# ============================================================
# workout_screen.R — CaTrack
# Active session screen: per-set logging, rest timer,
# last-session pre-fill, RPE, notes, exercise swap.
# Source this from global.R
# ============================================================

# Rest-timer + session-clock JS live statically in ui.R (loaded once). They
# used to be injected via tags$head on every re-render of this screen.

# Count only real (non-NULL) set logs. rv$set_logs[[we_id]] is a sparse list
# keyed by set_number, so length() overcounts when a set is skipped or logged
# out of order (e.g. logging the heavy top set first marked the whole exercise
# 100% done). Completion checks must use this, never length().
.n_logged <- function(logs) {
  if (is.null(logs) || length(logs) == 0) return(0L)
  sum(!vapply(logs, is.null, logical(1)))
}

# ── LOG FETCH (shared by history + last performance) ─────────
# One request using a PostgREST embedded (inner-join) filter on the slot's
# exercise_id. The old approach first fetched EVERY workout_exercises id for
# the exercise (including future, unlogged weeks) and pasted them all into an
# in.(...) URL that grew without bound. The embed also brings back the
# workout id (for grouping by SESSION, not UTC date) and the week number (to
# skip deload weeks when estimating strength).
.fetch_exercise_logs <- function(exercise_ids, user_id, token, limit = 500L) {
  ids <- unique(as.character(exercise_ids))
  ids <- ids[!is.na(ids) & nchar(ids) > 0]
  if (length(ids) == 0) return(NULL)
  logs <- sb_select("workout_set_logs", sprintf(paste0(
    "?user_id=eq.%s&is_warmup=eq.false",
    "&select=id,workout_exercise_id,weight_lbs,reps_completed,rpe_actual,notes,",
    "set_number,logged_at,",
    "workout_exercises!inner(exercise_id,rep_range_low,set_type,workout_id,workouts(week_number))",
    "&workout_exercises.exercise_id=in.(%s)",
    "&order=logged_at.desc&limit=%d"),
    user_id, paste(ids, collapse = ","), as.integer(limit)), token = token)
  if (is.null(logs) || nrow(logs) == 0) return(NULL)
  .flatten_log_embed(logs)
}

# Flatten the nested workout_exercises(...) embed into h_* columns.
.flatten_log_embed <- function(logs) {
  n  <- nrow(logs)
  we <- logs$workout_exercises
  col <- function(df, nm) {
    if (is.data.frame(df) && nm %in% names(df)) df[[nm]] else rep(NA, n)
  }
  logs$h_eid        <- as.character(col(we, "exercise_id"))
  logs$h_rl         <- suppressWarnings(as.integer(col(we, "rep_range_low")))
  logs$h_set_type   <- as.character(col(we, "set_type"))
  logs$h_workout_id <- as.character(col(we, "workout_id"))
  wk <- if (is.data.frame(we) && is.data.frame(we$workouts)) col(we$workouts, "week_number")
        else rep(NA, n)
  logs$h_week <- suppressWarnings(as.integer(wk))
  logs$workout_exercises <- NULL
  logs
}

.clean_note <- function(x) {
  n <- trimws(as.character(x %||% ""))
  if (n %in% c("", "NA", "NULL", "{}", "[]", "null")) "" else n
}

# ── EXERCISE HISTORY ─────────────────────────────────────────
# One row PER SET for the last n_sessions sessions, grouped by WORKOUT (the old
# UTC-date grouping split evening sessions across two days).
fetch_exercise_history <- function(exercise_id, user_id, token, n_sessions = 5) {
  logs <- tryCatch(.fetch_exercise_logs(exercise_id, user_id, token, limit = 120L),
                   error = \(e) NULL)
  if (is.null(logs) || nrow(logs) == 0) return(NULL)
  logs$date    <- local_date(logs$logged_at)
  logs$session <- ifelse(is.na(logs$h_workout_id), as.character(logs$date), logs$h_workout_id)
  sessions <- head(unique(logs$session), n_sessions)      # newest first
  do.call(rbind, lapply(sessions, function(sid) {
    day <- logs[logs$session == sid, ]
    sn  <- suppressWarnings(as.integer(day$set_number))
    day <- day[order(replace(sn, is.na(sn), .Machine$integer.max)), ]
    data.frame(session    = sid,
               date       = min(day$date, na.rm = TRUE),
               set_number = suppressWarnings(as.integer(day$set_number)),
               wt         = suppressWarnings(as.numeric(day$weight_lbs)),
               reps       = suppressWarnings(as.integer(day$reps_completed)),
               rpe        = suppressWarnings(as.numeric(day$rpe_actual)),
               note       = vapply(day$notes, .clean_note, character(1), USE.NAMES = FALSE),
               stringsAsFactors = FALSE)
  }))
}

# ── VARIANT-AWARE LAST PERFORMANCE ──────────────────────────
# The same lift can appear twice in a session (e.g. a heavy top-set and a
# lighter back-off set) as two workout_exercises rows sharing exercise_id but
# differing by rep range. Keying "last performance" on exercise_id alone made
# the heavy slot show the back-off's numbers (and vice versa). This matches
# each active slot to its OWN history by (exercise_id, rep_range_low), so the
# heavy slot pre-fills from the previous heavy, the back-off from the back-off.
# Deload-week sets (~60% load, far from failure) are skipped unless today is a
# deload too — they made the first week of Blocks B and C suggest ~40% too light.
# Returns a list keyed by the *current* workout_exercise id (we$id), each a
# data.frame of recent working sets (newest first) for that variant.
fetch_variant_last_perf <- function(active_we, user_id, token, current_week = NA) {
  if (is.null(active_we) || nrow(active_we) == 0) return(list())
  logs <- tryCatch(.fetch_exercise_logs(active_we$exercise_id, user_id, token, 500L),
                   error = \(e) NULL)
  if (is.null(logs) || nrow(logs) == 0) return(list())
  logs <- logs[!(logs$workout_exercise_id %in% active_we$id), , drop = FALSE]
  if (!isTRUE(is_deload_week(current_week)))
    logs <- logs[!is_deload_week(logs$h_week), , drop = FALSE]
  if (nrow(logs) == 0) return(list())

  cols <- c("weight_lbs", "reps_completed", "rpe_actual", "logged_at")
  out  <- list()
  for (j in seq_len(nrow(active_we))) {
    we_row  <- active_we[j, ]
    eid     <- as.character(we_row$exercise_id)
    rl      <- suppressWarnings(as.integer(we_row$rep_range_low))
    same_ex <- which(!is.na(logs$h_eid) & logs$h_eid == eid)
    if (length(same_ex) == 0) next
    # Prefer the same rep-range variant; fall back to any prior set of this lift
    variant <- same_ex[!is.na(logs$h_rl[same_ex]) & logs$h_rl[same_ex] == rl]
    idxs    <- if (length(variant) > 0) variant else same_ex
    out[[we_row$id]] <- logs[head(idxs, 10), cols]
  }
  out
}

# ── SUGGESTED WEIGHT (Nippard-style intensity-from-RIR scaling) ──
# Given last logged performance, estimate 1RM (Epley/Brzycki blend) and scale
# it to the current week's RIR + the rep-range midpoint. The lifter is free to
# override — this is a suggestion, not a prescription. NA if there's no data or
# the set type isn't rep-based (carries / holds log seconds; plyos are power).
#
# e1RM is RIR-ADJUSTED: Epley/Brzycki assume a set to failure, so a set logged
# at RPE 7 (3 in reserve) counts as reps + 3. Without this, every set logged
# short of failure under-estimated strength and the suggestion lagged behind.
#
# Math: %1RM ≈ 1 / (1 + (target_reps + RIR) / 30)   [Epley inverse]
#       suggested = e1RM × %1RM, rounded to 2.5 lb plate increments
#
# DATED PROGRAMS (dated = TRUE): the target effort comes from the SLOT's own
# rpe_target (RIR = 10 - rpe_target) — never the 12-week block RIR, which
# drops to 1.5 from week 5 and 0.5 from week 9 and would suggest loads far
# above an RPE-capped plan. No extra deload multiplier either: deload weeks
# already carry a lower rpe_target. If the slot has no rpe_target, no
# suggestion is made (safer than guessing).
suggest_weight <- function(last_log, target_reps, week_number, set_type = "working",
                           rpe_target = NA, dated = FALSE) {
  if (is.null(last_log)) return(NA_real_)
  if (!isTRUE(is_rep_based(set_type))) return(NA_real_)
  if (isTRUE(dated)) {
    rt <- suppressWarnings(as.numeric(rpe_target))
    if (length(rt) == 0 || is.na(rt[1])) return(NA_real_)
    w <- suppressWarnings(as.numeric(last_log$weight_lbs[1]))
    r <- suppressWarnings(as.integer(last_log$reps_completed[1]))
    if (length(w) == 0 || length(r) == 0 || is.na(w) || is.na(r) || w <= 0 || r <= 0)
      return(NA_real_)
    rpe <- suppressWarnings(as.numeric(last_log$rpe_actual[1]))
    rir_logged <- if (length(rpe) == 1 && !is.na(rpe) && rpe >= 5 && rpe <= 10)
                    min(4, 10 - rpe) else 0
    e1rm <- tryCatch(estimate_1rm(w, r + rir_logged), error = \(e) NA_real_)
    if (is.null(e1rm) || is.na(e1rm) || e1rm <= 0) return(NA_real_)
    rir <- max(0, min(10, 10 - rt[1]))
    wt  <- e1rm / (1 + (as.numeric(target_reps) + rir) / 30)
    return(round(wt / 2.5) * 2.5)
  }
  w <- suppressWarnings(as.numeric(last_log$weight_lbs[1]))
  r <- suppressWarnings(as.integer(last_log$reps_completed[1]))
  if (length(w) == 0 || length(r) == 0 || is.na(w) || is.na(r) || w <= 0 || r <= 0)
    return(NA_real_)
  rpe <- suppressWarnings(as.numeric(last_log$rpe_actual[1]))
  rir_logged <- if (length(rpe) == 1 && !is.na(rpe) && rpe >= 5 && rpe <= 10)
                  min(4, 10 - rpe) else 0

  # estimate_1rm() lives in progress_screen.R — sourced before runtime
  e1rm <- tryCatch(estimate_1rm(w, r + rir_logged), error = \(e) NA_real_)
  if (is.null(e1rm) || is.na(e1rm) || e1rm <= 0) return(NA_real_)

  # Effective RIR for this exact week — block target PLUS the week-in-block
  # modifier (base -> build -> peak). resolve_rir() lives in
  # program_generation.R (sourced first).
  wk     <- suppressWarnings(as.integer(week_number))
  if (length(wk) == 0 || is.na(wk)) wk <- 2L
  block  <- c("A","B","C")[min(3L, max(1L, ceiling(wk / 4)))]
  wib    <- ((wk - 1L) %% 4L) + 1L
  deload <- wib == 4L
  # Deload: compute at the block's normal RIR and take ~40% off, so the number
  # matches the deload banner (the +2 RIR modifier alone only lightens ~5%).
  rir <- if (deload) (BLOCK_PROFILES[[block]]$rir_target %||% 2.0)
         else tryCatch(resolve_rir(block, wib), error = \(e) 2.0)

  pct_1rm <- 1 / (1 + (as.numeric(target_reps) + as.numeric(rir)) / 30)
  wt      <- e1rm * pct_1rm
  if (deload) wt <- wt * 0.6
  round(wt / 2.5) * 2.5
}

# ── EXERCISE GROUP BUILDER ───────────────────────────────────
# Groups exercises by superset_group (adjacent rows with the same non-null
# superset_group share a block; each exercise with no superset_group is solo).
build_exercise_groups <- function(exercises) {
  group_order <- character(0)
  group_map   <- list()
  for (i in seq_len(nrow(exercises))) {
    sg_raw <- tryCatch(exercises$superset_group[i], error = \(e) NA)
    sg <- if (!is.null(sg_raw) && length(sg_raw) == 1 && !is.na(sg_raw))
      trimws(as.character(sg_raw)) else ""
    if (nchar(sg) == 0) {
      key <- paste0("solo_", i)
    } else {
      key <- paste0("ss_", sg)
    }
    if (!(key %in% group_order)) group_order <- c(group_order, key)
    group_map[[key]] <- c(group_map[[key]], i)
  }
  list(order = group_order, map = group_map)
}

# ── STOP / SWAP RULES (dated programs only) ─────────────────
# Shown on every session of a dated program. The stop list is always visible;
# the swap guidance is one tap away.
dated_safety_banner_ui <- function() {
  div(style = paste0("background:#1a0f0a; border:1px solid #7a3b14; border-radius:10px;",
                     "padding:10px 12px; margin-bottom:12px; font-size:11px; line-height:1.45;"),
      div(style = "color:#fbbf24; font-weight:700; margin-bottom:3px;",
          "Stop and call your care team if you have:"),
      div(style = "color:#ddd;",
          paste("vaginal bleeding, regular painful contractions, fluid leaking, shortness of",
                "breath before exertion, dizziness or fainting, headache, chest pain, calf pain",
                "or swelling, muscle weakness affecting balance, or reduced baby movement.")),
      tags$details(style = "margin-top:6px;",
        tags$summary(style = "color:#E0A94A; cursor:pointer; font-weight:600;",
                     "Swap and carry on when…"),
        tags$ul(style = "margin:6px 0 0 0; padding-left:16px; color:#bbb;",
          tags$li("Lightheaded, nauseous or short of breath lying flat → use the non-supine swap now and in later sessions."),
          tags$li("Pain at the pubic bone, SI joint, groin or hip on single-leg or wide-stance moves → Pain swap 1."),
          tags$li("Belly pressure or discomfort on the bench or lying face-down → Pain swap 1."),
          tags$li("Low-back pain on hinges → Cable Pull-Through or a lighter load."),
          tags$li("Doming, pelvic heaviness or new leakage during a move → lighter load, smaller range, or the swap."),
          tags$li("Exhale on the effort of every lift and never hold your breath. Stay at or under the RPE shown; no sets to failure."))))
}

# ── WORKOUT SCREEN UI ────────────────────────────────────────
workout_screen_ui <- function(workout, exercises, last_perf_map,
                              set_logs_rv, timer_active,
                              history_map = list(), program = NULL) {
  dated <- isTRUE(is_dated_program(program))

  if (is.null(workout) || is.null(exercises)) {
    return(div(style = "padding:40px; text-align:center; color:#555;",
               "Loading session..."))
  }

  wo        <- if (is.data.frame(workout)) workout[1, ] else workout
  is_review <- isTRUE(
    !is.null(wo$completed_at) && !is.na(wo$completed_at) &&
      nchar(as.character(wo$completed_at)) > 5
  )
  n_ex      <- nrow(exercises)
  completed <- sum(sapply(seq_len(n_ex), function(i) {
    we_id <- exercises$id[i]
    logs  <- set_logs_rv[[we_id]]
    .n_logged(logs) >= exercises$prescribed_sets[i]
  }))
  pct <- if (n_ex > 0) round(100 * completed / n_ex) else 0L

  # Build exercise groups for block-style display
  grp         <- build_exercise_groups(exercises)
  group_order <- grp$order
  group_map   <- grp$map

  # Block accent colors (cycle through these)
  BLOCK_COLORS <- c("#1D9E75", "#2979FF", "#9C27B0", "#FF7043", "#FF9800", "#00ACC1")

  wo_id <- tryCatch(as.character(wo$id[1]), error = \(e) "unknown")
  rpe_lbl <- function(x) {
    v <- suppressWarnings(as.numeric(x))
    if (length(v) == 0 || is.na(v)) "—" else as.character(v)
  }

  tagList(
    # Session clock (function defined once in ui.R). A body <script> is
    # replaced with the DOM on each re-render instead of piling up in <head>.
    if (!is_review && .is_uuid(wo_id))
      tags$script(HTML(sprintf(
        "if(window.ctStartSessionTimer)ctStartSessionTimer('%s');", wo_id))),

    # ── Top nav row ───────────────────────────────────────────
    div(style = paste0(
          "display:flex; align-items:center; gap:10px;",
          "margin-bottom:14px; padding:0 2px;"),
        tags$button("←",
                    style = paste0("background:#1e1e1e; border:none; border-radius:10px;",
                                   "width:38px; height:38px; font-size:17px; color:#aaa;",
                                   "cursor:pointer; flex-shrink:0; display:flex;",
                                   "align-items:center; justify-content:center;"),
                    onclick = "Shiny.setInputValue('close_workout', Math.random(), {priority:'event'})"),
        div(style = "flex:1; text-align:center;",
            div(style = "font-size:10px; color:#444; text-transform:uppercase; letter-spacing:0.07em;",
                paste0("Week ", wo$week_number, " · Day ", wo$session_number,
                       if (dated) paste0(" · ", dated_week_tag(program, wo$week_number)) else "")),
            div(style = "font-size:15px; font-weight:700; color:#f0f0f0; line-height:1.2;",
                wo$session_label),
            if (dated && !is.na(dated_size_line(program, wo$week_number)))
              div(style = "font-size:10px; color:#5DCAA5; margin-top:2px;",
                  dated_size_line(program, wo$week_number))
        ),
        div(style = "width:38px; text-align:right;") # spacer to center title
    ),

    # ── Stop / swap rules (dated programs only) ───────────────
    if (dated) dated_safety_banner_ui(),

    # ── Session elapsed timer ─────────────────────────────────
    if (!is_review)
      div(style = "text-align:center; margin-bottom:12px;",
          div(id    = "session-elapsed",
              style = paste0("font-size:44px; font-weight:700; color:#f0f0f0;",
                             "letter-spacing:-1px; font-variant-numeric:tabular-nums;",
                             "line-height:1;"),
              "0:00"),
          div(style = "font-size:10px; color:#333; text-transform:uppercase;",
              "elapsed")
      ),

    # ── Segmented progress bar ────────────────────────────────
    div(style = "margin-bottom:16px;",
        div(style = "display:flex; justify-content:space-between; margin-bottom:5px;",
            div(style = "font-size:11px; color:#444;",
                paste0(completed, " / ", n_ex, " done")),
            div(style = "font-size:11px; font-weight:700; color:#1D9E75;",
                paste0(pct, "%"))
        ),
        div(style = "display:flex; gap:2px; height:4px;",
            lapply(seq_len(n_ex), function(i) {
              we_id <- exercises$id[i]
              logs  <- set_logs_rv[[we_id]]
              done  <- .n_logged(logs) >= exercises$prescribed_sets[i]
              div(style = paste0("flex:1; border-radius:2px; background:",
                                 if (done) "#1D9E75" else "#222", ";"))
            })
        )
    ),

    # ── Review mode banner ────────────────────────────────────
    if (is_review)
      div(style = paste0("background:#061a12; border:1px solid #0F6E56; border-radius:10px;",
                         "padding:10px 14px; margin-bottom:12px;",
                         "display:flex; align-items:center; gap:10px;"),
          div(style = "color:#4ade80; font-size:17px;", "✓"),
          div(
            div(style = "font-size:13px; font-weight:600; color:#4ade80;",
                "Session Complete — Review Mode"),
            div(style = "font-size:11px; color:#555; margin-top:2px;",
                tryCatch(
                  paste0("Completed ",
                         format(as.POSIXct(wo$completed_at), "%b %d at %I:%M %p")),
                  error = \(e) "Previously completed"
                ))
          )
      ),

    # ── Exercise blocks ───────────────────────────────────────
    lapply(seq_along(group_order), function(g_idx) {
      key         <- group_order[[g_idx]]
      row_indices <- group_map[[key]]
      is_ss       <- startsWith(key, "ss_")
      block_color <- BLOCK_COLORS[((g_idx - 1L) %% length(BLOCK_COLORS)) + 1L]

      # Block completion
      block_done <- all(sapply(row_indices, function(i) {
        we_id <- exercises$id[i]
        logs  <- set_logs_rv[[we_id]]
        .n_logged(logs) >= exercises$prescribed_sets[i]
      }))

      # Meta from first exercise in the block
      first_we   <- exercises[row_indices[1], ]
      n_sets     <- first_we$prescribed_sets
      rest_s     <- first_we$rest_seconds
      rest_label <- if (rest_s >= 60)
        paste0(round(rest_s / 60, 1), " min rest")
      else
        paste0(rest_s, "s rest")

      accent <- if (block_done) "#1D9E75" else block_color

      div(style = paste0(
            "background:#141414; border-radius:14px; margin-bottom:12px;",
            "overflow:hidden; border:1px solid ",
            if (block_done) "#0F6E56" else "#1c1c1c", ";"),

          # Block header
          div(style = paste0(
                "background:", accent, "18;",
                "border-bottom:1px solid ", accent, "30;",
                "padding:10px 14px;",
                "display:flex; justify-content:space-between; align-items:center;"),
              div(style = "display:flex; align-items:center; gap:8px;",
                  # Label pill
                  div(style = paste0(
                        "background:", accent, "; color:#fff;",
                        "font-size:10px; font-weight:700;",
                        "border-radius:6px; padding:3px 9px;",
                        "text-transform:uppercase; letter-spacing:0.05em;"),
                      if (is_ss) "Superset" else paste0("Block ", g_idx)
                  ),
                  div(style = "font-size:11px; color:#888;",
                      paste0(n_sets, " sets · ", rest_label))
              ),
              # Right badge: done check OR "×N" sets badge
              if (block_done)
                div(style = paste0("color:#1D9E75; font-size:15px; font-weight:700;"), "✓")
              else
                div(style = paste0(
                      "background:", accent, "18;",
                      "color:", accent, ";",
                      "font-size:10px; font-weight:700;",
                      "border-radius:10px; padding:2px 8px;",
                      "border:1px solid ", accent, "40;"),
                    paste0("×", n_sets))
          ),

          # Exercises inside the block
          lapply(seq_along(row_indices), function(ex_in_block) {
            i        <- row_indices[ex_in_block]
            we       <- exercises[i, ]
            # Carries / isometric holds log SECONDS in the reps field.
            rep_unit <- if (isTRUE(as.character(we$set_type) %in% c("carry", "isometric")) ||
                            (dated && isTRUE(as.character(we$set_type) == "timed")))
                          " sec" else " reps"
            ex_info  <- tryCatch(we$exercises, error = \(e) NULL)
            ex_name  <- if (!is.null(ex_info) && !is.null(ex_info$name))
              ex_info$name else paste("Exercise", i)
            ex_cat   <- if (!is.null(ex_info) && !is.null(ex_info$category))
              ex_info$category else ""
            yt_url   <- if (!is.null(ex_info) &&
                            !is.null(ex_info$youtube_url) &&
                            !is.na(ex_info$youtube_url))
              ex_info$youtube_url else NULL
            note_tip <- if (!is.null(ex_info) &&
                            !is.null(ex_info$coaching_note) &&
                            !is.na(ex_info$coaching_note))
              ex_info$coaching_note else NULL

            # Muscle display string
            prim_raw <- if (!is.null(ex_info) && !is.null(ex_info$primary_muscles))
              ex_info$primary_muscles else NULL
            muscles_display <- tryCatch({
              m <- unlist(prim_raw)
              m <- m[nchar(trimws(m)) > 0]
              if (length(m) > 0)
                tools::toTitleCase(paste(gsub("_", " ", head(m, 2)), collapse = ", "))
              else
                tools::toTitleCase(gsub("_", " ", ex_cat))
            }, error = \(e) tools::toTitleCase(gsub("_", " ", ex_cat)))

            # Rep-matched last performance: find the most recent log whose
            # reps fall within this exercise's target range. Falls back to
            # the most recent log if no rep-matched entry exists.
            last <- tryCatch({
              # Keyed by this slot's id (we$id) so heavy and back-off variants
              # of the same lift pull their own history, not each other's.
              df <- last_perf_map[[we$id]]
              if (is.null(df) || nrow(df) == 0) {
                NULL
              } else {
                rep_lo <- tryCatch(as.integer(we$rep_range_low),  error = \(e) NA_integer_)
                rep_hi <- tryCatch(as.integer(we$rep_range_high), error = \(e) NA_integer_)
                if (!is.na(rep_lo) && !is.na(rep_hi)) {
                  matched <- df[!is.na(df$reps_completed) &
                                df$reps_completed >= rep_lo &
                                df$reps_completed <= (rep_hi + 2L), ]
                  if (nrow(matched) > 0) matched[1, ] else df[1, ]
                } else df[1, ]
              }
            }, error = \(e) NULL)
            we_logs  <- set_logs_rv[[we$id]] %||% list()
            n_logged <- .n_logged(we_logs)
            is_complete <- n_logged >= we$prescribed_sets

            ex_last_note <- tryCatch({
              last_entry <- if (length(we_logs) > 0) we_logs[[length(we_logs)]] else NULL
              raw <- if (!is.null(last_entry)) last_entry$notes else NULL
              s   <- tryCatch(as.character(raw %||% ""), error = \(e) "")
              if (s %in% c("", "NA", "{}", "[]", "null")) "" else s
            }, error = \(e) "")

            # Separator between exercises in a superset
            sep <- if (is_ss && ex_in_block > 1)
              div(style = paste0(
                    "display:flex; align-items:center; gap:8px;",
                    "padding:0 14px; margin:0;"),
                  div(style = "flex:1; height:1px; background:#1e1e1e;"),
                  div(style = "font-size:10px; color:#666; font-weight:600;",
                      "SUPERSET"),
                  div(style = "flex:1; height:1px; background:#1e1e1e;")
              )
            else NULL

            tagList(
              sep,
              div(style = "padding:12px 14px;",

                  # ── Exercise header: info + action btns ──
                  div(style = "display:flex; align-items:flex-start; gap:10px; margin-bottom:10px;",

                      # Name + tags
                      div(style = "flex:1; min-width:0;",
                          div(style = paste0(
                                "font-size:15px; font-weight:700; color:#f0f0f0;",
                                "line-height:1.2; margin-bottom:4px;"),
                              ex_name,
                              if (isTRUE(we$is_swapped))
                                span(style = paste0(
                                       "font-size:9px; color:#FF9800;",
                                       "background:#2d1e00; border:1px solid #FF980050;",
                                       "border-radius:4px; padding:2px 5px;",
                                       "margin-left:6px; vertical-align:middle;"),
                                     "SUBST"),
                              if (is_complete)
                                span(style = "color:#1D9E75; margin-left:6px; font-size:13px;",
                                     "✓")),
                          div(style = "display:flex; flex-wrap:wrap; gap:4px; align-items:center;",
                              if (nchar(muscles_display) > 0)
                                span(style = paste0(
                                       "font-size:10px; color:#aaa;",
                                       "background:#1e1e1e; border-radius:4px; padding:2px 7px;"),
                                     muscles_display),
                              if (nchar(ex_cat) > 0)
                                span(style = paste0(
                                       "font-size:10px; color:#777;",
                                       "background:#1a1a1a; border-radius:4px; padding:2px 7px;"),
                                     tools::toTitleCase(gsub("_", " ", ex_cat)))
                          ),
                          div(style = "font-size:11px; color:#888; margin-top:4px;",
                              paste0(we$rep_range_low, "–", we$rep_range_high, rep_unit,
                                     " · RPE ", rpe_lbl(we$rpe_target)))
                      ),

                      # Action buttons (stacked)
                      div(style = "display:flex; flex-direction:column; gap:4px; flex-shrink:0;",
                          if (!is.null(yt_url))
                            tags$button("▶",
                                        style = paste0(
                                          "background:#1e1e1e; border:none; border-radius:7px;",
                                          "padding:6px 8px; font-size:12px; color:#888;",
                                          "cursor:pointer;"),
                                        title   = "Watch demo",
                                        onclick = sprintf(
                                          "window.open('%s','_blank'); return false;", yt_url)),
                          tags$button("⇄",
                                      style = paste0(
                                        "background:#1e1e1e; border:none; border-radius:7px;",
                                        "padding:6px 8px; font-size:13px; color:#888;",
                                        "cursor:pointer;"),
                                      title   = "Swap exercise",
                                      onclick = sprintf(
                                        "Shiny.setInputValue('swap_exercise','%s|%s',{priority:'event'})",
                                        we$id, we$exercise_id))
                      )
                  ),

                  # Coaching tip
                  if (!is.null(note_tip))
                    div(style = paste0(
                          "background:#061a12; border-left:2px solid #1D9E75;",
                          "border-radius:0 7px 7px 0; padding:7px 10px;",
                          "font-size:11px; color:#5DCAA5; margin-bottom:10px; line-height:1.4;"),
                        note_tip),

                  # Last performance reference + smart suggestion
                  {
                    target_reps_mid <- (we$rep_range_low + we$rep_range_high) / 2
                    suggested_wt    <- if (!is.null(last))
                      suggest_weight(last, target_reps_mid, wo$week_number, we$set_type,
                                     rpe_target = we$rpe_target, dated = dated)
                      else NA_real_
                    if (!is.null(last)) {
                      tagList(
                        div(style = "font-size:11px; color:#888; margin-bottom:2px;",
                            paste0("Last: ",
                                   if ("weight_lbs" %in% names(last) && !is.na(last$weight_lbs))
                                     paste0(last$weight_lbs, " lbs × ")
                                   else "BW × ",
                                   if ("reps_completed" %in% names(last)) last$reps_completed else "?",
                                   rep_unit,
                                   if ("rpe_actual" %in% names(last) && !is.na(last$rpe_actual))
                                     paste0(" @ RPE ", last$rpe_actual) else "")),
                        if (!is.na(suggested_wt) && suggested_wt > 0)
                          div(style = "font-size:11px; color:#5DCAA5; margin-bottom:8px;",
                              paste0("Suggested today: ", suggested_wt, " lbs × ",
                                     we$rep_range_low, "–", we$rep_range_high, " reps"))
                        else
                          div(style = "margin-bottom:8px;")
                      )
                    }
                  },

                  # Warmup sets note
                  if (!is.null(we$warmup_sets) && !is.na(we$warmup_sets) && we$warmup_sets > 0)
                    div(style = "font-size:11px; color:#777; margin-bottom:8px;",
                        paste0(we$warmup_sets, " warm-up set(s) before working sets")),

                  # Drop set notice
                  if (!is.null(we$set_type) && !is.na(we$set_type) && we$set_type == "drop_set")
                    div(style = paste0(
                          "background:#1a1200; border-left:2px solid #FF9800;",
                          "border-radius:0 7px 7px 0; padding:6px 10px;",
                          "font-size:11px; color:#FF9800; margin-bottom:8px;"),
                        "Last set: DROP SET — reduce weight ~50% and push for max reps"),

                  # Isometric hold notice — for these the REPS field is SECONDS
                  if (!is.null(we$set_type) && !is.na(we$set_type) && we$set_type == "isometric")
                    div(style = paste0(
                          "background:#07141a; border-left:2px solid #2979FF;",
                          "border-radius:0 7px 7px 0; padding:6px 10px;",
                          "font-size:11px; color:#5DA9FF; margin-bottom:8px;"),
                        paste0("ISOMETRIC HOLD — enter SECONDS held in the reps field ",
                               "(target ", we$rep_range_low, "–", we$rep_range_high,
                               "s). Add load if you can hold past the range.")),

                  # Plyometric notice — quality over fatigue
                  if (!is.null(we$set_type) && !is.na(we$set_type) && we$set_type == "plyometric")
                    div(style = paste0(
                          "background:#0a1a10; border-left:2px solid #1D9E75;",
                          "border-radius:0 7px 7px 0; padding:6px 10px;",
                          "font-size:11px; color:#5DCAA5; margin-bottom:8px;"),
                        "EXPLOSIVE — maximal intent, full recovery between sets. Stop if reps slow down; this is for power, not fatigue."),

                  # Loaded-carry notice — reps field = time held / steps taken
                  if (!is.null(we$set_type) && !is.na(we$set_type) && we$set_type == "carry")
                    div(style = paste0(
                          "background:#14100a; border-left:2px solid #C98A2B;",
                          "border-radius:0 7px 7px 0; padding:6px 10px;",
                          "font-size:11px; color:#E0A94A; margin-bottom:8px;"),
                        paste0("LOADED CARRY — put the load in the weight field and the TIME (sec) ",
                               "or steps in the reps field (target ", we$rep_range_low, "–",
                               we$rep_range_high, "s). Walk tall, ribs down; progress by adding time or load.")),

                  # ── Set logging grid ─────────────────────────────────
                  div(
                    # Column headers
                    div(style = paste0(
                          "display:grid;",
                          "grid-template-columns:24px 1fr 1fr 50px 34px;",
                          "gap:4px; padding:0 2px 5px; border-bottom:1px solid #222;",
                          "margin-bottom:5px;"),
                        div(style = "font-size:9px; color:#666; text-transform:uppercase; text-align:center;", "SET"),
                        div(style = "font-size:9px; color:#666; text-transform:uppercase;", "WEIGHT (lbs)"),
                        div(style = "font-size:9px; color:#666; text-transform:uppercase;", "REPS"),
                        div(style = "font-size:9px; color:#666; text-transform:uppercase;", "RPE"),
                        div()
                    ),

                    # Set rows — each set has its own notes input below it
                    # so notes are *per-set*, not shared across the exercise.
                    lapply(seq_len(we$prescribed_sets), function(s) {
                      set_key   <- paste0(we$id, "_s", s)
                      note_key  <- paste0("note_", we$id, "_s", s)
                      log_entry <- if (s <= length(we_logs)) we_logs[[s]] else NULL
                      # editing=TRUE re-opens a previously logged set for correction —
                      # the green ✓ button toggles this on, log_set toggles it off.
                      is_editing <- isTRUE(tryCatch(log_entry$editing, error = \(e) FALSE))
                      is_logged <- !is.null(log_entry) && !is_editing
                      is_drop   <- !is.null(we$set_type) && !is.na(we$set_type) &&
                                   we$set_type == "drop_set" && s == we$prescribed_sets

                      # Per-set note default: only show the saved note for an
                      # already-logged (or being-edited) set. Fresh sets
                      # start blank — copying from the previous set was
                      # confusing on drop sets where the lifter typically
                      # wants a *different* observation than set 1.
                      # Drafts in localStorage are restored client-side
                      # without overwriting an already-saved note.
                      set_note_default <- tryCatch({
                        raw <- if (is_logged || is_editing) log_entry$notes else NULL
                        n <- as.character(raw %||% "")
                        if (n %in% c("", "NA", "{}", "[]", "null")) "" else n
                      }, error = \(e) "")

                      # When editing a previously logged set, defaults must
                      # come from the stored values, NOT from a fresh
                      # suggestion — otherwise the lifter can't correct a typo
                      # without retyping everything from scratch.
                      def_weight <- if (is_logged || is_editing) log_entry$weight_lbs
                        else if (is_drop && s > 1 && length(we_logs) >= s - 1) {
                          # Pre-fill drop set at ~50% of previous set
                          prev_w <- we_logs[[s-1]]$weight_lbs
                          if (!is.null(prev_w) && !is.na(prev_w)) round(prev_w * 0.5 / 2.5) * 2.5
                          else NA
                        }
                        else if (s > 1 && length(we_logs) >= s - 1) we_logs[[s-1]]$weight_lbs
                        else if (!is.null(last)) {
                          # First set with no current data: use Nippard-style
                          # suggestion derived from e1RM × block RIR target.
                          tr_mid <- (we$rep_range_low + we$rep_range_high) / 2
                          sugg   <- suggest_weight(last, tr_mid, wo$week_number, we$set_type,
                                                   rpe_target = we$rpe_target, dated = dated)
                          if (!is.na(sugg) && sugg > 0) sugg else last$weight_lbs
                        }
                        else NA
                      # Rep nudge (double progression): suggest one more rep than
                      # last time, toward the top of the range. Once you cap the
                      # range, reset to the bottom (the load suggestion has stepped
                      # up by then). Editing/logged sets keep their stored value.
                      def_reps <- if (is_logged || is_editing) log_entry$reps_completed
                        else if (!is.null(last)) {
                          lr <- suppressWarnings(as.integer(last$reps_completed))
                          lo <- suppressWarnings(as.integer(we$rep_range_low))
                          hi <- suppressWarnings(as.integer(we$rep_range_high))
                          if (!is.na(lr) && !is.na(lo) && !is.na(hi)) {
                            if (lr >= hi) lo else min(hi, lr + 1L)
                          } else if (!is.na(lr)) lr else we$rep_range_low
                        }
                        else we$rep_range_low
                      def_rpe  <- tryCatch({
                        raw <- if (is_logged || is_editing) log_entry$rpe_actual
                          else if (s > 1 && length(we_logs) >= s - 1) we_logs[[s-1]]$rpe_actual
                          else if (!is.null(last) && !is.na(last$rpe_actual)) last$rpe_actual
                          else NA
                        if (!is.null(raw) && length(raw) > 0 && !is.na(raw))
                          as.integer(round(as.numeric(raw))) else NA
                      }, error = \(e) NA)

                      input_bg  <- if (is_logged) "#071a10" else if (is_drop) "#1a1200" else "#0d0d0d"
                      input_bdr <- if (is_logged) "#0F6E56" else if (is_drop) "#FF9800" else "#1e1e1e"

                      tagList(
                      div(style = paste0(
                            "display:grid;",
                            "grid-template-columns:24px 1fr 1fr 50px 34px;",
                            "gap:4px; align-items:center;",
                            "padding:4px 2px; border-radius:7px; margin-bottom:3px;",
                            if (is_logged) " background:#071a10;"
                            else if (is_drop) " background:#1a1200;"
                            else ""),

                          # Set number (shows "DROP" for drop set row)
                          div(style = paste0(
                                "font-size:10px; font-weight:700; text-align:center; ",
                                if (is_logged && is_drop) "color:#FF9800;"
                                else if (is_logged) "color:#1D9E75;"
                                else if (is_drop) "color:#FF9800;"
                                else "color:#777;"),
                              if (is_drop) "DROP" else s),

                          # Weight input
                          tags$input(
                            type        = "number",
                            id          = paste0("w_", set_key),
                            value       = if (!is.na(def_weight %||% NA)) def_weight else "",
                            placeholder = if (!is.null(last) && !is.na(last$weight_lbs))
                              as.character(last$weight_lbs) else "lbs",
                            min = "0", step = "2.5",
                            style = paste0(
                              "background:", input_bg, ";",
                              "border:1px solid ", input_bdr, ";",
                              "color:#f0f0f0; border-radius:7px; padding:6px 8px;",
                              "font-size:13px; width:100%; box-sizing:border-box;"),
                            class        = "ct-set-input",
                            `data-we-id` = we$id,
                            `data-set`   = s,
                            `data-type`  = "weight"
                          ),

                          # Reps input
                          tags$input(
                            type        = "number",
                            id          = paste0("r_", set_key),
                            value       = if (!is.na(def_reps %||% NA)) def_reps else "",
                            placeholder = as.character(we$rep_range_low),
                            min = "0", step = "1",
                            style = paste0(
                              "background:", input_bg, ";",
                              "border:1px solid ", input_bdr, ";",
                              "color:#f0f0f0; border-radius:7px; padding:6px 8px;",
                              "font-size:13px; width:100%; box-sizing:border-box;"),
                            class        = "ct-set-input",
                            `data-we-id` = we$id,
                            `data-set`   = s,
                            `data-type`  = "reps"
                          ),

                          # RPE input
                          tags$input(
                            type        = "number",
                            id          = paste0("rpe_", set_key),
                            value       = if (!is.na(def_rpe %||% NA)) as.integer(def_rpe) else "",
                            placeholder = if (rpe_lbl(we$rpe_target) == "—") "RPE" else as.character(round(as.numeric(we$rpe_target))),
                            min = "0", max = "10", step = "1",
                            style = paste0(
                              "background:", input_bg, ";",
                              "border:1px solid ", input_bdr, ";",
                              "color:#f0f0f0; border-radius:7px; padding:6px 8px;",
                              "font-size:13px; width:100%; box-sizing:border-box;"),
                            `data-we-id` = we$id,
                            `data-set`   = s,
                            `data-type`  = "rpe"
                          ),

                          # Log / check button
                          # Completed = filled green ✓ (tap to edit)
                          # Incomplete = empty grey circle (tap to log)
                          if (is_logged)
                            tags$button(
                              "✓",
                              title = "Tap to edit",
                              style = paste0(
                                "background:#1D9E75; color:#fff; border:none;",
                                "border-radius:7px; font-size:17px; font-weight:700;",
                                "cursor:pointer;",
                                "width:34px; height:34px; display:flex;",
                                "align-items:center; justify-content:center; line-height:1;"),
                              onclick = sprintf(
                                "Shiny.setInputValue('edit_set','%s|%d',{priority:'event'})",
                                we$id, s))
                          else
                            tags$button(
                              "○",
                              style = paste0(
                                "background:#1a1a1a; color:#555; border:1.5px solid #333;",
                                "border-radius:7px; font-size:18px; cursor:pointer;",
                                "width:34px; height:34px; display:flex;",
                                "align-items:center; justify-content:center; line-height:1;"),
                              # Flush the current field values to the server in the
                              # SAME input batch as the log event, so an edit always
                              # saves even if the per-set 'input' listener was lost on
                              # a re-render (root cause of "edits don't save").
                              onclick = sprintf(
                                paste0("(function(){var b='%s_s%d';",
                                       "['w_','r_','rpe_','note_'].forEach(function(p){",
                                       "var el=document.getElementById(p+b);",
                                       "if(el&&window.Shiny&&Shiny.setInputValue)Shiny.setInputValue(p+b,el.value);});",
                                       "Shiny.setInputValue('log_set','%s|%d',{priority:'event'});})()"),
                                we$id, s, we$id, s))
                      ),
                      # Per-set notes input — small, inline, one per set.
                      # localStorage-backed so reconnects don't wipe a draft.
                      div(style = "margin:0 0 6px 28px;",
                          tags$input(
                            type        = "text",
                            id          = note_key,
                            value       = set_note_default,
                            placeholder = sprintf("Set %d note (optional)...", s),
                            style       = paste0(
                              "background:#0d0d0d; border:1px solid #1a1a1a;",
                              "color:#aaa; border-radius:6px; padding:5px 8px;",
                              "font-size:11px; width:calc(100% - 28px); box-sizing:border-box;",
                              "font-family:inherit;")
                          ),
                          tags$script(HTML(sprintf("
(function() {
  // Crash-safe set inputs: mirror weight/reps/RPE/note to localStorage so a
  // disconnect + reload never loses what you typed. On reload the draft is
  // restored (it only exists if you actually edited the field, so it beats
  // the pre-filled suggestion); once the set is saved to the server the draft
  // is cleared. Also flushes the value to Shiny immediately — the default
  // input binding only fires on blur, and mobile taps the log button first.
  var wid = '%s', sn = %d, logged = %s;
  var base = wid + '_s' + sn;
  var pairs = [
    ['w_'   + base, 'catrack_draft_w_'    + base],
    ['r_'   + base, 'catrack_draft_r_'    + base],
    ['rpe_' + base, 'catrack_draft_rpe_'  + base],
    ['note_'+ base, 'catrack_draft_note_' + base]
  ];
  pairs.forEach(function(p) {
    var id = p[0], key = p[1];
    var inp = document.getElementById(id);
    if (!inp) return;
    if (logged) {
      localStorage.removeItem(key);
    } else {
      var saved = localStorage.getItem(key);
      if (saved !== null && saved !== '') inp.value = saved;
    }
    if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue(id, inp.value);
    inp.addEventListener('input', function() {
      localStorage.setItem(key, inp.value);
      if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue(id, inp.value);
    });
  });
})();
", we$id, s, tolower(as.character(is_logged)))))
                      )
                      )  # end tagList wrapping set row + note
                    })
                  ),  # end set grid

                  # Exercise history (collapsible, lazy-loaded)
                  {
                    hist <- history_map[[we$exercise_id]]
                    if (!is.null(hist) && is.data.frame(hist) && nrow(hist) > 0) {
                      div(style = "margin-top:8px;",
                          # open = TRUE renders <details open> so history shows immediately
                          tags$details(open = TRUE,
                            tags$summary(
                              style = paste0(
                                "font-size:11px; color:#888; cursor:pointer; padding:3px 0;",
                                "list-style:none; -webkit-user-select:none; user-select:none;"),
                              "History"),
                            # hist is one row PER SET; group by session (workout)
                            # and show every set's weight × reps × RPE with its
                            # own note beside it.
                            div(style = "margin-top:6px; display:flex; flex-direction:column; gap:6px;",
                                lapply(unique(hist$session %||% hist$date), function(sid) {
                                  sets <- if ("session" %in% names(hist))
                                            hist[hist$session == sid, ] else hist[hist$date == sid, ]
                                  div(style = paste0(
                                        "padding:6px 8px; background:#0d0d0d; border-radius:6px;",
                                        "font-size:11px;"),
                                      div(style = "color:#888; font-weight:600; margin-bottom:3px;",
                                          format(sets$date[1], "%b %d")),
                                      div(style = "display:flex; flex-direction:column; gap:2px;",
                                          lapply(seq_len(nrow(sets)), function(k) {
                                            r <- sets[k, ]
                                            has_note <- !is.na(r$note) && nchar(r$note) > 0
                                            div(
                                              div(style = "display:flex; justify-content:space-between; gap:8px;",
                                                  span(style = "color:#777;",
                                                       if (!is.na(r$set_number)) paste0("Set ", r$set_number) else "Set"),
                                                  span(style = "color:#cfcfcf;",
                                                       paste0(if (!is.na(r$wt)) paste0(r$wt, " lbs") else "BW",
                                                              " × ", if (!is.na(r$reps)) r$reps else "—", rep_unit,
                                                              if (!is.na(r$rpe)) paste0("  ·  RPE ", r$rpe) else ""))),
                                              if (has_note)
                                                div(style = "color:#5DCAA5; font-style:italic; font-size:10px; margin-top:1px;",
                                                    paste0("\U0001F4DD ", r$note))
                                            )
                                          }))
                                  )
                                })
                            )
                          )
                      )
                    } else if (is.null(hist)) {
                      div(style = "margin-top:8px;",
                          tags$button(
                            "History",
                            style = paste0(
                              "background:none; border:1px solid #333;",
                              "border-radius:6px; padding:5px 10px;",
                              "font-size:11px; color:#777; cursor:pointer;"),
                            onclick = sprintf(
                              "Shiny.setInputValue('load_exercise_history','%s',{priority:'event'})",
                              we$exercise_id))
                      )
                    } else {
                      # Loaded, but this exercise has never been logged.
                      div(style = "margin-top:8px; font-size:11px; color:#555;",
                          "No history yet — this is your first time logging it.")
                    }
                  }

              ) # end exercise padding div
            ) # end tagList
          }) # end lapply exercises in block
      ) # end block card
    }), # end lapply groups

    # ── Action buttons ────────────────────────────────────────
    div(style = "margin-top:20px; padding-bottom:28px;",
        if (is_review) {
          tags$button(
            "← Back to Calendar",
            style = paste0(
              "width:100%; background:#1e1e1e; color:#aaa; border:none;",
              "border-radius:12px; padding:14px; font-size:14px;",
              "font-weight:600; cursor:pointer;"),
            onclick = "Shiny.setInputValue('close_workout', Math.random(), {priority:'event'})")
        } else {
          tagList(
            tags$button(
              "Finish Session",
              style = paste0(
                "width:100%; background:#1D9E75; color:#fff; border:none;",
                "border-radius:14px; padding:16px; font-size:16px;",
                "font-weight:700; cursor:pointer; letter-spacing:0.02em;",
                "box-shadow:0 4px 20px rgba(29,158,117,0.35);"),
              # Push elapsed time from the JS-side localStorage timer
              # before firing finish_session. The R-side
              # rv$session_start_time is lost when the websocket
              # reconnects mid-session, so without this the summary's
              # Duration tile shows "—" for any session that
              # disconnected (which on Posit Connect is most of them).
              onclick = sprintf(
                paste0("var k='catrack_ws_start_%s';",
                       "var st=parseInt(localStorage.getItem(k),10);",
                       "var el=(st&&!isNaN(st))?Math.floor((Date.now()-st)/1000):0;",
                       "Shiny.setInputValue('session_elapsed_secs',el,{priority:'event'});",
                       "Shiny.setInputValue('finish_session',Math.random(),{priority:'event'});",
                       "localStorage.removeItem(k);"),
                tryCatch(as.character(wo$id[1]), error = \(e) "unknown"))),
            tags$button(
              "← Close",
              style = paste0(
                "width:100%; background:none; color:#444; border:none;",
                "border-radius:12px; padding:12px; font-size:13px;",
                "cursor:pointer; margin-top:8px;"),
              onclick = "Shiny.setInputValue('close_workout', Math.random(), {priority:'event'})")
          )
        }
    )
  ) # end tagList
}

# ── SWAP MODAL UI ─────────────────────────────────────────────
swap_modal_ui <- function(we_id, exercise_id, suggestions) {
  div(style = paste0(
        "position:fixed; top:0; left:0; right:0; bottom:0;",
        "background:rgba(0,0,0,0.88); z-index:200;",
        "display:flex; align-items:flex-end; justify-content:center;"),
      div(style = paste0(
            "background:#141414; border-radius:20px 20px 0 0;",
            "width:100%; max-width:480px; padding:24px 24px 32px;",
            "border-top:1px solid #222;"),

          tags$script(HTML(sprintf("
            window._swapWeId   = '%s';
            window._swapExId   = null;
            window._swapScope  = 'session';

            function swapSelectEx(el, exId) {
              document.querySelectorAll('.swap-card').forEach(function(c) {
                c.style.border = '1px solid #242424';
                c.style.background = '#1a1a1a';
              });
              el.style.border = '1px solid #1D9E75';
              el.style.background = '#0a1f16';
              window._swapExId = exId;
              document.getElementById('do-swap-btn').style.opacity = '1';
              document.getElementById('do-swap-btn').disabled = false;
            }

            function swapSelectScope(scope) {
              window._swapScope = scope;
              var btns = document.querySelectorAll('.swap-scope-btn');
              btns.forEach(function(b) {
                b.style.background   = '#1e1e1e';
                b.style.color        = '#888';
                b.style.border       = '1px solid #333';
                b.style.fontWeight   = '400';
              });
              var active = document.getElementById('swap-scope-' + scope);
              if (active) {
                active.style.background  = '#0a1f16';
                active.style.color       = '#1D9E75';
                active.style.border      = '1px solid #1D9E75';
                active.style.fontWeight  = '700';
              }
            }

            function doSwap() {
              if (!window._swapExId) return;
              Shiny.setInputValue('confirm_swap',
                window._swapWeId + '|' + window._swapExId + '|' + window._swapScope,
                {priority:'event'});
            }
            // Init scope button state
            setTimeout(function() { swapSelectScope('session'); }, 50);
          ", we_id))),

          div(style = "width:40px; height:4px; background:#333; border-radius:2px; margin:0 auto 20px;"),

          div(style = "font-size:17px; font-weight:700; margin-bottom:4px; color:#f0f0f0;",
              "Swap Exercise"),
          div(style = "font-size:12px; color:#555; margin-bottom:16px;",
              "Pick a replacement, choose scope, then confirm."),

          if (is.null(suggestions)) {
            div(style = "color:#444; text-align:center; padding:24px;",
                "Finding substitutes...")
          } else if (length(suggestions) == 0) {
            div(style = "color:#444; text-align:center; padding:24px;",
                "No substitutes found with your equipment.")
          } else {
            tagList(
              # Selectable exercise cards, grouped into direct swaps (same
              # movement) and same-muscle alternatives, each labelled with its
              # equipment and, where clear, an easier/harder hint.
              local({
                card <- function(s, is_best) {
                  muscles_str <- tryCatch(
                    tools::toTitleCase(gsub("_", " ",
                      paste(unlist(s$primary_muscles), collapse = ", "))),
                    error = \(e) "")
                  lvl <- s$level
                  lvl_pill <- if (!is.null(lvl) && !is.na(lvl)) {
                    lc <- if (identical(lvl, "easier")) "#5DA9FF" else "#E0A94A"
                    span(style = sprintf(paste0("font-size:9px;font-weight:700;color:%s;",
                                 "border:1px solid %s;border-radius:4px;padding:1px 5px;margin-left:6px;"),
                                 lc, lc),
                         toupper(lvl))
                  } else NULL
                  best_pill <- if (isTRUE(is_best))
                    div(style = "font-size:10px;color:#1D9E75;font-weight:700;letter-spacing:0.07em;",
                        "BEST MATCH")
                  else if (identical(s$group, "pain"))
                    div(style = "font-size:10px;color:#E0A94A;font-weight:700;letter-spacing:0.07em;",
                        paste0("PAIN SWAP ", s$pain_rank %||% ""))
                  else NULL
                  cur_note <- if (isTRUE(s$is_curated))
                    span(style = "color:#5DCAA5;", " · recommended") else NULL
                  div(
                    class   = "swap-card",
                    style   = paste0(
                      "background:#1a1a1a; border:1px solid #242424;",
                      "border-radius:12px; padding:13px 15px; margin-bottom:8px;",
                      "cursor:pointer; transition:border 0.15s, background 0.15s;"),
                    onclick = sprintf("swapSelectEx(this,'%s')", s$id),
                    div(style = "display:flex; justify-content:space-between; align-items:center;",
                        div(style = "font-size:14px; font-weight:600; color:#f0f0f0;",
                            s$name, lvl_pill),
                        best_pill),
                    div(style = "font-size:11px; color:#666; margin-top:3px;",
                        paste0(s$equipment_label %||% "", " · ", muscles_str,
                               " · ", s$rep_low %||% 8, "–", s$rep_high %||% 12, " reps"),
                        cur_note)
                  )
                }
                # Pre-chosen per-slot swaps (dated programs only; empty otherwise)
                pain   <- Filter(function(s) identical(s$group, "pain"),      suggestions)
                direct <- Filter(function(s) identical(s$group, "direct"),    suggestions)
                alt    <- Filter(function(s) identical(s$group, "alternate"), suggestions)
                section <- function(title, items, best_first) {
                  if (length(items) == 0) return(NULL)
                  tagList(
                    div(style = "font-size:10px;color:#555;text-transform:uppercase;
                                 letter-spacing:0.08em;margin:2px 0 8px;", title),
                    lapply(seq_along(items),
                           function(k) card(items[[k]], best_first && k == 1))
                  )
                }
                tagList(
                  section("Pain swaps — pre-chosen for this slot", pain, FALSE),
                  section("Direct swaps — same movement",   direct, TRUE),
                  section("Other options — same muscles",    alt,    length(direct) == 0)
                )
              }),

              # Scope toggle
              div(style = "margin:16px 0 12px;",
                  div(style = "font-size:11px; color:#555; text-transform:uppercase;
                               letter-spacing:0.07em; margin-bottom:8px;",
                      "Apply swap to"),
                  div(style = "display:flex; gap:8px;",
                      tags$button(
                        "This session",
                        id    = "swap-scope-session",
                        class = "swap-scope-btn",
                        style = paste0(
                          "flex:1; border-radius:8px; padding:10px;",
                          "font-size:13px; cursor:pointer;"),
                        onclick = "swapSelectScope('session')"),
                      tags$button(
                        "Rest of block",
                        id    = "swap-scope-block",
                        class = "swap-scope-btn",
                        style = paste0(
                          "flex:1; border-radius:8px; padding:10px;",
                          "font-size:13px; cursor:pointer;"),
                        onclick = "swapSelectScope('block')")
                  )
              ),

              # Confirm button
              tags$button(
                "Confirm Swap",
                id    = "do-swap-btn",
                style = paste0(
                  "width:100%; background:#1D9E75; color:#fff; border:none;",
                  "border-radius:12px; padding:14px; font-size:15px;",
                  "font-weight:700; cursor:pointer; margin-bottom:10px;",
                  "opacity:0.35;"),
                disabled = NA,
                onclick  = "doSwap()"),

              tags$button(
                "Cancel",
                style = paste0(
                  "width:100%; background:none; color:#ccc; border:1px solid #333;",
                  "border-radius:10px; padding:10px; font-size:13px; cursor:pointer;"),
                onclick = "Shiny.setInputValue('cancel_swap', 1, {priority:'event'})")
            )
          }
      )
  )
}

# ── WORKOUT PREVIEW UI ───────────────────────────────────────
# Read-only view of an upcoming session. Shown when the user taps
# an incomplete session card on the dashboard. From here they can
# choose Start Session (→ logging screen) or Back.
workout_preview_ui <- function(workout, exercises, program = NULL) {
  dated <- isTRUE(is_dated_program(program))
  if (is.null(workout) || is.null(exercises))
    return(div(style = "padding:40px; text-align:center; color:#555;",
               "Loading preview..."))

  wo   <- if (is.data.frame(workout)) workout[1, ] else workout
  n_ex <- nrow(exercises)

  # ── Estimated duration ─────────────────────────────────────
  est_min <- tryCatch({
    total_sec <- sum(vapply(seq_len(n_ex), function(i) {
      n_sets <- as.integer(exercises$prescribed_sets[i] %||% 3L)
      rest   <- as.integer(exercises$rest_seconds[i]    %||% 120L)
      warm   <- as.integer(exercises$warmup_sets[i]     %||% 0L)
      set_time  <- 45L + rest       # ~45s execute + rest
      warm_time <- 30L + 60L
      n_sets * set_time + warm * warm_time
    }, numeric(1)))
    round(total_sec / 60)
  }, error = \(e) NA)

  # ── Muscle stimulus tally (primary muscles × prescribed sets) ──
  muscle_tally <- list()
  for (i in seq_len(n_ex)) {
    n_sets  <- as.integer(exercises$prescribed_sets[i] %||% 0L)
    ex_info <- tryCatch(exercises$exercises[i, ], error = \(e) NULL)
    if (is.null(ex_info)) next
    prim <- tryCatch(unlist(ex_info$primary_muscles), error = \(e) character(0))
    for (m in prim)
      muscle_tally[[m]] <- (muscle_tally[[m]] %||% 0L) + n_sets
  }
  if (length(muscle_tally) > 0)
    muscle_tally <- muscle_tally[order(-unlist(muscle_tally))]

  tagList(
    # Top nav
    div(style = paste0("display:flex; align-items:center; gap:10px;",
                       "margin-bottom:14px; padding:0 2px;"),
        tags$button("←",
          style = paste0("background:#1e1e1e; border:none; border-radius:10px;",
                         "width:38px; height:38px; font-size:17px; color:#aaa;",
                         "cursor:pointer; flex-shrink:0;"),
          onclick = "Shiny.setInputValue('close_preview', Math.random(), {priority:'event'})"),
        div(style = "flex:1; text-align:center;",
            div(style = "font-size:10px; color:#444; text-transform:uppercase; letter-spacing:0.07em;",
                paste0("Week ", wo$week_number, " · Day ", wo$session_number,
                       if (dated) paste0(" · ", dated_week_tag(program, wo$week_number)) else "",
                       " · Preview")),
            div(style = "font-size:15px; font-weight:700; color:#f0f0f0; line-height:1.2;",
                wo$session_label),
            if (dated && !is.na(dated_size_line(program, wo$week_number)))
              div(style = "font-size:10px; color:#5DCAA5; margin-top:2px;",
                  dated_size_line(program, wo$week_number))),
        div(style = "width:38px;")
    ),

    if (dated) dated_safety_banner_ui(),

    # Stats grid
    div(style = "display:grid; grid-template-columns:1fr 1fr 1fr; gap:8px;
                 margin-bottom:14px;",
        div(style = "background:#161616; border:1px solid #222; border-radius:10px;
                     padding:12px 8px; text-align:center;",
            div(style = "font-size:18px; font-weight:700; color:#1D9E75;",
                if (!is.na(est_min)) paste0(est_min, " min") else "—"),
            div(style = "font-size:10px; color:#555; text-transform:uppercase;
                         letter-spacing:0.06em; margin-top:2px;", "Est. duration")),
        div(style = "background:#161616; border:1px solid #222; border-radius:10px;
                     padding:12px 8px; text-align:center;",
            div(style = "font-size:18px; font-weight:700; color:#f0f0f0;",
                sum(as.integer(exercises$prescribed_sets), na.rm = TRUE)),
            div(style = "font-size:10px; color:#555; text-transform:uppercase;
                         letter-spacing:0.06em; margin-top:2px;", "Total sets")),
        div(style = "background:#161616; border:1px solid #222; border-radius:10px;
                     padding:12px 8px; text-align:center;",
            div(style = "font-size:18px; font-weight:700; color:#f0f0f0;", n_ex),
            div(style = "font-size:10px; color:#555; text-transform:uppercase;
                         letter-spacing:0.06em; margin-top:2px;", "Exercises"))
    ),

    # Muscle stimulus
    if (length(muscle_tally) > 0)
      div(style = "background:#161616; border:1px solid #222; border-radius:10px;
                   padding:12px 14px; margin-bottom:14px;",
          div(class = "ct-section-title", "MUSCLE STIMULUS (working sets)"),
          div(style = "display:flex; flex-wrap:wrap; gap:5px;",
              lapply(names(muscle_tally), function(m)
                span(style = paste0("font-size:11px; color:#5DCAA5;",
                                     "background:#061a12; border:1px solid #0F6E56;",
                                     "border-radius:5px; padding:3px 8px;"),
                     paste0(tools::toTitleCase(gsub("_", " ", m)),
                            " · ", muscle_tally[[m]]))
              )
          )
      ),

    # Exercise list (read-only)
    lapply(seq_len(n_ex), function(i) {
      we      <- exercises[i, ]
      ex_info <- tryCatch(we$exercises, error = \(e) NULL)
      ex_name <- if (!is.null(ex_info) && !is.null(ex_info$name))
                   ex_info$name else paste("Exercise", i)
      note <- tryCatch({
        n <- ex_info$coaching_note
        if (!is.na(n) && nchar(n) > 0) n else NULL
      }, error = \(e) NULL)
      prim_raw <- tryCatch(unlist(ex_info$primary_muscles), error = \(e) character(0))
      muscles  <- tools::toTitleCase(paste(gsub("_", " ", head(prim_raw, 2)),
                                            collapse = ", "))
      ss <- tryCatch(we$superset_group, error = \(e) NA)
      is_ss <- !is.null(ss) && length(ss) == 1 && !is.na(ss) && nchar(as.character(ss)) > 0

      div(style = paste0("background:#141414; border:1px solid #1c1c1c;",
                         "border-radius:12px; padding:12px 14px; margin-bottom:8px;"),
          div(style = "display:flex; gap:10px; align-items:flex-start;",
              div(style = "flex:1; min-width:0;",
                  div(style = "display:flex; align-items:center; gap:6px; flex-wrap:wrap;",
                      div(style = "font-size:14px; font-weight:700; color:#f0f0f0;",
                          ex_name),
                      if (is_ss)
                        span(style = paste0("font-size:9px; color:#5DCAA5;",
                                             "background:#061a12; border:1px solid #0F6E56;",
                                             "border-radius:4px; padding:2px 5px;"),
                             paste0("Superset ", ss))
                  ),
                  if (nchar(muscles) > 0)
                    div(style = "font-size:10px; color:#888; margin-top:2px;", muscles),
                  div(style = "font-size:11px; color:#5DCAA5; margin-top:4px;",
                      paste0(we$prescribed_sets, " × ",
                             we$rep_range_low, "–", we$rep_range_high, " reps",
                             "  ·  RPE ", if (is.na(suppressWarnings(as.numeric(we$rpe_target)))) "—" else we$rpe_target,
                             "  ·  Rest ",
                             if (we$rest_seconds >= 60)
                               paste0(round(we$rest_seconds / 60, 1), " min")
                             else paste0(we$rest_seconds, "s")))
              )
          ),
          if (!is.null(note))
            div(style = paste0("background:#061a12; border-left:2px solid #1D9E75;",
                               "border-radius:0 6px 6px 0; padding:6px 10px;",
                               "font-size:11px; color:#5DCAA5; margin-top:8px;",
                               "line-height:1.4;"),
                note)
      )
    }),

    # Action buttons
    div(style = "margin-top:20px; padding-bottom:32px;",
        tags$button("Start Session →",
          style = paste0("width:100%; background:#1D9E75; color:#fff; border:none;",
                         "border-radius:14px; padding:16px; font-size:16px;",
                         "font-weight:700; cursor:pointer; letter-spacing:0.02em;",
                         "box-shadow:0 4px 20px rgba(29,158,117,0.35);"),
          onclick = sprintf(
            "Shiny.setInputValue('start_from_preview','%s',{priority:'event'})",
            wo$id)),
        tags$button("← Back to Calendar",
          style = paste0("width:100%; background:none; color:#555; border:none;",
                         "border-radius:12px; padding:12px; font-size:13px;",
                         "cursor:pointer; margin-top:8px;"),
          onclick = "Shiny.setInputValue('close_preview', Math.random(), {priority:'event'})")
    )
  )
}

# ── WORKOUT SERVER LOGIC ─────────────────────────────────────

# A workout's exercises with the exercise row embedded (open, swap, preview).
.load_workout_exercises <- function(workout_id, token) {
  sb_select("workout_exercises",
    sprintf("?workout_id=eq.%s&select=*,exercises(*)&order=exercise_order", workout_id),
    token = token)
}

# DB set-log rows -> the sparse rv$set_logs structure (we_id -> [[set_n]]).
.build_set_logs <- function(existing) {
  logs <- list()
  if (is.null(existing) || safe_nrow(existing) == 0) return(logs)
  for (i in seq_len(nrow(existing))) {
    row   <- existing[i, ]
    we_id <- as.character(row$workout_exercise_id)
    set_n <- suppressWarnings(as.integer(row$set_number))
    if (is.na(set_n) || set_n < 1L) next
    if (is.null(logs[[we_id]])) logs[[we_id]] <- list()
    logs[[we_id]][[set_n]] <- list(
      id             = row$id,
      weight_lbs     = row$weight_lbs,
      reps_completed = row$reps_completed,
      rpe_actual     = row$rpe_actual,
      notes          = row$notes,
      set_number     = set_n
    )
  }
  logs
}

# Exercise name from a workout_exercises row with an embedded exercises(*).
# The to-one embed arrives as a nested data.frame, so the old
# `we_row$exercises[[1]]$name` indexed the first COLUMN (not the row) and
# errored — which silently skipped PR detection.
.we_exercise_name <- function(we_row) {
  tryCatch({
    e <- we_row$exercises
    nm <- if (is.data.frame(e)) e$name[1] else e[[1]]$name
    nm <- as.character(nm)
    if (length(nm) == 0 || is.na(nm) || nchar(nm) == 0) NA_character_ else nm
  }, error = \(e) NA_character_)
}

# Keep tracking sensible when a swap crosses exercise "types": a carry logs
# time/steps, an isometric hold logs seconds, everything else logs reps. Adjust
# set_type (and the rep field for time-based work) to match the NEW exercise;
# keep the slot's prescription for ordinary swaps.
swap_patch_for <- function(nx, orig_set_type) {
  patch <- list()
  if (is.null(nx) || safe_nrow(nx) == 0) return(patch)
  nm   <- tolower(as.character(nx$name[1] %||% ""))
  cat_ <- tolower(as.character(nx$category[1] %||% ""))
  pat  <- tolower(as.character(nx$movement_pattern[1] %||% ""))
  orig <- as.character(orig_set_type %||% "working")
  if (grepl("carry", nm) || pat == "locomotion") {
    patch$set_type <- "carry"; patch$rep_range_low <- 20L; patch$rep_range_high <- 40L
  } else if (cat_ == "isometric") {
    patch$set_type       <- "isometric"
    patch$rep_range_low  <- as.integer(nx$default_rep_range_low[1]  %||% 20L)
    patch$rep_range_high <- as.integer(nx$default_rep_range_high[1] %||% 45L)
  } else if (cat_ == "plyometric") {
    patch$set_type <- "plyometric"
  } else if (orig %in% NON_REP_SET_TYPES) {
    # Swapping a time/power slot back to an ordinary lift -> log reps again.
    patch$set_type       <- "working"
    patch$rep_range_low  <- as.integer(nx$default_rep_range_low[1]  %||% 8L)
    patch$rep_range_high <- as.integer(nx$default_rep_range_high[1] %||% 12L)
  }
  patch
}

# "Rest of block" swap. Replaces old_ex_id with new_ex_id in this program's
# NOT-YET-COMPLETED sessions from from_week to the END OF THE CURRENT BLOCK.
#  * The old version ran to week 12 (the rest of the PROGRAM), wrote rows one
#    at a time with the service key, skipped the set-type fix, and left no
#    exercise_swaps audit rows — which is why the 2026-09 DB Fly damage could
#    not be undone.
#  * Uses the USER token, so RLS caps any mistake to this user's own rows, one
#    scoped PATCH, a sanity cap, and an audit row per changed slot.
apply_block_swap <- function(program_id, user_id, token, from_week,
                             old_ex_id, new_ex_id, patch_extra = list(),
                             skip_we_id = NULL, program = NULL) {
  if (!.is_uuid(program_id) || !.is_uuid(old_ex_id) || !.is_uuid(new_ex_id) ||
      identical(old_ex_id, new_ex_id)) return(0L)
  fw <- suppressWarnings(as.integer(from_week))
  # Dated programs run longer than 12 weeks; everything else keeps the 12 cap.
  max_week <- if (isTRUE(is_dated_program(program))) .prog_weeks(program) else 12L
  if (is.na(fw) || fw < 1L || fw > max_week) return(0L)
  bb <- block_bounds(fw, program)
  wks <- sb_select("workouts",
    sprintf("?program_id=eq.%s&week_number=gte.%d&week_number=lte.%d&completed_at=is.null&select=id",
            program_id, fw, bb[2]), token = token)
  if (safe_nrow(wks) == 0) return(0L)
  wes <- sb_select("workout_exercises",
    sprintf("?workout_id=in.(%s)&exercise_id=eq.%s&select=id",
            paste(wks$id, collapse = ","), old_ex_id), token = token)
  if (safe_nrow(wes) == 0) return(0L)
  ids <- setdiff(as.character(wes$id), as.character(skip_we_id %||% ""))
  ids <- ids[vapply(ids, .is_uuid, logical(1))]
  if (length(ids) == 0) return(0L)
  # One exercise across the rest of a 4-week block is a dozen rows at most.
  if (length(ids) > 40L) {
    warning(sprintf("apply_block_swap: refusing %d rows (sanity cap)", length(ids)))
    return(0L)
  }
  r <- sb_update("workout_exercises", sprintf("?id=in.(%s)", paste(ids, collapse = ",")),
                 c(list(exercise_id = new_ex_id, is_swapped = TRUE), patch_extra),
                 token = token)
  if (!sb_ok(r)) return(0L)
  tryCatch(
    sb_insert("exercise_swaps",
              data.frame(user_id = user_id, workout_exercise_id = ids,
                         original_exercise_id = old_ex_id,
                         replacement_exercise_id = new_ex_id, scope = "block",
                         stringsAsFactors = FALSE),
              token = token),
    error = \(e) message("swap audit insert failed: ", conditionMessage(e)))
  length(ids)
}

# Save a PR. personal_records is keyed by (user, exercise name), but a PostgREST
# upsert without on_conflict merges on the PRIMARY KEY only — so update the
# existing row by name first, and insert only if there wasn't one.
.save_pr <- function(user_id, ex_name, ex_id, w, r, token) {
  vals <- list(exercise_id = ex_id, max_weight_lbs = w,
               reps_at_max_weight = as.integer(r), last_logged_at = utc_now())
  filt <- sprintf("?user_id=eq.%s&exercise_name=eq.%s", user_id,
                  utils::URLencode(ex_name, reserved = TRUE))
  upd <- tryCatch(sb_update("personal_records", filt, vals, token = token),
                  error = \(e) NULL)
  if (sb_ok(upd)) {
    body <- tryCatch(trimws(resp_body_string(upd)), error = \(e) "[]")
    if (!identical(body, "[]") && nchar(body) > 2) return(TRUE)
  }
  sb_ok(tryCatch(
    sb_insert("personal_records",
              c(list(user_id = user_id, exercise_name = ex_name), vals), token = token),
    error = \(e) NULL))
}

setup_workout_server <- function(input, output, session, rv) {

  # ── Preview an upcoming workout ─────────────────────────────
  observeEvent(input$open_preview, {
    rv$preview_workout_id <- input$open_preview
    rv$page    <- "preview"
    rv$nav_tab <- "dashboard"

    withProgress(message = "Loading preview...", value = 0.5, {
      data <- tryCatch({
        wo <- sb_select("workouts",
          sprintf("?id=eq.%s", rv$preview_workout_id), token = rv$token)
        we <- .load_workout_exercises(rv$preview_workout_id, rv$token)
        list(workout = wo, exercises = we)
      }, error = \(e) { message("Preview load error: ", e$message); NULL })

      if (!is.null(data)) {
        rv$preview_workout   <- data$workout
        rv$preview_exercises <- data$exercises
      }
    })
  })

  # ── Close preview → back to dashboard ───────────────────────
  observeEvent(input$close_preview, {
    rv$preview_workout_id <- NULL
    rv$preview_workout    <- NULL
    rv$preview_exercises  <- NULL
    rv$page    <- "dashboard"
    rv$nav_tab <- "dashboard"
  })

  # ── Start (or re-open) a session ────────────────────────────
  # Every entry point (preview "Start", dashboard "Edit", reconnect restore)
  # comes through here. Already-logged sets are reloaded from the DB.
  observeEvent(input$start_from_preview, {
    wid <- input$start_from_preview
    if (!.is_uuid(wid)) return()

    rv$preview_workout_id <- NULL
    rv$preview_workout    <- NULL
    rv$preview_exercises  <- NULL

    data <- withProgress(message = "Loading session...", value = 0.5, {
      tryCatch({
        wo <- sb_select("workouts", sprintf("?id=eq.%s", wid), token = rv$token)
        we <- .load_workout_exercises(wid, rv$token)
        existing <- if (safe_nrow(we) > 0)
          sb_select("workout_set_logs",
            sprintf("?user_id=eq.%s&workout_exercise_id=in.(%s)&order=set_number",
                    rv$user_id, paste(we$id, collapse = ",")),
            token = rv$token)
        else NULL
        lp <- if (safe_nrow(we) > 0)
          fetch_variant_last_perf(we, rv$user_id, rv$token,
                                  current_week = wo$week_number[1] %||% NA)
        else list()
        list(workout = wo, exercises = we, logs = .build_set_logs(existing), last_perf = lp)
      }, error = \(e) { message("Start session load error: ", e$message); NULL })
    })

    if (is.null(data) || safe_nrow(data$workout) == 0) {
      showNotification("Couldn't load that session — check your connection and try again.",
                       type = "error", duration = 5)
      rv$active_workout_id <- NULL
      rv$page    <- "dashboard"
      rv$nav_tab <- "dashboard"
      return()
    }

    rv$active_workout_id  <- wid
    rv$active_workout     <- data$workout
    rv$active_exercises   <- data$exercises
    rv$last_perf_map      <- data$last_perf %||% list()
    rv$set_logs           <- data$logs          # assigned once, not per row
    rv$exercise_history   <- list()             # history is re-fetched fresh
    rv$swap_we_id         <- NULL
    rv$swap_ex_id         <- NULL
    rv$swap_suggestions   <- NULL
    rv$session_start_time <- Sys.time()
    rv$page    <- "workout"
    rv$nav_tab <- "dashboard"
  })

  # ── Close workout ────────────────────────────────────────────
  observeEvent(input$close_workout, {
    if (!is.null(rv$active_workout_id))
      session$sendCustomMessage("clear_ws_start",
        list(workout_id = rv$active_workout_id))
    session$sendCustomMessage("stop_rest_timer", list())
    rv$page    <- "dashboard"
    rv$nav_tab <- "dashboard"
    rv$active_workout_id <- NULL
  })

  # ── Edit a logged set: flip it back into input mode ─────────
  # Triggered by tapping the green ✓ button on a logged set row.
  # The set retains its server id so the subsequent log_set call
  # PATCHes the existing row instead of inserting a duplicate.
  observeEvent(input$edit_set, {
    parts <- strsplit(input$edit_set, "\\|")[[1]]
    if (length(parts) < 2) return()
    we_id   <- parts[1]
    set_num <- suppressWarnings(as.integer(parts[2]))
    if (is.na(set_num)) return()
    current <- rv$set_logs[[we_id]] %||% list()
    if (length(current) >= set_num && !is.null(current[[set_num]])) {
      current[[set_num]]$editing <- TRUE
      rv$set_logs[[we_id]] <- current
    }
  })

  # ── Log (or update) a set ────────────────────────────────────
  # If the local entry already has an id, we PATCH that row.
  # Otherwise INSERT a new row and capture its id from the response.
  observeEvent(input$log_set, {
    parts   <- strsplit(input$log_set, "\\|")[[1]]
    if (length(parts) < 2) return()
    we_id   <- parts[1]
    set_num <- suppressWarnings(as.integer(parts[2]))
    if (is.na(set_num) || set_num < 1L) return()
    set_key  <- paste0("w_",   we_id, "_s", set_num)
    reps_key <- paste0("r_",   we_id, "_s", set_num)
    rpe_key  <- paste0("rpe_", we_id, "_s", set_num)
    note_key <- paste0("note_", we_id, "_s", set_num)

    weight <- suppressWarnings(as.numeric(input[[set_key]] %||% NA))
    reps   <- {
      v <- suppressWarnings(as.numeric(input[[reps_key]] %||% NA))
      if (is.na(v)) NA_integer_ else as.integer(round(v))
    }
    rpe    <- {
      v <- suppressWarnings(as.numeric(input[[rpe_key]] %||% NA))
      if (is.na(v)) NA_integer_ else as.integer(min(10L, max(0L, round(v))))
    }
    notes  <- trimws(as.character(input[[note_key]] %||% ""))

    if (is.na(reps) || reps <= 0) {
      showNotification("Please enter reps before logging.", type = "warning")
      return()
    }

    # Existing entry (edit case): if it has an id, PATCH that row instead of
    # inserting a duplicate.
    existing    <- if (length(rv$set_logs[[we_id]]) >= set_num)
                     rv$set_logs[[we_id]][[set_num]] else NULL
    existing_id <- tryCatch(existing$id, error = \(e) NULL)
    is_edit     <- !is.null(existing_id) && nchar(as.character(existing_id)) > 0

    # Blank weight / RPE / note are sent as JSON null (see .sb_json) — a
    # bodyweight set with an empty weight box used to fail to save.
    log_row <- list(
      workout_exercise_id = we_id,
      user_id             = rv$user_id,
      set_number          = as.integer(set_num),
      weight_lbs          = if (is.na(weight)) NULL else weight,
      reps_completed      = as.integer(reps),
      rpe_actual          = if (is.na(rpe)) NULL else as.integer(rpe),
      is_warmup           = FALSE,
      notes               = if (nchar(notes) > 0) notes else NULL
    )

    resp <- tryCatch(
      if (is_edit) sb_update("workout_set_logs", sprintf("?id=eq.%s", existing_id),
                             log_row, token = rv$token)
      else         sb_insert("workout_set_logs", log_row, token = rv$token),
      error = \(e) { message("log_set error: ", conditionMessage(e)); NULL })

    if (sb_ok(resp)) {
      log_row$id <- if (is_edit) existing_id else tryCatch({
        body <- fromJSON(resp_body_string(resp), simplifyDataFrame = TRUE)
        if (is.data.frame(body)) body$id[1] else body[[1]]$id
      }, error = \(e) NULL)
      log_row$editing <- FALSE

      current             <- rv$set_logs[[we_id]] %||% list()
      current[[set_num]]  <- log_row
      rv$set_logs[[we_id]] <- current

      # Only start the rest timer for fresh logs — edits don't need a rest
      if (!is_edit && !is.null(rv$active_exercises)) {
        we_row <- rv$active_exercises[rv$active_exercises$id == we_id, ]
        if (nrow(we_row) > 0)
          session$sendCustomMessage("start_rest_timer",
                                    list(seconds = we_row$rest_seconds[1]))
      }

      showNotification(paste0("Set ", set_num, if (is_edit) " updated ✓" else " logged ✓"),
                       type = "message", duration = 2)
    } else {
      # The set's values are mirrored to localStorage on the client, so a
      # failure here (usually a dropped connection) doesn't lose data.
      showNotification(
        "Couldn't save that set — your entry is kept on this device. Tap log again in a moment.",
        type = "warning", duration = 5)
    }
  })

  # ── Finish session ───────────────────────────────────────────
  observeEvent(input$finish_session, {
    wid <- rv$active_workout_id
    if (is.null(wid)) return()

    # Guard against accidental finish with zero sets logged
    total_logged <- sum(vapply(rv$set_logs, .n_logged, integer(1)))
    if (total_logged == 0) {
      showNotification("No sets logged yet. Log at least one set before finishing.",
                       type = "warning", duration = 4)
      return()
    }

    now <- Sys.time()

    # Duration = first logged set -> now, straight from the DB, so it survives
    # any number of disconnects / reloads. Fall back to the client clock.
    duration_mins <- tryCatch({
      we_ids <- unique(as.character(rv$active_exercises$id))
      fl <- if (length(we_ids) > 0)
        sb_select("workout_set_logs",
          sprintf(paste0("?user_id=eq.%s&workout_exercise_id=in.(%s)",
                         "&select=logged_at&order=logged_at.asc&limit=1"),
                  rv$user_id, paste(we_ids, collapse = ",")),
          token = rv$token)
      first <- if (safe_nrow(fl) > 0) parse_utc(fl$logged_at[1]) else NA
      m <- as.numeric(difftime(now, first, units = "mins"))
      if (length(m) == 1 && is.finite(m) && m >= 0) as.integer(round(m)) else NA_integer_
    }, error = \(e) NA_integer_)
    if (is.na(duration_mins)) {
      secs <- suppressWarnings(as.integer(input$session_elapsed_secs %||% NA_integer_))
      duration_mins <- if (!is.na(secs) && secs > 0) as.integer(round(secs / 60))
        else if (!is.null(rv$session_start_time))
          as.integer(as.numeric(difftime(now, rv$session_start_time, units = "mins")))
        else NA_integer_
    }

    completed_at_str <- utc_now()
    # is_skipped = FALSE: completing a previously-skipped session un-skips it.
    update_data <- list(completed_at = completed_at_str, is_skipped = FALSE)
    if (!is.na(duration_mins) && duration_mins >= 0)
      update_data$duration_minutes <- duration_mins

    resp <- tryCatch(sb_update("workouts", sprintf("?id=eq.%s", wid), update_data,
                               token = rv$token),
                     error = \(e) NULL)
    if (!sb_ok(resp)) {
      # Don't pretend it finished. Every set is already saved; only the
      # "completed" stamp failed, so retrying is safe.
      showNotification(
        "Couldn't mark the session finished — your sets are saved. Check your connection and tap Finish again.",
        type = "error", duration = 6)
      return()
    }

    # ── PR detection ─────────────────────────────────────────────
    # Rep-based sets only (carries / holds log seconds, plyos are power — their
    # e1RM is meaningless). Best set per exercise, ONE write + ONE toast each.
    tryCatch({
      ex  <- rv$active_exercises
      prs <- rv$prs
      best <- list()
      for (we_id in names(rv$set_logs)) {
        we_row <- ex[ex$id == we_id, ]
        if (nrow(we_row) == 0 || !isTRUE(is_rep_based(we_row$set_type[1]))) next
        ex_name <- .we_exercise_name(we_row)
        if (is.na(ex_name)) next
        for (lg in rv$set_logs[[we_id]]) {
          if (is.null(lg)) next
          w <- suppressWarnings(as.numeric(lg$weight_lbs %||% NA))
          r <- suppressWarnings(as.integer(lg$reps_completed %||% NA))
          if (is.na(w) || w <= 0 || is.na(r) || r <= 0) next
          e1 <- estimate_1rm(w, r)
          if (is.na(e1)) next
          if (is.null(best[[ex_name]]) || e1 > best[[ex_name]]$e1)
            best[[ex_name]] <- list(w = w, r = r, e1 = e1,
                                    ex_id = as.character(we_row$exercise_id[1]))
        }
      }
      new_prs <- character(0)
      for (nm in names(best)) {
        b <- best[[nm]]
        old_e1 <- NA_real_
        if (safe_nrow(prs) > 0 && "exercise_name" %in% names(prs)) {
          k <- which(prs$exercise_name == nm)
          if (length(k) > 0)
            old_e1 <- max(vapply(k, function(j)
              estimate_1rm(suppressWarnings(as.numeric(prs$max_weight_lbs[j])),
                           suppressWarnings(as.integer(prs$reps_at_max_weight[j]))),
              numeric(1)), na.rm = TRUE)
        }
        if (is.finite(old_e1) && b$e1 <= old_e1) next
        if (.save_pr(rv$user_id, nm, b$ex_id, b$w, b$r, rv$token))
          new_prs <- c(new_prs, sprintf("%s ~%d lbs", nm, round(b$e1)))
      }
      if (length(new_prs) > 0)
        showNotification(paste0(if (length(new_prs) > 1) "New PRs! " else "New PR! ",
                                paste(new_prs, collapse = " · "), " est. 1RM"),
                         type = "message", duration = 6)
    }, error = \(e) message("PR detection error: ", e$message))

    rv$all_logs <- NULL
    rv$prs <- tryCatch(fetch_prs(rv$user_id, rv$token), error = \(e) NULL)
    # Refresh the dashboard's workouts (this used to call a server()-local
    # helper that doesn't exist here, so the finished card never updated).
    refresh_workouts(rv)

    rv$summary_data <- list(
      workout_id    = wid,
      workout       = rv$active_workout,
      exercises     = rv$active_exercises,
      set_logs      = rv$set_logs,
      duration_mins = duration_mins,
      completed_at  = completed_at_str,
      notes         = ""
    )

    session$sendCustomMessage("clear_ws_start", list(workout_id = wid))
    session$sendCustomMessage("stop_rest_timer", list())
    rv$active_workout_id <- NULL
    rv$active_workout    <- NULL
    rv$active_exercises  <- NULL
    rv$set_logs          <- list()
    rv$page              <- "summary"
    rv$nav_tab           <- "dashboard"
  })

  # ── Exercise swap ────────────────────────────────────────────
  observeEvent(input$swap_exercise, {
    parts <- strsplit(input$swap_exercise, "\\|")[[1]]
    if (length(parts) < 2) return()
    rv$swap_we_id       <- parts[1]
    rv$swap_ex_id       <- parts[2]
    rv$swap_suggestions <- NULL

    tryCatch({
      # The PROGRAM's equipment is the source of truth (Edit Gear updates it);
      # the profile list is only a fallback.
      user_equip <- tryCatch(rv$program$equipment_snapshot[[1]], error = \(e) NULL) %||%
        tryCatch(rv$profile$equipment_available[[1]], error = \(e) NULL) %||%
        c("dumbbells", "bench", "cable_machine", "pullup_bar", "bodyweight")
      # Exclude every exercise already in today's session so a swap never
      # duplicates something you're already doing.
      exclude_ids <- tryCatch(
        setdiff(unique(as.character(rv$active_exercises$exercise_id)), rv$swap_ex_id),
        error = \(e) character(0))
      # Dated programs: this slot's pre-chosen pain swaps go first.
      pref_ids <- if (isTRUE(is_dated_program(rv$program))) tryCatch({
        row <- rv$active_exercises[rv$active_exercises$id == rv$swap_we_id, , drop = FALSE]
        as.character(c(row$swap_pref_1_id[1] %||% NA, row$swap_pref_2_id[1] %||% NA))
      }, error = \(e) character(0)) else character(0)
      rv$swap_suggestions <- get_swap_suggestions(
        current_ex_id  = rv$swap_ex_id,
        user_equipment = user_equip,
        exclude_ids    = exclude_ids,
        pref_ids       = pref_ids
      )
    }, error = function(e) {
      message("Swap suggestion error: ", e$message)
      rv$swap_suggestions <- list()
    })
  })

  observeEvent(input$cancel_swap, {
    rv$swap_we_id       <- NULL
    rv$swap_ex_id       <- NULL
    rv$swap_suggestions <- NULL
  })

  observeEvent(input$confirm_swap, {
    parts <- strsplit(input$confirm_swap, "\\|")[[1]]
    if (length(parts) < 3) return()
    we_id     <- parts[1]
    new_ex_id <- parts[2]
    scope     <- parts[3]

    # SAFETY: only act on a swap the user actually opened in this session. A
    # reconnect can replay a buffered confirm_swap after the modal state was
    # cleared; without this guard a stale/duplicated event could re-fire the
    # block swap. Require real UUIDs and a known scope too.
    if (is.null(rv$swap_we_id) || !identical(we_id, rv$swap_we_id)) return()
    if (!.is_uuid(we_id) || !.is_uuid(new_ex_id) || !.is_uuid(rv$swap_ex_id %||% "")) return()
    if (!scope %in% c("session", "block")) return()
    old_ex_id <- rv$swap_ex_id

    # Swapping back to the slot's original exercise clears the SUBST badge.
    # The slot's FIRST swap holds its true original. (The column is swapped_at —
    # the old query ordered by a non-existent created_at, so it always failed
    # and the badge never cleared.)
    orig_swap <- tryCatch(
      sb_select("exercise_swaps",
                sprintf("?workout_exercise_id=eq.%s&order=swapped_at.asc&limit=1", we_id),
                token = rv$token),
      error = \(e) NULL)
    is_back_to_original <- safe_nrow(orig_swap) > 0 &&
      identical(as.character(orig_swap$original_exercise_id[1]), new_ex_id)

    lib     <- tryCatch(get_exercise_library(), error = \(e) NULL)
    nx      <- if (!is.null(lib)) lib[lib$id == new_ex_id, , drop = FALSE] else NULL
    orig_st <- tryCatch(as.character(
      rv$active_exercises$set_type[rv$active_exercises$id == we_id][1]), error = \(e) "working")
    extra   <- swap_patch_for(nx, orig_st)

    r <- tryCatch(
      sb_update("workout_exercises", sprintf("?id=eq.%s", we_id),
                c(list(exercise_id = new_ex_id, is_swapped = !is_back_to_original), extra),
                token = rv$token),
      error = \(e) NULL)
    if (!sb_ok(r)) {
      showNotification("Swap didn't save — check your connection and try again.",
                       type = "error", duration = 5)
      return()
    }
    tryCatch(
      sb_insert("exercise_swaps",
                list(user_id = rv$user_id, workout_exercise_id = we_id,
                     original_exercise_id = old_ex_id,
                     replacement_exercise_id = new_ex_id, scope = scope),
                token = rv$token),
      error = \(e) message("swap audit insert failed: ", conditionMessage(e)))

    n_more <- 0L
    if (scope == "block" && !is.null(rv$active_workout) && !is.null(rv$program)) {
      n_more <- tryCatch(
        apply_block_swap(as.character(rv$program$id), rv$user_id, rv$token,
                         rv$active_workout$week_number[1], old_ex_id, new_ex_id,
                         patch_extra = extra, skip_we_id = we_id,
                         program = rv$program),
        error = \(e) { message("Block swap error: ", e$message); 0L })
    }

    we <- tryCatch(.load_workout_exercises(rv$active_workout_id, rv$token),
                   error = \(e) NULL)
    if (!is.null(we)) {
      rv$active_exercises <- we
      # The slot now holds a different exercise — reload its "Last:" and
      # suggested weight (they used to keep showing the OLD exercise's numbers).
      rv$last_perf_map <- tryCatch(
        fetch_variant_last_perf(we, rv$user_id, rv$token,
                                current_week = rv$active_workout$week_number[1] %||% NA),
        error = \(e) rv$last_perf_map)
    }
    rv$swap_we_id       <- NULL
    rv$swap_ex_id       <- NULL
    rv$swap_suggestions <- NULL

    showNotification(
      paste0("Swapped! ",
             if (scope == "block")
               sprintf("Also updated %d upcoming session%s in this block.",
                       n_more, if (n_more == 1) "" else "s")
             else "This session only."),
      type = "message", duration = 3)
  })

  # ── Load exercise history ────────────────────────────────────
  observeEvent(input$load_exercise_history, {
    req(rv$token, rv$user_id)
    ex_id <- trimws(input$load_exercise_history %||% "")
    if (nchar(ex_id) == 0 || !is.null(rv$exercise_history[[ex_id]])) return()
    hist <- fetch_exercise_history(ex_id, rv$user_id, rv$token)
    rv$exercise_history[[ex_id]] <- if (!is.null(hist)) hist else data.frame()
  })

}

# ── SWAP SUGGESTIONS ─────────────────────────────────────────
# Given the exercise you're swapping, return the best equipment-eligible
# substitutes from the WHOLE library, ranked and tagged so the modal can group
# them and describe each honestly. Two ideas drive the ranking:
#   • DIRECT swaps  = same movement_pattern (a row for a row, a squat for a
#     squat) — the truest like-for-like replacements, kept at the top.
#   • ALTERNATES    = a different pattern that still hits the same primary
#     muscle(s) (e.g. a fly or dip for a press) — variety / different angle.
# Curated substitution_1/2 are boosted. Anything already in today's session is
# excluded so you never get a duplicate. Each item carries an equipment label
# and, only where it's unambiguous, an "easier"/"harder" hint.
#
# Returns a flat list (ranked) of items:
#   id, name, primary_muscles(chr), equipment_label, rep_low, rep_high,
#   group ("direct"|"alternate"), level ("easier"|"harder"|NA), is_curated
get_swap_suggestions <- function(current_ex_id, user_equipment,
                                 exclude_ids = character(0), max_n = 8L,
                                 pref_ids = character(0)) {

  parse_arr <- function(val) {
    if (is.list(val))      return(tolower(trimws(unlist(val))))
    if (is.character(val)) return(tolower(trimws(strsplit(gsub('[{}\\[\\]"]', '', val[1]), ",")[[1]])))
    character(0)
  }
  has_equipment <- function(eq) {
    req <- eq[!is.na(eq) & nchar(eq) > 0]
    if (length(req) == 0) return(TRUE)
    all(req %in% c(tolower(user_equipment), "bodyweight"))
  }
  equip_label <- function(eq) {
    eq <- eq[!is.na(eq) & nchar(eq) > 0]
    if (length(eq) == 0 || all(eq == "bodyweight"))            return("Bodyweight")
    if (any(grepl("machine|pulldown|leg_press|pec_dec|hack|pendulum|belt_squat|smith", eq)))
      return("Machine")
    if ("cable_machine" %in% eq)                               return("Cable")
    if ("kettlebell" %in% eq)                                  return("Kettlebell")
    if (any(c("barbell", "trap_bar", "ez_bar", "t_bar_row") %in% eq)) return("Barbell")
    if ("dumbbells" %in% eq)                                   return("Dumbbell")
    if ("resistance_bands" %in% eq)                            return("Band")
    tools::toTitleCase(gsub("_", " ", eq[1]))
  }

  # The library is cached at process level (it only changes via seed scripts),
  # so a swap no longer costs two full-library round-trips.
  pool <- get_exercise_library()
  if (is.null(pool) || nrow(pool) == 0) return(list())
  cur <- pool[pool$id == current_ex_id, , drop = FALSE]
  if (nrow(cur) == 0) return(list())
  cur_pat  <- tolower(as.character(cur$movement_pattern[1] %||% ""))
  cur_cat  <- tolower(as.character(cur$category[1] %||% ""))
  cur_prim <- parse_arr(cur$primary_muscles[[1]])
  cur_sec  <- parse_arr(cur$secondary_muscles[[1]])
  subs     <- tolower(trimws(na.omit(c(
                tryCatch(cur$substitution_1[1], error = \(e) NA),
                tryCatch(cur$substitution_2[1], error = \(e) NA)))))
  subs     <- subs[nchar(subs) > 0]

  # Pre-chosen per-slot swaps (dated programs only — pref_ids is empty for
  # everything else, so this block is a no-op and the menu is unchanged).
  # Listed first, in order, still equipment-filtered, never duplicated below.
  pain <- list()
  pref_ids <- unique(as.character(pref_ids))
  pref_ids <- pref_ids[!is.na(pref_ids) & nchar(pref_ids) > 0]
  for (k in seq_along(pref_ids)) {
    p <- pool[pool$id == pref_ids[k], , drop = FALSE]
    if (nrow(p) == 0 || pref_ids[k] == current_ex_id) next
    eqp <- parse_arr(p$equipment_required[[1]])
    if (!has_equipment(eqp)) next
    pain[[length(pain) + 1L]] <- list(
      id = p$id[1], name = as.character(p$name[1]),
      primary_muscles = parse_arr(p$primary_muscles[[1]]),
      equipment_label = equip_label(eqp),
      rep_low  = p$default_rep_range_low[1]  %||% 8L,
      rep_high = p$default_rep_range_high[1] %||% 12L,
      group = "pain", pain_rank = k, level = exercise_level(p$name[1]),
      is_curated = FALSE, score = Inf)
  }

  excl <- unique(c(current_ex_id, exclude_ids, vapply(pain, \(s) s$id, "")))
  out  <- list()
  for (i in seq_len(nrow(pool))) {
    id <- pool$id[i]
    if (id %in% excl) next
    eq <- parse_arr(pool$equipment_required[[i]])
    if (!has_equipment(eq)) next

    pat  <- tolower(as.character(pool$movement_pattern[i] %||% ""))
    cat_ <- tolower(as.character(pool$category[i] %||% ""))
    prim <- parse_arr(pool$primary_muscles[[i]])
    sec  <- parse_arr(pool$secondary_muscles[[i]])
    nm   <- as.character(pool$name[i])

    same_pat <- nchar(pat) > 0 && pat == cur_pat
    prim_ov  <- length(intersect(prim, cur_prim))
    sec_ov   <- length(intersect(sec,  cur_sec))

    # Must be a plausible substitute: same movement, or shares a primary muscle.
    if (!same_pat && prim_ov == 0) next

    score <- prim_ov * 20 + sec_ov * 5
    if (same_pat)              score <- score + 100
    if (cat_ == cur_cat)       score <- score + 30
    if (tolower(nm) %in% subs) score <- score + 60          # curated pick

    out[[length(out) + 1L]] <- list(
      id = id, name = nm,
      primary_muscles = prim,
      equipment_label = equip_label(eq),
      rep_low  = pool$default_rep_range_low[i]  %||% 8L,
      rep_high = pool$default_rep_range_high[i] %||% 12L,
      group    = if (same_pat) "direct" else "alternate",
      level    = exercise_level(nm),
      is_curated = tolower(nm) %in% subs,
      score = score)
  }
  if (length(out) == 0) return(pain)
  out <- out[order(-vapply(out, \(x) x$score, numeric(1)))]
  c(pain, head(out, max_n))
}
