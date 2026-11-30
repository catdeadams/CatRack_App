# ============================================================
# program_screen.R — CaTrack  (Session 10)
# Program overview, past programs, skip workout, rename.
# Source from global.R
# ============================================================

# ── DATA FETCHERS ─────────────────────────────────────────────

fetch_all_programs <- function(user_id, token) {
  sb_select("program_summary",
    sprintf("?user_id=eq.%s&order=created_at.desc", user_id),
    token = token)
}

# ── SKIP WORKOUT ──────────────────────────────────────────────
# (Un-skipping happens automatically: finishing a skipped session clears it.)

skip_workout <- function(workout_id, token) {
  sb_update("workouts",
    sprintf("?id=eq.%s", workout_id),
    list(is_skipped = TRUE),
    token = token)
}

# ── PROGRAM CARD UI ───────────────────────────────────────────

program_card_ui <- function(prog, is_active = FALSE, prs = NULL) {
  completed  <- as.integer(prog$completed_sessions %||% 0)
  total      <- as.integer(prog$total_sessions     %||% 0)
  skipped    <- as.integer(prog$skipped_sessions   %||% 0)
  consist    <- tryCatch(as.numeric(prog$consistency_pct), error = \(e) NA)
  pct        <- if (total > 0) round(100 * completed / total) else 0L
  name       <- as.character(prog$display_name %||% prog$name %||% "Program")
  goal_label <- tools::toTitleCase(gsub("_", " ", prog$goal %||% ""))
  diff_label <- tools::toTitleCase(prog$difficulty %||% "")
  start_str  <- tryCatch(format(as.Date(prog$start_date), "%b %d, %Y"),
                          error = \(e) "")

  div(style = paste0(
    "background:#161616; border-radius:12px; padding:16px; margin-bottom:10px;",
    "border:1px solid ", if (is_active) "#1D9E75" else "#222", ";"
  ),
    # Header row
    div(style = "display:flex; justify-content:space-between; align-items:flex-start;
                 margin-bottom:12px;",
      div(style = "flex:1; min-width:0;",
        if (is_active)
          div(style = "font-size:10px; font-weight:700; color:#1D9E75; letter-spacing:0.1em;
                       text-transform:uppercase; margin-bottom:4px;", "ACTIVE"),
        div(style = "font-size:15px; font-weight:700; color:#f0f0f0;
                     white-space:nowrap; overflow:hidden; text-overflow:ellipsis;",
            name),
        div(style = "font-size:11px; color:#555; margin-top:3px;",
            paste0(goal_label, " · ", diff_label,
                   " · ", prog$sessions_per_week %||% "?", "x/week",
                   if (nchar(start_str) > 0) paste0(" · Started ", start_str) else ""))
      ),
      div(style = "text-align:right; flex-shrink:0; margin-left:12px;",
        div(style = "font-size:18px; font-weight:700; color:#1D9E75;",
            paste0(pct, "%")),
        div(style = "font-size:10px; color:#555;", "done")
      )
    ),

    # Progress bar
    div(style = "background:#1e1e1e; border-radius:3px; height:4px; margin-bottom:12px;",
      div(style = sprintf(
        "width:%d%%; height:100%%; border-radius:3px; background:%s;",
        pct, if (is_active) "#1D9E75" else "#0F6E56"))),

    # Stats row
    div(style = "display:grid; grid-template-columns:1fr 1fr 1fr; gap:8px; margin-bottom:12px;",
      prog_stat("Sessions", paste0(completed, " / ", total)),
      prog_stat("Skipped",  as.character(skipped)),
      prog_stat("Consistency",
                if (!is.na(consist)) paste0(consist, "%") else "—")
    ),

    # Action buttons
    div(style = "display:flex; gap:6px;",
      if (is_active) {
        tagList(
          tags$button("Rename",
            style = "flex:1; background:#1e1e1e; color:#aaa; border:1px solid #262626;
                     border-radius:8px; padding:8px; font-size:12px; cursor:pointer;",
            onclick = sprintf(
              "Shiny.setInputValue('rename_program','%s',{priority:'event'})", prog$program_id)),
          tags$button("Delete",
            style = "background:#1a0808; color:#f87171; border:1px solid #3d1515;
                     border-radius:8px; padding:8px 12px; font-size:12px; cursor:pointer;",
            onclick = sprintf(
              "Shiny.setInputValue('delete_program','%s|%s',{priority:'event'})",
              prog$program_id, gsub("'", "", name, fixed = TRUE)))
        )
      } else {
        tagList(
          tags$button("Re-activate",
            style = "flex:1; background:#061a12; color:#1D9E75; border:1px solid #0F6E56;
                     border-radius:8px; padding:8px; font-size:12px; font-weight:600;
                     cursor:pointer;",
            onclick = sprintf(
              "Shiny.setInputValue('reactivate_program','%s',{priority:'event'})",
              prog$program_id)),
          tags$button("Rename",
            style = "background:#1e1e1e; color:#555; border:1px solid #222;
                     border-radius:8px; padding:8px 12px; font-size:12px; cursor:pointer;",
            onclick = sprintf(
              "Shiny.setInputValue('rename_program','%s',{priority:'event'})",
              prog$program_id)),
          tags$button("Delete",
            style = "background:#1a0808; color:#f87171; border:1px solid #3d1515;
                     border-radius:8px; padding:8px 10px; font-size:12px; cursor:pointer;",
            onclick = sprintf(
              "Shiny.setInputValue('delete_program','%s|%s',{priority:'event'})",
              prog$program_id, gsub("'", "", name, fixed = TRUE)))
        )
      }
    )
  )
}

prog_stat <- function(label, value) {
  div(style = "background:#1e1e1e; border-radius:6px; padding:8px 10px;",
    div(style = "font-size:10px; color:#555; text-transform:uppercase;
                 letter-spacing:0.07em; margin-bottom:2px;", label),
    div(style = "font-size:13px; font-weight:600; color:#f0f0f0;", value)
  )
}

# ── RENAME MODAL ──────────────────────────────────────────────

rename_modal_ui <- function(program_id, current_name) {
  div(style = "position:fixed; top:0; left:0; right:0; bottom:0;
               background:rgba(0,0,0,0.85); z-index:200;
               display:flex; align-items:center; justify-content:center;",
    div(style = "background:#161616; border:1px solid #262626; border-radius:16px;
                 width:calc(100% - 48px); max-width:400px; padding:24px;",
      div(style = "font-size:16px; font-weight:700; margin-bottom:6px; color:#f0f0f0;",
          "Rename Program"),
      div(style = "font-size:13px; color:#555; margin-bottom:16px;",
          "Give this program a name that means something to you."),
      tags$input(
        type = "text", id = "rename_input",
        value = current_name,
        style = "background:#1e1e1e; border:1.5px solid #262626; color:#f0f0f0;
                 border-radius:10px; padding:10px 12px; font-size:14px;
                 width:100%; box-sizing:border-box; margin-bottom:14px;"),
      div(style = "display:flex; gap:8px;",
        tags$button("Cancel",
          style = "flex:1; background:#1e1e1e; color:#aaa; border:1px solid #262626;
                   border-radius:8px; padding:10px; cursor:pointer; font-size:13px;",
          onclick = "Shiny.setInputValue('cancel_rename', 1, {priority:'event'})"),
        tags$button("Save",
          style = "flex:1; background:#1D9E75; color:#fff; border:none;
                   border-radius:8px; padding:10px; font-weight:700; cursor:pointer;
                   font-size:13px;",
          onclick = sprintf(
            "Shiny.setInputValue('save_rename','%s|'+document.getElementById('rename_input').value,{priority:'event'})",
            program_id))
      )
    )
  )
}

# ── DELETE CONFIRMATION MODAL ────────────────────────────────

delete_program_modal_ui <- function(program_id, program_name) {
  div(style = "position:fixed; top:0; left:0; right:0; bottom:0;
               background:rgba(0,0,0,0.85); z-index:200;
               display:flex; align-items:flex-end; justify-content:center;",
    div(style = "background:#161616; border-radius:16px 16px 0 0; border:1px solid #222;
                 width:100%; max-width:480px; padding:24px;",
      div(style = "font-size:16px; font-weight:700; color:#f87171; margin-bottom:6px;",
          "Delete program?"),
      div(style = "font-size:14px; font-weight:600; color:#f0f0f0; margin-bottom:4px;",
          program_name),
      div(style = "font-size:12px; color:#555; margin-bottom:20px; line-height:1.5;",
          "This permanently deletes the program and all its workouts and logged sets. This cannot be undone."),
      div(style = "display:flex; gap:8px;",
        tags$button("Cancel",
          style = "flex:1; background:#1e1e1e; color:#aaa; border:1px solid #262626;
                   border-radius:8px; padding:12px; cursor:pointer; font-size:14px;",
          onclick = "Shiny.setInputValue('cancel_delete_program', 1, {priority:'event'})"),
        tags$button("Delete permanently",
          style = "flex:1; background:#2d0f0f; color:#f87171; border:1px solid #3d1515;
                   border-radius:8px; padding:12px; font-weight:700; cursor:pointer;
                   font-size:14px;",
          onclick = sprintf(
            "Shiny.setInputValue('confirm_delete_program','%s',{priority:'event'})",
            program_id))
      )
    )
  )
}

# ── SKIP CONFIRMATION MODAL ───────────────────────────────────

skip_modal_ui <- function(workout_id, session_label) {
  div(style = "position:fixed; top:0; left:0; right:0; bottom:0;
               background:rgba(0,0,0,0.85); z-index:200;
               display:flex; align-items:flex-end; justify-content:center;",
    div(style = "background:#161616; border-radius:16px 16px 0 0; border:1px solid #222;
                 width:100%; max-width:480px; padding:24px;",
      div(style = "font-size:16px; font-weight:700; color:#f0f0f0; margin-bottom:6px;",
          "Skip this session?"),
      div(style = "font-size:13px; color:#555; margin-bottom:4px;",
          session_label),
      div(style = "font-size:12px; color:#444; margin-bottom:20px; line-height:1.5;",
          "Skipped sessions are greyed out on your calendar and count against your streak. You can still open and complete it later — that un-skips it."),
      div(style = "display:flex; gap:8px;",
        tags$button("Cancel",
          style = "flex:1; background:#1e1e1e; color:#aaa; border:1px solid #262626;
                   border-radius:8px; padding:12px; cursor:pointer; font-size:14px;",
          onclick = "Shiny.setInputValue('cancel_skip', 1, {priority:'event'})"),
        tags$button("Skip Session",
          style = "flex:1; background:#2d0f0f; color:#f87171; border:1px solid #3d1515;
                   border-radius:8px; padding:12px; font-weight:700; cursor:pointer;
                   font-size:14px;",
          onclick = sprintf(
            "Shiny.setInputValue('confirm_skip','%s',{priority:'event'})", workout_id))
      )
    )
  )
}

# ── PROGRAMS PAGE UI ──────────────────────────────────────────

programs_page_ui <- function(active_program, all_programs,
                              rename_program_id = NULL,
                              rename_current_name = NULL,
                              delete_program_id = NULL,
                              delete_program_name = NULL) {

  tagList(
    div(style = "margin-bottom:16px;",
      div(style = "font-size:18px; font-weight:700; color:#f0f0f0;", "Programs"),
      div(style = "font-size:12px; color:#555;", "Manage your training blocks")
    ),

    # Rename modal (if active)
    if (!is.null(rename_program_id))
      rename_modal_ui(rename_program_id, rename_current_name %||% ""),

    # Delete confirmation modal (if active)
    if (!is.null(delete_program_id))
      delete_program_modal_ui(delete_program_id, delete_program_name %||% "Program"),

    # Active program card
    if (!is.null(active_program)) {
      tagList(
        div(style = "display:flex; justify-content:space-between; align-items:center;",
            div(class = "ct-section-title", style = "margin-bottom:0;", "ACTIVE PROGRAM"),
            downloadButton("download_program_excel", "Export .csv",
              style = paste0(
                "font-size:11px; color:#1D9E75; background:none; border:1px solid #1D9E75;",
                "border-radius:8px; padding:4px 10px; cursor:pointer; height:auto;",
                "line-height:1.4; box-shadow:none;"))
        ),
        div(style = "margin-top:8px;",
            program_card_ui(active_program, is_active = TRUE))
      )
    },

    # Past programs — exclude the active program by ID (type-safe)
    {
      # active_program comes from the programs table ($id);
      # all_programs comes from the program_summary VIEW ($program_id). Use program_id.
      active_id <- tryCatch(active_program$id %||% active_program$program_id,
                            error = \(e) NULL)
      past <- if (!is.null(all_programs) && nrow(all_programs) > 0 && !is.null(active_id))
        all_programs[!(all_programs$program_id %in% active_id), ]
      else if (!is.null(all_programs) && nrow(all_programs) > 0)
        all_programs[!(as.logical(all_programs$is_active) %in% TRUE), ]
      else NULL

      if (!is.null(past) && nrow(past) > 0) {
        tagList(
          div(class = "ct-section-title", style = "margin-top:16px;", "PAST PROGRAMS"),
          lapply(seq_len(nrow(past)), function(i)
            program_card_ui(past[i, ], is_active = FALSE))
        )
      }
    },

    # New program button
    div(style = "margin-top:16px;",
      tags$button("+ New Program",
        class = "ct-btn-secondary",
        onclick = "Shiny.setInputValue('go_onboarding', 1, {priority:'event'})")
    )
  )
}

# ── PROGRAM MANAGEMENT SERVER LOGIC ──────────────────────────

setup_program_server <- function(input, output, session, rv) {

  # Load all programs when page opens
  observe({
    req(rv$token, rv$user_id)
    if (rv$page != "programs") return()
    if (is.null(rv$all_programs)) {
      rv$all_programs <- tryCatch(
        fetch_all_programs(rv$user_id, rv$token),
        error = \(e) NULL)
    }
  })

  # ── Skip workout ──────────────────────────────────────────
  observeEvent(input$skip_workout_prompt, {
    wid <- strsplit(input$skip_workout_prompt %||% "", "|", fixed = TRUE)[[1]][1]
    if (!.is_uuid(wid)) return()
    # Label looked up server-side (the dashboard only sends the id).
    lbl <- tryCatch({
      w <- rv$workouts[as.character(rv$workouts$id) == wid, ]
      if (nrow(w) > 0) sprintf("Week %s · %s", w$week_number[1], w$session_label[1]) else "Session"
    }, error = \(e) "Session")
    rv$skip_workout_id    <- wid
    rv$skip_session_label <- lbl
  })

  observeEvent(input$cancel_skip, {
    rv$skip_workout_id    <- NULL
    rv$skip_session_label <- NULL
  })

  observeEvent(input$confirm_skip, {
    req(rv$token)
    wid <- input$confirm_skip
    if (!.is_uuid(wid) || !identical(wid, rv$skip_workout_id)) return()
    resp <- tryCatch(skip_workout(wid, rv$token), error = \(e) NULL)
    if (sb_ok(resp)) {
      # Global helper — the old call hit a server()-local function that
      # doesn't exist in this scope, which crashed the session.
      refresh_workouts(rv)
      showNotification("Session skipped.", type = "message", duration = 2)
    } else {
      showNotification("Error skipping session.", type = "error")
    }
    rv$skip_workout_id    <- NULL
    rv$skip_session_label <- NULL
  })

  # ── Rename program ────────────────────────────────────────
  observeEvent(input$rename_program, {
    pid     <- input$rename_program
    cur_name <- ""
    # Try the active program first (dashboard's edit pencil hits this path
    # before the user has visited the Programs tab to populate all_programs).
    if (!is.null(rv$program) &&
        as.character(rv$program$id %||% "") == as.character(pid)) {
      cur_name <- as.character(rv$program$name %||% "")
    } else if (!is.null(rv$all_programs) && nrow(rv$all_programs) > 0) {
      row <- rv$all_programs[rv$all_programs$program_id == pid, ]
      if (nrow(row) > 0)
        cur_name <- as.character(row$display_name[1] %||% row$name[1] %||% "")
    }
    rv$rename_program_id    <- pid
    rv$rename_current_name  <- cur_name
  })

  observeEvent(input$cancel_rename, {
    rv$rename_program_id   <- NULL
    rv$rename_current_name <- NULL
  })

  observeEvent(input$save_rename, {
    req(rv$token)
    # NOTE: fixed=TRUE means the pattern is literal — "\\|" matched the
    # two-char string `\|` which never appears, so the rename Save
    # silently failed. Use the literal pipe instead.
    parts    <- strsplit(input$save_rename, "|", fixed = TRUE)[[1]]
    if (length(parts) < 2) return()
    pid      <- parts[1]
    new_name <- paste(parts[-1], collapse = "|")  # handle | in name
    new_name <- trimws(new_name)
    if (nchar(new_name) == 0) {
      showNotification("Name cannot be empty.", type = "warning"); return()
    }

    # Always update `name` — the dashboard and profile read
    # rv$program$name directly, and the program_summary view shown on
    # the Programs tab coalesces over `name` too. Writing only to
    # custom_name left the other surfaces showing the stale value.
    resp <- sb_update("programs",
      sprintf("?id=eq.%s", pid),
      list(name = new_name),
      token = rv$token)

    if (resp$status_code %in% c(200, 201, 204)) {
      # Refresh program data
      rv$all_programs <- tryCatch(
        fetch_all_programs(rv$user_id, rv$token), error = \(e) NULL)
      # Also refresh active program name if it's the same program
      if (!is.null(rv$program) && rv$program$id == pid) {
        prog <- sb_select("programs",
          sprintf("?id=eq.%s", pid), token = rv$token)
        if (!is.null(prog)) rv$program <- prog[1, ]
      }
      showNotification(paste0("Renamed to \"", new_name, "\""),
                       type = "message", duration = 3)
    } else {
      showNotification("Error saving name.", type = "error")
    }
    rv$rename_program_id   <- NULL
    rv$rename_current_name <- NULL
  })

  # ── Delete program ────────────────────────────────────────
  observeEvent(input$delete_program, {
    parts <- strsplit(input$delete_program, "\\|")[[1]]
    if (length(parts) < 1) return()
    rv$delete_program_id   <- parts[1]
    rv$delete_program_name <- paste(parts[-1], collapse = "|")
  })

  observeEvent(input$cancel_delete_program, {
    rv$delete_program_id   <- NULL
    rv$delete_program_name <- NULL
  })

  observeEvent(input$confirm_delete_program, {
    req(rv$token, rv$user_id)
    pid <- input$confirm_delete_program

    tryCatch({
      # Step through the cascade: set_logs → workout_exercises → workouts → program
      # Always scope to both program_id AND user_id to prevent cross-user deletes.
      wkts <- sb_select("workouts",
        sprintf("?program_id=eq.%s&user_id=eq.%s&select=id", pid, rv$user_id),
        token = rv$token)

      # Delete child rows in chunks so the in.(...) URL can't blow past
      # PostgREST/proxy URL-length limits on a 12-week program (200+ ids),
      # and check every response so we never delete the parent while children
      # remain (which would orphan set_logs).
      del_in_chunks <- function(table, key, ids) {
        ok <- TRUE
        for (grp in split(ids, ceiling(seq_along(ids) / 50))) {
          r <- tryCatch(sb_delete(table,
            sprintf("?%s=in.(%s)", key, paste(grp, collapse = ",")),
            token = rv$token), error = \(e) NULL)
          if (!sb_ok(r)) ok <- FALSE
        }
        ok
      }

      # Order matters: exercise_swaps rows reference workout_exercises, so they
      # go first — otherwise the workout_exercises delete can fail AFTER the set
      # logs are already gone. Stop at the first failure.
      cascade_ok <- TRUE
      if (!is.null(wkts) && nrow(wkts) > 0) {
        wes <- sb_select("workout_exercises",
          sprintf("?workout_id=in.(%s)&select=id", paste(wkts$id, collapse = ",")),
          token = rv$token)
        if (!is.null(wes) && nrow(wes) > 0) {
          cascade_ok <- del_in_chunks("exercise_swaps", "workout_exercise_id", wes$id)
          if (cascade_ok)
            cascade_ok <- del_in_chunks("workout_set_logs", "workout_exercise_id", wes$id)
        }
        if (cascade_ok)
          cascade_ok <- del_in_chunks("workout_exercises", "workout_id", wkts$id)
        if (cascade_ok) {
          r_w <- sb_delete("workouts",
            sprintf("?program_id=eq.%s&user_id=eq.%s", pid, rv$user_id),
            token = rv$token)
          cascade_ok <- sb_ok(r_w)
        }
      }

      if (!cascade_ok) {
        showNotification(
          "Couldn't finish deleting this program — part of it may already be removed. Please try again.",
          type = "error", duration = 6)
        rv$delete_program_id   <- NULL
        rv$delete_program_name <- NULL
        return()
      }

      resp <- sb_delete("programs",
        sprintf("?id=eq.%s&user_id=eq.%s", pid, rv$user_id),
        token = rv$token)

      if (resp$status_code %in% c(200, 201, 204)) {
        was_active <- !is.null(rv$program) && rv$program$id == pid

        refreshed <- tryCatch(
          fetch_all_programs(rv$user_id, rv$token), error = \(e) NULL)
        if (!is.null(refreshed)) rv$all_programs <- refreshed

        if (was_active) {
          rv$program  <- NULL
          rv$workouts <- NULL
          rv$streak   <- NULL
          rv$page     <- "dashboard"
          rv$nav_tab  <- "dashboard"
        }

        rv$all_logs <- NULL   # its sets are gone — Progress must refetch
        showNotification("Program deleted.", type = "message", duration = 3)
      } else {
        showNotification("Error deleting program.", type = "error")
      }
    }, error = function(e) {
      showNotification(paste("Error:", conditionMessage(e)), type = "error")
    })

    rv$delete_program_id   <- NULL
    rv$delete_program_name <- NULL
  })

  # ── Re-activate past program ──────────────────────────────
  observeEvent(input$reactivate_program, {
    req(rv$token, rv$user_id)
    pid <- input$reactivate_program
    if (!.is_uuid(pid %||% "")) return()

    # Activate the selected program FIRST (scoped to user for RLS safety),
    # then retire the others — so a failure never leaves zero active programs.
    resp <- tryCatch(sb_update("programs",
      sprintf("?id=eq.%s&user_id=eq.%s", pid, rv$user_id),
      list(is_active = TRUE),
      token = rv$token), error = \(e) NULL)

    if (sb_ok(resp)) {
      tryCatch(
        sb_update("programs",
          sprintf("?user_id=eq.%s&is_active=eq.true&id=neq.%s", rv$user_id, pid),
          list(is_active = FALSE),
          token = rv$token),
        error = \(e) NULL)
      prog <- tryCatch(
        sb_select("programs", sprintf("?id=eq.%s&user_id=eq.%s", pid, rv$user_id),
                  token = rv$token),
        error = \(e) NULL)
      if (!is.null(prog) && nrow(prog) > 0) rv$program <- prog[1, ]

      workouts <- tryCatch(
        sb_select("workouts",
          sprintf("?program_id=eq.%s&order=week_number,session_number", pid),
          token = rv$token),
        error = \(e) NULL)
      rv$workouts <- workouts
      rv$streak   <- calculate_streak(rv$workouts, rv$program)

      refreshed <- tryCatch(
        fetch_all_programs(rv$user_id, rv$token), error = \(e) NULL)
      if (!is.null(refreshed)) rv$all_programs <- refreshed

      rv$page    <- "dashboard"
      rv$nav_tab <- "dashboard"
      showNotification("Program re-activated!", type = "message", duration = 3)
    } else {
      showNotification(
        paste0("Error re-activating program (HTTP ", resp$status_code %||% "?", ")."),
        type = "error")
    }
  })

  # ── CSV export ────────────────────────────────────────────
  output$download_program_excel <- downloadHandler(
    filename = function() {
      prog_name <- tryCatch(
        gsub("[^A-Za-z0-9_-]", "_", rv$program$name %||% "program"),
        error = \(e) "program")
      paste0(prog_name, "_", format(Sys.Date(), "%Y%m%d"), ".csv")
    },
    content = function(file) {
      req(rv$token, rv$program)
      pid <- rv$program$id

      wkts <- tryCatch(
        sb_select("workouts",
          sprintf("?program_id=eq.%s&order=week_number,session_number", pid),
          token = rv$token),
        error = \(e) NULL)

      if (is.null(wkts) || nrow(wkts) == 0) {
        write.csv(data.frame(Note = "No workout data found."), file, row.names = FALSE)
        return()
      }

      # One batched query for every session's exercises instead of an
      # N+1 loop (was up to 36+ round-trips for a 12-week program).
      wkt_ids <- paste(wkts$id, collapse = ",")
      exs <- tryCatch(
        sb_select("workout_exercises",
          sprintf(paste0("?workout_id=in.(%s)&select=*,exercises(name)",
                         "&order=workout_id,exercise_order"), wkt_ids),
          token = rv$token),
        error = \(e) NULL)

      if (is.null(exs) || nrow(exs) == 0) {
        write.csv(data.frame(Note = "No exercise data found."), file, row.names = FALSE)
        return()
      }

      # Join each exercise row back to its workout's week/day/label.
      wo_idx <- match(exs$workout_id, wkts$id)
      ex_names <- vapply(seq_len(nrow(exs)), function(j)
        tryCatch(as.character(exs$exercises$name[j]) %||% paste("Exercise", j),
                 error = \(e) paste("Exercise", j)),
        character(1))

      all_rows <- data.frame(
        Week     = as.integer(wkts$week_number[wo_idx]),
        Day      = as.integer(wkts$session_number[wo_idx]),
        Session  = as.character(wkts$session_label[wo_idx] %||% ""),
        Exercise = ex_names,
        Sets     = as.integer(exs$prescribed_sets %||% NA),
        Rep_Low  = as.integer(exs$rep_range_low  %||% NA),
        Rep_High = as.integer(exs$rep_range_high %||% NA),
        RPE      = exs$rpe_target     %||% "",
        Set_Type = exs$set_type       %||% "normal",
        Superset = exs$superset_group %||% "",
        stringsAsFactors = FALSE
      )
      # Preserve program order: week, then day, then exercise slot.
      all_rows <- all_rows[order(all_rows$Week, all_rows$Day), , drop = FALSE]
      write.csv(all_rows, file, row.names = FALSE)
    }
  )
}
