# ============================================================
# program_generation.R — CaTrack  (v2 — Nippard framework)
#
# Rewrite (2026-06): volume targets driven by methodology.R,
# scored exercise selection (no more alphabetical pick),
# goal-aware session templates, time-budget enforcement,
# pull-up baseline branching for assisted/eccentric beginners.
#
# Constants used:
#   VOLUME_TARGETS_HYPERTROPHY_INTERMEDIATE  (methodology.R)
#   GOAL_VOLUME_MULTIPLIERS                  (methodology.R)
#   EXPERIENCE_MAV_POSITION                  (methodology.R)
#   BLOCK_PROFILES                           (methodology.R)
#   WEEK_IN_BLOCK_PROFILES                   (methodology.R)
#   SLOT_TIME_COST                           (methodology.R)
# ============================================================

library(httr2)
library(jsonlite)
library(dplyr)

# When sourced from global.R these are already set; guard for standalone use.
if (!exists("SUPABASE_URL") || nchar(SUPABASE_URL) == 0) {
  SUPABASE_URL         <- Sys.getenv("SUPABASE_URL")
  SUPABASE_SERVICE_KEY <- Sys.getenv("SUPABASE_SERVICE_KEY")
}

# ── SUPABASE HELPERS ─────────────────────────────────────────
# Service-key requests (bypass RLS). Used only for program generation, where
# every write is scoped to a program_id this code just created or validated.
.svc_req <- function(path) {
  request(paste0(SUPABASE_URL, "/rest/v1/", path)) |>
    req_headers(
      "apikey"        = SUPABASE_SERVICE_KEY,
      "Authorization" = paste("Bearer", SUPABASE_SERVICE_KEY),
      "Content-Type"  = "application/json",
      "Accept"        = "application/json"
    ) |>
    req_timeout(if (exists("HTTP_TIMEOUT_S")) HTTP_TIMEOUT_S else 20) |>
    req_error(is_error = \(r) FALSE)
}

.svc_json <- function(data) toJSON(data, auto_unbox = TRUE, na = "null", null = "null")

sb_post <- function(table, data, return_rows = TRUE) {
  .svc_req(table) |>
    req_headers("Prefer" = if (return_rows) "return=representation" else "return=minimal") |>
    req_body_raw(.svc_json(data)) |>
    req_method("POST") |>
    req_perform()
}

# Returns the parsed rows, list() for an empty result, or NULL on ERROR — so
# callers can tell "nothing there" from "couldn't check".
sb_get <- function(table, params = "") {
  resp <- .svc_req(paste0(table, params)) |> req_perform()
  if (resp$status_code == 200) fromJSON(resp_body_string(resp), simplifyDataFrame = TRUE)
  else { cat("sb_get error:", resp_body_string(resp), "\n"); NULL }
}

# SAFETY: refuse an unscoped write. An empty/collapsed filter would rewrite or
# delete every row in the table (root cause of the 2026-09-17 DB Fly
# corruption). The filter must be "?...=<op>.<value>" with a real value.
.svc_filter_ok <- function(params) {
  if (exists(".sb_filter_ok")) return(.sb_filter_ok(params))
  length(params) == 1 && !is.na(params) && is.character(params) &&
    startsWith(params, "?") && nchar(params) >= 5 &&
    grepl("=(eq|in|gte|lte|gt|lt|neq|like|ilike|is)\\.[^&]", params)
}

sb_patch <- function(table, params, data) {
  if (!.svc_filter_ok(params)) {
    warning(sprintf("sb_patch REFUSED unscoped filter on '%s': '%s'",
                    table, paste(params, collapse = "")))
    return(list(status_code = 400L, refused = TRUE))
  }
  .svc_req(paste0(table, params)) |>
    req_headers("Prefer" = "return=representation") |>
    req_body_raw(.svc_json(data)) |>
    req_method("PATCH") |>
    req_perform()
}

sb_svc_delete <- function(table, params) {
  if (!.svc_filter_ok(params)) {
    warning(sprintf("sb_svc_delete REFUSED unscoped filter on '%s': '%s'",
                    table, paste(params, collapse = "")))
    return(list(status_code = 400L, refused = TRUE))
  }
  .svc_req(paste0(table, params)) |> req_method("DELETE") |> req_perform()
}

.svc_ok <- function(resp) !is.null(resp) && isTRUE(resp$status_code %in% c(200L, 201L, 204L))

sb_insert_one <- function(table, row) {
  resp <- sb_post(table, list(row))
  if (resp$status_code %in% c(200, 201)) {
    result <- fromJSON(resp_body_string(resp), simplifyDataFrame = TRUE)
    if (is.data.frame(result)) result$id[1] else result[[1]]$id
  } else {
    cat(sprintf("Insert error [%s]: %s\n", table, resp_body_string(resp)))
    NULL
  }
}

# Delete rows by id in chunks (keeps in.(...) URLs short). TRUE if all chunks ok.
.svc_delete_ids <- function(table, key, ids) {
  ids <- unique(as.character(ids)); ids <- ids[!is.na(ids) & nchar(ids) > 0]
  ok <- TRUE
  for (grp in split(ids, ceiling(seq_along(ids) / 50))) {
    r <- tryCatch(sb_svc_delete(table, sprintf("?%s=in.(%s)", key, paste(grp, collapse = ","))),
                  error = \(e) NULL)
    if (!.svc_ok(r)) ok <- FALSE
  }
  ok
}

# ── EXERCISE LIBRARY (process-level cache) ────────────────────
# ~176 rows that only change when a seed script runs. Cached for 10 minutes so
# swaps and generation don't refetch the whole table every time.
.exlib_cache <- new.env(parent = emptyenv())
get_exercise_library <- function(force = FALSE, ttl_s = 600) {
  fresh <- !force && !is.null(.exlib_cache$data) &&
    as.numeric(difftime(Sys.time(), .exlib_cache$at, units = "secs")) < ttl_s
  if (fresh) return(.exlib_cache$data)
  lib <- sb_get("exercises", "?select=*&order=category,name")
  if (is.null(lib) || !is.data.frame(lib) || nrow(lib) == 0) {
    if (!is.null(.exlib_cache$data)) return(.exlib_cache$data)   # stale > nothing
    stop("Could not fetch exercise library")
  }
  .exlib_cache$data <- lib
  .exlib_cache$at   <- Sys.time()
  lib
}

# Difficulty hint from the exercise name — only where it's unambiguous.
# Shared by the swap modal (labels) and generation (beginner penalty).
exercise_level <- function(nm) {
  cn <- tolower(as.character(nm %||% ""))
  if (grepl("assisted|band", cn)) return("easier")
  if (grepl("eccentric|nordic|pistol|deficit|weighted|single-leg|single leg|single-arm|single arm|deep|sissy|reverse nordic|copenhagen|depth", cn))
    return("harder")
  NA_character_
}

# ============================================================
# 1. RESOLVE WEEKLY VOLUME TARGET PER MUSCLE
# ============================================================
# target = base MAV in [low, high] interpolated by experience,
#          × goal multiplier × block multiplier × week-in-block multiplier.
# Floored at MV (unless goal multiplier is 0), capped at MRV.
resolve_weekly_target <- function(goal, difficulty, block_variant,
                                  week_in_block, muscle) {
  base <- VOLUME_TARGETS_HYPERTROPHY_INTERMEDIATE[[muscle]]
  if (is.null(base)) return(0L)

  goal_mult  <- GOAL_VOLUME_MULTIPLIERS[[goal]][[muscle]] %||% 1.0
  if (goal_mult <= 0) return(0L)

  exp_pos    <- EXPERIENCE_MAV_POSITION[[difficulty]] %||% 0.5
  mav_target <- base$MAV_low + exp_pos * (base$MAV_high - base$MAV_low)

  block_mult <- BLOCK_PROFILES[[block_variant]]$volume_mult        %||% 1.0
  week_mult  <- WEEK_IN_BLOCK_PROFILES[[as.character(week_in_block)]]$volume_mult %||% 1.0

  target <- mav_target * goal_mult * block_mult * week_mult

  # Guard rails: NA/NaN from a missing constant or zero-mult muscle
  # bubbling into the integer cast would propagate NA_integer_ into
  # weekly_targets and crash the volume coverage report (`if (NA == 0)`).
  if (!is.finite(target)) return(0L)
  if (target < base$MV)  target <- base$MV
  if (target > base$MRV) target <- base$MRV
  as.integer(round(target))
}

# Convenience: all 13 muscles → weekly target for a given block+week
weekly_targets_for_week <- function(goal, difficulty, block_variant, week_in_block) {
  muscles <- names(VOLUME_TARGETS_HYPERTROPHY_INTERMEDIATE)
  setNames(
    vapply(muscles, function(m)
      resolve_weekly_target(goal, difficulty, block_variant, week_in_block, m),
      integer(1)),
    muscles)
}

# ============================================================
# 2. RIR / RPE RESOLUTION
# ============================================================
resolve_rir <- function(block_variant, week_in_block) {
  base_rir <- BLOCK_PROFILES[[block_variant]]$rir_target %||% 2.0
  week_mod <- WEEK_IN_BLOCK_PROFILES[[as.character(week_in_block)]]$rir_mod %||% 0.0
  max(0, min(5, base_rir + week_mod))
}

rir_to_rpe <- function(rir) max(5, min(10, 10 - rir))

# ============================================================
# 3. SESSION FOCUS (which muscles to bias per session in the week)
# ============================================================
# For each (split, sessions_per_week, goal) returns an ordered list
# of sessions. Each session has:
#   label  — display name on calendar
#   focus  — vector of muscle names to bias exercise selection toward
#   slots  — function(goal, block, week_in_block, baseline) -> slot list
# The slot list captures the *ideal* full session before time-budget trim.

# Helper: slot constructors (closures over goal/block/week)
.make_slot <- function(role, movement_patterns, categories = NULL,
                       label, sets, reps_low, reps_high, rest_s,
                       superset_group = NA, prefer_compound = NULL,
                       is_drop_set = FALSE, reuse_heavy = FALSE) {
  list(
    role             = role,           # "heavy" | "compound" | "isolation" | "superset"
    label            = label,
    movement_patterns = movement_patterns,
    categories       = categories,
    sets             = as.integer(sets),
    rep_range_low    = as.integer(reps_low),
    rep_range_high   = as.integer(reps_high),
    rest_seconds     = as.integer(rest_s),
    prefer_compound  = if (is.null(prefer_compound))
                         role %in% c("heavy","compound") else prefer_compound,
    superset_group   = superset_group,
    set_type         = if (is_drop_set) "drop_set" else "working",
    reuse_heavy      = reuse_heavy
  )
}

# Heavy main lift: rep ranges shift by goal.
# running_support uses 4-6 (heavy, low-volume) — the meta-analytic sweet
# spot for improving running economy via tendon stiffness / recruitment
# without the fatigue or hypertrophy of higher-rep work.
.heavy_slot <- function(patterns, label, goal, sets = 3L, categories = NULL) {
  rl <- switch(goal, strength = 3L, running_support = 4L, 5L)
  rh <- switch(goal, strength = 5L, running_support = 6L, 8L)
  .make_slot("heavy", patterns, categories, label, sets, rl, rh, 180L)
}

# Plyometric / explosive slot — bodyweight jumps, low reps, full recovery.
# The rep field is real reps; intent is maximal (quality over volume).
# role = "plyometric" so budget-trimming keeps it (it's a priority for
# runners), and instantiate_session assigns 0 warm-up sets.
.plyo_slot <- function(patterns = c("plyometric"), label,
                       categories = c("plyometric"), sets = 3L,
                       reps_low = 5L, reps_high = 8L, rest_s = 120L,
                       superset_group = NA) {
  s <- .make_slot("plyometric", patterns, categories, label, sets,
                  reps_low, reps_high, rest_s,
                  superset_group = superset_group, prefer_compound = FALSE)
  s$set_type <- "plyometric"
  s
}

# Isometric hold slot — for tendon stiffness / soleus / core durability.
# The rep field represents SECONDS to hold (set_type = "isometric"); the
# workout screen shows a "hold" note so the number reads as time, not reps.
.iso_hold_slot <- function(patterns, label, categories = c("isometric"),
                           sets = 3L, secs_low = 20L, secs_high = 45L,
                           rest_s = 90L, superset_group = NA) {
  s <- .make_slot("isolation", patterns, categories, label, sets,
                  secs_low, secs_high, rest_s,
                  superset_group = superset_group, prefer_compound = FALSE)
  s$set_type <- "isometric"
  s
}

# Back-off using the heavy compound exercise
.backoff_slot <- function(patterns, label, goal) {
  rl <- if (goal == "strength")  5L else 8L
  rh <- if (goal == "strength")  8L else 12L
  .make_slot("compound", patterns, NULL, label, 2L, rl, rh, 150L,
             reuse_heavy = TRUE)
}

# Generic working compound. running_support biases toward strength-y
# 6-10 (unilateral leg strength for running), not hypertrophy 8-12.
.compound_slot <- function(patterns, label, goal, categories = NULL, sets = 3L) {
  rl <- switch(goal, strength = 5L, pull_up = 6L, running_support = 6L, 8L)
  rh <- switch(goal, strength = 8L, pull_up = 10L, running_support = 10L, 12L)
  .make_slot("compound", patterns, categories, label, sets, rl, rh, 150L)
}

# Isolation / accessory
.iso_slot <- function(patterns, label, categories = NULL, sets = 2L,
                      reps_low = 10L, reps_high = 15L, rest_s = 90L,
                      superset_group = NA, is_drop = FALSE) {
  .make_slot("isolation", patterns, categories, label, sets, reps_low,
             reps_high, rest_s, superset_group = superset_group,
             prefer_compound = FALSE, is_drop_set = is_drop)
}

# ============================================================
# 3a. SESSION TEMPLATES BY GOAL × SPLIT × SESSION INDEX
# ============================================================
build_ideal_session <- function(goal, split_style, sessions_per_week,
                                session_idx, block_variant, week_in_block,
                                pullup_baseline = 0L) {

  # Pull-up baseline branching: for pull_up goal users < 3 strict reps,
  # substitute assisted/eccentric in block A.
  # `pullup_baseline < 3L` returns NA when baseline is NA, which would
  # crash the `&&` chain — coerce to 0L when missing.
  # Vertical-pull slots always use the vertical_pull pattern. The
  # assisted/pulldown-vs-strict decision for sub-3 pull-up users is handled
  # by score_exercise() (baseline_score) in every block, so no branching is
  # needed here. (This was previously a no-op if/else returning the same
  # value on both branches.)
  pull_pattern <- c("vertical_pull")

  key <- paste(split_style, sessions_per_week, session_idx, sep = "_")

  # Fallback: many split × frequency × goal × session_idx combinations
  # don't have a hand-written template (e.g. upper_lower at 3x/wk, PPL
  # at 2x/wk, running_support + PPL). Returning `list()` would create
  # an empty workout AND propagate NAs into the weekly volume math.
  # Resolve recursively to the full_body equivalent so the user always
  # gets a real program even on under-supported combos.
  result <- .build_session_inner(goal, split_style, sessions_per_week,
                                 session_idx, block_variant, week_in_block,
                                 pull_pattern, key)
  # Remap ANY missing key (including an unsupported full_body frequency like
  # full_body_4_*) onto the defined full_body 2x/3x templates, so a workout
  # is never generated empty. (Frequency is currently capped at 2/3 in the
  # UI, but running_support forces full_body regardless of split, so this
  # guards the whole matrix defensively.)
  if (length(result) == 0) {
    cat(sprintf("\n  [info] No %s template for %s/%dx/sess %d — falling back to full_body\n",
                goal, split_style, sessions_per_week, session_idx))
    fb_sessions <- if (sessions_per_week >= 3L) 3L else 2L
    fb_idx      <- ((session_idx - 1L) %% fb_sessions) + 1L
    fb_key      <- paste("full_body", fb_sessions, fb_idx, sep = "_")
    result <- .build_session_inner(goal, "full_body", fb_sessions,
                                   fb_idx, block_variant, week_in_block,
                                   pull_pattern, fb_key)
  }
  return(result)
}

# Helper holding the switch tables. Lives outside build_ideal_session so
# the wrapper can call it recursively for the fallback path without
# re-running the pull_pattern / key set-up.
.build_session_inner <- function(goal, split_style, sessions_per_week,
                                 session_idx, block_variant, week_in_block,
                                 pull_pattern, key) {

  # ── HYPERTROPHY ──────────────────────────────────────────
  if (goal == "hypertrophy") {
    return(switch(key,
      "full_body_3_1" = list(
        .heavy_slot(c("squat"), "Heavy Squat", goal),
        .backoff_slot(c("squat"), "Squat Back-off", goal),
        .compound_slot(c("horizontal_pull"), "Horizontal Row", goal),
        .compound_slot(c("horizontal_push"), "Horizontal Press", goal),
        .iso_slot(c("knee_flexion"), "Leg Curl", c("leg_curl"), is_drop = TRUE),
        .iso_slot(c("shoulder_abduction"), "Lateral Raise", c("lateral_raise"))
      ),
      "full_body_3_2" = list(
        .heavy_slot(c("hinge"), "Heavy Hinge", goal),
        .compound_slot(pull_pattern, "Vertical Pull", goal),
        .compound_slot(c("incline_push"), "Incline Press", goal),
        .iso_slot(c("elbow_extension"), "Tricep", c("triceps"), superset_group = "A"),
        .iso_slot(c("elbow_flexion"), "Bicep", c("biceps"), superset_group = "A"),
        .iso_slot(c("rear_delt_fly"), "Rear Delt", c("rear_delt"))
      ),
      "full_body_3_3" = list(
        .compound_slot(c("squat","lunge"), "Single Leg / Squat Variation", goal,
                       categories = c("single_leg","squat")),
        .compound_slot(c("vertical_push"), "Shoulder Press", goal),
        .compound_slot(c("horizontal_pull"), "Row Variation", goal),
        .iso_slot(c("chest_fly"), "Chest Fly", c("chest_fly"), is_drop = TRUE),
        .iso_slot(c("knee_extension"), "Leg Extension", c("leg_extension")),
        .iso_slot(c("plantarflexion"), "Calves", c("calves"), superset_group = "B"),
        .iso_slot(c("spinal_flexion","anti_extension"), "Core", c("core"),
                  superset_group = "B")
      ),
      "full_body_2_1" = list(
        .heavy_slot(c("squat"), "Heavy Squat", goal),
        .backoff_slot(c("squat"), "Squat Back-off", goal),
        .compound_slot(c("hinge"), "Hinge", goal),
        .compound_slot(c("horizontal_pull"), "Row", goal),
        .iso_slot(c("knee_flexion"), "Leg Curl", c("leg_curl"), is_drop = TRUE),
        .iso_slot(c("rear_delt_fly"), "Rear Delt", c("rear_delt")),
        .iso_slot(c("plantarflexion"), "Calves", c("calves"), superset_group = "B"),
        .iso_slot(c("spinal_flexion"), "Core", c("core"), superset_group = "B")
      ),
      "full_body_2_2" = list(
        .heavy_slot(c("horizontal_push"), "Heavy Press", goal),
        .compound_slot(pull_pattern, "Vertical Pull", goal),
        .compound_slot(c("incline_push"), "Incline Press", goal),
        .compound_slot(c("lunge","squat"), "Single Leg", goal, categories = "single_leg"),
        .iso_slot(c("elbow_extension"), "Tricep", c("triceps"), superset_group = "A"),
        .iso_slot(c("elbow_flexion"), "Bicep", c("biceps"), superset_group = "A"),
        .iso_slot(c("shoulder_abduction"), "Lateral Raise", c("lateral_raise"))
      ),
      "push_pull_legs_3_1" = list(  # PUSH
        .heavy_slot(c("horizontal_push"), "Heavy Bench Press", goal),
        .compound_slot(c("incline_push"), "Incline Press", goal),
        .compound_slot(c("vertical_push"), "Overhead Press", goal),
        .iso_slot(c("chest_fly"), "Chest Fly", c("chest_fly")),
        .iso_slot(c("shoulder_abduction"), "Lateral Raise", c("lateral_raise"),
                  superset_group = "A"),
        .iso_slot(c("elbow_extension"), "Tricep", c("triceps"), superset_group = "A")
      ),
      "push_pull_legs_3_2" = list(  # PULL
        .heavy_slot(pull_pattern, "Heavy Vertical Pull", goal),
        .compound_slot(c("horizontal_pull"), "Horizontal Row", goal),
        .compound_slot(c("horizontal_pull"), "Row Variation", goal),
        .iso_slot(c("elbow_flexion"), "Bicep", c("biceps"), superset_group = "A"),
        .iso_slot(c("rear_delt_fly"), "Rear Delt", c("rear_delt"),
                  superset_group = "A"),
        .iso_slot(c("shoulder_abduction"), "Lateral Raise", c("lateral_raise"))
      ),
      "push_pull_legs_3_3" = list(  # LEGS
        .heavy_slot(c("squat"), "Heavy Squat", goal),
        .backoff_slot(c("squat"), "Squat Back-off", goal),
        .compound_slot(c("hinge"), "Hinge", goal),
        .iso_slot(c("knee_flexion"), "Leg Curl", c("leg_curl"), is_drop = TRUE),
        .iso_slot(c("knee_extension"), "Leg Extension", c("leg_extension"),
                  is_drop = TRUE),
        .iso_slot(c("hip_extension"), "Glute", c("hip_thrust","glute_accessory")),
        .iso_slot(c("plantarflexion"), "Calves", c("calves"), superset_group = "B"),
        .iso_slot(c("spinal_flexion"), "Core", c("core"), superset_group = "B")
      ),
      "upper_lower_4_1" = list(  # UPPER A
        .heavy_slot(c("horizontal_push"), "Heavy Bench Press", goal),
        .backoff_slot(c("horizontal_push"), "Press Back-off", goal),
        .compound_slot(pull_pattern, "Vertical Pull", goal),
        .compound_slot(c("horizontal_pull"), "Row", goal),
        .iso_slot(c("elbow_extension"), "Tricep", c("triceps"), superset_group = "A"),
        .iso_slot(c("elbow_flexion"), "Bicep", c("biceps"), superset_group = "A"),
        .iso_slot(c("shoulder_abduction"), "Lateral Raise", c("lateral_raise"))
      ),
      "upper_lower_4_2" = list(  # LOWER A
        .heavy_slot(c("squat"), "Heavy Squat", goal),
        .backoff_slot(c("squat"), "Squat Back-off", goal),
        .compound_slot(c("hinge"), "Hinge", goal),
        .iso_slot(c("knee_flexion"), "Leg Curl", c("leg_curl"), is_drop = TRUE),
        .iso_slot(c("knee_extension"), "Leg Extension", c("leg_extension"),
                  is_drop = TRUE),
        .iso_slot(c("plantarflexion"), "Calves", c("calves"), superset_group = "B"),
        .iso_slot(c("spinal_flexion"), "Core", c("core"), superset_group = "B")
      ),
      "upper_lower_4_3" = list(  # UPPER B
        .compound_slot(c("vertical_push"), "Overhead Press", goal),
        .compound_slot(c("incline_push"), "Incline Press", goal),
        .compound_slot(c("horizontal_pull"), "Row Variation", goal),
        .iso_slot(c("chest_fly"), "Chest Fly", c("chest_fly")),
        .iso_slot(c("elbow_flexion"), "Bicep", c("biceps"), superset_group = "A"),
        .iso_slot(c("elbow_extension"), "Tricep", c("triceps"), superset_group = "A"),
        .iso_slot(c("rear_delt_fly"), "Rear Delt", c("rear_delt"))
      ),
      "upper_lower_4_4" = list(  # LOWER B
        .heavy_slot(c("hinge"), "Heavy Hinge", goal),
        .compound_slot(c("lunge","squat"), "Single Leg", goal, categories = "single_leg"),
        .compound_slot(c("hip_extension"), "Hip Thrust", goal, categories = "hip_thrust"),
        .iso_slot(c("knee_flexion"), "Leg Curl", c("leg_curl"), is_drop = TRUE),
        .iso_slot(c("abduction"), "Glute Accessory", c("glute_accessory")),
        .iso_slot(c("plantarflexion"), "Calves", c("calves"), superset_group = "B"),
        .iso_slot(c("spinal_flexion"), "Core", c("core"), superset_group = "B")
      ),
      "upper_lower_3_1" = list(  # LOWER
        .heavy_slot(c("squat"), "Heavy Squat", goal),
        .backoff_slot(c("squat"), "Squat Back-off", goal),
        .compound_slot(c("hinge"), "Hinge", goal),
        .iso_slot(c("knee_flexion"), "Leg Curl", c("leg_curl"), is_drop = TRUE),
        .iso_slot(c("knee_extension"), "Leg Extension", c("leg_extension")),
        .iso_slot(c("plantarflexion"), "Calves", c("calves"), superset_group = "B"),
        .iso_slot(c("spinal_flexion","anti_extension"), "Core", c("core"),
                  superset_group = "B")
      ),
      "upper_lower_3_2" = list(  # UPPER
        .heavy_slot(c("horizontal_push"), "Heavy Bench Press", goal),
        .backoff_slot(c("horizontal_push"), "Press Back-off", goal),
        .compound_slot(pull_pattern, "Vertical Pull", goal),
        .compound_slot(c("horizontal_pull"), "Row", goal),
        .iso_slot(c("elbow_extension"), "Tricep", c("triceps"), superset_group = "A"),
        .iso_slot(c("elbow_flexion"), "Bicep", c("biceps"), superset_group = "A"),
        .iso_slot(c("shoulder_abduction"), "Lateral Raise", c("lateral_raise"))
      ),
      "upper_lower_3_3" = list(  # FULL BODY balancer
        .heavy_slot(c("hinge"), "Heavy Hinge", goal),
        .compound_slot(c("incline_push"), "Incline Press", goal),
        .compound_slot(c("horizontal_pull"), "Row Variation", goal),
        .compound_slot(c("lunge","squat"), "Single Leg", goal, categories = "single_leg"),
        .iso_slot(c("rear_delt_fly"), "Rear Delt", c("rear_delt"), superset_group = "A"),
        .iso_slot(c("plantarflexion"), "Calves", c("calves"), superset_group = "A")
      ),
      list()
    ))
  }

  # ── STRENGTH ─────────────────────────────────────────────
  if (goal == "strength") {
    # Bias: more main-lift sets, fewer accessories
    return(switch(key,
      "full_body_3_1" = list(
        .heavy_slot(c("squat"), "Heavy Squat", goal, sets = 4L),
        .backoff_slot(c("squat"), "Squat Back-off", goal),
        .compound_slot(c("horizontal_pull"), "Row", goal),
        .iso_slot(c("knee_flexion"), "Leg Curl", c("leg_curl"))
      ),
      "full_body_3_2" = list(
        .heavy_slot(c("horizontal_push"), "Heavy Bench Press", goal, sets = 4L),
        .backoff_slot(c("horizontal_push"), "Bench Back-off", goal),
        .compound_slot(pull_pattern, "Vertical Pull", goal),
        .iso_slot(c("elbow_extension"), "Tricep", c("triceps"))
      ),
      "full_body_3_3" = list(
        .heavy_slot(c("hinge"), "Heavy Deadlift", goal, sets = 4L),
        .compound_slot(c("vertical_push"), "Overhead Press", goal),
        .compound_slot(c("horizontal_pull"), "Row", goal),
        .iso_slot(c("spinal_flexion","anti_extension"), "Core", c("core"))
      ),
      "full_body_2_1" = list(
        .heavy_slot(c("squat"), "Heavy Squat", goal, sets = 5L),
        .heavy_slot(c("horizontal_push"), "Heavy Bench Press", goal, sets = 3L),
        .compound_slot(c("horizontal_pull"), "Row", goal),
        .iso_slot(c("knee_flexion"), "Leg Curl", c("leg_curl"))
      ),
      "full_body_2_2" = list(
        .heavy_slot(c("hinge"), "Heavy Deadlift", goal, sets = 4L),
        .heavy_slot(c("vertical_push"), "Heavy Overhead Press", goal, sets = 3L),
        .compound_slot(pull_pattern, "Vertical Pull", goal),
        .iso_slot(c("elbow_extension"), "Tricep", c("triceps"))
      ),
      "push_pull_legs_3_1" = list(
        .heavy_slot(c("horizontal_push"), "Heavy Bench Press", goal, sets = 5L),
        .backoff_slot(c("horizontal_push"), "Bench Back-off", goal),
        .compound_slot(c("vertical_push"), "Overhead Press", goal),
        .iso_slot(c("elbow_extension"), "Tricep", c("triceps"))
      ),
      "push_pull_legs_3_2" = list(
        .heavy_slot(pull_pattern, "Weighted Pull-up / Heavy Pulldown", goal, sets = 4L),
        .compound_slot(c("horizontal_pull"), "Heavy Row", goal),
        .compound_slot(c("horizontal_pull"), "Row Variation", goal),
        .iso_slot(c("elbow_flexion"), "Bicep", c("biceps"))
      ),
      "push_pull_legs_3_3" = list(
        .heavy_slot(c("squat"), "Heavy Squat", goal, sets = 5L),
        .heavy_slot(c("hinge"), "Heavy Deadlift", goal, sets = 3L),
        .compound_slot(c("squat","lunge"), "Squat/Lunge Accessory", goal),
        .iso_slot(c("spinal_flexion"), "Core", c("core"))
      ),
      "upper_lower_4_1" = list(
        .heavy_slot(c("horizontal_push"), "Heavy Bench Press", goal, sets = 5L),
        .backoff_slot(c("horizontal_push"), "Bench Back-off", goal),
        .compound_slot(pull_pattern, "Vertical Pull", goal),
        .compound_slot(c("horizontal_pull"), "Row", goal),
        .iso_slot(c("elbow_extension"), "Tricep", c("triceps"))
      ),
      "upper_lower_4_2" = list(
        .heavy_slot(c("squat"), "Heavy Squat", goal, sets = 5L),
        .backoff_slot(c("squat"), "Squat Back-off", goal),
        .compound_slot(c("hinge"), "Hinge", goal),
        .iso_slot(c("knee_flexion"), "Leg Curl", c("leg_curl"))
      ),
      "upper_lower_4_3" = list(
        .heavy_slot(c("vertical_push"), "Heavy Overhead Press", goal, sets = 5L),
        .compound_slot(c("incline_push"), "Incline Press", goal),
        .compound_slot(c("horizontal_pull"), "Row Variation", goal),
        .iso_slot(c("elbow_flexion"), "Bicep", c("biceps"))
      ),
      "upper_lower_4_4" = list(
        .heavy_slot(c("hinge"), "Heavy Deadlift", goal, sets = 5L),
        .compound_slot(c("lunge","squat"), "Single Leg", goal, categories = "single_leg"),
        .compound_slot(c("hip_extension"), "Hip Thrust", goal, categories = "hip_thrust"),
        .iso_slot(c("plantarflexion"), "Calves", c("calves"))
      ),
      "upper_lower_3_1" = list(  # LOWER
        .heavy_slot(c("squat"), "Heavy Squat", goal, sets = 5L),
        .backoff_slot(c("squat"), "Squat Back-off", goal),
        .compound_slot(c("hinge"), "Hinge", goal),
        .iso_slot(c("knee_flexion"), "Leg Curl", c("leg_curl"))
      ),
      "upper_lower_3_2" = list(  # UPPER
        .heavy_slot(c("horizontal_push"), "Heavy Bench Press", goal, sets = 5L),
        .backoff_slot(c("horizontal_push"), "Bench Back-off", goal),
        .compound_slot(pull_pattern, "Vertical Pull", goal),
        .compound_slot(c("horizontal_pull"), "Row", goal),
        .iso_slot(c("elbow_extension"), "Tricep", c("triceps"))
      ),
      "upper_lower_3_3" = list(  # FULL BODY balancer
        .heavy_slot(c("hinge"), "Heavy Deadlift", goal, sets = 4L),
        .compound_slot(c("vertical_push"), "Overhead Press", goal),
        .compound_slot(c("horizontal_pull"), "Row Variation", goal),
        .iso_slot(c("spinal_flexion","anti_extension"), "Core", c("core"))
      ),
      list()
    ))
  }

  # ── PULL-UP FOCUS ────────────────────────────────────────
  if (goal == "pull_up") {
    # Pulling emphasis on every session, with light lower-body work
    # so full-body splits don't turn into upper-only programs.
    return(switch(key,
      "full_body_3_1" = list(
        .heavy_slot(pull_pattern, "Heavy Vertical Pull", goal),
        .backoff_slot(pull_pattern, "Vertical Pull Back-off", goal),
        .compound_slot(c("horizontal_pull"), "Horizontal Row", goal),
        .compound_slot(c("squat"), "Squat (Maintenance)", goal, sets = 2L),
        .iso_slot(c("elbow_flexion"), "Bicep — wide grip", c("biceps")),
        .iso_slot(c("rear_delt_fly"), "Rear Delt", c("rear_delt"))
      ),
      "full_body_3_2" = list(
        .heavy_slot(c("horizontal_pull"), "Heavy Row", goal),
        .compound_slot(pull_pattern, "Vertical Pull Variation", goal),
        .compound_slot(c("hinge"), "Hinge (Maintenance)", goal, sets = 2L),
        .compound_slot(c("horizontal_push"), "Chest Press (Maintenance)", goal, sets = 2L),
        .iso_slot(c("elbow_flexion"), "Bicep — chin grip", c("biceps")),
        .iso_slot(c("spinal_flexion"), "Core", c("core"))
      ),
      "full_body_3_3" = list(
        .heavy_slot(pull_pattern, "Heavy Vertical Pull", goal),
        .compound_slot(c("horizontal_pull"), "Row Variation", goal),
        .compound_slot(c("lunge","squat"), "Single Leg (Maintenance)", goal,
                       categories = "single_leg", sets = 2L),
        .iso_slot(c("elbow_flexion"), "Bicep", c("biceps"), superset_group = "A"),
        .iso_slot(c("rear_delt_fly"), "Rear Delt", c("rear_delt"), superset_group = "A"),
        .iso_slot(c("spinal_flexion","anti_extension"), "Core", c("core"))
      ),
      "full_body_2_1" = list(
        .heavy_slot(pull_pattern, "Heavy Vertical Pull", goal),
        .compound_slot(c("horizontal_pull"), "Row", goal),
        .compound_slot(c("squat"), "Squat (Maintenance)", goal, sets = 2L),
        .compound_slot(c("horizontal_push"), "Chest Press (Maintenance)", goal, sets = 2L),
        .iso_slot(c("elbow_flexion"), "Bicep", c("biceps")),
        .iso_slot(c("rear_delt_fly"), "Rear Delt", c("rear_delt"))
      ),
      "full_body_2_2" = list(
        .heavy_slot(c("horizontal_pull"), "Heavy Row", goal),
        .compound_slot(pull_pattern, "Vertical Pull", goal),
        .compound_slot(c("hinge"), "Hinge (Maintenance)", goal, sets = 2L),
        .iso_slot(c("elbow_flexion"), "Bicep", c("biceps"), superset_group = "A"),
        .iso_slot(c("rear_delt_fly"), "Rear Delt", c("rear_delt"), superset_group = "A"),
        .iso_slot(c("spinal_flexion"), "Core", c("core"))
      ),
      "push_pull_legs_3_1" = list(  # Push (light/maint for pull-up goal)
        .compound_slot(c("horizontal_push"), "Chest Press", goal, sets = 2L),
        .compound_slot(c("vertical_push"), "Overhead Press", goal, sets = 2L),
        .iso_slot(c("rear_delt_fly"), "Rear Delt", c("rear_delt")),
        .iso_slot(c("shoulder_abduction"), "Lateral Raise", c("lateral_raise"))
      ),
      "push_pull_legs_3_2" = list(  # Pull — the main day
        .heavy_slot(pull_pattern, "Heavy Vertical Pull", goal),
        .backoff_slot(pull_pattern, "Vertical Pull Back-off", goal),
        .compound_slot(c("horizontal_pull"), "Heavy Row", goal),
        .compound_slot(c("horizontal_pull"), "Row Variation", goal),
        .iso_slot(c("elbow_flexion"), "Bicep — wide", c("biceps"), superset_group = "A"),
        .iso_slot(c("elbow_flexion"), "Bicep — chin", c("biceps"), superset_group = "A")
      ),
      "push_pull_legs_3_3" = list(  # Legs (minimal)
        .compound_slot(c("squat"), "Squat", goal, sets = 2L),
        .compound_slot(c("hinge"), "Hinge", goal, sets = 2L),
        .iso_slot(c("spinal_flexion","anti_extension"), "Core", c("core"))
      ),
      "upper_lower_3_1" = list(  # LOWER (kept light — pull-up goal)
        .compound_slot(c("squat"), "Squat", goal),
        .compound_slot(c("hinge"), "Hinge", goal),
        .compound_slot(c("lunge","squat"), "Single Leg", goal,
                       categories = "single_leg", sets = 2L),
        .iso_slot(c("plantarflexion"), "Calves", c("calves"))
      ),
      "upper_lower_3_2" = list(  # UPPER (pull-emphasis)
        .heavy_slot(pull_pattern, "Heavy Vertical Pull", goal),
        .backoff_slot(pull_pattern, "Vertical Pull Back-off", goal),
        .compound_slot(c("horizontal_pull"), "Heavy Row", goal),
        .compound_slot(c("horizontal_pull"), "Row Variation", goal),
        .iso_slot(c("elbow_flexion"), "Bicep — wide", c("biceps"),
                  superset_group = "A"),
        .iso_slot(c("rear_delt_fly"), "Rear Delt", c("rear_delt"),
                  superset_group = "A"),
        .compound_slot(c("horizontal_push"), "Chest Press (Maintenance)",
                       goal, sets = 2L)
      ),
      "upper_lower_3_3" = list(  # FULL BODY balancer
        .heavy_slot(pull_pattern, "Heavy Vertical Pull", goal),
        .compound_slot(c("horizontal_pull"), "Row", goal),
        .compound_slot(c("hinge"), "Hinge (Maintenance)", goal, sets = 2L),
        .iso_slot(c("elbow_flexion"), "Bicep — chin grip", c("biceps")),
        .iso_slot(c("spinal_flexion","anti_extension"), "Core", c("core"))
      ),
      list()
    ))
  }

  # ── RUNNING SUPPORT ──────────────────────────────────────
  # Full-body only (forced upstream). Each session follows the evidence
  # order: heavy compound → explosive/plyometric (the "complex" pairing
  # that beats either alone) → single-leg strength → posterior-chain /
  # eccentric-hamstring durability → calf (soleus + gastroc, with an
  # isometric hold for tendon stiffness) → anti-rotation core / hip
  # stability. Upper body is a single maintenance slot at most. Volume
  # is deliberately low so lifting complements running, not competes.
  if (goal == "running_support") {
    return(switch(key,
      # ── 3x / week ──────────────────────────────────────────
      "full_body_3_1" = list(  # Heavy bilateral + jump (economy day)
        .heavy_slot(c("squat"), "Heavy Squat", goal),
        .plyo_slot(label = "Explosive Jump (squat / box jump)"),
        .compound_slot(c("lunge","squat"), "Single Leg (split squat / step-up)",
                       goal, categories = "single_leg"),
        .iso_slot(c("knee_flexion"), "Nordic / Eccentric Hamstring", c("leg_curl")),
        .iso_hold_slot(c("plantarflexion"), "Calf Raise Hold — standing (gastroc, sec)",
                       superset_group = "B"),
        .iso_slot(c("anti_extension","rotation"), "Anti-rotation Core",
                  c("core"), superset_group = "B")
      ),
      "full_body_3_2" = list(  # Posterior chain + hip stability
        .heavy_slot(c("hinge"), "Heavy Hinge / RDL", goal),
        .plyo_slot(c("plyometric"), "Pogo / Ankle Hops (Achilles)",
                   reps_low = 10L, reps_high = 15L),
        .compound_slot(c("hip_extension"), "Hip Thrust", goal, categories = "hip_thrust"),
        .compound_slot(c("abduction"), "Hip Abduction (band/cable)", goal,
                       categories = "glute_accessory"),
        .iso_slot(c("knee_flexion"), "Nordic / Eccentric Hamstring",
                  c("leg_curl"), is_drop = TRUE),
        .iso_hold_slot(c("plantarflexion"), "Calf Raise Hold — seated (soleus, sec)"),
        .iso_slot(c("anti_extension"), "Dead Bug / Pallof", c("core"))
      ),
      "full_body_3_3" = list(  # Single-leg + lateral power + upper maint
        .compound_slot(c("squat","lunge"), "Bulgarian Split / Step-up", goal,
                       categories = "single_leg"),
        .plyo_slot(c("plyometric"), "Lateral Skater / Bounding (frontal plane)"),
        .compound_slot(c("hinge"), "Single Leg RDL", goal),
        .iso_hold_slot(c("knee_extension","lunge"), "Wall Sit / Split-Squat Hold (sec)"),
        .iso_slot(c("rotation","spinal_flexion"), "Rotational Core", c("core")),
        .compound_slot(c("horizontal_pull"), "Row (upper maintenance)", goal, sets = 2L)
      ),
      # ── 2x / week (condensed, still hits every base) ───────
      "full_body_2_1" = list(  # Heavy strength + jump + posterior chain
        .heavy_slot(c("squat"), "Heavy Squat", goal),
        .plyo_slot(label = "Explosive Jump (squat / box jump)"),
        .compound_slot(c("lunge","squat"), "Single Leg (split squat / step-up)",
                       goal, categories = "single_leg"),
        .compound_slot(c("hinge"), "Hinge / RDL", goal),
        .iso_slot(c("knee_flexion"), "Nordic / Eccentric Hamstring", c("leg_curl")),
        .iso_hold_slot(c("plantarflexion"), "Calf Raise Hold — gastroc (sec)",
                       superset_group = "B"),
        .iso_slot(c("anti_extension","rotation"), "Anti-rotation Core",
                  c("core"), superset_group = "B")
      ),
      "full_body_2_2" = list(  # Hinge + hip stability + Achilles plyo
        .heavy_slot(c("hinge"), "Heavy Hinge / Deadlift", goal),
        .plyo_slot(c("plyometric"), "Pogo / Ankle Hops (Achilles)",
                   reps_low = 10L, reps_high = 15L),
        .compound_slot(c("squat","lunge"), "Bulgarian Split / Step-up", goal,
                       categories = "single_leg"),
        .compound_slot(c("abduction"), "Hip Abduction", goal,
                       categories = "glute_accessory"),
        .iso_hold_slot(c("plantarflexion"), "Calf Raise Hold — soleus (seated, sec)",
                       superset_group = "B"),
        .iso_slot(c("anti_extension"), "Dead Bug / Plank", c("core"),
                  superset_group = "B")
      ),
      list()
    ))
  }

  # ── FUNCTIONAL ───────────────────────────────────────────
  # Heavy carries on every session (single biggest "real world"
  # transfer), unilateral pressing/pulling (asymmetric load = trunk
  # work without dedicated abs), rotational/anti-rotation core every
  # day, KB/explosive work where equipment allows. Direct arm
  # isolation is intentionally pulled back so the time goes to
  # patterns that show up outside the gym.
  if (goal == "functional") {
    return(switch(key,
      "full_body_3_1" = list(  # Squat + push + carry
        .heavy_slot(c("squat"), "Heavy Goblet/Front Squat", goal),
        .compound_slot(c("lunge","squat"), "Reverse Lunge / Step-up",
                       goal, categories = "single_leg"),
        .compound_slot(c("vertical_push"), "Single Arm OH Press", goal),
        .compound_slot(c("locomotion"), "Farmer's / Suitcase Carry",
                       goal, sets = 3L),
        .iso_slot(c("anti_extension","rotation"), "Pallof / Anti-rotation",
                  c("core"))
      ),
      "full_body_3_2" = list(  # Hinge + pull + rotational
        .heavy_slot(c("hinge"), "Heavy Hinge / KB Swing", goal),
        .compound_slot(c("horizontal_pull"), "Single Arm Row", goal),
        .compound_slot(c("vertical_push"), "Push Press / OH Press", goal),
        .compound_slot(c("locomotion"), "Suitcase Carry (asymmetric)",
                       goal, sets = 2L),
        .iso_slot(c("rotation","spinal_flexion"), "Russian Twist / Cable Chop",
                  c("core"), superset_group = "B"),
        .iso_slot(c("plantarflexion"), "Calves", c("calves"), superset_group = "B")
      ),
      "full_body_3_3" = list(  # Single-leg + multi-planar + carry
        .compound_slot(c("squat","lunge"), "Bulgarian Split / Pistol Progression",
                       goal, categories = "single_leg"),
        .compound_slot(pull_pattern, "Vertical Pull (chin/pulldown)", goal),
        .compound_slot(c("incline_push","horizontal_push"), "Landmine Press / Push-up",
                       goal),
        .compound_slot(c("locomotion"), "Trap Bar / Sled Carry", goal, sets = 3L),
        .iso_slot(c("anti_extension"), "Dead Bug / Hollow Hold", c("core"))
      ),
      "full_body_2_1" = list(
        .heavy_slot(c("squat"), "Heavy Goblet/Front Squat", goal),
        .compound_slot(c("horizontal_pull"), "Single Arm Row", goal),
        .compound_slot(c("lunge","squat"), "Reverse Lunge / Step-up",
                       goal, categories = "single_leg"),
        .compound_slot(c("locomotion"), "Farmer's Carry", goal, sets = 3L),
        .iso_slot(c("anti_extension","rotation"), "Pallof / Anti-rotation",
                  c("core"), superset_group = "B"),
        .iso_slot(c("plantarflexion"), "Calves", c("calves"), superset_group = "B")
      ),
      "full_body_2_2" = list(
        .heavy_slot(c("hinge"), "Heavy Hinge / KB Swing", goal),
        .compound_slot(c("horizontal_push"), "Landmine Press / Push-up", goal),
        .compound_slot(pull_pattern, "Pulldown / Chin-up", goal),
        .compound_slot(c("locomotion"), "Suitcase Carry (asymmetric)",
                       goal, sets = 3L),
        .iso_slot(c("rotation","spinal_flexion"), "Cable Chop / Russian Twist",
                  c("core"))
      ),
      "upper_lower_3_1" = list(  # LOWER
        .heavy_slot(c("squat"), "Heavy Goblet/Front Squat", goal),
        .compound_slot(c("lunge","squat"), "Reverse Lunge / Step-up", goal,
                       categories = "single_leg"),
        .compound_slot(c("hinge"), "Hinge / KB Swing", goal),
        .compound_slot(c("locomotion"), "Farmer's Carry", goal, sets = 2L),
        .iso_slot(c("anti_extension","rotation"), "Pallof / Anti-rotation",
                  c("core"))
      ),
      "upper_lower_3_2" = list(  # UPPER
        .heavy_slot(c("vertical_push"), "Heavy OH / Push Press", goal),
        .compound_slot(c("horizontal_push"), "Landmine / Single Arm Press", goal),
        .compound_slot(c("horizontal_pull"), "Single Arm Row", goal),
        .compound_slot(pull_pattern, "Pulldown / Chin-up", goal),
        .compound_slot(c("locomotion"), "Suitcase Carry (asymmetric)",
                       goal, sets = 2L),
        .iso_slot(c("rotation","spinal_flexion"), "Cable Chop / Russian Twist",
                  c("core"))
      ),
      "upper_lower_3_3" = list(  # FULL BODY
        .compound_slot(c("squat","lunge"), "Bulgarian Split / Pistol Progression",
                       goal, categories = "single_leg"),
        .compound_slot(c("hinge"), "Single Leg RDL", goal),
        .compound_slot(c("incline_push","horizontal_push"), "Push-up / Landmine Press",
                       goal),
        .compound_slot(c("horizontal_pull"), "Row Variation", goal),
        .compound_slot(c("locomotion"), "Trap Bar / Sled Carry", goal, sets = 2L),
        .iso_slot(c("anti_extension"), "Dead Bug / Hollow Hold", c("core"))
      ),
      list()
    ))
  }

  list()
}

# ============================================================
# 4. ELIGIBLE EXERCISES (filter by equipment)
# ============================================================
get_eligible_exercises <- function(user_equipment) {
  all_ex <- get_exercise_library()

  eligible <- all_ex[vapply(seq_len(nrow(all_ex)), function(i) {
    required <- tryCatch(all_ex$equipment_required[[i]], error = \(e) character(0))
    # Strip NAs that come from Supabase JSON arrays so downstream
    # `all(... == "bodyweight")` can't yield NA and crash the `if`.
    required <- required[!is.na(required)]
    if (length(required) == 0) return(TRUE)
    if (all(required == "bodyweight")) return(TRUE)
    isTRUE(all(required %in% c(user_equipment, "bodyweight")))
  }, logical(1)), ]

  cat(sprintf("  Exercise library: %d total, %d eligible\n",
              nrow(all_ex), nrow(eligible)))
  eligible
}

# ============================================================
# 5. EXERCISE SCORING + PICK (replaces alphabetical pick)
# ============================================================
# Block equipment preference (broadly aligned with Nippard variety theme).
BLOCK_EQUIPMENT_PREF <- list(
  A = c("barbell","squat_rack","ez_bar","trap_bar"),
  B = c("cable_machine","lat_pulldown_machine","hack_squat_machine",
        "leg_press_machine","leg_extension_machine",
        "seated_leg_curl_machine","lying_leg_curl_machine",
        "chest_press_machine","pec_dec_machine","hip_thrust_machine",
        "hip_abduction_machine","calf_raise_machine","ab_machine",
        "incline_press_machine","shoulder_press_machine","row_machine",
        "lateral_raise_machine"),
  C = c("dumbbells","bodyweight","resistance_bands","pullup_bar","dip_bars","bench")
)

# Score: higher is better.
# Advanced-progression moves that a beginner shouldn't be handed by default
# (they still appear as swap options, labelled "harder").
.BEGINNER_HARD_RX <- "nordic|pistol|sissy|copenhagen|depth jump|deficit|weighted|dragon flag|muscle-up"

score_exercise <- function(exercise, slot, block_variant, used_ids,
                           muscle_deficit, goal, pullup_baseline = 0L,
                           prev_block_ids = character(0),
                           week_used_ids = character(0),
                           difficulty = "intermediate") {
  if (exercise$id %in% used_ids) return(-Inf)

  # Determine primary muscles for this exercise
  prim <- tryCatch(unlist(exercise$primary_muscles), error = \(e) character(0))
  sec  <- tryCatch(unlist(exercise$secondary_muscles), error = \(e) character(0))

  # Base: 1.0 if compound slot wants compound and this is compound.
  # isTRUE() wraps `slot$prefer_compound` defensively — if the slot
  # constructor ever yields NA here, an unwrapped `if(NA)` would crash.
  base <- if (isTRUE(slot$prefer_compound)) {
    if (isTRUE(exercise$is_compound)) 1.0 else -0.5
  } else {
    if (isTRUE(exercise$is_compound)) 0.2 else 1.0
  }

  # Muscle deficit bonus: how much do the muscles this hits need volume?
  # Coerce NA deficit (possible if a muscle target collapsed to NA upstream)
  # to 0 so sum() doesn't propagate NA into the score.
  safe_def <- function(m) {
    v <- muscle_deficit[[m]] %||% 0
    if (is.na(v)) 0 else v
  }
  prim_def <- sum(vapply(prim, safe_def, numeric(1)))
  sec_def  <- sum(vapply(sec,  safe_def, numeric(1))) * 0.5
  # The deficit signal guides selection toward muscles that still owe weekly
  # volume, but is CAPPED so a big multi-muscle deficit SUM can't dominate the
  # equipment preference and variety terms. Uncapped, this reached 3-4 and made
  # whichever exercise touched the most needy muscles win every time (push-ups
  # over presses, Farmer's over every other carry). Now base(1.0) + block(0.6) +
  # muscle_score(<=1.5) + variety penalties are all comparable.
  muscle_score <- min(1.5, (prim_def + sec_def) / 10.0)

  # Block equipment preference. isTRUE() guards against `any(NA)` -> NA
  # crashing the `if`, which can happen if eq contains NA entries from
  # a malformed Supabase array column.
  eq <- tryCatch(unlist(exercise$equipment_required), error = \(e) character(0))
  pref <- BLOCK_EQUIPMENT_PREF[[block_variant]] %||% character(0)
  block_score <- if (isTRUE(length(pref) > 0 && any(eq %in% pref))) 0.6 else 0

  # Pull-up baseline override: for vertical_pull slots in Block A when baseline < 3,
  # prefer lat pulldown / band-assisted variants (downrank "Pull-up" and "Chin-up").
  pb <- if (is.null(pullup_baseline) || length(pullup_baseline) == 0 ||
            is.na(pullup_baseline[[1]])) 0L else as.integer(pullup_baseline)
  # Sub-3-strict pull-up users get assisted/pulldown biased UP and strict
  # pull-ups/chin-ups biased DOWN in EVERY block (not just A) — the old code
  # only did this in Block A, so weeks 5-12 prescribed strict reps a beginner
  # still can't do. Once the baseline is >= 3 the bias switches off.
  baseline_score <- 0
  if (goal == "pull_up" && pb < 3L &&
      isTRUE(exercise$movement_pattern == "vertical_pull")) {
    nm <- tolower(as.character(exercise$name %||% ""))
    if (grepl("pulldown|assisted", nm))      baseline_score <- 1.5
    else if (grepl("pull-?up|chin-?up", nm)) baseline_score <- -1.5
  }

  # Pattern-specific variety penalties.
  #  • Across blocks: everything rotates (systematic variation drives regional
  #    hypertrophy), main lifts a little more gently so a great squat can carry
  #    over if it's clearly best.
  #  • Within a week: MAIN lifts (the heavy lift + its back-off) should REPEAT
  #    so you can progressively overload the same movement week to week; but
  #    accessories and loaded carries rotate HARD for variety, and secondary
  #    compounds rotate mildly.
  # Loaded carries are accessories to rotate even though they use a compound
  # slot, so classify them by movement pattern, not slot role.
  is_carry_e <- isTRUE(exercise$movement_pattern == "locomotion")
  is_main    <- isTRUE(slot$role == "heavy") || isTRUE(slot$reuse_heavy)
  is_compnd  <- isTRUE(slot$role == "compound") && !is_carry_e
  week_w  <- if (is_main) 0.0 else if (is_compnd) 0.4 else 2.0
  block_w <- if (is_main) 0.5 else 0.7

  variety_pen <- 0
  if (length(prev_block_ids) > 0 && exercise$id %in% prev_block_ids)
    variety_pen <- variety_pen + block_w
  if (length(week_used_ids) > 0 && exercise$id %in% week_used_ids)
    variety_pen <- variety_pen + week_w

  # Experience: beginners are steered away from advanced progressions (Nordics,
  # pistols, sissy squats, Copenhagens, deficit/weighted variants) so their
  # first program isn't full of moves they can't do yet.
  exp_pen <- 0
  if (identical(difficulty, "beginner") &&
      grepl(.BEGINNER_HARD_RX, tolower(as.character(exercise$name %||% ""))))
    exp_pen <- 1.2

  base + muscle_score + block_score + baseline_score - variety_pen - exp_pen
}

pick_exercise_scored <- function(exercises, slot, block_variant, used_ids,
                                 muscle_deficit, goal, pullup_baseline,
                                 prev_block_ids = character(0),
                                 week_used_ids = character(0), rotation = 0L,
                                 difficulty = "intermediate") {
  if (is.null(exercises) || nrow(exercises) == 0) return(NULL)

  cands <- exercises
  if (!is.null(slot$movement_patterns))
    cands <- cands[cands$movement_pattern %in% slot$movement_patterns, ]
  if (!is.null(slot$categories))
    cands <- cands[cands$category %in% slot$categories, ]

  if (nrow(cands) == 0) return(NULL)

  scores <- vapply(seq_len(nrow(cands)), function(i)
    score_exercise(cands[i, ], slot, block_variant, used_ids,
                   muscle_deficit, goal, pullup_baseline,
                   prev_block_ids, week_used_ids, difficulty),
    numeric(1))

  best <- max(scores)
  if (!is.finite(best)) return(NULL)
  # Among all top-scoring ties, rotate the pick by `rotation` instead of
  # always taking the alphabetically-first (which.max). This is what lets a
  # limited-equipment user still see different exercises across blocks and
  # sessions when several candidates score equally.
  top <- which(scores >= best - 1e-9)
  idx <- top[(as.integer(rotation) %% length(top)) + 1L]
  cands[idx, ]
}

# ============================================================
# 6. SLOT TIME COST + BUDGET TRIM
# ============================================================
slot_time_cost <- function(slot) {
  cost <- switch(slot$role,
    heavy      = SLOT_TIME_COST$heavy_compound,
    compound   = SLOT_TIME_COST$compound,
    plyometric = SLOT_TIME_COST$plyometric %||% 7,
    isolation  = if (isTRUE(slot$set_type == "isometric"))
                   (SLOT_TIME_COST$isometric %||% 5) else SLOT_TIME_COST$isolation,
    SLOT_TIME_COST$compound)
  # Supersets are paired — share fixed rest, count as 1.5× a solo
  if (!is.na(slot$superset_group %||% NA))
    cost <- cost * 0.75   # each leg of a superset pair is 0.75× → pair = 1.5×
  cost
}

# Trim priority — higher survives longer. Protects the work that DEFINES a
# goal (heavy lifts + their back-offs, plyometrics, isometric holds, and
# compounds incl. loaded carries), plus calf/core isolation, and trims the
# generic hypertrophy accessories (biceps, triceps, lateral raises, rear
# delts, chest flys) FIRST. The old trim removed trailing isolation by
# position, which stripped a runner's calf/core/plyo before a bodybuilder's
# arm work and collapsed 30-min sessions to two lifts.
slot_priority <- function(slot) {
  cats <- slot$categories %||% character(0)
  if (isTRUE(slot$role == "heavy"))         return(100L)
  if (isTRUE(slot$reuse_heavy))             return(90L)   # back-off tied to the heavy lift
  if (isTRUE(slot$role == "plyometric"))    return(88L)
  if (isTRUE(slot$set_type == "isometric")) return(82L)   # tendon / soleus / quad holds
  if (isTRUE(slot$role == "compound"))      return(70L)   # incl. loaded carries (locomotion)
  if (any(c("calves", "core") %in% cats))   return(55L)   # goal-defining isolation
  return(30L)                                             # generic accessory isolation
}

trim_to_budget <- function(slots, budget_min) {
  if (length(slots) == 0) return(slots)
  total <- sum(vapply(slots, slot_time_cost, numeric(1)))
  while (total > budget_min && length(slots) > 2) {
    pr       <- vapply(slots, slot_priority, integer(1))
    lowest   <- min(pr)
    # Among the lowest-priority slots, drop the last (latest) one.
    drop_idx <- tail(which(pr == lowest), 1)
    slots    <- slots[-drop_idx]
    total    <- sum(vapply(slots, slot_time_cost, numeric(1)))
  }
  slots
}

# ============================================================
# 7. INSTANTIATE A SESSION
#    Pick exercises for each slot, applying RIR/RPE math
# ============================================================
instantiate_session <- function(slots, exercises, goal, difficulty,
                                block_variant, week_in_block,
                                weekly_targets, sets_already_scheduled,
                                pullup_baseline = 0L,
                                prev_block_ids = character(0),
                                week_used_ids = character(0),
                                session_rotation = 0L,
                                fixed_picks = list()) {
  used_ids    <- character(0)
  heavy_ex_id <- NULL
  result      <- list()
  order_idx   <- 1L
  picks       <- list()   # slot key -> exercise id (reused for the rest of the block)

  rir <- resolve_rir(block_variant, week_in_block)
  # Strength: RPE bias +0.5 across the board (as the methodology states) —
  # heavier relative loading in exchange for the lower volume.
  if (identical(goal, "strength") && week_in_block != 4L) rir <- max(0, rir - 0.5)
  rpe <- rir_to_rpe(rir)

  # Build initial deficit map: how short of weekly target are we per muscle?
  muscle_deficit <- list()
  for (m in names(weekly_targets)) {
    muscle_deficit[[m]] <- max(0, weekly_targets[[m]] - (sets_already_scheduled[[m]] %||% 0))
  }

  for (si in seq_along(slots)) {
    slot     <- slots[[si]]
    slot_key <- paste(si, slot$label, sep = "|")
    fixed_id <- fixed_picks[[slot_key]]
    chosen   <- NULL
    if (isTRUE(slot$reuse_heavy) && !is.null(heavy_ex_id)) {
      chosen <- exercises[exercises$id == heavy_ex_id, ]
    } else if (!is.null(fixed_id) && !(fixed_id %in% used_ids)) {
      # Same exercise as week 1 of this block — the methodology promises the
      # same lifts for all 4 weeks so load can be progressed cleanly. (Re-
      # scoring every week let the week's volume multiplier flip the ranking.)
      chosen <- exercises[exercises$id == fixed_id, ]
    }
    if (is.null(chosen) || nrow(chosen) == 0) {
      chosen <- pick_exercise_scored(exercises, slot, block_variant,
                                     used_ids, muscle_deficit, goal,
                                     pullup_baseline, prev_block_ids,
                                     week_used_ids, session_rotation,
                                     difficulty)
    }
    if (is.null(chosen) || nrow(chosen) == 0) next
    chosen <- chosen[1, ]
    picks[[slot_key]] <- chosen$id
    if (slot$role == "heavy") heavy_ex_id <- chosen$id

    # Set progression that the athlete actually sees (the old week_mult
    # rounded to a flat count and block_mult never touched sets at all):
    #   • Block C adds a set to heavy + compound work (accumulation → MRV)
    #   • Peak week (week 3) adds one more set to the heavy lift
    #   • Deload week (week 4) roughly halves the sets
    # Weeks 1-2 progress by LOAD (double progression + tightening RIR).
    if (week_in_block == 4L) {
      adj_sets <- max(1L, round(slot$sets * 0.5))
    } else {
      adj_sets <- slot$sets
      if (block_variant == "C" && slot$role %in% c("heavy", "compound"))
        adj_sets <- adj_sets + 1L
      if (week_in_block == 3L && slot$role == "heavy")
        adj_sets <- adj_sets + 1L
    }
    adj_sets <- as.integer(max(1L, adj_sets))

    # Update deficit map — but only for real hypertrophy volume. Plyometric
    # and isometric-hold slots are neurological / tendon work, not volume
    # landmarks, so they must not "fill" a muscle's weekly set target.
    is_volume <- !(isTRUE(slot$set_type %in% c("plyometric", "isometric")))
    prim <- tryCatch(unlist(chosen$primary_muscles), error = \(e) character(0))
    if (is_volume) for (m in prim) {
      muscle_deficit[[m]] <- max(0, (muscle_deficit[[m]] %||% 0) - adj_sets)
    }

    # Warm-up sets: 2 for heavy, 1 for compound, 0 for isolation
    warmup_n <- switch(slot$role, heavy = 2L, compound = 1L, 0L)

    # Loaded carries track time/steps, not reps — flag the set_type and give a
    # time-based "rep" range so the workout screen shows carry guidance and the
    # number reads as seconds, not reps. (A generic locomotion slot may resolve
    # to a carry, a sled, or a get-up; only actual carries get this treatment.)
    is_carry     <- isTRUE(grepl("carry", tolower(chosen$name %||% "")))
    set_type_out <- if (is_carry) "carry" else slot$set_type
    rl_out       <- if (is_carry) 20L else as.integer(slot$rep_range_low)
    rh_out       <- if (is_carry) 40L else as.integer(slot$rep_range_high)
    warmup_out   <- if (is_carry) 0L  else warmup_n

    result[[order_idx]] <- list(
      exercise_id    = chosen$id,
      exercise_name  = chosen$name,
      slot_label     = slot$label,
      exercise_order = order_idx,
      prescribed_sets = as.integer(adj_sets),
      rep_range_low  = as.integer(rl_out),
      rep_range_high = as.integer(rh_out),
      rpe_target     = round(rpe, 1),
      rest_seconds   = as.integer(slot$rest_seconds),
      set_type       = set_type_out,
      warmup_sets    = warmup_out,
      superset_group = slot$superset_group %||% NA_character_
    )

    used_ids  <- c(used_ids, chosen$id)
    order_idx <- order_idx + 1L
  }

  # Return scheduled sets per muscle so caller can carry into next session.
  # Skip plyometric/isometric slots — they aren't hypertrophy volume.
  sets_added <- list()
  for (ea in result) {
    if (isTRUE(ea$set_type %in% c("plyometric", "isometric"))) next
    ex <- exercises[exercises$id == ea$exercise_id, ]
    if (nrow(ex) == 0) next
    prim <- tryCatch(unlist(ex$primary_muscles), error = \(e) character(0))
    for (m in prim) {
      sets_added[[m]] <- (sets_added[[m]] %||% 0) + ea$prescribed_sets
    }
  }

  # used_ids lets the caller accumulate per-week and per-block exercise sets
  # for the variety penalties in score_exercise.
  list(exercises = result, sets_added = sets_added, used_ids = used_ids,
       picks = picks)
}

# ============================================================
# 8. SPLIT SCHEDULE (labels + count)
# ============================================================
get_split_schedule <- function(split_style, sessions_per_week, goal) {
  result <- switch(paste(split_style, sessions_per_week, sep = "_"),
    "full_body_3" = list(
      labels = c("Full Body A", "Full Body B", "Full Body C"),
      n_sessions = 3L
    ),
    "full_body_2" = list(
      labels = c("Full Body (Lower Focus)", "Full Body (Upper Focus)"),
      n_sessions = 2L
    ),
    "push_pull_legs_3" = list(
      labels = c("Push", "Pull", "Legs"),
      n_sessions = 3L
    ),
    "upper_lower_4" = list(
      labels = c("Upper A", "Lower A", "Upper B", "Lower B"),
      n_sessions = 4L
    ),
    "upper_lower_2" = list(
      # At 2x/week, "upper/lower" is really two full-body sessions
      # biased toward one half — strict halves leave too much volume
      # on the table when each muscle only gets one direct hit.
      labels = c("Lower Focus", "Upper Focus"),
      n_sessions = 2L
    ),
    "upper_lower_3" = list(
      # 3x can't divide evenly into upper/lower — third day is a full
      # body session so the user gets a balanced week instead of two
      # upper days carrying lopsided volume.
      labels = c("Lower", "Upper", "Full Body"),
      n_sessions = 3L
    ),
    "push_pull_legs_2" = list(
      # PPL only makes sense at 3+ sessions; at 2x/wk we run two full body
      # sessions instead so the user still gets balanced volume.
      labels = c("Lower Focus", "Upper Focus"),
      n_sessions = 2L
    ),
    NULL
  )

  # Final fallback — always honour the user's sessions_per_week
  # so day_offset indexing can't run off the end into NA dates.
  if (is.null(result)) {
    spw <- as.integer(sessions_per_week)
    if (is.na(spw) || spw < 1L) spw <- 3L
    labels <- c("Full Body A", "Full Body B", "Full Body C", "Full Body D")[seq_len(min(spw, 4L))]
    result <- list(labels = labels, n_sessions = length(labels))
  }
  result
}

# ============================================================
# 9. BUILD PROGRAM ROWS  (pure — no database writes)
# ============================================================
# Builds every session for `weeks` in memory: workout fields + exercise rows.
# Shared by generate_program() and regenerate_remaining_weeks() (they used to
# carry two copies of this loop), and testable offline (dev_checks.R).
#
# Exercises are chosen ONCE per block (the first generated week of the block)
# and reused for the remaining weeks — only sets / RPE change week to week.
build_program_rows <- function(goal, difficulty, sessions_per_week, split_style,
                               session_length_minutes, pullup_baseline,
                               exercises, weeks = 1:12, start_date = Sys.Date(),
                               verbose = TRUE) {
  schedule   <- get_split_schedule(split_style, sessions_per_week, goal)
  day_offset <- switch(as.character(sessions_per_week),
                       "2" = c(0L, 3L), "3" = c(0L, 2L, 4L),
                       "4" = c(0L, 1L, 3L, 4L), c(0L, 2L, 4L))
  start_date <- as.Date(start_date)

  prev_block_ids     <- character(0)   # exercise ids used in the previous block
  current_block_ids  <- character(0)   # exercise ids used in the block in progress
  last_block_variant <- NULL
  block_picks        <- list()         # session idx -> (slot key -> exercise id)
  sessions           <- list()

  for (week in weeks) {
    block_variant <- c("A","B","C")[ceiling(week / 4)]
    week_in_block <- ((week - 1L) %% 4L) + 1L
    if (!is.null(last_block_variant) && block_variant != last_block_variant) {
      prev_block_ids    <- current_block_ids
      current_block_ids <- character(0)
      block_picks       <- list()
    }
    last_block_variant <- block_variant
    week_used_ids      <- character(0)
    if (verbose) cat(sprintf("\n  Week %02d [Block %s %s]", week, block_variant,
                             BLOCK_PROFILES[[block_variant]]$label))

    week_targets   <- weekly_targets_for_week(goal, difficulty, block_variant, week_in_block)
    sets_scheduled <- list()

    for (sess_idx in seq_len(schedule$n_sessions)) {
      slots <- build_ideal_session(goal, split_style, sessions_per_week,
                                   sess_idx, block_variant, week_in_block,
                                   pullup_baseline)
      slots <- trim_to_budget(slots, session_length_minutes)
      session_rotation <- (match(block_variant, c("A","B","C")) - 1L) * 3L + sess_idx
      sk <- as.character(sess_idx)

      sess <- instantiate_session(slots, exercises, goal, difficulty,
                                  block_variant, week_in_block,
                                  week_targets, sets_scheduled,
                                  pullup_baseline,
                                  prev_block_ids   = prev_block_ids,
                                  week_used_ids    = week_used_ids,
                                  session_rotation = session_rotation,
                                  fixed_picks      = block_picks[[sk]] %||% list())
      new_keys <- setdiff(names(sess$picks), names(block_picks[[sk]] %||% list()))
      block_picks[[sk]] <- c(block_picks[[sk]] %||% list(), sess$picks[new_keys])

      for (m in names(sess$sets_added))
        sets_scheduled[[m]] <- (sets_scheduled[[m]] %||% 0) + sess$sets_added[[m]]
      week_used_ids     <- union(week_used_ids,     sess$used_ids %||% character(0))
      current_block_ids <- union(current_block_ids, sess$used_ids %||% character(0))

      sched_date <- start_date + ((week - 1L) * 7L) +
                    day_offset[min(sess_idx, length(day_offset))]
      sessions[[length(sessions) + 1L]] <- list(
        workout = list(
          week_number    = as.integer(week),
          session_number = as.integer(sess_idx),
          session_label  = schedule$labels[sess_idx],
          scheduled_date = as.character(sched_date)
        ),
        exercises = lapply(sess$exercises, function(ea) list(
          exercise_id     = ea$exercise_id,
          exercise_order  = as.integer(ea$exercise_order),
          prescribed_sets = as.integer(ea$prescribed_sets),
          rep_range_low   = as.integer(ea$rep_range_low),
          rep_range_high  = as.integer(ea$rep_range_high),
          rpe_target      = ea$rpe_target,
          rest_seconds    = as.integer(ea$rest_seconds),
          set_type        = ea$set_type,
          warmup_sets     = as.integer(ea$warmup_sets),
          superset_group  = ea$superset_group
        )),
        exercise_names = vapply(sess$exercises, \(ea) as.character(ea$exercise_name),
                                character(1))
      )
      if (verbose) cat(".")
    }

    if (verbose && week_in_block == 2) {
      cat(sprintf("\n      Week %d volume coverage:", week))
      for (m in names(week_targets)) {
        tgt <- week_targets[[m]]
        if (is.null(tgt) || is.na(tgt) || tgt == 0) next
        got <- sets_scheduled[[m]] %||% 0
        marker <- if (got >= tgt) "✓" else if (got >= tgt * 0.7) "~" else "!"
        cat(sprintf(" %s%s %d/%d", marker, m, got, tgt))
      }
    }
  }
  sessions
}

# ============================================================
# 10. WRITE PROGRAM ROWS  (2 batched requests, all-or-nothing)
# ============================================================
# All sessions in ONE insert (Postgres runs a bulk insert as one statement, so
# it fully succeeds or fully fails), then all exercise rows in ONE insert. The
# old per-session loop made ~75 sequential calls and silently skipped any
# session whose insert failed, leaving holes or empty workouts.
insert_program_rows <- function(program_id, user_id, sessions) {
  if (length(sessions) == 0) stop("Generation produced no sessions")
  wrows <- lapply(sessions, function(s)
    c(list(program_id = program_id, user_id = user_id), s$workout))
  resp <- sb_post("workouts", wrows, return_rows = TRUE)
  if (!(resp$status_code %in% c(200, 201)))
    stop("Couldn't save the sessions (HTTP ", resp$status_code, ")")
  ins <- fromJSON(resp_body_string(resp), simplifyDataFrame = TRUE)
  if (!is.data.frame(ins) || nrow(ins) != length(wrows)) {
    if (is.data.frame(ins)) .svc_delete_ids("workouts", "id", ins$id)
    stop("Session insert returned an unexpected result")
  }
  id_of <- setNames(as.character(ins$id), paste(ins$week_number, ins$session_number))

  ex_rows <- list()
  for (s in sessions) {
    wid <- id_of[[paste(s$workout$week_number, s$workout$session_number)]]
    for (ea in s$exercises) ex_rows[[length(ex_rows) + 1L]] <- c(list(workout_id = wid), ea)
  }
  if (length(ex_rows) > 0) {
    r2 <- sb_post("workout_exercises", ex_rows, return_rows = FALSE)
    if (!.svc_ok(r2)) {
      .svc_delete_ids("workouts", "id", ins$id)
      stop("Couldn't save the exercises (HTTP ", r2$status_code, ")")
    }
  }
  empty <- sum(vapply(sessions, \(s) length(s$exercises) == 0, logical(1)))
  if (empty > 0) cat(sprintf("\n  WARN: %d session(s) have no exercises (equipment too limited?)\n", empty))
  list(workout_ids = as.character(ins$id), n_sessions = length(wrows),
       n_exercises = length(ex_rows))
}

# Remove a program and everything under it (generation rollback only).
.rollback_program <- function(program_id) {
  tryCatch({
    wk <- sb_get("workouts", paste0("?program_id=eq.", program_id, "&select=id"))
    if (is.data.frame(wk) && nrow(wk) > 0) {
      .svc_delete_ids("workout_exercises", "workout_id", wk$id)
      .svc_delete_ids("workouts", "id", wk$id)
    }
    sb_svc_delete("programs", paste0("?id=eq.", program_id))
  }, error = \(e) cat(sprintf("  Rollback failed: %s\n", conditionMessage(e))))
}

# ============================================================
# 11. MAIN: generate_program
# ============================================================
generate_program <- function(
    user_id,
    goal             = "hypertrophy",   # hypertrophy | strength | pull_up |
    #                                     running_support | functional
    difficulty       = "intermediate",
    sessions_per_week = 3L,
    split_style      = "full_body",
    session_length_minutes = 45L,
    pullup_baseline  = 0L,
    equipment        = NULL,
    block_number     = 1L,
    start_date       = Sys.Date(),
    program_name     = NULL
) {
  if (!.is_uuid(as.character(user_id))) stop("invalid user id")
  cat(sprintf("\n=== CatRack generator: %s / %s / %dx %s / %d min ===\n",
              goal, difficulty, as.integer(sessions_per_week), split_style,
              as.integer(session_length_minutes)))

  # Running support is full-body only (concurrent-training evidence: keep
  # lifting low-volume, full-body and legs-biased so it complements running).
  if (goal == "running_support" && split_style != "full_body") split_style <- "full_body"

  if (is.null(equipment)) {
    profile <- sb_get("user_profiles",
                      paste0("?id=eq.", user_id, "&select=equipment_available"))
    equipment <- if (is.data.frame(profile) && nrow(profile) > 0)
      profile$equipment_available[[1]]
    else
      c("dumbbells","bench","cable_machine","lat_pulldown_machine",
        "leg_press_machine","pullup_bar","bodyweight")
  }

  # Build the whole program in memory BEFORE touching the database, so a
  # generation bug can never leave a half-written program behind.
  exercises <- get_eligible_exercises(equipment)
  sessions  <- build_program_rows(goal, difficulty, as.integer(sessions_per_week),
                                  split_style, as.integer(session_length_minutes),
                                  as.integer(pullup_baseline %||% 0L), exercises,
                                  weeks = 1:12, start_date = start_date)

  # Default name is "<display_name>'s Block N — Goal", read fresh from the
  # profile. Falls back to a goal/split label if no name exists yet.
  if (is.null(program_name)) {
    goal_label <- tools::toTitleCase(gsub("_", " ", goal))
    nm <- tryCatch({
      prof <- sb_get("user_profiles", paste0("?id=eq.", user_id, "&select=display_name"))
      if (is.data.frame(prof) && nrow(prof) > 0)
        trimws(as.character(prof$display_name[[1]] %||% "")) else ""
    }, error = \(e) "")
    if (nchar(nm) > 0 && nm != "NA") {
      possessive <- if (substr(nm, nchar(nm), nchar(nm)) %in% c("s", "S"))
                      paste0(nm, "'") else paste0(nm, "'s")
      program_name <- sprintf("%s Block %d — %s", possessive, block_number, goal_label)
    } else {
      split_label  <- tools::toTitleCase(gsub("_", " ", split_style))
      program_name <- sprintf("%s %s — Block %d", goal_label, split_label, block_number)
    }
  }

  program_id <- sb_insert_one("programs", list(
    user_id           = user_id,
    name              = program_name,
    goal              = goal,
    difficulty        = difficulty,
    sessions_per_week = as.integer(sessions_per_week),
    split_style       = split_style,
    session_length_minutes = as.integer(session_length_minutes),
    equipment_snapshot = I(equipment),
    block_number      = as.integer(block_number),
    total_weeks       = 12L,
    start_date        = as.character(start_date),
    is_active         = TRUE
  ))
  if (is.null(program_id)) stop("Failed to create program record")

  res <- tryCatch(insert_program_rows(program_id, user_id, sessions),
                  error = function(e) {
                    cat(sprintf("\n  ERROR: %s — rolling back\n", conditionMessage(e)))
                    .rollback_program(program_id)
                    stop(conditionMessage(e), call. = FALSE)
                  })

  # Only now — with the new program fully written — retire the old active one.
  # (Onboarding used to do this BEFORE generating, so a failure left the user
  # with no active program at all.)
  tryCatch(
    sb_patch("programs",
             sprintf("?user_id=eq.%s&is_active=eq.true&id=neq.%s", user_id, program_id),
             list(is_active = FALSE)),
    error = \(e) cat("  WARN: couldn't deactivate the previous program\n"))

  cat(sprintf("\n\nDone: program %s — %d sessions, %d exercise prescriptions.\n",
              program_id, res$n_sessions, res$n_exercises))
  invisible(program_id)
}

# ============================================================
# 12. REGENERATE REMAINING WEEKS of an existing program
# ============================================================
# Used when the user changes equipment or frequency mid-program. Rebuilds only
# weeks that have NO completed session and NO logged set — the first such week
# after the last week with any activity — so nothing you've done is ever
# touched. (The old version started at the CALENDAR week and deleted every
# workout + set log from there, destroying sessions already done this week.)
#
# New rows are written FIRST and the old future rows removed only after that
# succeeds, so a failure leaves either the old weeks or the new ones — never a
# hole. Custom / imported programs are refused.
#
# Returns invisible(list(from_week, sessions)).
regenerate_remaining_weeks <- function(
    program_id,
    user_id,
    from_week              = NULL,
    new_equipment          = NULL,
    new_sessions_per_week  = NULL,
    new_split_style        = NULL
) {
  if (!.is_uuid(as.character(program_id)) || !.is_uuid(as.character(user_id)))
    stop("invalid program or user id")
  prog <- sb_get("programs", paste0("?id=eq.", program_id))
  if (!is.data.frame(prog) || nrow(prog) == 0) stop("Program not found")
  prog <- prog[1, ]
  # The service key bypasses RLS, so check ownership explicitly.
  if (!identical(as.character(prog$user_id), as.character(user_id)))
    stop("Program doesn't belong to this user")
  if (is_custom_program(prog))
    stop("This is a custom (imported) program, so it can't be rebuilt automatically.")

  goal       <- as.character(prog$goal)
  difficulty <- as.character(prog$difficulty)
  sessions_per_week <- as.integer(new_sessions_per_week %||% prog$sessions_per_week)
  split_style <- as.character(new_split_style %||% prog$split_style)
  if (goal == "running_support") split_style <- "full_body"
  session_length_minutes <- as.integer(prog$session_length_minutes %||% 45L)
  pullup_baseline <- tryCatch({
    p <- sb_get("user_profiles", paste0("?id=eq.", user_id, "&select=pullup_baseline"))
    if (is.data.frame(p) && nrow(p) > 0) as.integer(p$pullup_baseline %||% 0L) else 0L
  }, error = \(e) 0L)
  start_date <- tryCatch(as.Date(prog$start_date), error = \(e) Sys.Date())
  equipment  <- new_equipment %||% tryCatch(prog$equipment_snapshot[[1]], error = \(e) character(0))

  # ── 1. Which weeks have activity? (fail closed: if we can't check, stop) ──
  wk <- sb_get("workouts", sprintf("?program_id=eq.%s&select=id,week_number,completed_at",
                                   program_id))
  if (is.null(wk)) stop("Couldn't read the program's sessions — nothing was changed.")
  wk <- if (is.data.frame(wk)) wk else data.frame(id = character(0), week_number = integer(0))
  active_weeks <- integer(0)
  if (nrow(wk) > 0) {
    done <- vapply(seq_len(nrow(wk)), \(i) is_done_value(wk$completed_at[i]), logical(1))
    active_weeks <- as.integer(wk$week_number[done])
    wes <- sb_get("workout_exercises", sprintf("?workout_id=in.(%s)&select=id,workout_id",
                                               paste(wk$id, collapse = ",")))
    if (is.null(wes)) stop("Couldn't read the program's exercises — nothing was changed.")
    if (is.data.frame(wes) && nrow(wes) > 0) {
      logged <- character(0)
      for (grp in split(wes$id, ceiling(seq_along(wes$id) / 50))) {
        lg <- sb_get("workout_set_logs",
                     sprintf("?workout_exercise_id=in.(%s)&select=workout_exercise_id",
                             paste(grp, collapse = ",")))
        if (is.null(lg)) stop("Couldn't check for logged sets — nothing was changed.")
        if (is.data.frame(lg) && nrow(lg) > 0) logged <- c(logged, lg$workout_exercise_id)
      }
      logged_wids  <- unique(wes$workout_id[wes$id %in% logged])
      active_weeks <- c(active_weeks, as.integer(wk$week_number[wk$id %in% logged_wids]))
    }
  }
  safe_from <- if (length(active_weeks) > 0) max(active_weeks, na.rm = TRUE) + 1L else 1L
  from_week <- max(safe_from, as.integer(from_week %||% 1L))
  if (from_week > 12L) {
    cat("Every week already has activity — nothing to regenerate.\n")
    return(invisible(list(from_week = from_week, sessions = 0L)))
  }
  old_ids <- as.character(wk$id[as.integer(wk$week_number) >= from_week])
  cat(sprintf("\n=== Regenerating weeks %d-12 of program %s ===\n", from_week, program_id))

  # ── 2. Build + write the new weeks ──
  exercises <- get_eligible_exercises(equipment)
  sessions  <- build_program_rows(goal, difficulty, sessions_per_week, split_style,
                                  session_length_minutes, pullup_baseline, exercises,
                                  weeks = from_week:12, start_date = start_date)
  res <- insert_program_rows(program_id, user_id, sessions)

  # ── 3. Remove the old (activity-free) future weeks ──
  ok <- TRUE
  if (length(old_ids) > 0) {
    old_we <- sb_get("workout_exercises", sprintf("?workout_id=in.(%s)&select=id",
                                                  paste(old_ids, collapse = ",")))
    if (is.null(old_we)) ok <- FALSE
    else if (is.data.frame(old_we) && nrow(old_we) > 0) {
      ok <- .svc_delete_ids("exercise_swaps", "workout_exercise_id", old_we$id) && ok
      ok <- .svc_delete_ids("workout_exercises", "id", old_we$id) && ok
    }
    if (ok) ok <- .svc_delete_ids("workouts", "id", old_ids)
  }
  if (!ok) {
    # Roll the NEW rows back so the program isn't doubled up.
    new_we <- sb_get("workout_exercises", sprintf("?workout_id=in.(%s)&select=id",
                                                  paste(res$workout_ids, collapse = ",")))
    if (is.data.frame(new_we) && nrow(new_we) > 0)
      .svc_delete_ids("workout_exercises", "id", new_we$id)
    .svc_delete_ids("workouts", "id", res$workout_ids)
    stop("Couldn't replace the old sessions — your program was left as it was.")
  }

  # ── 4. Record what changed on the program ──
  patch_fields <- list()
  if (!is.null(new_equipment))         patch_fields$equipment_snapshot <- I(equipment)
  if (!is.null(new_sessions_per_week)) patch_fields$sessions_per_week  <- as.integer(sessions_per_week)
  if (!is.null(new_split_style))       patch_fields$split_style        <- split_style
  if (length(patch_fields) > 0)
    sb_patch("programs", paste0("?id=eq.", program_id), patch_fields)

  cat(sprintf("\nRegenerated weeks %d-12: %d sessions, %d exercises.\n",
              from_week, res$n_sessions, res$n_exercises))
  invisible(list(from_week = from_week, sessions = res$n_sessions))
}

# ============================================================
# 13. PREVIEW (dev console helper — not called by the app)
# ============================================================
preview_program <- function(program_id, week = 1) {
  workouts <- sb_get("workouts",
    sprintf("?program_id=eq.%s&week_number=eq.%d&order=session_number", program_id, week))
  if (!is.data.frame(workouts) || nrow(workouts) == 0) {
    cat("No workouts found for this week.\n"); return(invisible(NULL))
  }
  for (i in seq_len(nrow(workouts))) {
    wo <- workouts[i, ]
    cat(sprintf("\n  %s (%s)\n", wo$session_label, wo$scheduled_date))
    ex_list <- sb_get("workout_exercises",
      sprintf("?workout_id=eq.%s&select=*,exercises(name,category)&order=exercise_order", wo$id))
    if (is.data.frame(ex_list) && nrow(ex_list) > 0) {
      for (j in seq_len(nrow(ex_list))) {
        e <- ex_list[j, ]
        cat(sprintf("  %d. %s — %dx %d-%d @ RPE %.1f\n", e$exercise_order,
                    e$exercises$name, e$prescribed_sets, e$rep_range_low,
                    e$rep_range_high, e$rpe_target))
      }
    }
  }
  invisible(NULL)
}
