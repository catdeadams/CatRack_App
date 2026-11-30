# ============================================================
# global.R — CaTrack
# Loaded once at app startup. Shared across all sessions.
# ============================================================

library(shiny)
library(bslib)
library(httr2)
library(jsonlite)
library(dplyr)
library(lubridate)
library(plotly)

# ── CREDENTIALS ─────────────────────────────────────────────
# All secrets come exclusively from environment variables.
# Locally:  .Renviron file in the project root (never commit this)
# Deployed: Posit Connect → Settings → Environment Variables
#
# Required variables:
#   SUPABASE_URL
#   SUPABASE_ANON_KEY
#   SUPABASE_SERVICE_KEY

SUPABASE_URL         <- Sys.getenv("SUPABASE_URL")
SUPABASE_ANON_KEY    <- Sys.getenv("SUPABASE_ANON_KEY")
SUPABASE_SERVICE_KEY <- Sys.getenv("SUPABASE_SERVICE_KEY")

# Local time zone used for anything shown to the user as a DATE (history,
# progress, charts). Timestamps are stored in UTC; grouping by the UTC date
# split/misdated evening sessions. Override with CATRACK_TZ if needed.
APP_TZ <- Sys.getenv("CATRACK_TZ", "America/Denver")

# Every Supabase call gets a hard timeout: one R process serves both users,
# so a hung request would otherwise freeze the whole app.
HTTP_TIMEOUT_S <- 20

# ── KIOSK AUTO-LOGIN ────────────────────────────────────────
# Two friends share this app. Each signs in by USERNAME (no password typed);
# the username maps to a real Supabase account whose credentials live only in
# env vars (Posit Connect + local .Renviron), never in the browser — so RLS
# still isolates each person's data. The last username is remembered in the
# browser (localStorage) and auto-continues on the next launch, preserving the
# kiosk feel while allowing a switch. If a username's creds are unset/rejected,
# the app shows the username screen rather than bricking.
CATRACK_EMAIL    <- Sys.getenv("CATRACK_EMAIL", "catadamsm@gmail.com")
CATRACK_PASSWORD <- Sys.getenv("CATRACK_PASSWORD")

# username -> hidden Supabase credentials. Passwords come from env only.
CATRACK_USERS <- list(
  adamsc  = list(email = CATRACK_EMAIL,
                 password = CATRACK_PASSWORD),
  miyanoc = list(email    = Sys.getenv("CATRACK_MIYA_EMAIL", "miyanoc@catrack.app"),
                 password = Sys.getenv("CATRACK_MIYA_PASSWORD"))
)
# Returns list(email, password) for a username, or NULL if unknown / creds unset.
catrack_creds_for <- function(username) {
  u <- tolower(trimws(if (is.null(username)) "" else as.character(username)))
  creds <- CATRACK_USERS[[u]]
  if (is.null(creds)) return(NULL)
  em <- if (is.null(creds$email))    "" else creds$email
  pw <- if (is.null(creds$password)) "" else creds$password
  if (nchar(em) == 0 || nchar(pw) == 0) return(NULL)
  list(email = em, password = pw)
}

# Warn loudly at startup if any required key is missing
missing_keys <- c("SUPABASE_URL","SUPABASE_ANON_KEY","SUPABASE_SERVICE_KEY")[
  c(SUPABASE_URL, SUPABASE_ANON_KEY, SUPABASE_SERVICE_KEY) == ""
]
if (length(missing_keys) > 0)
  warning("Missing environment variables: ", paste(missing_keys, collapse=", "),
          "\nCreate a .Renviron file or set them in Posit Connect.")

# ── NULL coalescing — defined here so ui.R + server.R can use it ──
`%||%` <- function(a, b) {
  if (is.null(a)) return(b)
  if (is.list(a) && !is.data.frame(a)) return(if (length(a) > 0) a else b)
  if (length(a) == 0) return(b)
  if (is.na(a[[1]])) return(b)
  a
}

# ── SHARED HELPERS ───────────────────────────────────────────
# These live at global scope on purpose. The setup_*_server() functions are
# defined in their own files at global scope, so they CANNOT see closures
# defined inside server() — calling one (e.g. the old server-local
# safe_nrow / refresh_workouts) failed at runtime.

safe_nrow <- function(x) {
  if (is.null(x)) return(0L)
  if (is.data.frame(x)) return(nrow(x))
  if (is.list(x)) return(length(x))
  0L
}

.is_uuid <- function(x) is.character(x) && length(x) == 1 && !is.na(x) &&
  grepl("^[0-9a-fA-F]{8}(-[0-9a-fA-F]{4}){3}-[0-9a-fA-F]{12}$", x)

# Current time as a real UTC ISO-8601 string (the old format() stamped LOCAL
# time with a "Z", which is only right when the server happens to run UTC).
utc_now <- function() format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

# Parse a Supabase timestamp ("2026-09-17T12:37:00.123456+00:00") as UTC.
# Supabase always returns UTC; fractional seconds + offset are dropped.
parse_utc <- function(ts) {
  s <- sub("(\\.\\d+)?([+-]\\d\\d:?\\d\\d|Z)?$", "", as.character(ts))
  s <- sub(" ", "T", s, fixed = TRUE)
  suppressWarnings(as.POSIXct(s, format = "%Y-%m-%dT%H:%M:%S", tz = "UTC"))
}

# Calendar date of a Supabase timestamp in the user's time zone (APP_TZ).
local_date <- function(ts) as.Date(parse_utc(ts), tz = APP_TZ)

# Set types whose "reps" field is real reps (so e1RM / PRs / volume make
# sense). Carries and isometric holds log SECONDS; plyometrics are power work.
NON_REP_SET_TYPES <- c("carry", "isometric", "plyometric", "timed")
is_rep_based <- function(set_type) {
  st <- as.character(set_type)
  is.na(st) | !(st %in% NON_REP_SET_TYPES)
}

is_done_value <- function(x) {
  !is.null(x) && length(x) > 0 && !is.na(x[1]) && nchar(as.character(x[1])) > 5
}

# Week-in-program helpers. Blocks are weeks 1-4 / 5-8 / 9-12; week 4 of each
# block is the deload.
block_bounds  <- function(week, program = NULL) {
  if (isTRUE(is_dated_program(program))) {
    # Dated programs: 4-week blocks, then the final 2 weeks are one light block.
    tw <- .prog_weeks(program)
    w  <- max(1L, min(tw, as.integer(week)))
    if (w >= tw - 1L) return(c(tw - 1L, tw))
    first <- ((w - 1L) %/% 4L) * 4L + 1L
    return(c(first, min(first + 3L, tw - 2L)))
  }
  w <- max(1L, min(12L, as.integer(week)))
  first <- ((w - 1L) %/% 4L) * 4L + 1L
  c(first, first + 3L)
}
is_deload_week <- function(week) {
  w <- suppressWarnings(as.integer(week))
  !is.na(w) & ((w - 1L) %% 4L) + 1L == 4L
}

# The program's CURRENT week is PROGRESS-based (deliberate — see design notes):
# the earliest week that still has an unfinished (not completed, not skipped)
# session. Falls back to the calendar estimate only before workouts exist.
# Shared by the dashboard, the deload banner, and program regeneration.
program_current_week <- function(program, workouts, current_date = Sys.Date()) {
  if (is.null(program)) return(1L)
  n_weeks <- as.integer(program$total_weeks %||% 12L)
  wk <- if (!is.null(workouts) && safe_nrow(workouts) > 0 &&
            all(c("week_number", "completed_at") %in% names(workouts))) {
    done_or_skip <- vapply(seq_len(nrow(workouts)), function(i) {
      is_done_value(workouts$completed_at[i]) ||
        isTRUE(tryCatch(as.logical(workouts$is_skipped[i]), error = \(e) FALSE))
    }, logical(1))
    unfinished <- suppressWarnings(as.integer(workouts$week_number[!done_or_skip]))
    unfinished <- unfinished[!is.na(unfinished)]
    if (length(unfinished) > 0) min(unfinished) else n_weeks
  } else {
    start <- tryCatch(as.Date(program$start_date), error = \(e) current_date)
    as.integer(floor(as.numeric(current_date - start) / 7)) + 1L
  }
  max(1L, min(n_weeks, as.integer(wk)))
}

# ── DATED PROGRAMS (programs.due_date set) ───────────────────
# A program with a due date runs a longer, effort-capped plan: 4-week blocks
# A, B, C, ... then a final 2-week light phase. EVERY behaviour difference for
# these programs is gated on is_dated_program(); a program without a due date
# (i.e. every generated or imported 12-week program) takes the unchanged path.
is_dated_program <- function(program) {
  if (is.null(program)) return(FALSE)
  dd <- tryCatch(program$due_date, error = \(e) NULL)
  !is.null(dd) && length(dd) > 0 && !is.na(dd[1]) && nchar(as.character(dd[1])) >= 8
}
is_pregnancy_program <- is_dated_program   # name used in the design notes

.prog_weeks <- function(program) as.integer(program$total_weeks %||% 12L)

dated_is_light_week <- function(week, program) {
  w <- suppressWarnings(as.integer(week))
  isTRUE(is_dated_program(program)) && !is.na(w) && w >= .prog_weeks(program) - 1L
}

# Block letter for a dated program's week: "A".."F", or "LIGHT PHASE".
dated_block_letter <- function(week, program) {
  w <- max(1L, suppressWarnings(as.integer(week)))
  if (dated_is_light_week(w, program)) return("LIGHT PHASE")
  LETTERS[ceiling(w / 4)]
}
dated_n_blocks <- function(program) LETTERS[ceiling((.prog_weeks(program) - 2L) / 4)]

# Monday-style start of a program week (schedule is informational).
program_week_start <- function(program, week)
  as.Date(program$start_date) + 7L * (as.integer(week) - 1L)

# Whole weeks along at a date, counting back 280 days from the due date.
dated_weeks_along <- function(date, due_date)
  as.integer(floor((280 - as.numeric(as.Date(due_date) - as.Date(date))) / 7))

.DATED_SIZE <- c(
  `14` = "a deck of cards (~3 oz)",        `15` = "a stick of butter (~4 oz)",
  `16` = "a baseball (~5 oz)",             `17` = "a hockey puck (~6 oz)",
  `18` = "a brick of cream cheese (~8 oz)", `19` = "a can of soup (~10 oz)",
  `20` = "a can of soda (~12 oz)",         `21` = "a big mug of coffee (~14 oz)",
  `22` = "a jar of peanut butter (~1 lb)", `23` = "a loaf of sandwich bread (~1.25 lb)",
  `24` = "a dozen eggs (~1.5 lb)",         `25` = "a rolling pin (~1.75 lb)",
  `26` = "a guinea pig (~2 lb)",           `27` = "a liter bottle of water (~2.3 lb)",
  `28` = "a 13-inch laptop (~2.7 lb)",     `29` = "a rotisserie chicken (~3 lb)",
  `30` = "a head of cabbage (~3.4 lb)",    `31` = "a 4-lb bag of sugar",
  `32` = "a 2-liter bottle of soda (~4.3 lb)", `33` = "a bag of flour (~5 lb)",
  `34` = "a 5-lb dumbbell",                `35` = "a pair of 3-lb dumbbells (~6 lb)",
  `36` = "a lightweight bowling ball (~6 lb)", `37` = "a big cast-iron skillet (~7 lb)",
  `38` = "a small house cat (~7 lb)",      `39` = "a 4-kg kettlebell (~9 lb)",
  `40` = "a gallon of milk (~8.6 lb)")
dated_size_label <- function(weeks_along) {
  s <- .DATED_SIZE[as.character(weeks_along)]
  if (length(s) == 0 || is.na(s)) NA_character_ else unname(s)
}

# "26w" for a program week (from the scheduled week start), or NA.
dated_week_tag <- function(program, week) {
  if (!is_dated_program(program)) return(NA_character_)
  paste0(dated_weeks_along(program_week_start(program, week), program$due_date), "w")
}
dated_size_line <- function(program, week) {
  if (!is_dated_program(program)) return(NA_character_)
  ga <- dated_weeks_along(program_week_start(program, week), program$due_date)
  sz <- dated_size_label(ga)
  if (is.na(sz)) NA_character_ else paste0("Baby is about the size of ", sz)
}

# One-time scheduled start: a dated program imported with activate_on set
# becomes the active program the first time the app loads on/after that date
# (local time), then activate_on is cleared so a later manual re-activation of
# another program never flips back. Programs without a due date are ignored.
activate_scheduled_program <- function(user_id, token,
                                       today = as.Date(Sys.time(), tz = APP_TZ)) {
  due <- tryCatch(sb_select("programs", sprintf(
           "?user_id=eq.%s&due_date=not.is.null&activate_on=lte.%s&select=id&order=activate_on.desc&limit=1",
           user_id, format(today)), token = token), error = \(e) NULL)
  if (safe_nrow(due) == 0) return(invisible(FALSE))
  pid <- as.character(due$id[1])
  if (!.is_uuid(pid)) return(invisible(FALSE))
  r <- tryCatch(sb_update("programs", sprintf("?id=eq.%s&user_id=eq.%s", pid, user_id),
                          list(is_active = TRUE, activate_on = NULL), token = token),
                error = \(e) NULL)
  if (!sb_ok(r)) return(invisible(FALSE))
  tryCatch(sb_update("programs",
                     sprintf("?user_id=eq.%s&is_active=eq.true&id=neq.%s", user_id, pid),
                     list(is_active = FALSE), token = token),
           error = \(e) NULL)
  invisible(TRUE)
}

# Imported / hand-built programs must never be regenerated (that would replace
# the athlete's own exercises). Uses programs.is_custom when the column exists,
# plus a hard-coded list for programs imported before the column was added.
PROTECTED_PROGRAM_IDS <- c(
  "6f36667e-b6c5-4184-8794-bf8773525e78"   # Carissa's 12-week strength + trail plan
)
is_custom_program <- function(program) {
  if (is.null(program)) return(FALSE)
  pid <- as.character(program$id %||% program$program_id %||% "")
  # Dated programs are hand-built too (and longer than the 12-week rebuild
  # logic understands), so they are never regenerated either.
  pid %in% PROTECTED_PROGRAM_IDS || isTRUE(as.logical(program$is_custom %||% FALSE)) ||
    isTRUE(is_dated_program(program))
}

# Re-read the active program's workouts (call after anything that changes a
# workout's status) and recompute the streak.
refresh_workouts <- function(rv) {
  if (is.null(rv$token) || is.null(rv$program)) return(invisible(FALSE))
  ok <- tryCatch({
    workouts <- sb_select("workouts",
                          sprintf("?program_id=eq.%s&order=week_number,session_number",
                                  rv$program$id),
                          token = rv$token)
    rv$workouts <- if (safe_nrow(workouts) > 0) workouts else NULL
    rv$streak   <- calculate_streak(rv$workouts, rv$program)
    TRUE
  }, error = function(e) {
    message("refresh_workouts error: ", conditionMessage(e)); FALSE
  })
  invisible(ok)
}

for (f in c("methodology.R", "program_generation.R", "workout_screen.R", "progress_screen.R",
            "program_screen.R", "profile_screen.R", "workout_summary.R")) {
  tryCatch(
    source(f),
    error = function(e) stop("Error sourcing ", f, ": ", conditionMessage(e))
  )
}

# ── SUPABASE AUTH HELPERS ────────────────────────────────────

.sb_auth_post <- function(path, body) {
  resp <- request(paste0(SUPABASE_URL, path)) |>
    req_headers(
      "apikey"       = SUPABASE_ANON_KEY,
      "Content-Type" = "application/json"
    ) |>
    req_body_raw(toJSON(body, auto_unbox = TRUE)) |>
    req_method("POST") |>
    req_timeout(HTTP_TIMEOUT_S) |>
    req_error(is_error = \(r) FALSE) |>
    req_perform()
  list(status = resp$status_code,
       body   = tryCatch(fromJSON(resp_body_string(resp)), error = \(e) list()))
}

sb_login <- function(email, password)
  .sb_auth_post("/auth/v1/token?grant_type=password",
                list(email = email, password = password))

sb_refresh <- function(refresh_token)
  .sb_auth_post("/auth/v1/token?grant_type=refresh_token",
                list(refresh_token = refresh_token))

# ── SUPABASE DATA HELPERS ────────────────────────────────────
# All user-facing calls pass the user's JWT so RLS applies.

# JSON body for PostgREST. null = "null" matters: jsonlite's default encodes an
# R NULL as {} — which PostgREST rejects for numeric columns (blank weight /
# RPE sets failed to save) and stored as the literal text "{}" in notes.
.sb_json <- function(data) {
  toJSON(data, auto_unbox = TRUE, na = "null", null = "null")
}

.sb_req <- function(path, token = NULL) {
  key <- if (!is.null(token)) token else SUPABASE_ANON_KEY
  request(paste0(SUPABASE_URL, "/rest/v1/", path)) |>
    req_headers(
      "apikey"        = SUPABASE_ANON_KEY,
      "Authorization" = paste("Bearer", key),
      "Content-Type"  = "application/json"
    ) |>
    req_timeout(HTTP_TIMEOUT_S) |>
    req_error(is_error = \(r) FALSE)
}

# Parse a PostgREST JSON array. fromJSON returns list() for empty arrays;
# normalise so callers can safely use: !is.null(x) && nrow(x) > 0
.sb_parse <- function(resp) {
  result <- tryCatch(
    fromJSON(resp_body_string(resp), simplifyDataFrame = TRUE),
    error = \(e) NULL)
  if (is.null(result)) return(NULL)
  if (is.list(result) && !is.data.frame(result) && length(result) == 0) return(NULL)
  if (is.data.frame(result) && nrow(result) == 0) return(NULL)
  result
}

sb_select <- function(table, params = "", token = NULL) {
  resp <- .sb_req(paste0(table, params), token) |>
    req_retry(max_tries = 2, retry_on_failure = TRUE,
              is_transient = \(r) resp_status(r) %in% c(429, 502, 503, 504)) |>
    req_perform()
  if (resp$status_code != 200) return(NULL)
  .sb_parse(resp)
}

# Like sb_select but follows pagination, so results aren't silently capped by
# the project's API "Max rows" setting (1000 by default on Supabase).
sb_select_all <- function(table, params = "", token = NULL,
                          page_size = 1000L, max_rows = 20000L) {
  out <- list(); offset <- 0L
  sep <- if (grepl("?", params, fixed = TRUE)) "&" else "?"
  repeat {
    page <- sb_select(table, sprintf("%s%slimit=%d&offset=%d",
                                     params, sep, page_size, offset), token)
    if (is.null(page) || nrow(page) == 0) break
    out[[length(out) + 1L]] <- page
    if (nrow(page) < page_size || offset + page_size >= max_rows) break
    offset <- offset + page_size
  }
  if (length(out) == 0) return(NULL)
  if (length(out) == 1) return(out[[1]])
  jsonlite::rbind_pages(out)
}

sb_insert <- function(table, data, token = NULL) {
  .sb_req(table, token) |>
    req_headers("Prefer" = "return=representation") |>
    req_body_raw(.sb_json(if (is.data.frame(data)) data else list(data))) |>
    req_method("POST") |>
    req_perform()
}

sb_upsert <- function(table, data, token = NULL) {
  .sb_req(table, token) |>
    req_headers("Prefer" = "resolution=merge-duplicates,return=representation") |>
    req_body_raw(.sb_json(if (is.data.frame(data)) data else list(data))) |>
    req_method("POST") |>
    req_perform()
}

# TRUE when a write call came back 2xx. Accepts NULL (a caught network error).
sb_ok <- function(resp) {
  !is.null(resp) && isTRUE(resp$status_code %in% c(200L, 201L, 204L))
}

# A write filter must scope to specific rows. An empty / collapsed filter on a
# PATCH or DELETE rewrites or wipes EVERY row in the table — this is exactly how
# the 2026-09-17 "every exercise became DB Fly" corruption happened. Require the
# filter to be a single "?...=<op>.<value>" string with a non-empty value.
.sb_filter_ok <- function(fp) {
  length(fp) == 1 && !is.na(fp) && is.character(fp) &&
    startsWith(fp, "?") && nchar(fp) >= 5 &&
    grepl("=(eq|in|gte|lte|gt|lt|neq|like|ilike|is)\\.[^&]", fp)
}

sb_update <- function(table, filter_params, data, token = NULL) {
  if (!.sb_filter_ok(filter_params)) {
    warning(sprintf("sb_update REFUSED unscoped filter on '%s': '%s'",
                    table, paste(filter_params, collapse = "")))
    return(list(status_code = 400L, refused = TRUE))
  }
  .sb_req(paste0(table, filter_params), token) |>
    req_headers("Prefer" = "return=representation") |>
    req_body_raw(.sb_json(data)) |>
    req_method("PATCH") |>
    req_perform()
}

sb_delete <- function(table, filter_params, token = NULL) {
  if (!.sb_filter_ok(filter_params)) {
    warning(sprintf("sb_delete REFUSED unscoped filter on '%s': '%s'",
                    table, paste(filter_params, collapse = "")))
    return(list(status_code = 400L, refused = TRUE))
  }
  .sb_req(paste0(table, filter_params), token) |>
    req_method("DELETE") |>
    req_perform()
}

# ── CONSTANTS ────────────────────────────────────────────────

GOALS <- list(
  hypertrophy = list(
    label = "Hypertrophy",
    desc  = "Build muscle size. Moderate loads, 8–15 reps, high volume.",
    icon  = "◈"
  ),
  strength = list(
    label = "Strength",
    desc  = "Get stronger. Heavy loads, 3–6 reps, focused on big lifts.",
    icon  = "▲"
  ),
  pull_up = list(
    label = "Pull-up Focus",
    desc  = "Build pulling strength. Upper back emphasis, weighted progressions.",
    icon  = "↑"
  ),
  running_support = list(
    label = "Running Support",
    desc  = "Complement your running. Single-leg, posterior chain, calves.",
    icon  = "→"
  ),
  functional = list(
    label = "Functional",
    desc  = "Move athletically. Compound lifts across multiple planes.",
    icon  = "○"
  )
)

EQUIPMENT_CATEGORIES <- list(
  "Free Weights" = list(
    barbell        = "Barbell",
    dumbbells      = "Dumbbells",
    ez_bar         = "EZ Bar",
    trap_bar       = "Trap Bar",
    kettlebell     = "Kettlebell",
    squat_rack     = "Squat Rack / Power Rack",
    bench          = "Adjustable Bench",
    pullup_bar     = "Pull-up Bar",
    dip_bars       = "Dip Bars",
    resistance_bands = "Resistance Bands"
  ),
  "Machines" = list(
    cable_machine           = "Cable Machine",
    lat_pulldown_machine    = "Lat Pulldown Machine",
    leg_press_machine       = "Leg Press Machine",
    hack_squat_machine      = "Hack Squat Machine",
    leg_extension_machine   = "Leg Extension Machine",
    seated_leg_curl_machine = "Seated Leg Curl Machine",
    lying_leg_curl_machine  = "Lying Leg Curl Machine",
    hip_thrust_machine      = "Hip Thrust Machine",
    hip_abduction_machine   = "Hip Abduction Machine",
    calf_raise_machine      = "Calf Raise Machine",
    seated_calf_raise_machine = "Seated Calf Raise Machine",
    pec_dec_machine         = "Pec Dec Machine",
    chest_press_machine     = "Chest Press Machine",
    incline_press_machine   = "Incline Press Machine",
    shoulder_press_machine  = "Shoulder Press Machine",
    lateral_raise_machine   = "Lateral Raise Machine",
    ab_machine              = "Ab Crunch Machine",
    row_machine             = "Row Machine"
  ),
  "Specialty" = list(
    sled                    = "Sled",
    hyperextension_bench    = "45° Hyperextension Bench",
    preacher_bench          = "Preacher Curl Bench",
    pendulum_squat_machine  = "Pendulum Squat Machine",
    belt_squat_machine      = "Belt Squat Machine",
    t_bar_row               = "T-Bar Row"
  )
)

# All equipment as flat named vector (id = label)
ALL_EQUIPMENT <- unlist(EQUIPMENT_CATEGORIES, use.names = FALSE)
names(ALL_EQUIPMENT) <- unlist(lapply(EQUIPMENT_CATEGORIES, names))

SPLIT_OPTIONS <- c(
  "Full Body"       = "full_body",
  "Push / Pull / Legs" = "push_pull_legs",
  "Upper / Lower"   = "upper_lower"
)

FREQUENCY_OPTIONS <- c("2x per week" = 2, "3x per week" = 3)

# Session length budget. Picked at program creation; locked for the 12 weeks.
# Generator fills slots until the budget is met, then trims accessories.
SESSION_LENGTH_OPTIONS <- c(
  "30 min — quick" = 30,
  "45 min — standard" = 45,
  "60 min — long"     = 60
)

DIFFICULTY_OPTIONS <- c(
  "Beginner — new to lifting or returning after a long break" = "beginner",
  "Intermediate — consistently training for 6+ months"       = "intermediate",
  "Advanced — 2+ years of structured training"               = "advanced"
)

# Muscle group display names for volume tracker
MUSCLE_DISPLAY <- c(
  quads = "Quads", hamstrings = "Hamstrings", glutes = "Glutes",
  chest = "Chest", lats = "Lats", mid_back = "Mid Back",
  front_delts = "Front Delts", mid_delts = "Side Delts",
  rear_delts = "Rear Delts", biceps = "Biceps",
  triceps = "Triceps", calves = "Calves", core = "Core"
)

# ── THEME ────────────────────────────────────────────────────
# Use system fonts only — font_google() makes outbound HTTP calls
# at startup which are blocked in Posit Connect's build sandbox.
catrack_theme <- bs_theme(
  version   = 5,
  bg        = "#0f0f0f",
  fg        = "#f0f0f0",
  primary   = "#1D9E75",
  secondary = "#1e1e1e",
  success   = "#4ade80",
  danger    = "#f87171",
  warning   = "#fbbf24",
  info      = "#60a5fa",
  font_scale = 0.9,
  `border-radius` = "12px",
  `btn-border-radius` = "8px"
)

# ── SVG LOGO ─────────────────────────────────────────────────
catrack_logo_svg <- function(size = "full", color = "#1D9E75") {
  # size: "full" = mark + wordmark, "icon" = mark only
  light  <- "#5DCAA5"
  deep   <- "#0F6E56"
  darker <- "#085041"
  if (size == "icon") {
    HTML(sprintf('<svg width="48" height="52" viewBox="0 0 148 158" xmlns="http://www.w3.org/2000/svg">
      <rect x="0"   y="34" width="14" height="108" rx="4" fill="%s"/>
      <rect x="134" y="34" width="14" height="108" rx="4" fill="%s"/>
      <polygon points="0,34 14,34 0,8"     fill="%s"/>
      <polygon points="134,34 148,34 148,8" fill="%s"/>
      <polygon points="3,30 11,30 3,14"    fill="%s" opacity="0.55"/>
      <polygon points="137,30 145,30 145,14" fill="%s" opacity="0.55"/>
      <rect x="-14" y="70" width="176" height="9" rx="3" fill="%s"/>
      <rect x="-24" y="61" width="10"  height="27" rx="3" fill="%s"/>
      <rect x="162" y="61" width="10"  height="27" rx="3" fill="%s"/>
      <rect x="14"  y="70" width="10"  height="6"  rx="1.5" fill="%s"/>
      <rect x="124" y="70" width="10"  height="6"  rx="1.5" fill="%s"/>
      <circle cx="52" cy="52" r="5" fill="%s"/>
      <circle cx="96" cy="52" r="5" fill="%s"/>
      <rect x="-10" y="142" width="168" height="10" rx="3" fill="%s"/>
      <rect x="-18" y="148" width="22"  height="6"  rx="2" fill="%s"/>
      <rect x="144" y="148" width="22"  height="6"  rx="2" fill="%s"/>
    </svg>',
                 color,color,color,color,light,light,color,darker,darker,light,light,light,light,deep,color,color))
  } else {
    HTML(sprintf('<div style="display:flex;flex-direction:column;align-items:center;gap:0;">
      <svg width="96" height="82" viewBox="-40 0 228 158" xmlns="http://www.w3.org/2000/svg">
        <rect x="0"   y="34" width="14" height="108" rx="4" fill="%s"/>
        <rect x="134" y="34" width="14" height="108" rx="4" fill="%s"/>
        <polygon points="0,34 14,34 0,8"     fill="%s"/>
        <polygon points="134,34 148,34 148,8" fill="%s"/>
        <polygon points="3,30 11,30 3,14"    fill="%s" opacity="0.55"/>
        <polygon points="137,30 145,30 145,14" fill="%s" opacity="0.55"/>
        <rect x="-14" y="70" width="176" height="9" rx="3" fill="%s"/>
        <rect x="-24" y="61" width="10"  height="27" rx="3" fill="%s"/>
        <rect x="162" y="61" width="10"  height="27" rx="3" fill="%s"/>
        <rect x="14"  y="70" width="10"  height="6"  rx="1.5" fill="%s"/>
        <rect x="124" y="70" width="10"  height="6"  rx="1.5" fill="%s"/>
        <circle cx="52" cy="52" r="5" fill="%s"/>
        <circle cx="96" cy="52" r="5" fill="%s"/>
        <line x1="30" y1="58" x2="64" y2="60" stroke="%s" stroke-width="1.5" stroke-linecap="round" opacity="0.6"/>
        <line x1="84" y1="60" x2="118" y2="58" stroke="%s" stroke-width="1.5" stroke-linecap="round" opacity="0.6"/>
        <rect x="-10" y="142" width="168" height="10" rx="3" fill="%s"/>
        <rect x="-18" y="148" width="22"  height="6"  rx="2" fill="%s"/>
        <rect x="144" y="148" width="22"  height="6"  rx="2" fill="%s"/>
      </svg>
      <div style="font-size:26px;font-weight:700;color:#f0f0f0;letter-spacing:-1px;margin-top:-4px;font-family:system-ui,sans-serif;">CatRack</div>
    </div>',
                 color,color,color,color,light,light,color,darker,darker,light,light,light,light,light,light,deep,color,color))
  }
}

# ── PAGE UI HELPER FUNCTIONS ─────────────────────────────────
# Defined here in global.R so they are available to both
# ui.R and server.R (split-file Shiny shares global.R only).

# Global runtime JS — session restore, keep-alive heartbeat, custom-message
# handlers, offline/disconnect self-heal, and back-button guard. Mounted ONCE
# in ui.R so it loads on every page.
catrack_runtime_js <- function() {
      tags$script(HTML('
      (function() {
        // ── localStorage session restore ──────────────────────────
        // Saves/restores the Supabase refresh token so the user
        // stays logged in after screen timeout or browser reload.
        // Also restores the current page + active workout so a
        // disconnect mid-session returns you to your session, not
        // back to the dashboard.
        function tryRestore() {
          // Wait until Shiny is fully ready — the object appears before
          // setInputValue is defined, and calling it early throws.
          if (!window.Shiny || typeof Shiny.setInputValue !== "function") { setTimeout(tryRestore, 150); return; }
          // Multi-user: report the remembered username so the server can
          // auto-continue as that person (or show the username screen if none).
          var _remembered = "";
          try { _remembered = localStorage.getItem("catrack_username") || ""; } catch(e) {}
          Shiny.setInputValue("ct_remembered_user", _remembered, {priority:"event"});
          var rt = localStorage.getItem("catrack_refresh_token");
          if (rt && rt.length > 10) {
            Shiny.setInputValue("restore_session_refresh", rt, {priority:"event"});
          }
          var lastPage = localStorage.getItem("catrack_last_page");
          var lastWo   = localStorage.getItem("catrack_last_workout_id");
          if (lastPage || lastWo) {
            Shiny.setInputValue("restore_last_view",
              JSON.stringify({page: lastPage || "", workout_id: lastWo || ""}),
              {priority:"event"});
          }
        }
        tryRestore();

        // ── Keep-alive heartbeat ──────────────────────────────────
        // Posit Connect drops idle websocket connections. Mid-workout a
        // user can rest 2-3 min between sets with no client->server
        // traffic, so the socket goes idle and disconnects — bouncing
        // them out of the session. A tiny periodic input keeps the
        // connection busy. Window-scoped so re-renders do not stack
        // multiple intervals. (Mobile browsers pause timers when the
        // screen locks, which is fine — that is not an active workout.)
        if (!window._catrackHeartbeat) {
          window._catrackHeartbeat = setInterval(function() {
            if (window.Shiny && Shiny.setInputValue) {
              Shiny.setInputValue("client_heartbeat", Date.now(), {priority:"event"});
            }
          }, 30000);
        }

        if (!window._catrackHandlersRegistered) {
          window._catrackHandlersRegistered = true;

          Shiny.addCustomMessageHandler("save_auth_session", function(msg) {
            if (msg.refresh_token) localStorage.setItem("catrack_refresh_token", msg.refresh_token);
            if (msg.email)         localStorage.setItem("catrack_email",         msg.email);
          });
          Shiny.addCustomMessageHandler("clear_auth_session", function(msg) {
            localStorage.removeItem("catrack_refresh_token");
            localStorage.removeItem("catrack_email");
            localStorage.removeItem("catrack_last_page");
            localStorage.removeItem("catrack_last_workout_id");
          });
          Shiny.addCustomMessageHandler("save_last_view", function(msg) {
            if (msg.page)        localStorage.setItem("catrack_last_page",        msg.page);
            else                 localStorage.removeItem("catrack_last_page");
            if (msg.workout_id)  localStorage.setItem("catrack_last_workout_id",  msg.workout_id);
            else                 localStorage.removeItem("catrack_last_workout_id");
          });
          // Server-driven input trigger — used to deep-link the user
          // back into an in-progress workout after a session restore.
          Shiny.addCustomMessageHandler("trigger_input", function(msg) {
            if (!msg || !msg.name) return;
            Shiny.setInputValue(msg.name, msg.value, {priority:"event"});
          });

          // ── Username sign-in (multi-user) ──
          // Submit the typed username to the server; the server confirms and
          // then tells us to remember it (ct_store_username) so typos are not saved.
          window.ctSubmitUsername = function() {
            var el = document.getElementById("username_input");
            var u  = el ? el.value.trim().toLowerCase() : "";
            if (!u) return;
            Shiny.setInputValue("do_username_login", u + "|" + Date.now(), {priority:"event"});
          };
          Shiny.addCustomMessageHandler("ct_store_username", function(msg) {
            if (msg && msg.username) { try { localStorage.setItem("catrack_username", msg.username); } catch(e){} }
          });
          Shiny.addCustomMessageHandler("ct_clear_username", function(msg) {
            try { localStorage.removeItem("catrack_username"); } catch(e){}
          });
        }

        // ── Offline / disconnect banner ──────────────────────────
        // Shown when the browser loses network OR Shiny disconnects
        // from the R server. Without this the app silently freezes
        // and the user has no signal that anything is wrong.
        if (!document.getElementById("catrack-offline-banner")) {
          var banner = document.createElement("div");
          banner.id = "catrack-offline-banner";
          banner.style.cssText = "position:fixed;top:0;left:0;right:0;" +
            "background:#854F0B;color:#ffe9c0;padding:8px 12px;" +
            "font-size:12px;text-align:center;z-index:9999;" +
            "display:none;font-family:system-ui,sans-serif;" +
            "box-shadow:0 2px 8px rgba(0,0,0,0.4);";
          banner.innerText = "⚠  You are offline — changes will sync when reconnected.";
          document.body && document.body.appendChild(banner);

          function showBanner(msg) {
            if (!banner) return;
            if (msg) banner.innerText = msg;
            banner.style.display = "block";
          }
          function hideBanner() {
            if (banner) banner.style.display = "none";
          }
          window.addEventListener("online",  hideBanner);
          window.addEventListener("offline", function() {
            showBanner("⚠  You are offline — changes will sync when reconnected.");
          });
          // Disconnect self-heal: reconnect briefly, then reload + restore.
          // The default Shiny disconnect overlay dims and freezes the screen
          // with no way back once Posit has dropped the session (the top
          // usability complaint). We suppress it and drive our own recovery:
          // show a clear Reconnecting screen, give Shiny auto-reconnect a
          // short grace period, then reload — which restores the session AND
          // the open workout from localStorage, so no manual re-login.
          if (!document.getElementById("catrack-hide-shiny-overlay")) {
            var _st = document.createElement("style");
            _st.id = "catrack-hide-shiny-overlay";
            _st.textContent = "#shiny-disconnected-overlay{display:none !important;}" +
              "@keyframes ctspin{to{transform:rotate(360deg)}}";
            document.head.appendChild(_st);
          }
          var _catrackReconnectTimer = null;
          var _catrackDisconnected   = false;
          function catrackShowReconnect() {
            var ov = document.getElementById("catrack-reconnect-overlay");
            if (!ov) {
              ov = document.createElement("div");
              ov.id = "catrack-reconnect-overlay";
              ov.style.cssText = "position:fixed;inset:0;z-index:10000;" +
                "background:rgba(12,12,12,0.94);display:flex;flex-direction:column;" +
                "align-items:center;justify-content:center;gap:14px;color:#f0f0f0;" +
                "font-family:system-ui,sans-serif;text-align:center;padding:24px;";
              var sp = document.createElement("div");
              sp.style.cssText = "width:34px;height:34px;border:3px solid #333;" +
                "border-top-color:#1D9E75;border-radius:50%;" +
                "animation:ctspin 0.9s linear infinite;";
              var t1 = document.createElement("div");
              t1.style.cssText = "font-size:15px;font-weight:700;";
              t1.textContent = "Reconnecting…";
              var t2 = document.createElement("div");
              t2.style.cssText = "font-size:12px;color:#aaa;max-width:270px;line-height:1.4;";
              t2.textContent = "Your session and workout are saved — this restores automatically.";
              var btn = document.createElement("button");
              btn.textContent = "Resume now";
              btn.style.cssText = "margin-top:6px;background:#1D9E75;color:#fff;border:none;" +
                "border-radius:10px;padding:11px 20px;font-size:14px;font-weight:700;cursor:pointer;";
              btn.addEventListener("click", function(){ location.reload(); });
              ov.appendChild(sp); ov.appendChild(t1); ov.appendChild(t2); ov.appendChild(btn);
              document.body.appendChild(ov);
            }
            ov.style.display = "flex";
          }
          function catrackHideReconnect() {
            var ov = document.getElementById("catrack-reconnect-overlay");
            if (ov) ov.style.display = "none";
          }
          // Remove notifications Shiny re-flushes from its buffer when it
          // resumes the SAME session on reconnect — otherwise every popup from
          // before the drop (swaps, PRs, saves) reappears at once "as if new".
          function catrackClearNotifications() {
            var np = document.getElementById("shiny-notification-panel");
            if (np) np.innerHTML = "";
          }
          document.addEventListener("shiny:disconnected", function() {
            _catrackDisconnected = true;
            showBanner("⟳  Reconnecting…");
            catrackShowReconnect();
            if (_catrackReconnectTimer) clearTimeout(_catrackReconnectTimer);
            // Short grace for a transient blip to self-recover, then reload. A
            // clean reload + kiosk auto-login returns you to the workout with
            // your logged sets, and (being a fresh page) shows no stale popups.
            _catrackReconnectTimer = setTimeout(function(){ location.reload(); }, 3500);
          });
          document.addEventListener("shiny:connected", function() {
            if (_catrackReconnectTimer) {
              clearTimeout(_catrackReconnectTimer); _catrackReconnectTimer = null;
            }
            // On a genuine reconnect (not the first connect) drop replayed popups.
            if (_catrackDisconnected) setTimeout(catrackClearNotifications, 300);
            _catrackDisconnected = false;
            catrackHideReconnect();
            hideBanner();
          });
          // Returning to the app after it was backgrounded (screen lock / app
          // switch): the OS pauses timers, so the keep-alive heartbeat stops and
          // Posit drops the idle socket. On return, ping immediately; and if the
          // socket already died, recover right away instead of leaving a frozen
          // screen the user has to fight with.
          document.addEventListener("visibilitychange", function() {
            if (document.visibilityState !== "visible") return;
            try {
              if (window.Shiny && Shiny.setInputValue)
                Shiny.setInputValue("client_heartbeat", Date.now(), {priority:"event"});
            } catch (e) {}
            // Recover immediately if the socket died while backgrounded, rather
            // than waiting out the disconnect grace timer.
            var dead = _catrackDisconnected;
            try {
              var s = window.Shiny && Shiny.shinyapp && Shiny.shinyapp.$socket;
              if (s && typeof s.readyState === "number" && s.readyState > 1) dead = true;
            } catch (e) {}
            if (dead) { catrackShowReconnect(); location.reload(); }
          });
          if (!navigator.onLine) showBanner();
        }

        // ── Back-button / swipe-back guard ────────────────────────
        // Without this the OS back gesture navigates the browser away and
        // closes the PWA (very easy to trigger by accident, especially on
        // the dim reconnect screen). We trap back navigation and route it
        // INSIDE the app instead: a sub-page (workout, progress, profile,
        // etc.) goes back to the dashboard; the dashboard stays put so the
        // app never closes from an accidental swipe.
        if (!window._catrackBackGuard) {
          window._catrackBackGuard = true;
          // Keep a sentinel history entry to absorb the gesture. Re-arm it on
          // every pop AND every time the app is shown, so a back/swipe can NEVER
          // reach the entry that would exit the app — no matter which page or
          // how fast you swipe.
          var ctArm = function () {
            try { history.pushState({ctBack: Date.now()}, ""); } catch (e) {}
          };
          ctArm();
          window.addEventListener("popstate", function () {
            ctArm();  // immediately re-assert so back can never leave the app
            var page = "";
            try { page = localStorage.getItem("catrack_last_page") || ""; } catch (e) {}
            // Anything that is not the dashboard goes back to the program page
            // (dashboard). Harmless no-op if we are already there.
            if (page !== "dashboard" && page !== "login" && page !== "onboarding" &&
                window.Shiny && Shiny.setInputValue) {
              Shiny.setInputValue("nav_tab", "dashboard", {priority: "event"});
            }
          });
          // Re-arm after returning from background (a reload/gesture may have
          // consumed the sentinel while the tab was hidden).
          document.addEventListener("visibilitychange", function () {
            if (document.visibilityState === "visible") ctArm();
          });
        }
      })();
    '))
}

# Brief splash while the kiosk auto-login runs at startup.
loading_page_ui <- function() {
  div(class = "ct-onboard-step",
      style = "min-height:70vh; display:flex; flex-direction:column;
               align-items:center; justify-content:center; gap:16px;",
      div(class = "ct-logo-wrap", catrack_logo_svg("full")),
      tags$div(style = paste0(
        "width:30px; height:30px; border:3px solid #222; border-top-color:#1D9E75;",
        "border-radius:50%; animation:ctspin 0.9s linear infinite;")),
      div(style = "font-size:12px; color:#555;", "Loading your training…"),
      tags$style(HTML("@keyframes ctspin{to{transform:rotate(360deg)}}"))
  )
}

# Primary sign-in screen: username only (no password). The username maps to a
# hidden Supabase account (CATRACK_USERS) so RLS still applies. The field is
# pre-filled from the remembered username; window.ctSubmitUsername (defined in
# catrack_runtime_js) sends it to the server. See server.R do_username_login.
username_login_ui <- function() {
  div(class = "ct-onboard-step",
      div(class = "ct-logo-wrap", catrack_logo_svg("full")),
      div(class = "ct-tagline", "Science-based training. Built around you."),
      div(class = "ct-auth-card",
          h5("Sign in", style = "font-weight:700; margin-bottom:6px;"),
          div(style = "font-size:12px; color:#888; margin-bottom:16px;",
              "Enter your username to continue."),
          tags$input(id = "username_input", type = "text", class = "form-control",
                     autocomplete = "username", autocapitalize = "none",
                     spellcheck = "false", placeholder = "username",
                     onkeydown = "if(event.key==='Enter'){event.preventDefault();window.ctSubmitUsername&&window.ctSubmitUsername();}"),
          uiOutput("auth_error"),
          tags$button("Continue", class = "ct-btn-primary", style = "margin-top:12px;",
                      onclick = "window.ctSubmitUsername&&window.ctSubmitUsername()"),
          # Pre-fill the remembered username on render (best-effort).
          tags$script(HTML(paste0(
            "(function(){try{var el=document.getElementById('username_input');",
            "if(el){var u=localStorage.getItem('catrack_username')||'';if(u)el.value=u;el.focus();}}catch(e){}})()")))
      )
  )
}

onboarding_page_ui <- function(step, values = list()) {
  n_steps <- 5
  dots <- lapply(1:n_steps, function(i)
    div(class = paste("ct-step-dot",
                      if (i < step) "done" else if (i == step) "active" else "")))
  
  step_content <- switch(as.character(step),
                         "1" = tagList(
                           div(class = "ct-step-title", "What's your goal?"),
                           div(class = "ct-step-sub",
                               "This shapes your rep ranges, exercises, and volume for the whole 12-week block."),
                           div(class = "ct-goal-grid",
                               lapply(names(GOALS), function(g) {
                                 info   <- GOALS[[g]]
                                 is_sel <- isTRUE(values$goal == g)
                                 div(class = paste("ct-goal-card", if (is_sel) "selected"),
                                     onclick = sprintf("Shiny.setInputValue('select_goal','%s',{priority:'event'})", g),
                                     div(class = "ct-goal-icon",  info$icon),
                                     div(class = "ct-goal-label", gsub("^.+ ", "", info$label)),
                                     div(class = "ct-goal-desc",  info$desc))
                               })
                           )
                         ),
                         "2" = tagList(
                           div(class = "ct-step-title", "How experienced are you?"),
                           div(class = "ct-step-sub", "This adjusts volume, loading, and progression speed."),
                           div(style = "display:flex; flex-direction:column; gap:8px;",
                               lapply(names(DIFFICULTY_OPTIONS), function(label) {
                                 val    <- DIFFICULTY_OPTIONS[[label]]
                                 is_sel <- isTRUE(values$difficulty == val)
                                 div(class = paste("ct-session-card", if (is_sel) "today" else "future"),
                                     style = "cursor:pointer;",
                                     onclick = sprintf(
                                       "Shiny.setInputValue('select_difficulty','%s',{priority:'event'})", val),
                                     div(class = "ct-sess-type", style = "font-size:14px;",
                                         switch(val, beginner="🌱 Beginner",
                                                intermediate="🔥 Intermediate", advanced="⚡ Advanced")),
                                     div(class = "ct-sess-date", style = "margin-top:4px;", label))
                               })
                           ),
                           # ── Conditional: pull-up baseline (only for pull_up goal) ──
                           if (isTRUE(values$goal == "pull_up")) {
                             pu_baseline <- as.integer(values$pullup_baseline %||% 0L)
                             pu_buckets <- list(
                               list(val = 0L, label = "Zero",     sub = "Can't do one yet"),
                               list(val = 1L, label = "1",        sub = "Working on it"),
                               list(val = 3L, label = "2–3",      sub = "Getting there"),
                               list(val = 6L, label = "4–7",      sub = "Solid"),
                               list(val = 10L, label = "8+",      sub = "Advanced")
                             )
                             tagList(
                               div(class = "ct-section-title", style = "margin-top:18px;",
                                   "How many strict pull-ups can you do?"),
                               div(style = "font-size:11px; color:#555; margin-bottom:8px;",
                                   "Block A will start with band-assisted or eccentric work if you're under 3."),
                               div(style = "display:grid; grid-template-columns:1fr 1fr; gap:6px;",
                                   lapply(pu_buckets, function(b) {
                                     is_sel <- isTRUE(pu_baseline == b$val)
                                     div(class = paste("ct-goal-card", if (is_sel) "selected"),
                                         style = "padding:10px 8px;",
                                         onclick = sprintf(
                                           "Shiny.setInputValue('select_pullup_baseline',%d,{priority:'event'})", b$val),
                                         div(class = "ct-goal-label", b$label),
                                         div(class = "ct-goal-desc",  b$sub))
                                   })
                               )
                             )
                           }
                         ),
                         "3" = tagList(
                           div(class = "ct-step-title", "How often and how?"),
                           div(class = "ct-step-sub", "Choose your weekly frequency, session length, and split."),
                           div(class = "ct-section-title", "Sessions per week"),
                           div(style = "display:flex; gap:8px; margin-bottom:16px;",
                               lapply(names(FREQUENCY_OPTIONS), function(label) {
                                 val    <- as.integer(FREQUENCY_OPTIONS[[label]])
                                 is_sel <- isTRUE(as.integer(values$sessions_per_week) == val)
                                 div(class = paste("ct-session-card", if (is_sel) "today" else "future"),
                                     style = "cursor:pointer; text-align:center; padding:14px;",
                                     onclick = sprintf(
                                       "Shiny.setInputValue('select_frequency',%d,{priority:'event'})", val),
                                     div(class = "ct-sess-type", style = "font-size:22px;", val),
                                     div(class = "ct-sess-date", "days/week"))
                               })
                           ),
                           div(class = "ct-section-title", "Session length"),
                           div(style = "display:flex; gap:8px; margin-bottom:16px;",
                               lapply(names(SESSION_LENGTH_OPTIONS), function(label) {
                                 val    <- as.integer(SESSION_LENGTH_OPTIONS[[label]])
                                 is_sel <- isTRUE(as.integer(values$session_length_minutes %||% 45L) == val)
                                 sub    <- strsplit(label, " — ")[[1]][2]
                                 div(class = paste("ct-session-card", if (is_sel) "today" else "future"),
                                     style = "cursor:pointer; text-align:center; padding:14px;",
                                     onclick = sprintf(
                                       "Shiny.setInputValue('select_session_length',%d,{priority:'event'})", val),
                                     div(class = "ct-sess-type", style = "font-size:18px;", paste0(val, " min")),
                                     div(class = "ct-sess-date", sub %||% ""))
                               })
                           ),
                           div(class = "ct-section-title", "Split style"),
                           # Running support is full-body only — the split choice
                           # is fixed (concurrent-training evidence), so show a note
                           # instead of the selector for that goal.
                           if (isTRUE(values$goal == "running_support"))
                             div(class = "ct-session-card today", style = "cursor:default;",
                                 div(class = "ct-sess-type", "Full Body (fixed)"),
                                 div(class = "ct-sess-date",
                                     "Running support runs a low-volume, legs-biased full-body plan every session — no split to choose."))
                           else
                           tagList(
                           div(style = "display:flex; flex-direction:column; gap:8px;",
                               lapply(names(SPLIT_OPTIONS), function(label) {
                                 val    <- SPLIT_OPTIONS[[label]]
                                 is_sel <- isTRUE(values$split_style == val)
                                 div(class = paste("ct-session-card", if (is_sel) "today" else "future"),
                                     style = "cursor:pointer;",
                                     onclick = sprintf(
                                       "Shiny.setInputValue('select_split','%s',{priority:'event'})", val),
                                     div(class = "ct-sess-type", label),
                                     div(class = "ct-sess-date", switch(val,
                                                                        full_body      = "Every session hits all major muscle groups",
                                                                        push_pull_legs = "Separate pushing, pulling, and leg days",
                                                                        upper_lower    = "Alternate upper and lower body days")))
                               })
                           ),
                           # Push/Pull/Legs and Upper/Lower need 3+ days to
                           # split cleanly; at 2x/week the generator runs two
                           # full-body sessions (lower- / upper-focused). Say so
                           # instead of silently substituting.
                           if (isTRUE(as.integer(values$sessions_per_week) == 2L) &&
                               isTRUE(values$split_style %in% c("push_pull_legs", "upper_lower")))
                             div(class = "ct-coaching-tip", style = "margin-top:8px;",
                                 "At 2 days/week this runs as two full-body sessions (lower-focus + upper-focus) so every muscle still gets trained.")
                           )
                         ),
                         "4" = tagList(
                           div(class = "ct-step-title", "What equipment do you have?"),
                           div(class = "ct-step-sub",
                               "Only exercises you can actually do will be prescribed."),
                           div(style = "text-align:right; margin-bottom:8px;",
                               tags$a("Select all", href="#",
                                      onclick="Shiny.setInputValue('equip_select_all',Math.random(),{priority:'event'})"),
                               " · ",
                               tags$a("Clear", href="#",
                                      onclick="Shiny.setInputValue('equip_clear_all',Math.random(),{priority:'event'})")
                           ),
                           lapply(names(EQUIPMENT_CATEGORIES), function(cat_name) {
                             cat_items <- EQUIPMENT_CATEGORIES[[cat_name]]
                             tagList(
                               div(class = "ct-equip-category", cat_name),
                               div(class = "ct-equip-grid",
                                   lapply(names(cat_items), function(equip_id) {
                                     is_sel <- equip_id %in% (values$equipment %||% character(0))
                                     div(class = paste("ct-equip-item", if (is_sel) "selected"),
                                         onclick = sprintf(
                                           "Shiny.setInputValue('toggle_equip','%s',{priority:'event'})", equip_id),
                                         div(class = "ct-equip-check", if (is_sel) "✓" else ""),
                                         cat_items[[equip_id]])
                                   })
                               )
                             )
                           })
                         ),
                         "5" = tagList(
                           div(class = "ct-step-title", "You're all set!"),
                           div(class = "ct-step-sub", "Here's your plan. We'll generate your 12-week program now."),
                           textInput("display_name", "Your name (used in your program names)",
                                     value = values$display_name %||% "", placeholder = "e.g. Cat"),
                           div(class = "ct-session-card future", style = "margin:12px 0;",
                               div(style = "display:grid; grid-template-columns:1fr 1fr; gap:12px;",
                                   div(div(class="ct-sess-label","GOAL"),
                                       div(class="ct-sess-type", GOALS[[values$goal %||% "hypertrophy"]]$label)),
                                   div(div(class="ct-sess-label","LEVEL"),
                                       div(class="ct-sess-type",
                                           tools::toTitleCase(values$difficulty %||% "intermediate"))),
                                   div(div(class="ct-sess-label","FREQUENCY"),
                                       div(class="ct-sess-type", paste0(values$sessions_per_week %||% 3,"x / week"))),
                                   div(div(class="ct-sess-label","SESSION LENGTH"),
                                       div(class="ct-sess-type",
                                           paste0(values$session_length_minutes %||% 45L, " min"))),
                                   div(div(class="ct-sess-label","SPLIT"),
                                       div(class="ct-sess-type",
                                           names(SPLIT_OPTIONS)[
                                             SPLIT_OPTIONS == (values$split_style %||% "full_body")])),
                                   div(div(class="ct-sess-label","EQUIPMENT"),
                                       div(class="ct-sess-type",
                                           paste0(length(values$equipment %||% character(0)), " items"))),
                                   if (isTRUE(values$goal == "pull_up"))
                                     div(div(class="ct-sess-label","PULL-UP BASELINE"),
                                         div(class="ct-sess-type",
                                             paste0(as.integer(values$pullup_baseline %||% 0L), " strict"))),
                                   div(div(class="ct-sess-label","BLOCK"),
                                       div(class="ct-sess-type","12 weeks · Block 1"))
                               )
                           ),
                           div(style = "text-align:center; margin-top:10px;",
                               methodology_info_link("How is this built? →")),
                           uiOutput("onboard_generate_msg")
                         )
  )
  
  back_btn <- if (step > 1)
    tags$button("← Back", class = "ct-btn-secondary ct-btn-sm",
                onclick = "Shiny.setInputValue('onboard_back',Math.random(),{priority:'event'})")
  else div()
  
  next_label <- if (step < n_steps) "Continue →" else "Generate My Program 🚀"
  next_btn   <- tags$button(next_label, class = "ct-btn-primary",
                            onclick = "Shiny.setInputValue('onboard_next',Math.random(),{priority:'event'})")
  
  div(class = "ct-onboard-step",
      div(class = "ct-step-indicator", dots),
      step_content,
      br(),
      div(style = "display:flex; gap:8px; align-items:center;",
          back_btn, div(style="flex:1;", next_btn))
  )
}

dashboard_page_ui <- function(program, workouts, current_date = Sys.Date()) {
  if (is.null(program)) {
    return(div(style = "text-align:center; padding:60px 20px; color:#555;",
               div(style="font-size:40px;", "🏋️"),
               div(style="font-size:16px; margin-top:12px;", "No active program found."),
               tags$button("Create Program", class="ct-btn-primary",
                           onclick="Shiny.setInputValue('go_onboarding',1,{priority:'event'})")))
  }
  
  n_weeks      <- program$total_weeks
  completed    <- if (!is.null(workouts) && "completed_at" %in% names(workouts)) {
    sum(sapply(workouts$completed_at, function(x) {
      isTRUE(!is.null(x) && !is.na(x) && nchar(as.character(x)) > 5)
    }))
  } else 0L
  total_wo     <- if (!is.null(workouts)) nrow(workouts) else 0L
  pct          <- if (total_wo > 0) round(100 * completed / total_wo) else 0L
  # Current week tracks PROGRESS, not the calendar (see program_current_week).
  current_week <- program_current_week(program, workouts, current_date)
  dated        <- is_dated_program(program)
  goal_label   <- GOALS[[as.character(program$goal %||% "")]]$label %||%
                    tools::toTitleCase(gsub("_", " ", as.character(program$goal %||% "")))

  tagList(
    div(class = "ct-block-header",
        div(
          div(class = "ct-block-label",
              paste("Block", program$block_number, "·", goal_label, "·",
                    tools::toTitleCase(as.character(program$difficulty %||% "")))),
          div(style = "display:flex; align-items:center; gap:8px;",
              div(class = "ct-block-title", program$name),
              tags$button(
                HTML("&#9998;"),
                title = "Rename program",
                style = paste0(
                  "background:#1e1e1e; border:1px solid #2a2a2a; border-radius:50%;",
                  "width:22px; height:22px; padding:0; color:#5DCAA5;",
                  "font-size:11px; cursor:pointer; line-height:1;",
                  "display:inline-flex; align-items:center; justify-content:center;"),
                onclick = sprintf(
                  "Shiny.setInputValue('rename_program','%s',{priority:'event'})",
                  program$id)),
              methodology_info_btn("sm"))
        ),
        div(style = "text-align:right; font-size:12px; color:#888;",
            div(style="font-size:20px; font-weight:700; color:#1D9E75;", paste0(pct, "%")),
            "complete")
    ),
    div(class = "ct-progress-bar",
        div(class = "ct-progress-fill", style = sprintf("width:%d%%", pct))),
    div(style = "display:flex; justify-content:space-between;
                 font-size:11px; color:#555; margin-bottom:20px;",
        span(paste(completed, "sessions done")),
        span(paste0("Week ", current_week, " of ", n_weeks,
                    if (dated) paste0(" · ", dated_week_tag(program, current_week)) else ""))
    ),
    if (dated && !is.na(dated_size_line(program, current_week)))
      div(style = "font-size:11px; color:#5DCAA5; margin:-14px 0 18px; text-align:right;",
          dated_size_line(program, current_week)),
    lapply(1:n_weeks, function(w) {
      week_workouts <- if (!is.null(workouts)) workouts[workouts$week_number == w, ] else NULL
      block_char    <- c("A","B","C")[min(3L, ceiling(w/4))]
      is_current    <- isTRUE(w == current_week)
      week_label    <- if (!dated) sprintf("WEEK %d — BLOCK %s", w, block_char)
        else if (dated_is_light_week(w, program))
          sprintf("WEEK %d — LIGHT PHASE · %s", w, dated_week_tag(program, w))
        else sprintf("WEEK %d — BLOCK %s · %s", w, dated_block_letter(w, program),
                     dated_week_tag(program, w))

      div(class = "ct-week-row",
          div(class = paste("ct-week-label", if (is_current) "current"),
              week_label),
          div(class = "ct-sessions-row",
              if (!is.null(week_workouts) && nrow(week_workouts) > 0) {
                lapply(seq_len(nrow(week_workouts)), function(s) {
                  wo      <- week_workouts[s, ]
                  # Week-based (not day-based): sessions stay fully
                  # actionable — do or skip — any time, even if they bleed
                  # into a later week. No per-day date labels or "missed"
                  # gating that used to block skipping a late session.
                  completed_val <- tryCatch(wo$completed_at, error = \(e) NA)
                  is_done <- isTRUE(
                    !is.null(completed_val) &&
                      length(completed_val) > 0 &&
                      !is.na(completed_val) &&
                      nchar(as.character(completed_val)) > 5
                  )
                  is_skipped <- isTRUE(tryCatch(
                    as.logical(wo$is_skipped), error = \(e) FALSE))

                  card_class <- paste("ct-session-card",
                                      if (is_done) "completed"
                                      else if (!is_skipped && is_current) "today"
                                      else "future")

                  div(class = card_class,
                      onclick = if (!is_done) sprintf(
                        "Shiny.setInputValue('open_preview','%s',{priority:'event'})",
                        wo$id) else NULL,
                      div(style="display:flex;justify-content:space-between;align-items:flex-start;",
                          div(div(class="ct-sess-label", paste0("SESSION ", wo$session_number)),
                              div(class="ct-sess-type",  wo$session_label)),
                          if (is_done) div(class="ct-sess-check", "✓")
                          else if (is_skipped)
                            div(style="color:#777;font-size:10px;font-weight:700;", "SKIPPED")
                          else NULL
                      ),
                      if (is_done)
                        # Completed: view the read-only summary, OR re-open the
                        # session to fix a weight/rep you mis-logged. Editing a
                        # finished workout opens it in review mode (inputs stay
                        # editable; changes save immediately).
                        div(style="margin-top:6px; display:flex; gap:16px; align-items:center;",
                          tags$button("View Summary",
                            style=paste0("font-size:11px;color:#1D9E75;",
                                         "background:none;border:none;cursor:pointer;padding:0;",
                                         "text-decoration:underline;font-weight:600;"),
                            onclick=sprintf(
                              "Shiny.setInputValue('view_summary','%s',{priority:'event'});event.stopPropagation();",
                              wo$id)),
                          tags$button("Edit",
                            style=paste0("font-size:11px;color:#5DCAA5;",
                                         "background:none;border:none;cursor:pointer;padding:0;",
                                         "text-decoration:underline;font-weight:600;"),
                            onclick=sprintf(
                              "Shiny.setInputValue('start_from_preview','%s',{priority:'event'});event.stopPropagation();",
                              wo$id)))
                      else if (!is_skipped)
                        # Skip is available for ANY incomplete session now,
                        # regardless of how many days have passed.
                        div(style="margin-top:5px;",
                            tags$button("Skip",
                                        style="font-size:10px;color:#555;background:none;border:none;
                             cursor:pointer;padding:0;text-decoration:underline;",
                                        # Only the id goes to JS — the label is
                                        # looked up server-side, so a quote in a
                                        # session name can't break the handler.
                                        onclick=sprintf(
                                          "Shiny.setInputValue('skip_workout_prompt','%s',{priority:'event'});event.stopPropagation();",
                                          wo$id)))
                      else NULL
                  )
                })
              } else {
                div(style="color:#333;font-size:12px;padding:10px;", "No sessions")
              }
          )
      )
    })
  )
}

# ── Bottom navigation (SVG icons) ────────────────────────────
nav_icon_program  <- '<svg style="width:22px;height:22px;" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.6" stroke-linecap="round" stroke-linejoin="round"><rect x="3" y="4" width="18" height="18" rx="2"/><line x1="16" y1="2" x2="16" y2="6"/><line x1="8" y1="2" x2="8" y2="6"/><line x1="3" y1="10" x2="21" y2="10"/><rect x="7" y="14" width="3" height="3" rx="0.5"/></svg>'
nav_icon_progress <- '<svg style="width:22px;height:22px;" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.6" stroke-linecap="round" stroke-linejoin="round"><polyline points="22 12 18 12 15 21 9 3 6 12 2 12"/></svg>'
nav_icon_profile  <- '<svg style="width:22px;height:22px;" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.6" stroke-linecap="round" stroke-linejoin="round"><circle cx="12" cy="8" r="4"/><path d="M4 20c0-4 3.6-7 8-7s8 3 8 7"/></svg>'

bottom_nav_ui <- function(active = "dashboard") {
  nav_item <- function(id, icon_svg, label) {
    is_active <- identical(as.character(active %||% ""), id)
    tags$button(
      class   = trimws(paste("ct-nav-btn", if (is_active) "active" else "")),
      onclick = sprintf("Shiny.setInputValue('nav_tab','%s',{priority:'event'})", id),
      HTML(icon_svg),
      label
    )
  }
  div(class = "ct-bottom-nav",
      nav_item("dashboard", nav_icon_program,  "Program"),
      nav_item("progress",  nav_icon_progress, "Progress"),
      nav_item("profile",   nav_icon_profile,  "Profile")
  )
}
