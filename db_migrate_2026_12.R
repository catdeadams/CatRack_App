# ============================================================
# db_migrate_2026_12.R — CatRack: dated-program support
#
#   Rscript db_migrate_2026_12.R            # DRY RUN (default): no writes
#   Rscript db_migrate_2026_12.R --apply    # schema + seed
#
# 1. Schema (additive, idempotent; needs RPostgres + SUPABASE_DB_PASSWORD and,
#    off IPv6, the session-pooler host in CATRACK_DB_HOST / CATRACK_DB_USER):
#      programs.due_date date, programs.is_custom boolean default false,
#      programs.activate_on date,
#      workout_exercises.swap_pref_1_id / swap_pref_2_id uuid (plain ids, NO foreign
#      key: a second/third FK to exercises makes PostgREST's exercises(*) embed
#      ambiguous and breaks every session load — learned the hard way)
# 2. Seed 6 exercises (skips any name that already exists).
#
# No existing row is modified. The app never sources this file.
# ============================================================
if (file.exists(".Renviron")) readRenviron(".Renviron")
suppressPackageStartupMessages({ library(httr2); library(jsonlite) })
APPLY <- "--apply" %in% commandArgs(TRUE)
URL <- Sys.getenv("SUPABASE_URL"); KEY <- Sys.getenv("SUPABASE_SERVICE_KEY")
stopifnot("SUPABASE_URL not set" = nchar(URL) > 0, "SUPABASE_SERVICE_KEY not set" = nchar(KEY) > 0)
cat(if (APPLY) "== APPLY ==\n" else "== DRY RUN (no writes) ==\n")

# ── 1. Schema ────────────────────────────────────────────────
SCHEMA_SQL <- c(
  "ALTER TABLE public.programs ADD COLUMN IF NOT EXISTS due_date date",
  "ALTER TABLE public.programs ADD COLUMN IF NOT EXISTS is_custom boolean NOT NULL DEFAULT false",
  "ALTER TABLE public.programs ADD COLUMN IF NOT EXISTS activate_on date",
  "ALTER TABLE public.workout_exercises ADD COLUMN IF NOT EXISTS swap_pref_1_id uuid",
  "ALTER TABLE public.workout_exercises ADD COLUMN IF NOT EXISTS swap_pref_2_id uuid",
  "NOTIFY pgrst, 'reload schema'"   # PostgREST picks up the new columns now
)
cat("\nSchema SQL (one transaction):\n"); for (s in SCHEMA_SQL) cat("  ", s, ";\n", sep = "")

.libPaths(c(Sys.getenv("R_LIBS_USER"), .libPaths()))
if (requireNamespace("RPostgres", quietly = TRUE)) {
  ref  <- sub("^https://([^.]+)\\..*$", "\\1", URL)
  host <- Sys.getenv("CATRACK_DB_HOST", paste0("db.", ref, ".supabase.co"))
  user <- Sys.getenv("CATRACK_DB_USER", "postgres")
  con <- tryCatch(DBI::dbConnect(RPostgres::Postgres(), host = host, port = 5432L,
                                 dbname = "postgres", user = user,
                                 password = Sys.getenv("SUPABASE_DB_PASSWORD"),
                                 sslmode = "require", connect_timeout = 10),
                  error = function(e) { cat("\n  DB connect failed:", conditionMessage(e), "\n"); NULL })
  if (!is.null(con)) {
    have <- DBI::dbGetQuery(con, "SELECT table_name, column_name FROM information_schema.columns
      WHERE table_schema='public' AND ((table_name='programs' AND column_name IN ('due_date','is_custom','activate_on'))
      OR (table_name='workout_exercises' AND column_name IN ('swap_pref_1_id','swap_pref_2_id')))")
    cat(sprintf("\n  columns already present: %d of 5\n", nrow(have)))
    if (APPLY) {
      DBI::dbWithTransaction(con, for (s in SCHEMA_SQL) DBI::dbExecute(con, s))
      have <- DBI::dbGetQuery(con, "SELECT count(*) AS n FROM information_schema.columns
        WHERE table_schema='public' AND ((table_name='programs' AND column_name IN ('due_date','is_custom','activate_on'))
        OR (table_name='workout_exercises' AND column_name IN ('swap_pref_1_id','swap_pref_2_id')))")
      cat(sprintf("  schema applied: %s of 5 columns present\n", format(as.numeric(have$n))))
    }
    DBI::dbDisconnect(con)
  } else if (APPLY) stop("Schema not applied (no DB connection) — stopping before the seed.")
} else if (APPLY) stop("RPostgres not installed — run the SQL above in the Supabase SQL editor first.")

# ── 2. Seed exercises ────────────────────────────────────────
sb_get <- function(path) {
  r <- request(paste0(URL, "/rest/v1/", path)) |>
    req_headers(apikey = KEY, Authorization = paste("Bearer", KEY)) |>
    req_error(is_error = \(x) FALSE) |> req_perform()
  if (r$status_code != 200) stop("GET failed: HTTP ", r$status_code)
  fromJSON(resp_body_string(r), simplifyDataFrame = TRUE)
}
ex <- function(name, category, movement_pattern, primary, secondary = character(0),
               equipment = "bodyweight", is_compound = FALSE, rl = 8L, rh = 12L,
               sets = 3L, rpe = 6.5, rest = 60L, set_type = "working", note = NA_character_) {
  list(name = name, category = category, movement_pattern = movement_pattern,
       primary_muscles = I(primary), secondary_muscles = I(secondary),
       equipment_required = I(equipment), is_compound = is_compound,
       default_rep_range_low = as.integer(rl), default_rep_range_high = as.integer(rh),
       default_sets = as.integer(sets), default_rpe_target = rpe,
       rest_seconds = as.integer(rest), set_type = set_type, coaching_note = note)
}
# Muscle tags for the four prep/floor moves deliberately use their own terms
# (not the library's shared ones) so they only ever appear where chosen.
NEW_EX <- list(
  ex("Connection Breath", "core", "breathing", c("transverse_abdominis", "pelvic_floor"),
     rl = 8L, rh = 10L, sets = 1L, rpe = 5, rest = 15L,
     note = "360° breath: inhale — ribs, belly and pelvic floor expand and relax; exhale — gentle pelvic-floor lift, lower abs draw in. No breath-hold."),
  ex("Pelvic Floor Contraction", "core", "pelvic_floor", c("pelvic_floor"),
     rl = 8L, rh = 10L, sets = 2L, rpe = 5, rest = 30L,
     note = "Squeeze and lift, hold 6 s, release fully. Breathe normally. Stop if there is pain or a bearing-down feeling."),
  ex("Cat-Cow", "core", "mobility", c("spinal_erectors", "abdominals"),
     rl = 8L, rh = 10L, sets = 1L, rpe = 5, rest = 15L,
     note = "Quadruped. Move slowly with the breath."),
  ex("Thread the Needle", "core", "mobility", c("thoracic_spine"),
     rl = 6L, rh = 8L, sets = 1L, rpe = 5, rest = 15L,
     note = "Quadruped. Reach under and rotate; follow the hand with your eyes. Reps are per side."),
  ex("DB Kas Glute Bridge", "hip_thrust", "hip_extension", c("glutes"), c("hamstrings"),
     equipment = "dumbbells", rl = 10L, rh = 12L,
     note = "Dumbbell on hips, short range in the top half of the bridge, squeeze at the top. Lying on your back — swap if that feels wrong."),
  ex("Standing Cable Chest Press", "horizontal_push", "horizontal_push", c("chest"),
     c("front_delts", "triceps"), equipment = "cable_machine", is_compound = TRUE,
     rl = 8L, rh = 12L,
     note = "Split stance, handles at chest height, press forward, exhale on the press.")
)
lib <- sb_get("exercises?select=id,name")
cat("\nSeed exercises:\n")
for (row in NEW_EX) {
  exists <- tolower(row$name) %in% tolower(lib$name)
  cat(sprintf("  %-28s %-16s %-14s %-38s %s\n", row$name, row$category, row$movement_pattern,
              paste(row$primary_muscles, collapse = ","),
              if (exists) "[exists — skip]" else if (APPLY) "" else "[would insert]"))
  if (APPLY && !exists) {
    r <- request(paste0(URL, "/rest/v1/exercises")) |>
      req_headers(apikey = KEY, Authorization = paste("Bearer", KEY),
                  "Content-Type" = "application/json", Prefer = "return=minimal") |>
      req_body_raw(toJSON(row, auto_unbox = TRUE, na = "null")) |>
      req_method("POST") |> req_error(is_error = \(x) FALSE) |> req_perform()
    cat(sprintf("    -> HTTP %d%s\n", r$status_code,
                if (r$status_code %in% c(200, 201)) "" else paste(":", resp_body_string(r))))
  }
}
cat("\nDone.\n")
