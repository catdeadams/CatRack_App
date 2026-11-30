# ============================================================
# dev_checks.R — CatRack offline sanity checks (NOT deployed)
#
#   Rscript dev_checks.R            # pure-function checks only
#   Rscript dev_checks.R --live     # + read-only generator dry run (needs .Renviron)
#
# Never writes to the database. The app never sources this file.
# ============================================================
if (file.exists(".Renviron")) readRenviron(".Renviron")
suppressPackageStartupMessages(source("global.R"))

pass <- 0L; fail <- 0L
check <- function(desc, ok) {
  if (isTRUE(ok)) { pass <<- pass + 1L; cat("  ok   ", desc, "\n") }
  else            { fail <<- fail + 1L; cat("  FAIL ", desc, "\n") }
}

cat("\n── JSON encoding (blank fields must be null, not {}) ──\n")
j <- as.character(.sb_json(list(list(w = NULL, r = 5L, n = NULL))))
check("NULL -> null", grepl('"w":null', j) && grepl('"n":null', j) && !grepl("\\{\\}", j))

cat("\n── Week helpers ──\n")
check("block_bounds(6) == 5..8", identical(block_bounds(6), c(5L, 8L)))
check("block_bounds(12) == 9..12", identical(block_bounds(12), c(9L, 12L)))
check("deload weeks 4/8/12", identical(is_deload_week(c(3, 4, 8, 9, 12, NA)),
                                       c(FALSE, TRUE, TRUE, FALSE, TRUE, FALSE)))
prog <- list(id = "x", total_weeks = 12L, start_date = as.character(Sys.Date() - 60))
wk <- data.frame(id = 1:6, week_number = c(1, 1, 2, 2, 3, 3),
                 completed_at = c("2026-01-01T10:00:00", "2026-01-02T10:00:00",
                                  "2026-01-05T10:00:00", NA, NA, NA),
                 is_skipped = c(FALSE, FALSE, FALSE, TRUE, FALSE, FALSE))
check("progress week skips done + skipped", program_current_week(prog, wk) == 3L)
check("calendar fallback w/o workouts", program_current_week(prog, NULL) == 9L)

cat("\n── Time handling ──\n")
check("parse_utc strips offset", format(parse_utc("2026-09-17T01:30:00.123+00:00"),
                                        "%H:%M", tz = "UTC") == "01:30")
check("evening UTC set is the previous local day",
      local_date("2026-09-17T01:30:00+00:00") == as.Date("2026-09-16"))
check("utc_now ends with Z", grepl("Z$", utc_now()))

cat("\n── Weight suggestion ──\n")
last <- data.frame(weight_lbs = 200, reps_completed = 8, rpe_actual = 7)
s_rpe   <- suggest_weight(last, 8, 2)
s_norpe <- suggest_weight(transform(last, rpe_actual = NA), 8, 2)
check("RPE-adjusted e1RM suggests more than failure-assumed",
      !is.na(s_rpe) && s_rpe > s_norpe)
check("deload ~40% lighter", suggest_weight(last, 8, 4) < 0.7 * s_rpe)
check("carry / isometric get no suggestion",
      is.na(suggest_weight(last, 30, 2, "carry")) && is.na(suggest_weight(last, 30, 2, "isometric")))
check("rounded to 2.5", s_rpe %% 2.5 == 0)

cat("\n── Set types / misc ──\n")
check("is_rep_based", identical(is_rep_based(c("working", "drop_set", "carry", NA)),
                                c(TRUE, TRUE, FALSE, TRUE)))
check("custom program protected", is_custom_program(list(id = PROTECTED_PROGRAM_IDS[1])))
check("normal program not protected", !is_custom_program(list(id = "abc")))
we <- jsonlite::fromJSON('[{"id":"w1","set_type":"working","exercises":{"id":"e1","name":"Back Squat"}}]')
check("exercise name from nested embed", identical(.we_exercise_name(we[1, ]), "Back Squat"))
check("swap patch: plain -> carry",
      identical(swap_patch_for(data.frame(name = "Farmer's Carry", category = "carry",
                                          movement_pattern = "locomotion"), "working")$set_type, "carry"))
check("swap patch: carry -> lift resets to reps",
      identical(swap_patch_for(data.frame(name = "Goblet Squat", category = "squat",
                                          movement_pattern = "squat",
                                          default_rep_range_low = 8L,
                                          default_rep_range_high = 12L), "carry")$set_type, "working"))

cat("\n── Dated programs (due_date set) ──\n")
dp <- list(id = "d", due_date = "2027-06-02", total_weeks = 26L, start_date = "2026-12-07",
           block_number = 1L)
np <- list(id = "n", total_weeks = 12L, start_date = "2026-12-07")
check("gate: due_date -> dated, none -> not", is_dated_program(dp) && !is_dated_program(np) &&
        !is_dated_program(list(id = "x", due_date = NA)) && !is_dated_program(NULL))
check("week 1 is 14w, week 13 is 26w, week 25 is 38w",
      identical(c(dated_week_tag(dp, 1), dated_week_tag(dp, 13), dated_week_tag(dp, 25)),
                c("14w", "26w", "38w")))
check("undated program has no week tag", is.na(dated_week_tag(np, 1)))
check("baby size labels", grepl("guinea pig", dated_size_line(dp, 13)) &&
        grepl("deck of cards", dated_size_line(dp, 1)))
check("block letters A..F then LIGHT PHASE",
      identical(vapply(c(1, 5, 13, 24, 25, 26), \(w) dated_block_letter(w, dp), ""),
                c("A", "B", "D", "F", "LIGHT PHASE", "LIGHT PHASE")) && dated_n_blocks(dp) == "F")
check("dated block_bounds: wk 14 -> 13..16, wk 24 -> 21..24, wk 25 -> 25..26",
      identical(block_bounds(14, dp), c(13L, 16L)) && identical(block_bounds(24, dp), c(21L, 24L)) &&
        identical(block_bounds(25, dp), c(25L, 26L)))
check("undated block_bounds unchanged (14 clamps to 9..12)",
      identical(block_bounds(14), c(9L, 12L)) && identical(block_bounds(14, np), c(9L, 12L)))
check("deload banner weeks 4..24 only, not 25-26",
      identical(which(is_deload_week(1:26)), c(4L, 8L, 12L, 16L, 20L, 24L)))
check("dated programs are never regenerated", is_custom_program(dp) && !is_custom_program(np))

cat("\n── C3 SAFETY: dated suggestions follow the slot's RPE, never block RIR ──\n")
last <- data.frame(weight_lbs = 100, reps_completed = 10, rpe_actual = 6.5)
e1   <- estimate_1rm(100, 10 + 3.5)                      # RPE 6.5 logged = 3.5 in reserve
exp65 <- round(e1 / (1 + (10 + 3.5) / 30) / 2.5) * 2.5   # 10 reps @ 3.5 RIR
s_all <- vapply(1:26, \(w) suggest_weight(last, 10, w, "working", rpe_target = 6.5, dated = TRUE),
                numeric(1))
check("rpe_target 6.5 -> same ~3.5-RIR load in EVERY week (1-26)", all(s_all == exp65))
exp55 <- round(e1 / (1 + (10 + 4.5) / 30) / 2.5) * 2.5
check("deload slot (rpe_target 5.5) -> ~4.5 RIR, no extra 40% cut",
      suggest_weight(last, 10, 4, "working", rpe_target = 5.5, dated = TRUE) == exp55)
blockC <- suggest_weight(last, 10, 9)                    # what a 12-week program gets
check("dated week 9 is lighter than the 12-week Block C suggestion",
      s_all[9] < blockC)
check("dated: no rpe_target -> no suggestion (never guesses)",
      is.na(suggest_weight(last, 10, 5, "working", rpe_target = NA, dated = TRUE)))
check("dated: carries / holds still get no suggestion",
      is.na(suggest_weight(last, 30, 5, "timed", rpe_target = 6, dated = TRUE)))
check("undated path unchanged by the new arguments",
      identical(suggest_weight(last, 10, 9), suggest_weight(last, 10, 9, rpe_target = 6.5)))

if ("--live" %in% commandArgs(TRUE)) {
  cat("\n── LIVE (read-only): generator dry run ──\n")
  lib <- get_exercise_library(force = TRUE)
  check("exercise library loads", nrow(lib) > 50)
  eq <- c("barbell","dumbbells","squat_rack","bench","pullup_bar","cable_machine",
          "lat_pulldown_machine","leg_press_machine")
  ex <- get_eligible_exercises(eq)
  for (cfg in list(list("hypertrophy", "intermediate", 3L, "full_body"),
                   list("strength",    "beginner",     2L, "upper_lower"),
                   list("running_support", "beginner", 3L, "full_body"),
                   list("functional",  "advanced",     3L, "full_body"))) {
    rows <- build_program_rows(cfg[[1]], cfg[[2]], cfg[[3]], cfg[[4]], 45L, 0L, ex,
                               weeks = 1:12, verbose = FALSE)
    lbl <- paste(cfg[1:4], collapse = "/")
    check(sprintf("%s: %d sessions", lbl, 12L * cfg[[3]]), length(rows) == 12L * cfg[[3]])
    check(sprintf("%s: no empty sessions", lbl),
          all(vapply(rows, \(s) length(s$exercises) > 0, logical(1))))
    # Same exercise per slot across all 4 weeks of each block
    stable <- TRUE
    for (b in 0:2) for (si in seq_len(cfg[[3]])) {
      ids <- lapply(1:4, function(w) {
        s <- rows[[(b * 4 + w - 1) * cfg[[3]] + si]]
        vapply(s$exercises, \(e) e$exercise_id, "")
      })
      if (!all(vapply(ids, \(x) identical(x, ids[[1]]), logical(1)))) stable <- FALSE
    }
    check(sprintf("%s: same exercises all 4 weeks of each block", lbl), stable)
    if (cfg[[2]] == "beginner") {
      nm <- unlist(lapply(rows, \(s) s$exercise_names))
      check(sprintf("%s: no advanced progressions for a beginner", lbl),
            !any(grepl(.BEGINNER_HARD_RX, tolower(nm))))
    }
  }
}

cat(sprintf("\n%d passed, %d failed\n", pass, fail))
if (fail > 0) quit(status = 1)
