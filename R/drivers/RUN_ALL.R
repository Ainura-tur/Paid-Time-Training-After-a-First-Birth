# =============================================================================
# RUN_ALL.R runs the paper's stages on the HILDA release, in order, each in its own
# R process. It compares each stage's log with values from the verified run of
# December 2026, and it stops at the first stage that fails.
#
#   From a terminal:  Rscript RUN_ALL.R 03a 03b
#   From R:           RUN_STAGES <- c("03a", "03b"); source("RUN_ALL.R")
#
# "all" runs every stage, "fast" leaves out the slow ones, and "verify" runs the
# tables and the check of the typed numbers. run_all.R calls this script in real mode.
# =============================================================================

# Namespace protection (avoid MASS/stats masking dplyr verbs)
select    <- dplyr::select;    filter    <- dplyr::filter
mutate    <- dplyr::mutate;    slice     <- dplyr::slice
recode    <- dplyr::recode;    rename    <- dplyr::rename
summarise <- dplyr::summarise; summarize <- dplyr::summarize
arrange   <- dplyr::arrange;   count     <- dplyr::count
lag       <- dplyr::lag

ROOT <- if (nzchar(Sys.getenv("HILDA_ROOT"))) Sys.getenv("HILDA_ROOT") else getwd()
LOGS <- file.path(ROOT, "run_logs")
dir.create(LOGS, showWarnings = FALSE, recursive = TRUE)
RSCRIPT <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
if (!file.exists(RSCRIPT)) RSCRIPT <- Sys.which("Rscript")
if (!nzchar(RSCRIPT) || !file.exists(RSCRIPT))
  stop("Rscript not found at ", file.path(R.home("bin"), "Rscript"), ". Set RSCRIPT by hand.", call. = FALSE)

# ---- the stages ----------------------------------------------------------------
# id, script     the stage's name and its file.
# mins           minutes on the authors' machine.
# log            the start of the name of the log that the stage writes.
# expect         what that log must hold, as regular expressions. The name is what
#                prints when a value is not found.
# halt_on        the checks without which no later stage may run.
# pre            code that the stage's process runs before the script.
STAGES <- list(
  # The panel. The later stages build on it, so every check here stops the run.
  list(id = "loader", script = "01_build_panel.R", mins = 1, log = "^01_build_panel_",
       expect = list(
         "row count"        = "134,131",
         "parents carried"  = "81,275 -> 81,404 \\(gained 129",
         "women's groups"   = "moved out: 6,136 person-waves across 1,398 women",
         "firm size"        = "firm_size_post22 non-missing: 23,237",
         "own-child rule"   = "only sign of a child on 759 person-waves",
         "education rules"  = "copied rules reproduce the wave mutate on all 125,090",
         "the sample"       = "2,708 treated \\+ 8,194 never-treated = 10,902"),
       halt_on = c("row count", "parents carried", "women's groups", "firm size", "own-child rule",
                   "education rules", "the sample")),

  # The design stages. 03a drops the frame and the event roster that an earlier run
  # left in handoff/, so that both come from the panel on disk.
  list(id = "03a", script = "03a_design_audit.R", mins = 1, log = "^03a_design_audit_",
       pre = 'source("00_contract.R"); td_forget(); ',
       expect = list(
         "event sample"     = "68,361 person-waves, 10,902 persons",
         "rate before"      = "(?m)^ +1 +3085 +0\\.2972 +0\\.0716",
         "missingness"      = "T0b_missingness_by_group\\.csv",
         "ledger rows"      = "contributes 33 ledger rows"),
       halt_on = "event sample"),
  list(id = "03b", script = "03b_fee_descriptives.R", mins = 1, log = "^03b_fee_descriptives_",
       expect = list(
         "stacked sample"   = "114,710 person-wave-sources, 9,953 persons",
         "ledger rows"      = "contributes 15 ledger rows")),

  # The main estimates, and the checks on them.
  list(id = "master", script = "MASTER_training_y.R", mins = 9, log = "^MASTER_training_",
       expect = list(
         "main estimate"    = "(?m)^  paid-time training, employed, mothers less fathers: -0\\.0972 \\(SE 0\\.0218\\)",
         "run complete"     = "Run complete")),
  list(id = "employer_checks", script = "employer_profile_checks.R", mins = 1, log = "^employer_profile_checks_",
       expect = list(
         "rates before"     = "Own time only 0\\.019, both 0\\.053, paid time only 0\\.245",
         "same employer"    = "(?m)^ +no job change since the birth +-0\\.109[0-9]* +0\\.017")),
  # Mechanisms and the tables of Online Appendix H. The bootstrap takes most of the time.
  list(id = "05", script = "05_mechanisms.R", mins = 23, slow = TRUE, log = "^05_mechanisms_",
       pre = 'Sys.setenv(RR_BLOCKS = "all"); ',
       expect = list("main estimates" = "REPRODUCTION: 5 of 5 targets")),
  # Leave in the Wave 24 calendar. It reads the raw Wave 24 file.
  list(id = "w24", script = "w24_calendar_check.R", mins = 1, log = "^w24_calendar_check_",
       expect = list("the paper"   = "(?m)^  both numbers in the paper agree")),
  list(id = "robust", script = "robust_30_49.R", mins = 1, log = "^robust_30_49_",
       expect = list(
         "reproduces"       = "(?m)^  all full-window fits reproduce the published values\\.",
         "written"          = "(?m)^  wrote [^\\n]*robust_30_49\\.csv")),
  list(id = "06", script = "06_inference.R", mins = 9, log = "^06_inference_",
       expect = list(
         "main estimate"    = "(?m)^  REPRODUCED: the main gap",
         "wages"            = "(?m)^  REPRODUCED: the wage window",
         "written"          = "(?m)^  wrote [^\\n]*inference_summary\\.csv")),
  list(id = "07", script = "07_channels.R", mins = 24, slow = TRUE, log = "^07_channels_",
       expect = list("main estimate" = "(?m)^  REPRODUCED: the main Sun-Abraham average")),
  list(id = "sensitivity", script = "sensitivity_checks.R", mins = 2, log = "^sensitivity_checks_",
       expect = list("main estimate" = "(?m)^  REPRODUCED: the main Sun-Abraham average")),
  list(id = "four_states", script = "four_states.R", mins = 2, log = "^four_states_",
       expect = list(
         "proportional"     = "(?m)^  proportional contrast, Sun-Abraham: -0\\.272 \\(SE 0\\.158")),
  list(id = "selection", script = "employment_selection_checks.R", mins = 7, slow = TRUE,
       log = "^employment_selection_checks_",
       expect = list(
         "Table 2 counts"   = "(?m)^Table 2 counts: own-time fits 55,204, paid-less-own fits 55,204",
         "Table 3 contrast" = "(?m)^Table 3: paid time only less both, Sun-Abraham -8\\.29 \\(SE 2\\.43\\)",
         "main estimate"    = "(?m)^Post-birth average, headline:\\s+-9\\.72 ",
         "two dates"        = "(?m)^Post-birth average, paired:\\s+-10\\.05 ")),
  # HonestDiD computes the bounds on trends, which take most of this stage's time.
  list(id = "identification", script = "identification_checks.R", mins = 13, slow = TRUE,
       log = "^identification_checks_",
       expect = list(
         "main estimate"    = "(?m)^  REPRODUCED: the main Sun-Abraham average",
         "net of a trend"   = "(?m)^    average -9\\.72 \\(SE 2\\.18\\); net of the line -7\\.72 \\(SE 3\\.28\\)",
         "fixed cohorts"    = "same cohorts -11\\.31 \\(SE 2\\.07\\), births in Waves 13-21",
         "bounds on trends" = "(?m)^  paid birth seven leads: -11\\.03 \\(SE 2\\.20\\) .* breakdown 0\\.6[0-9]$")),
  # Any workplace training, hours and the cost of training. This stage and the last
  # one read the two-date estimates, which the authors run by hand (README Section 6).
  list(id = "net_participation", script = "net_participation_checks.R", mins = 120, slow = TRUE,
       log = "^net_participation_checks_",
       expect = list(
         "main estimate"    = "(?m)^  REPRODUCED: the main Sun-Abraham average",
         "own time offsets" = "own time only offsets 3\\.3 percent of the paid-time fall \\(95 percent interval -11\\.2 to 17\\.8\\)",
         "hours"            = "(?m)^  REPRODUCED reduction in the paid-time gap, dfl5, percent: \\+12\\.1218 here",
         "two dates"        = "employed at both dates, any workplace training \\(two-date bundle\\): -9\\.91 \\(SE 2\\.26\\)")),
  # The panel from Wave 7. The first run builds a second panel from the raw release;
  # later runs read that file and take 15 seconds.
  list(id = "wave7", script = "wave7_panel.R", mins = 2, slow = TRUE, log = "^wave7_panel_",
       expect = list(
         "main estimate"    = "(?m)^  REPRODUCED: the main Sun-Abraham average",
         "the paper"        = "(?m)^  ALL AGREE: every Wave 7 number in the paper")),
  list(id = "figures", script = "RUN_FIGURES_PAPER.R", mins = 1, log = "^RUN_FIGURES_PAPER_",
       expect = list(
         "Figure 1(a)"      = "(?m)^  wrote [^\\n]*ch_training_path\\.pdf",
         "Figure 1(b)"      = "(?m)^  wrote [^\\n]*selection_paths\\.pdf",
         "wage sample"      = "(?m)^  wrote [^\\n]*P4_wage_sample_selection\\.pdf",
         "paid less own"    = "(?m)^  wrote [^\\n]*SA_paid_own_contrast\\.pdf")),
  list(id = "tables", script = "paper_tables.R", mins = 1, log = "^paper_tables_",
       expect = list(
         "tables match"     = "(?m)^  gate ok: [0-9]+ fragment")),
  # The numbers that the paper types, checked against what every stage above wrote.
  list(id = "text_numbers", script = "check_text_numbers.R", mins = 1, log = "^check_text_numbers_",
       expect = list("all agree"   = "(?m)^  ALL AGREE")))
names(STAGES) <- vapply(STAGES, `[[`, "", "id")

# A name in halt_on that matches no check would never stop the run.
for (.s in STAGES) if (length(setdiff(.s$halt_on, names(.s$expect))))
  stop("halt_on of stage ", .s$id, " names a check that does not exist.", call. = FALSE)
rm(.s)

# ---- which stages ----------------------------------------------------------------
.asked <- if (exists("RUN_STAGES")) RUN_STAGES else commandArgs(trailingOnly = TRUE)
if (exists("RUN_STAGES")) rm(RUN_STAGES)
if (!length(.asked))
  stop("Name the stages, or \"all\", \"fast\" or \"verify\". The stages: ",
       paste(names(STAGES), collapse = ", "), ".", call. = FALSE)
.slow <- vapply(STAGES, function(s) isTRUE(s$slow), NA)
.want <- if (identical(.asked, "all")) names(STAGES) else
  if (identical(.asked, "fast")) names(STAGES)[!.slow] else
    if (identical(.asked, "verify")) c("tables", "text_numbers") else .asked
if (length(setdiff(.want, names(STAGES))))
  stop("unknown stage(s): ", paste(setdiff(.want, names(STAGES)), collapse = ", "), call. = FALSE)
.want <- intersect(names(STAGES), .want)

# training_ledger.csv collects the rows of 03a and 03b. When both run, 03a starts
# the file again, so that no row of an earlier run stays in it.
.reset <- all(c("03a", "03b") %in% .want)

cat(strrep("=", 70), "\nRUN_ALL  ", format(Sys.time()), "   root: ", ROOT, "\nstages: ",
    paste(.want, collapse = " -> "), "\n", strrep("=", 70), "\n", sep = "")

# ---- run them --------------------------------------------------------------------
.newest <- function(pattern) {
  f <- list.files(LOGS, pattern = pattern, full.names = TRUE)
  if (length(f)) f[which.max(file.mtime(f))] else NA_character_
}
.res <- list()
for (.st in STAGES[.want]) {
  cat(sprintf("\n[%s] %s   (about %d min)\n", .st$id, .st$script, .st$mins))
  .before <- .newest(.st$log); .t0 <- Sys.time()
  .pre <- paste(c(if (.reset && .st$id == "03a") "TD03_LEDGER_RESET <- TRUE; ", .st$pre), collapse = "")
  .console <- file.path(LOGS, sprintf("RUN_ALL_%s_console.log", .st$id))
  # Not --vanilla, which would keep the process from reading .Renviron.
  .code <- system2(RSCRIPT, c("--no-save", "--no-restore", "-e",
                              shQuote(sprintf('setwd("%s"); %ssource("%s", echo = TRUE)', ROOT, .pre, .st$script))),
                   stdout = .console, stderr = .console)
  .log <- .newest(.st$log)
  # A stage that wrote no log did not run, whatever its exit code says.
  .fresh <- !is.na(.log) && !identical(.log, .before)
  .text <- if (.fresh) paste(readLines(.log, warn = FALSE), collapse = "\n") else ""
  .lost <- names(.st$expect)[!vapply(.st$expect, grepl, NA, x = .text, perl = TRUE)]
  .status <- if (.code != 0) "ERROR" else if (!.fresh) "no new log" else
    if (length(.lost)) "CHECK FAILED" else "ok"
  cat(sprintf("      %s in %.1f min%s\n", .status, as.numeric(difftime(Sys.time(), .t0, units = "mins")),
              if (.fresh) paste0("  ->  ", basename(.log)) else ""))
  if (.status == "CHECK FAILED") cat(sprintf("      *** expected but not found: %s\n", .lost), sep = "")
  if (.status %in% c("ERROR", "no new log")) {
    cat("      last lines of the stage's console (", basename(.console), "):\n", sep = "")
    cat(paste("      |", utils::tail(readLines(.console, warn = FALSE), 15)), sep = "\n")
  }
  .res[[.st$id]] <- data.frame(stage = .st$id, status = .status, stringsAsFactors = FALSE,
                               not_found = if (.status == "ok") "" else paste(.lost, collapse = "; "))
  if (.status == "ERROR" || length(intersect(.lost, .st$halt_on))) {
    cat("      stopping: the later stages read what this one writes.\n"); break
  }
}

# ---- the summary -----------------------------------------------------------------
.out <- do.call(rbind, .res)
cat("\n", strrep("=", 70), "\nSUMMARY\n", strrep("=", 70), "\n", sep = "")
print(.out, row.names = FALSE)
utils::write.csv(.out, file.path(LOGS, paste0("RUN_ALL_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv")),
                 row.names = FALSE)
if (any(.out$status != "ok") && !identical(get0("RUN_ALL_STOP_ON_FAIL"), FALSE))
  stop("RUN_ALL did not complete cleanly. Read the check named above in the log of: ",
       paste(.out$stage[.out$status != "ok"], collapse = ", "), ".", call. = FALSE)
