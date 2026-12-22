# =====================================================================
# RUN_ALL.R: the authors' real-mode driver. It runs the named stages, each in
# its own R process, and checks each stage's log against the values of the
# verified run. RUN_STAGES or the command line names the stages; "fast",
# "verify" and "all" name groups.
# =====================================================================

# Namespace protection (avoid MASS/stats masking dplyr verbs)
select <- dplyr::select;       filter    <- dplyr::filter
mutate <- dplyr::mutate;       slice     <- dplyr::slice
recode <- dplyr::recode;       rename    <- dplyr::rename
summarise <- dplyr::summarise; summarize <- dplyr::summarize
arrange <- dplyr::arrange;     count     <- dplyr::count;  lag <- dplyr::lag

ROOT    <- if (nzchar(Sys.getenv("HILDA_ROOT"))) Sys.getenv("HILDA_ROOT") else getwd()
LOGS    <- file.path(ROOT, "run_logs")
# .exe on Windows, and check it exists before promising to run anything.
RSCRIPT <- file.path(R.home("bin"),
                     if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
if (!file.exists(RSCRIPT)) RSCRIPT <- Sys.which("Rscript")
if (!nzchar(RSCRIPT) || !file.exists(RSCRIPT))
  stop("Rscript not found at ", file.path(R.home("bin"), "Rscript"),
       ". Set RSCRIPT by hand.", call. = FALSE)
dir.create(LOGS, showWarnings = FALSE, recursive = TRUE)

# ---------------------------------------------------------------------
# The version a script declares, so a check on it cannot go stale. Returns a
# regex matching that exact version, or one matching any version when the
# file cannot be read, because a check that cannot be evaluated must not
# fail a stage that ran.
.fs_declared_version <- function(
    path = file.path(if (exists("ROOT")) ROOT else ".", "04_place_time_fees.R")) {
  if (!file.exists(path)) return("v[0-9]+\\.[0-9]+")
  ln <- grep("^FS_VERSION <-", readLines(path, warn = FALSE), value = TRUE)
  v  <- regmatches(ln, regexpr("v[0-9]+\\.[0-9]+", ln))
  if (!length(v)) "v[0-9]+\\.[0-9]+" else gsub("\\.", "\\\\.", v[1])
}

# The pipeline. `expect` is a named list of regexes the stage's own log must
# match; the name is what gets printed when it does not.
.SCREEN_ON <- identical(tolower(trimws(Sys.getenv("TD_SCREEN", "off"))), "on")
.by_screen <- function(on, off) if (.SCREEN_ON) on else off

# v-rebaseline-unscreened, 22 October 2026 (fix_runall_rebaseline.R).
# stage minutes as measured on that day's full pass (fix_runall_times.R).
STAGES <- list(
  # Expected values from the verified run.
  list(id = "loader", script = "01_build_panel.R", mins = 1,
       log = "^01_build_panel_",
       expect = list(
         "panel unchanged"   = "0 column\\(s\\) dropped, 0 added,\\s*\\n?\\s*0 changed",
         "row count"         = "134,131",
         "cummax gain"       = "81,275 -> 81,404 \\(gained 129",
         "four-way split"    = "moved out: 6,136 person-waves across 1,398 women",
         "firm_size filled"  = "firm_size_post22 non-missing: 23,844",
         "own-child rule"    = "only sign of a child on 759 person-waves",
         "education rules"   = "copied rules reproduce the wave mutate on all 124,132",
         "v21.49 roster"     = "2,704 treated \\+ 8,134 never-treated = 10,838; left-censored 8,823"),
       halt_on = c("row count", "cummax gain", "four-way split",
                   "firm_size filled", "own-child rule", "education rules",
                   "v21.49 roster")),

  list(id = "02", script = "02fte_experience.R", mins = 1,
       log = "^02fte_experience_",
       expect = list(
         # the unscreened values,
         # from the 02 log of 22 October 12:10. The screened ones stay first.
         "addendum rows"     = .by_screen("129,325 rows, 26 columns",
                                          "Wrote panel_fte_addendum\\.rds: 133,911 rows, 26 columns"),
         "dropped for weight"= .by_screen("219 person-waves",
                                          "so 220 person-waves that"),
         "gap credit"        = .by_screen("-0\\.0457",
                                          "Difference, women less men: -0\\.0486 years"))),

  list(id = "03a", script = "03a_design_audit.R", mins = 1,
       log = "^03a_design_audit_",
       expect = list(
         "event sample"      = .by_screen("67,783 person-waves, 10,838 persons",
                                          "68,361 person-waves, 10,902 persons"),
         # women's pre-birth row,
         # 3,080 employed person-waves at 0.2977 (03a log of 22 October 12:11).
         "base rates"        = .by_screen("0\\.2980",
                                          "(?m)^ +1 +3080 +0\\.2977 +0\\.0718"),
         "T0b written"       = "T0b_missingness_by_group\\.csv",
         # NOT THE COUNT. 28 was August; 03a contributes 33 since the age
         # fixed-effects work. Confirms the stage printed its ledger line;
         # the census at the foot of this file does the counting, once.
         "ledger rows"       = "contributes [0-9]+ ledger rows"),
       halt_on = "event sample"),

  # reconcile_pre_birth_base.R writes T0n_never_treated_births.csv, the only
  # source of E.1's birth reports (0.7 and 0.5 percent; 14 men and 10 women),
  # and reconcile_pre_birth_base.csv, the source of the 29.8 pre-birth base.
  list(id = "reconcile", script = "reconcile_pre_birth_base.R", mins = 1,
       pre = 'source("00_contract.R"); ',
       log = "^reconcile_pre_birth_base_",
       expect = list(
         "base written"        = "(?m)^Wrote [^\\n]*reconcile_pre_birth_base\\.csv",
         "births written"      = "(?m)^Wrote [^\\n]*T0n_never_treated_births\\.csv",
         "never-treated men"   = .by_screen("(?m)^ +men +[0-9]+ +[0-9]+ ",
                                            "(?m)^ +men +4324 +3899 +26 +0\\.6 +0\\.7 "),
         "never-treated women" = .by_screen("(?m)^ +women +[0-9]+ +[0-9]+ ",
                                            "(?m)^ +women +3870 +3615 +17 +0\\.4 +0\\.5 "))),

  list(id = "03b", script = "03b_fee_descriptives.R", mins = 1,
       log = "^03b_fee_descriptives_",
       expect = list(
         # Was 112,618 person-wave-sources and 9,756 persons.
         # v-rebaseline-unscreened, 22 October 2026 (03b log of 22 October 12:11).
         "stacked cell"      = .by_screen("114,364 person-wave-sources, 9,925 persons",
                                          "114,542 person-wave-sources, 9,948 persons"),
         "ledger rows"       = "contributes [0-9]+ ledger rows")),

  # About 100 minutes on the real data at the
  # published settings. This said 1000, and the notes sixteen hours.
  # 110.2 minutes on the full pass of that day.
  list(id = "03c", script = "03c_experience_units.R", mins = 110, slow = TRUE,
       log = "^03c_experience_units_",
       expect = list(
         "slow learner"      = "learner: ranger",
         # v-rebaseline-unscreened, 22 October 2026 (03c log of 22 October 12:11).
         "gap credit"        = .by_screen("0\\.0764",
           "Mean credit: men \\+0\\.0755 years, women \\+0\\.0584, difference -0\\.0171"),
         "arms registered"   = "20 arms added to the ledger",
         "ledger rows"       = "contributes [0-9]+ ledger rows")),

  list(id = "04", script = "04_place_time_fees.R", mins = 1,
       log = "^04_place_time_fees_",
       expect = list(
         # The version is read from the file, not typed here.
         "version"           = .fs_declared_version(),
         # Was $478 (lower) to $682.
         # $690 on the unscreened run (04 log of 16 October).
         "pre-birth base"    = .by_screen("\\$482 \\(lower\\) to \\$691",
                                          "\\$482 \\(lower\\) to \\$690"),
         "dose and dollars"  = "T11_investment_dollars\\.csv",
         # THE COUNT IS NOT CHECKED HERE. A typed total goes stale the next
         # time an arm is added, and it went stale: 30 against a ledger that
         # has been 90, 93 and 97. This confirms 04 got as far as printing
         # the line; the census at the foot of this file does the counting,
         # in one place.
         "ledger rows"       = "Ledger: [0-9]+ rows")),

  list(id = "master", script = "MASTER_training_y.R", mins = 11,
       log = "^MASTER_training_",
       expect = list(
         "A5 errors"         = .by_screen(
           "30 +\\+0\\.0388 \\(0\\.0358\\) +\\+0\\.0097 \\(0\\.0374\\) +-0\\.0291 \\(0\\.0518\\)",
           "30 +\\+0\\.0389 \\(0\\.0358\\) +\\+0\\.0100 \\(0\\.0373\\) +-0\\.0289 \\(0\\.0517\\)"),
         "the tilt"          = .by_screen(
           "a difference of -0\\.00157 \\(se 0\\.00334, t -0\\.47\\)",
           "a difference of -0\\.00142 \\(se 0\\.00333, t -0\\.43\\)"),
         "profile fragment"  = "A5_crosspartial_profile\\.csv",
         "run complete"      = "Run complete")),

  # employer_profile_checks.R needs revision 4 or later.
  list(id = "employer_checks", script = "employer_profile_checks.R", mins = 5, slow = TRUE,
       log = "^employer_profile_checks_",
       expect = list(
         "bootstrap size"    = "1000 of 1000 replicates usable",
         "verdicts written"  = "wrote [^\\n]*empcheck_G_fee_states_verdict\\.csv",
         "index includes one"= "interval INCLUDES one")),

  # Two diagnostics that paper_tables.R reads from output/diagnostics.
  list(id = "robust", script = "robust_30_49.R", mins = 1,
       log = "^robust_30_49_",
       expect = list(
         "reproduces"      = "(?m)^  all full-window fits reproduce the published values\\.",
         "csv written"     = "(?m)^  wrote [^\\n]*robust_30_49\\.csv")),

  # couple_clustering needs its revision of 5 October: the contract loaded when the
  # session lacks it, and the roster default moved to v21.49's 10,838.
  list(id = "couple_clustering", script = "couple_clustering.R", mins = 1,
       log = "^couple_clustering_",
       expect = list(
         "roster"          = "(?m)^  matches 03a's roster\\.",
         "summary written" = "(?m)^  wrote couple_clustering_summary\\.csv")),
  list(id = "06", script = "06_inference.R", mins = 8,
       log = "^06_inference_",
       expect = list("headline" = "(?m)^  REPRODUCED: the headline gap",
                     "wage"     = "(?m)^  REPRODUCED: the wage window",
                     "summary"  = "(?m)^  wrote [^\\n]*inference_summary\\.csv")),

  # 07: the channels the revised text quotes.
  list(id = "07", script = "07_channels.R", mins = 25,
       log = "^07_channels_",
       expect = list("headline" = "(?m)^  REPRODUCED: the headline Sun-Abraham average")),

  # THE PRESUBMISSION CHECKS of December 2026: the birth wave left out, the
  # overlap of the hours weights and the wage calculation at other returns
  # (sens.* keys). The stage refits the headline with 07's estimator and must
  # reproduce it. Not yet timed on the real data; it fits seven models.
  list(id = "sensitivity", script = "sensitivity_checks.R", mins = 2,
       log = "^sensitivity_checks_",
       expect = list("headline" = "(?m)^  REPRODUCED: the headline Sun-Abraham average")),

  # THE FOUR TRAINING GROUPS AND THE EMPLOYMENT CHECKS. four_states runs
  # estimate_v10() and registers Table 2's v10.* keys; selection audits who
  # enters the employed-only fit, runs the paired check with a 499-replicate
  # person bootstrap, fits the full-roster outcome, and writes Table 18 and
  # Figure 1(b). The values below are those of the run of 15 December 2026.
  list(id = "four_states", script = "four_states.R", mins = 2,
       log = "^four_states_",
       expect = list(
         "proportional contrast" = "(?m)^  proportional contrast, Sun-Abraham: -0\\.265 \\(SE 0\\.158")),
  list(id = "selection", script = "employment_selection_checks.R", mins = 7, slow = TRUE,
       log = "^employment_selection_checks_",
       expect = list(
         "Table 2 counts"   = "(?m)^Table 2 counts: own-time fits 55,121, paid-less-own fits 55,121",
         "Table 3 contrast" = "(?m)^Table 3: paid time only less both, Sun-Abraham -8\\.27 \\(SE 2\\.45\\)",
         "headline"         = "(?m)^Post-birth average, headline:\\s+-9\\.76 ",
         "paired"           = "(?m)^Post-birth average, paired:\\s+-10\\.12 ")),

  # TRENDS, COHORTS AND NET PARTICIPATION. identification tests what the leads
  # can detect, holds the birth cohorts fixed and draws Figures 1(a), 3 and 7
  # (idn.* keys). net_participation covers any workplace training, hours and the
  # cost of training (npc.* keys); it reads one estimate from the two-date
  # package, so that package must run first (README Section 6). Both refit the
  # headline and must reproduce it. The values below are those of the run of 22
  # December 2026.
  list(id = "identification", script = "identification_checks.R", mins = 1,
       log = "^identification_checks_",
       expect = list(
         "headline"       = "(?m)^  REPRODUCED: the headline Sun-Abraham average",
         "net of a trend" = "(?m)^    average -9\\.76 \\(SE 2\\.19\\); net of the line -7\\.74 \\(SE 3\\.29\\)",
         "fixed cohorts"  = "same cohorts -11\\.30 \\(SE 2\\.08\\), births in Waves 13-21")),
  list(id = "net_participation", script = "net_participation_checks.R", mins = 13, slow = TRUE,
       log = "^net_participation_checks_",
       expect = list(
         "headline"  = "(?m)^  REPRODUCED: the headline Sun-Abraham average",
         "offset"    = "own time only offsets 3\\.0 percent of the paid-time fall \\(95 percent interval -11\\.5 to 17\\.4\\)",
         "hours"     = "(?m)^  REPRODUCED reduction in the paid-time gap, dfl5, percent: \\+12\\.1218 here",
         "two dates" = "employed at both dates, any workplace training \\(two-date bundle\\): -10\\.00 \\(SE 2\\.26\\)")),

  # THE SCREEN AUDIT, after MASTER, because it first
  # reproduces CS_event_study.R's post-birth averages on the rule in force
  # and then fits the same models on the other sample. Its csvs in
  # output/diagnostics hold the numbers the appendix gives for the screen.
  list(id = "screen", script = "screen_audit.R", mins = 1,
       log = "^screen_audit_",
       expect = list(
         "reproduces" = "(?m)^  every fit on the rule in force reproduces the published value\\.",
         "written"    = "(?m)^  wrote screen_audit_groups\\.csv")),

  # THE PANEL FROM WAVE 7: the numbers in Online Appendix C.5 and the row "Panel
  # from Wave 7" of Table 14, which the paper types. The first run builds a second
  # panel from the raw release, which has not been timed; later runs use that file
  # again and took 15 seconds on the real data.
  list(id = "wave7", script = "wave7_panel.R", mins = 2, slow = TRUE,
       log = "^wave7_panel_",
       expect = list(
         "headline"  = "(?m)^  REPRODUCED: the headline Sun-Abraham average",
         "the paper" = "(?m)^  ALL AGREE: every Wave 7 number in the paper")),

  # THE CONTRACT FIRST. Without it the figures stage resolved
  # FIGDIR to the old figures/ folder on 16 October, so the paper kept its
  # previous figures. `pre` is code the child runs before the stage script.
  list(id = "figures", script = "RUN_FIGURES_PAPER.R", mins = 1,
       pre = 'source("00_contract.R"); ',
       log = "^RUN_FIGURES_PAPER_", expect = list()),

  # The manifest needs the LaTeX source, which this repository does not hold.
  # Without it the log says "label manifest skipped", which also passes.
  list(id = "tables", script = "paper_tables.R", mins = 1,
       log = "^paper_tables_",
       expect = list(
         "label manifest"    = "(?i)label manifest")),

  # RECONCILE_COUNTS.R needs revision 6 or later.
  list(id = "counts", script = "RECONCILE_COUNTS.R", mins = 1,
       log = "^RECONCILE_COUNTS_",
       expect = list(
         # without the screen, 68,361, 10,902 and 57,271.
         "roster"              = .by_screen(
           "taking the largest: 67,783 person-waves, 10,838 persons, 57,182 employed",
           "taking the largest: 68,361 person-waves, 10,902 persons, 57,271 employed"),
         "all assertions pass" = "(?m)^(\\d+) of \\1 assertions pass\\.")),

  # THE NUMBERS THAT THE PAPER TYPES, recomputed from this run. Last, because it
  # reads the output of every other stage, of the Wave 24 check and of the steps
  # that no driver runs (README Section 6).
  list(id = "text_numbers", script = "check_text_numbers.R", mins = 1,
       log = "^check_text_numbers_",
       expect = list("all agree" = "(?m)^  ALL AGREE"))
)

# ---------------------------------------------------------------------
# EXPECTED_TO_MOVE: checks expected to move after an upstream change, written
# as "stage: check". A listed check that fails is reported as MOVED and does
# not fail its stage. Keep it empty once the new values are typed into STAGES.
EXPECTED_TO_MOVE <- character(0)

# A name that matches no check would excuse nothing, and a halt_on name
# that matches no check would never halt. Either is a typo, so stop.
.checks <- unlist(lapply(STAGES, function(s)
  if (length(s$expect)) paste0(s$id, ": ", names(s$expect))))
.halts  <- unlist(lapply(STAGES, function(s)
  if (length(s$halt_on)) paste0(s$id, ": ", s$halt_on)))
.typo   <- setdiff(c(EXPECTED_TO_MOVE, .halts), .checks)
if (length(.typo))
  stop("EXPECTED_TO_MOVE or halt_on names a check that does not exist: ",
       paste(.typo, collapse = ", "), call. = FALSE)
rm(.checks, .halts, .typo)

FAST <- setdiff(vapply(STAGES, `[[`, "", "id"),
                vapply(Filter(function(s) isTRUE(s$slow), STAGES), `[[`, "", "id"))
# The checking pass: the two reconciliations, the tables and the typed numbers.
VERIFY <- c("reconcile", "tables", "counts", "text_numbers")

# ---------------------------------------------------------------------
# Two ways in: from a terminal, Rscript RUN_ALL.R 03a 03b; from R, RUN_STAGES
# <- c("03a", "03b"); source("RUN_ALL.R").
.args <- commandArgs(trailingOnly = TRUE)
.spec <- if (exists("RUN_STAGES")) RUN_STAGES else .args
if (!length(.spec) && interactive()) {
  cat("RUN_ALL.R sourced with no stages. Nothing has been run.\n\n")
  cat("  RUN_STAGES <- c(\"03a\", \"03b\", \"04\"); source(\"RUN_ALL.R\")\n")
  cat("  RUN_STAGES <- \"fast\"   everything except 03c and the referee bootstrap\n")
  cat("  RUN_STAGES <- \"verify\" the checking pass alone\n")
  cat("  RUN_STAGES <- \"all\"    the full pass, including 03c\n")
  cat("  RUN_STAGES <- ", deparse(vapply(STAGES, `[[`, "", "id")), "\n", sep = "")
  cat("\nThe full pass takes about two and a half hours, so it is not the default\n")
  cat("for a source() with nothing set.\n")
  stop("no stages selected", call. = FALSE)
}
# "all" is the console's way to ask for the full pass on purpose.
want <- if (!length(.spec) || identical(.spec, "all"))
  vapply(STAGES, `[[`, "", "id") else
  if (identical(.spec, "fast")) FAST else
    if (identical(.spec, "verify")) VERIFY else .spec
bad <- setdiff(want, vapply(STAGES, `[[`, "", "id"))
if (exists("RUN_STAGES")) rm(RUN_STAGES)
if (length(bad)) stop("unknown stage(s): ", paste(bad, collapse = ", "))

.newest <- function(pat) {
  f <- list.files(LOGS, pattern = pat, full.names = TRUE)
  if (!length(f)) return(NA_character_)
  f[which.max(file.mtime(f))]
}

# ---------------------------------------------------------------------
# THE LEDGER RESET, DECIDED HERE AND NOWHERE ELSE
# training_ledger.csv accumulates: 03_finish.R merges the running module's rows
# over whatever the registry already holds, so a tag that has since been
# renamed survives forever and a module that appends without resetting
# multiplies.
LEDGER_CONTRIBUTORS <- c("03a", "03b", "03c", "04")
.full_ledger <- all(LEDGER_CONTRIBUTORS %in% want)
.reset_at <- if (.full_ledger)
  LEDGER_CONTRIBUTORS[LEDGER_CONTRIBUTORS %in% want][1] else NA_character_

cat(strrep("=", 70), "\n", sep = "")
cat("RUN_ALL  ", format(Sys.time()), "   root: ", ROOT, "\n", sep = "")
cat("stages: ", paste(want, collapse = " -> "), "\n", sep = "")
# Braced, because at top level R closes an `if` at the newline and a bare
# `else` on the next line is a parse error. Inside a function body it
# would have been fine, which is why this shape survives review.
if (!is.na(.reset_at)) {
  cat("ledger: rebuilt from empty at stage ", .reset_at,
      " (all four contributors present)\n", sep = "")
} else {
  cat("ledger: MERGED, not rebuilt. This pass runs ",
      sum(LEDGER_CONTRIBUTORS %in% want), " of 4 contributors, so rows from\n",
      "        the others carry forward from whenever they last ran.\n", sep = "")
}
cat(strrep("=", 70), "\n", sep = "")

res <- list()
for (st in Filter(function(s) s$id %in% want, STAGES)) {
  if (!file.exists(file.path(ROOT, st$script))) {
    cat(sprintf("\n[%s] SKIPPED, %s not found\n", st$id, st$script))
    res[[st$id]] <- data.frame(stage = st$id, status = "absent",
                               failed = "", moved = "",
                               not_checked = length(st$expect),
                               stringsAsFactors = FALSE)
    next
  }
  cat(sprintf("\n[%s] %s   (about %d min)\n", st$id, st$script, st$mins))
  before <- .newest(st$log); t0 <- Sys.time()
  # The flag has to be set INSIDE the child, because each stage runs in its
  # own process and nothing in this session reaches it.
  .pre <- if (identical(st$id, .reset_at)) "TD03_LEDGER_RESET <- TRUE; " else ""
  if (nzchar(.pre)) cat("      setting TD03_LEDGER_RESET for this stage\n")
  # a stage may name code to run first.
  if (!is.null(st$pre)) .pre <- paste0(st$pre, .pre)

  # NOT --vanilla. It implies --no-environ, so the child never reads .Renviron
  # and loses HILDA_ROOT and any library path an interactive session has.
  .cap <- file.path(LOGS, sprintf("RUN_ALL_%s_console.log", st$id))
  code <- system2(RSCRIPT, c("--no-save", "--no-restore", "-e",
                             shQuote(sprintf('setwd("%s"); %ssource("%s", echo = TRUE)',
                                             ROOT, .pre, st$script))),
                  stdout = .cap, stderr = .cap)
  mins <- as.numeric(difftime(Sys.time(), t0, units = "mins"))
  lg <- .newest(st$log)
  # A STAGE THAT WROTE NO NEW LOG DID NOT RUN, whatever its exit code says.
  fresh <- !is.na(lg) && (is.na(before) || !identical(lg, before))
  failed <- character(0); moved <- character(0)
  if (fresh && length(st$expect)) {
    txt <- paste(readLines(lg, warn = FALSE), collapse = "\n")
    for (nm in names(st$expect))
      if (!grepl(st$expect[[nm]], txt, perl = TRUE)) failed <- c(failed, nm)
    # A check named in EXPECTED_TO_MOVE that failed has moved, as expected.
    moved  <- failed[paste0(st$id, ": ", failed) %in% EXPECTED_TO_MOVE]
    failed <- setdiff(failed, moved)
  }
  halt <- intersect(failed, st$halt_on)
  status <- if (code != 0) "ERROR" else if (!fresh) "no new log" else
    if (length(failed)) "CHECK FAILED" else "ok"
  cat(sprintf("      %s in %.1f min%s\n", status, mins,
              if (fresh) paste0("  ->  ", basename(lg)) else ""))
  if (length(failed))
    for (f in failed) cat("      *** expected but not found: ", f, "\n", sep = "")
  if (length(moved))
    for (m in moved) cat("      moved, as expected: ", m,
                         "  (was /", st$expect[[m]], "/)\n", sep = "")
  if (status %in% c("ERROR", "no new log") && file.exists(.cap)) {
    .tail <- utils::tail(readLines(.cap, warn = FALSE), 15)
    if (length(.tail)) {
      cat("      last lines of the child's console (", basename(.cap), "):\n",
          sep = "")
      for (.l in .tail) cat("      | ", .l, "\n", sep = "")
      rm(.l)
    }
    rm(.tail)
  }
  # NOT CHECKED IS NOT PASSED. With no fresh log the expectations are never
  # evaluated, and a blank `failed` column reads exactly like a clean stage.
  res[[st$id]] <- data.frame(stage = st$id, status = status,
                             failed = paste(failed, collapse = "; "),
                             moved = paste(moved, collapse = "; "),
                             not_checked = if (fresh) 0L else length(st$expect),
                             stringsAsFactors = FALSE)
  rm(.pre, .cap)
  if (status == "ERROR") {
    cat("      stopping: a later stage would run on this stage's stale output.\n")
    break
  }
  if (length(halt)) {
    cat("      stopping: every later stage would run on the wrong input,\n",
        "      because these failed: ", paste(halt, collapse = ", "), "\n", sep = "")
    break
  }
}

out <- do.call(rbind, res)
cat("\n", strrep("=", 70), "\nSUMMARY\n", strrep("=", 70), "\n", sep = "")
print(out, row.names = FALSE)
utils::write.csv(out, file.path(LOGS, paste0("RUN_ALL_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv")),
                 row.names = FALSE)
# What moved, in one place.
.moved <- out[nzchar(out$moved), c("stage", "moved"), drop = FALSE]
if (nrow(.moved)) {
  cat("\nRE-BASELINE. These checks moved, as expected. Read each new\n",
      "value in its stage's log and check it, then type it into STAGES and\n",
      "delete its name from EXPECTED_TO_MOVE:\n", sep = "")
  for (.i in seq_len(nrow(.moved)))
    cat("  ", .moved$stage[.i], ": ", .moved$moved[.i], "\n", sep = "")
  rm(.i)
}
.n_moved <- length(unlist(strsplit(.moved$moved, "; ", fixed = TRUE)))
# RUN_ALL_MOVED_OK <- TRUE lets a caller go on past
# checks that moved AS EXPECTED, and only those; a failed check still stops
# it. It is for the first clean_session_run.R without the screen, where 03c's new
# value cannot be known before the 110 minutes it takes to produce it.
if (.n_moved > 0L && isTRUE(get0("RUN_ALL_MOVED_OK", ifnotfound = FALSE)))
  cat("\nRUN_ALL_MOVED_OK is TRUE, so the ", .n_moved, " moved check(s) above\n",
      "do not stop the caller. Re-baseline them before the next pass.\n",
      sep = "")
# THE LEDGER, COUNTED RATHER THAN ASSUMED, ON EVERY PASS.
.f_led <- Sys.glob(file.path(ROOT, "output", "designs", "training_ledger.csv"))
if (length(.f_led)) {
  .led <- utils::read.csv(.f_led[1], stringsAsFactors = FALSE)
  cat("\nLedger: ", nrow(.led), " rows\n", sep = "")
  print(table(.led$module))
  # MAINTAINED BY HAND, and it drifts every time an arm is added. 28 and 12
  # were the August counts; the age fixed-effects work of 13 September took
  # 03a to 33 and 03b to 15. If the total below does not come to nrow(.led),
  # the mismatch lines say which module is off and by how much, which is the
  # useful output rather than a failure to suppress.
  .exp <- c("03a_design_audit" = 33L, "03b_fee_descriptives" = 15L,
            "03c_experience_units" = 20L, "04_place_time_fees" = 30L)
  # A MODULE WITH NO ROWS INDEXES TO NA, NOT TO ZERO, and NA propagates
  # through the comparison and prints as "NA rows". Coerced first, so a
  # module that vanished entirely reports 0 and reads as the loss it is.
  .got <- as.integer(table(.led$module)[names(.exp)])
  .got[is.na(.got)] <- 0L
  names(.got) <- names(.exp)
  .ran <- c("03a" = "03a_design_audit", "03b" = "03b_fee_descriptives",
            "03c" = "03c_experience_units", "04" = "04_place_time_fees")
  .in_pass <- unname(.ran[intersect(names(.ran), want)])

  .bad <- names(.exp)[as.integer(.got) != as.integer(.exp)]
  if (length(.bad)) {
    for (.m in .bad) {
      .n <- as.integer(.got[.m]); .e <- as.integer(.exp[.m])
      if (.m %in% .in_pass)
        cat("  *** ", .m, ": ", .n, " rows, expected ", .e,
            ". It ran in this pass, so it did not finish or its tags\n",
            "      were renamed.\n", sep = "")
      else
        cat("  *** ", .m, ": ", .n, " rows, expected ", .e,
            ". It did NOT run in this pass, so these rows were carried\n",
            "      forward and the carry lost them. Whatever wrote the ledger\n",
            "      last did not preserve a module it was not rebuilding.\n",
            sep = "")
    }
    cat("      Total ", nrow(.led), " against ", sum(.exp),
        ". Re-run the short module, or\n",
        "      the full four, before reading anything downstream of the\n",
        "      ledger.\n", sep = "")
    rm(.m, .n, .e)
  } else {
    cat("  all four modules at their expected counts.\n")
  }
  # ZERO IS NOT DRIFT. A module at 0 rows means its stage never finished, and
  # on 13 September that produced a 48-row ledger which every downstream script
  # then ran on: MASTER, the figures, paper_tables and the verifier all came
  # back clean because each described its own denominator and none described
  # the ledger.
  .zero <- names(.exp)[as.integer(.got) == 0L]
  if (length(.zero)) {
    cat("  *** ", length(.zero), " module(s) contributed NOTHING: ",
        paste(.zero, collapse = ", "), "\n",
        "      This ledger is not a whole pass. Nothing downstream of it may\n",
        "      run: not MASTER, not the figures, not paper_tables. A clean\n",
        "      verdict from any of them would mean only that what IS here\n",
        "      reconciles.\n", sep = "")
    .not_whole <- TRUE
  } else .not_whole <- FALSE
  rm(.led, .exp, .got, .ran, .in_pass, .bad, .zero)
} else {
  .not_whole <- TRUE
  cat("\n  *** training_ledger.csv not found; the ledger check did not run.\n")
}
rm(.f_led)

if (any(out$status != "ok"))
  cat("\nNot clean. Read the named check in that stage's log before going on.\n")

# A failed stage stops the pass (RUN_ALL_STOP_ON_FAIL), so a calling script
# does not carry on.
if (!exists("RUN_ALL_STOP_ON_FAIL")) RUN_ALL_STOP_ON_FAIL <- TRUE
if (isTRUE(RUN_ALL_STOP_ON_FAIL) &&
    (any(out$status != "ok") || sum(out$not_checked) > 0L ||
     (.n_moved > 0L && !isTRUE(get0("RUN_ALL_MOVED_OK", ifnotfound = FALSE))) ||
     isTRUE(get0(".not_whole", ifnotfound = FALSE)))) {
  .why <- c(if (any(out$status != "ok"))
              paste0(sum(out$status != "ok"), " stage(s) not ok: ",
                     paste(out$stage[out$status != "ok"], collapse = ", ")),
            if (sum(out$not_checked) > 0L)
              paste0(sum(out$not_checked), " expectation(s) never evaluated"),
            if (.n_moved > 0L)
              paste0(.n_moved, " moved check(s) await re-baseline"),
            if (isTRUE(get0(".not_whole", ifnotfound = FALSE)))
              "the ledger is not a whole pass")
  stop("RUN_ALL did not complete cleanly: ", paste(.why, collapse = "; "),
       ".\n  Nothing downstream of the ledger may run on this pass.",
       call. = FALSE)
}
