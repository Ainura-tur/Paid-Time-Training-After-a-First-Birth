# =============================================================================
# clean_session_run.R: the authors' full real-mode build in one fresh session,
# so every artefact the manuscript reads comes from the same run. It runs 02 to
# 04, the master, the employer checks, 05, the diagnostics, the figures, the
# tables and the two reconciliations, then checks that no artefact predates the
# session.
# =============================================================================

# Namespace protection (avoid MASS/stats masking dplyr verbs)
select <- dplyr::select;       filter    <- dplyr::filter
mutate <- dplyr::mutate;       slice     <- dplyr::slice
recode <- dplyr::recode;       rename    <- dplyr::rename
summarise <- dplyr::summarise; summarize <- dplyr::summarize
arrange <- dplyr::arrange;     count     <- dplyr::count;  lag <- dplyr::lag

FP_STRICT  <- if (exists("FP_STRICT"))  FP_STRICT  else TRUE
FP_CLEANUP <- if (exists("FP_CLEANUP")) FP_CLEANUP else FALSE
FP_T0      <- Sys.time()

.fp_say <- function(...) cat("\n[clean_session_run] ", ..., "\n", sep = "")
.fp_stop <- function(...) {
  if (isTRUE(FP_STRICT)) stop(paste0(...), call. = FALSE)
  cat("  *** ", ..., "\n      (FP_STRICT is FALSE, so continuing.)\n", sep = "")
}

# -----------------------------------------------------------------------------
# 0. PRE-FLIGHT: the session is empty, and the sink is at zero
.fp_say("0. pre-flight")
if (sink.number() > 0L)
  .fp_stop("a sink is open at depth ", sink.number(),
           " before anything has run.\n  Restart R. Do not source the contract",
           " on top of it: the baseline it records\n  will be wrong for the",
           " rest of the session.")

.fp_left <- intersect(c("panel", "ev", "RUN_STAGES", "FIGDIR", "OUTDIR",
                        "PUB", "HALF", "d"), ls(envir = globalenv()))
if (length(.fp_left))
  .fp_stop("this is not a restarted session. Still in scope: ",
           paste(.fp_left, collapse = ", "),
           "\n  Every one of these has decided a run's behaviour before.")
rm(.fp_left)

# -----------------------------------------------------------------------------
# 1. THE CONTRACT
# -----------------------------------------------------------------------------
.fp_say("1. contract")
source("00_contract.R")

if (!exists("PROJ_ROOT")) .fp_stop("00_contract.R did not define PROJ_ROOT.")

# THE WORKING DIRECTORY MUST BE PROJ_ROOT.
if (!identical(normalizePath(getwd(),   winslash = "/", mustWork = FALSE),
               normalizePath(PROJ_ROOT, winslash = "/", mustWork = FALSE)))
  .fp_stop("getwd() is\n    ", getwd(), "\n  and PROJ_ROOT is\n    ",
           PROJ_ROOT, "\n  Scripts resolve inputs from the first and outputs",
           " from the second.\n  setwd(PROJ_ROOT), or set HILDA_ROOT to the",
           " tree you mean, and restart.")

# A SENSITIVITY RUN MUST NOT BUILD THE PAPER.
.fp_rule0 <- get0("TD_SAMPLE_RULE_DEFAULT", ifnotfound = "none")
.fp_scr   <- isTRUE(get0("TD_SCREEN_ON", ifnotfound = FALSE)) ||
  identical(tolower(trimws(Sys.getenv("TD_SCREEN", "off"))), "on")
if (.fp_scr ||
    (exists("TD_SAMPLE_RULE") && !identical(TD_SAMPLE_RULE, .fp_rule0)))
  stop("this is a sensitivity run. TD_SCREEN is \"",
       Sys.getenv("TD_SCREEN", ""), "\" and the sample rule is ",
       get0("TD_SAMPLE_RULE", ifnotfound = "unset"), ", not the default (",
       .fp_rule0, ").\n",
       "  This pass writes the manuscript's figures and table fragments,",
       " so it\n  would put another sample's estimates under the paper's",
       " captions.\n  Run Sys.unsetenv(c(\"TD_SCREEN\", \"TD_SAMPLE_HI\")),",
       " restart R, and\n  check that Sys.getenv(\"TD_SCREEN\") is empty",
       " before sourcing this file.\n  If it is still \"on\" after a",
       " restart, it is set in .Renviron or .Rprofile.\n  The screened",
       " pass goes through RUN_ALL alone.", call. = FALSE)
rm(.fp_rule0, .fp_scr)
if (sink.number() != 0L)
  .fp_stop("the contract loaded with a sink at depth ", sink.number(),
           ".\n  td_log_rescue(), restart, and source it again.")

# THE FOLDERS THAT HOLD THE SAME NAME TWICE, REPORTED BEFORE ANYTHING RUNS.
.fp_dups <- list(
  list(keep = if (exists("PAPER_FIGURES")) PAPER_FIGURES else NA_character_,
       drop = file.path(PROJ_ROOT, "figures"),
       why  = "\\includegraphics reads the manuscript's neighbour"),
  list(keep = if (exists("DIR_DESIGNS")) DIR_DESIGNS else NA_character_,
       drop = file.path(PROJ_ROOT, "training_designs"),
       why  = "the contract routes every design artefact to output/designs"),
  list(keep = if (exists("PAPER_FIGURES")) PAPER_FIGURES else NA_character_,
       drop = file.path(PROJ_ROOT, "els-cas-templates", "figs"),
       why  = "a sibling of figures/ that has held a duplicate manuscript"),
  list(keep = if (exists("DIR_FIGURES")) DIR_FIGURES else NA_character_,
       drop = file.path(PROJ_ROOT, "output", "figures"),
       why  = "nothing writes there and the contract does not name it"))

cat("\n  duplicate artefact locations:\n")
for (.p in .fp_dups) {
  if (is.na(.p$drop) || !dir.exists(.p$drop)) next
  .n <- length(list.files(.p$drop, recursive = TRUE))
  cat(sprintf("    %-46s %3d file(s)\n", .p$drop, .n))
  cat("      keep: ", .p$keep, "\n      because ", .p$why, "\n", sep = "")
  if (isTRUE(FP_CLEANUP) && .n > 0L && !is.na(.p$keep) && dir.exists(.p$keep)) {
    .dup <- intersect(list.files(.p$drop), list.files(.p$keep))
    cat("      FP_CLEANUP: removing ", length(.dup),
        " name(s) that exist in both.\n", sep = "")
    unlink(file.path(.p$drop, .dup), recursive = TRUE)
  }
}
if (!isTRUE(FP_CLEANUP))
  cat("  FP_CLEANUP is FALSE, so nothing was removed. Read the list, then\n",
      "  set FP_CLEANUP <- TRUE and source this file again, or remove them\n",
      "  by hand. A folder emptied here is recreated by the contract on the\n",
      "  next load unless the contract stops naming it.\n", sep = "")
rm(.fp_dups)
if (exists(".p")) rm(.p)
if (exists(".n")) rm(.n)
if (exists(".dup")) rm(.dup)

# Old copies of files that changed destination, reported.
.fp_moved <- c("headline_figures.csv",
               outer(c("tab1_descriptives_", "tab2_couples_", "tab_samples_"),
                     c("20-55", "30-49"), paste0))
.fp_stale <- character(0)
for (.f in .fp_moved) {
  .where <- Filter(function(d) !is.na(d) && dir.exists(d) &&
                     length(list.files(d, pattern = paste0("^", .f))),
                   c(get0("DIR_TABLES",  ifnotfound = NA),
                     get0("DIR_DESIGNS", ifnotfound = NA),
                     get0("DIR_DIAG",    ifnotfound = NA)))
  if (length(.where) > 1L) {
    cat("\n  ", .f, " is in ", length(.where), " folders:\n", sep = "")
    for (.d in .where) cat("      ", .d, "\n", sep = "")
    .fp_stale <- c(.fp_stale, .f)
  }
}
if (length(.fp_stale))
  .fp_stop("the copies these artefacts were moved out of are still there.\n",
           "  Delete the ones under output/tables. paper_tables.R will",
           " otherwise read\n  whichever comes first in PT_CSV_DIRS and the",
           " precedence, not the vintage,\n  will decide which numbers reach",
           " the paper.")
rm(.fp_moved, .fp_stale)
if (exists(".where")) rm(.where)
if (exists(".f")) rm(.f)
if (exists(".d")) rm(.d)

# THE TWO TABLE FOLDERS, AND WHY ONE OF THEM BEING EMPTY MATTERS.
.fp_build <- get0("DIR_TABLES",   ifnotfound = NA_character_)
.fp_page  <- get0("PAPER_TABLES", ifnotfound = NA_character_)
.fp_nb <- if (!is.na(.fp_build) && dir.exists(.fp_build))
  length(list.files(.fp_build, pattern = "[.]tex$")) else 0L
.fp_np <- if (!is.na(.fp_page) && dir.exists(.fp_page))
  length(list.files(.fp_page, pattern = "[.]tex$")) else 0L
cat("\n  table fragments: ", .fp_nb, " in the build folder, ", .fp_np,
    " on the page.\n", sep = "")
if (.fp_nb == 0L)
  cat("    The build folder is empty, so write_body()'s refusal has nothing\n",
      "    to protect this pass. Every stage has to run for the gate to come\n",
      "    back clean; anything skipped will show as stale or orphaned.\n",
      sep = "")
if (.fp_np == 0L)
  .fp_stop("the manuscript's tables folder is empty:\n  ", .fp_page,
           "\n  Every \\input in the draft will fail. paper_tables.R has to",
           " build and sync\n  before the document can compile at all.")
rm(.fp_build, .fp_page, .fp_nb, .fp_np)

.fp_hf <- get0("DIR_DESIGNS", ifnotfound = NA_character_)
if (!is.na(.fp_hf) &&
    !file.exists(file.path(.fp_hf, "headline_figures.csv")))
  cat("\n  headline_figures.csv is not in ", .fp_hf, ".\n",
      "    Step 4d writes it, in its own process, before the tables.\n", sep = "")
rm(.fp_hf)

# -----------------------------------------------------------------------------
# 2. FORGET, so nothing carries a vintage
# -----------------------------------------------------------------------------
.fp_say("2. forget")
rm(list = intersect("panel", ls(envir = globalenv())), envir = globalenv())
if (exists("td_forget", mode = "function")) td_forget() else
  cat("  td_forget() is not defined; the contract did not load its cache.\n")

# -----------------------------------------------------------------------------
# 3. THE STAGES, NAMED
.fp_say("3. RUN_ALL, the addendum and all four contributors")
RUN_STAGES <- c("02", "03a", "03b", "03c", "04")
source("RUN_ALL.R")

# THE ASSERTION IS ON THE VARIABLE, NOT ON THE CONSOLE. RUN_ALL.R sets
# .full_ledger TRUE only when all four contributors are in the pass, and
# prints "MERGED, not rebuilt" otherwise. Reading the flag rather than the
# printed line means this cannot be satisfied by a message that happens to
# scroll past.
if (!isTRUE(get0(".full_ledger", ifnotfound = FALSE)))
  .fp_stop("RUN_ALL merged the ledger rather than rebuilding it, so at least\n",
           "  one module's rows carry a timestamp from an earlier pass. The\n",
           "  28 / 12 / 20 / 30 counts cannot all be this run's.")

# -----------------------------------------------------------------------------
# 4. THE MASTER, THE FIGURES, THE TABLES
# -----------------------------------------------------------------------------
.fp_say("4. master")
source("MASTER_training_y.R")

# 4a. THE REFEREE BOOTSTRAP, AFTER THE MASTER, IN ITS OWN PROCESS.
# employer_profile_checks.R writes the empcheck_* files in output/designs/, and
# the text quotes five numbers from them, the fee-state shares among them.
.fp_say("4a. referee bootstrap (employer_profile_checks.R in its own process)")
.fp_rs <- file.path(R.home("bin"),
                    if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
if (!file.exists(.fp_rs)) .fp_rs <- Sys.which("Rscript")
.fp_cap <- file.path(get0("LOG_DIR", ifnotfound = file.path(getwd(), "run_logs")),
                     sprintf("clean_session_run_checks_%s_console.log",
                             format(Sys.time(), "%Y%m%d_%H%M%S")))
.fp_code <- system2(.fp_rs, c("--no-save", "--no-restore", "-e",
  shQuote(sprintf(paste0('setwd("%s"); source("00_contract.R"); ',
                         'panel <- td_frame(context = "employer_checks"); ',
                         'source("employer_profile_checks.R", echo = TRUE)'), getwd()))),
  stdout = .fp_cap, stderr = .fp_cap)
.fp_rv <- file.path(get0("DIR_DESIGNS", ifnotfound = file.path(getwd(), "output", "designs")),
                    "empcheck_G_fee_states_verdict.csv")
if (!identical(as.integer(.fp_code), 0L) || !file.exists(.fp_rv) ||
    file.mtime(.fp_rv) < FP_T0)
  .fp_stop("employer_profile_checks.R did not rewrite its verdicts.\n  Its console is in ",
           .fp_cap, ", and its own log is the newest employer_profile_checks_ file in run_logs.")
cat("  referee verdicts rewritten: ", format(file.mtime(.fp_rv), "%H:%M"), "\n", sep = "")
rm(.fp_rs, .fp_cap, .fp_code, .fp_rv)

# 4b. THE REVIEW RESPONSE, AFTER THE MASTER AND BEFORE THE TABLES.
.fp_say("4b. review response (05, all blocks)")
Sys.setenv(RR_BLOCKS = "all")
source("05_mechanisms.R")
# THE REPRODUCTION BLOCK, ASSERTED. R0 re-estimates numbers the paper prints
# on 05's own frames; a miss means the appendix was estimated on something
# other than what the main text was.
.fp_rep <- tryCatch(rr$tabs$reproduction, error = function(e) NULL)
if (is.null(.fp_rep) || !nrow(.fp_rep) || any(is.na(.fp_rep$match)) ||
    !all(.fp_rep$match))
  .fp_stop("05's reproduction block did not match every number it checks.\n",
           "  Read its R0 table above before trusting any appendix table.")
# EVERY APPENDIX TABLE THE TEXT CITES, WRITTEN. A table R16 skips for want of
# results leaves its \ref unresolved, which LaTeX prints as ?? and which no
# number check notices.
.fp_tex  <- get0("MANUSCRIPT", ifnotfound = NA_character_)
.fp_tdir <- get0("DIR_TABLES", ifnotfound = file.path(
  get0("PROJ_ROOT", ifnotfound = getwd()), "output", "tables"))
if (length(.fp_tex) == 1L && !is.na(.fp_tex) && file.exists(.fp_tex)) {
  .fp_s <- paste(readLines(.fp_tex, warn = FALSE), collapse = "\n")
  .fp_cited <- unique(unlist(regmatches(.fp_s, gregexpr(
    "(?<=\\\\ref\\{)tab:ph_[^}]+", .fp_s, perl = TRUE))))
  .fp_have <- unique(unlist(lapply(
    list.files(.fp_tdir, pattern = "^PH_.*[.]tex$", full.names = TRUE),
    function(f) {
      x <- paste(readLines(f, warn = FALSE), collapse = "\n")
      regmatches(x, gregexpr("(?<=\\\\label\\{)tab:ph_[^}]+", x, perl = TRUE))[[1]]
    })))
  .fp_gap <- setdiff(.fp_cited, .fp_have)
  if (length(.fp_gap))
    .fp_stop("the text cites appendix tables R16 did not write: ",
             paste(.fp_gap, collapse = ", "), "\n  Its log lists the results",
             " it was missing.")
  cat("  appendix tables: ", length(.fp_cited), " cited, all written to ",
      .fp_tdir, "\n", sep = "")
  rm(.fp_s, .fp_cited, .fp_have, .fp_gap)
} else {
  cat("  MANUSCRIPT is not bound, so the appendix labels were not checked.\n")
}
rm(.fp_rep, .fp_tex, .fp_tdir)

# 4c. THE WAVE 24 CALENDAR CHECK. The paper quotes three numbers from it, and
# its csv sits in output/results/, so step 9 would stop on a copy left by an
# earlier session. It reads only the raw Wave 24 file, so its place in the
# pass is free; it sits beside the other post-hoc evidence. The comparison
# uses the script's own W24_QUOTED, so the paper's numbers live in one place.
.fp_say("4c. Wave 24 calendar check")
source("w24_calendar_check.R")
.fp_w24 <- tryCatch(utils::read.csv(td_out("results", "w24_calendar_check.csv"),
                                    stringsAsFactors = FALSE),
                    error = function(e) NULL)
.fp_q <- get0("W24_QUOTED", ifnotfound = c(persons = 528, median = 100,
                                            mean_180 = 96.5))
.fp_g <- if (is.null(.fp_w24)) rep(NA_real_, 3L) else c(
  .fp_w24$persons[.fp_w24$group == "took parental leave"][1],
  .fp_w24$median_capj[.fp_w24$group == "took parental leave"][1],
  .fp_w24$mean_capj[.fp_w24$group == "leave days (180,400]"][1])
if (anyNA(.fp_g) || any(abs(.fp_g - .fp_q) > c(0.5, 0.05, 0.05)))
  .fp_stop("the Wave 24 check does not give the paper's numbers: ",
           paste(sprintf("%s %s (paper %s)", names(.fp_q), format(.fp_g),
                         format(.fp_q)), collapse = "; "), ".")
rm(.fp_w24, .fp_q, .fp_g)

# 4d. headline_figures.csv, WRITTEN THIS PASS IN ITS OWN PROCESS.
# pre_analysis_diagnostics.R writes it, and paper_tables.R reads it for the
# birth-item validation.
.fp_say("4d. pre_analysis_diagnostics.R in its own process (headline_figures.csv)")
.fp_rs <- file.path(R.home("bin"),
                    if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
if (!file.exists(.fp_rs)) .fp_rs <- Sys.which("Rscript")
.fp_cap <- file.path(get0("LOG_DIR", ifnotfound = file.path(getwd(), "run_logs")),
                     sprintf("clean_session_run_pre_analysis_%s_console.log",
                             format(Sys.time(), "%Y%m%d_%H%M%S")))
.fp_code <- system2(.fp_rs, c("--no-save", "--no-restore", "-e",
  shQuote(sprintf('setwd("%s"); source("pre_analysis_diagnostics.R", echo = TRUE)',
                  getwd()))), stdout = .fp_cap, stderr = .fp_cap)
.fp_hf <- file.path(get0("DIR_DESIGNS", ifnotfound = file.path(getwd(), "output", "designs")),
                    "headline_figures.csv")
if (!identical(as.integer(.fp_code), 0L) || !file.exists(.fp_hf) ||
    file.mtime(.fp_hf) < FP_T0)
  .fp_stop("pre_analysis_diagnostics.R did not rewrite headline_figures.csv.\n",
           "  Its console is in ", .fp_cap, ".")
cat("  headline_figures.csv rewritten: ", format(file.mtime(.fp_hf), "%H:%M"), "\n", sep = "")
rm(.fp_rs, .fp_cap, .fp_code, .fp_hf)

# THE FRAME THE TWO BUILDERS GET, SET EXPLICITLY RATHER THAN INHERITED.
.fp_frame <- function(stage) {
  rm(list = intersect("panel", ls(envir = globalenv())), envir = globalenv())
  assign("panel", td_frame(context = stage), envir = globalenv())
  cat("  frame for ", stage, ": ", format(nrow(panel), big.mark = ","),
      " rows x ", ncol(panel), " cols\n", sep = "")
  if (ncol(panel) < 100)
    .fp_stop("the frame has ", ncol(panel), " columns. The builders need the",
             " full panel;\n  a narrow one yields stale figures and \\tofill",
             " macros that read as content faults.")
}

.fp_say("5. figures")
.fp_frame("figures")
PUB <- TRUE; HALF <- "both"
source("RUN_FIGURES_PAPER.R")
# FIGDIR is resolved inside that file and is the one thing about it worth
# asserting from outside: a run that wrote to the wrong folder produces a
# complete, current set of figures that the manuscript does not read.
if (exists("FIGDIR") && exists("PAPER_FIGURES") &&
    !identical(normalizePath(FIGDIR, mustWork = FALSE),
               normalizePath(PAPER_FIGURES, mustWork = FALSE)))
  .fp_stop("FIGDIR is ", FIGDIR, "\n  and the manuscript reads ",
           PAPER_FIGURES, ".\n  The figures written this pass are not the",
           " ones that will compile.")

.fp_say("6. tables")
# AGAIN, because RUN_FIGURES_PAPER.R and anything it sources may have left a
# different object in `panel`. Cheap: td_frame() returns the registry copy.
.fp_frame("tables")
source("paper_tables.R")

# The two gates that paper_tables.R reports, asserted here.
if (exists("pt_gate_check", mode = "function") && !isTRUE(pt_gate_check()))
  .fp_stop("the table gate did not come back clean. The page is compiling\n",
           "  against fragments this build did not produce, so the PDF and",
           " the\n  estimates behind it would not share a vintage.")
if (exists("pt_csv_report", mode = "function")) pt_csv_report()

# THE PRE-BIRTH BASE RECONCILIATION. reconcile_pre_birth_base.R writes two csvs
# into DIR_DESIGNS; the text quotes counts and rates from them.
if (file.exists("reconcile_pre_birth_base.R")) {
  .fp_say("7. pre-birth base reconciliation")
  source("reconcile_pre_birth_base.R")
} else {
  cat("\n  reconcile_pre_birth_base.R not found. Section 4.4's 321, 8.5 and\n",
      "  10.0 will have no artefact behind them.\n",
      sep = "")
}
# THE COUNT RECONCILIATION. RECONCILE_COUNTS.R writes reconcile_counts.csv into
# DIR_DESIGNS, the source of the couple counts the text quotes, and the pass
# stops when one of its assertions fails.
if (file.exists("RECONCILE_COUNTS.R")) {
  .fp_say("7b. count reconciliation")
  if (exists(".fp_frame", mode = "function")) {
    .fp_frame("count reconciliation")
  } else if (exists(".fp_reload_panel", mode = "function")) {
    panel <- .fp_reload_panel("count reconciliation")
  } else {
    rm(list = intersect("panel", ls(envir = globalenv())), envir = globalenv())
    assign("panel", td_frame(context = "count reconciliation"),
           envir = globalenv())
  }
  WRITE_REPORT <- TRUE
  source("RECONCILE_COUNTS.R")
  WRITE_REPORT <- FALSE
  if (exists("reconcile_ok") && !isTRUE(reconcile_ok))
    .fp_stop("RECONCILE_COUNTS.R reported a failing assertion. A manuscript\n",
             "  count no longer matches the cell it is asserted to come from.")
} else {
  cat("\n  RECONCILE_COUNTS.R not found. The couple counts and Section 4.3's\n",
      "  triple will have no artefact behind them; 23,508 and the rest fall\n",
      "  back to whatever else in the corpus happens to contain the string.\n",
      sep = "")
}

# -----------------------------------------------------------------------------
# 5. ONE VINTAGE: every artefact the manuscript reads must have been written in
# this session.
.fp_say("8. vintages")
# output/fte_experience IS RESOLVED BY HAND BECAUSE THE CONTRACT DOES NOT NAME
# IT.
.fp_fte <- file.path(get0("PROJ_ROOT", ifnotfound = getwd()),
                     "output", "fte_experience")
.fp_dirs <- Filter(dir.exists, c(get0("DIR_RESULTS", ifnotfound = NA),
                                 get0("DIR_DESIGNS", ifnotfound = NA),
                                 get0("DIR_TABLES",  ifnotfound = NA),
                                 get0("PAPER_FIGURES", ifnotfound = NA),
                                 .fp_fte))
.fp_f <- list.files(.fp_dirs, full.names = TRUE, recursive = TRUE,
                    pattern = "[.](csv|rds|tex|pdf|png)$")
.fp_old <- .fp_f[file.mtime(.fp_f) < FP_T0]
if (length(.fp_old)) {
  cat("\n  ", length(.fp_old), " of ", length(.fp_f),
      " artefacts predate this session:\n", sep = "")
  .fp_ord <- .fp_old[order(file.mtime(.fp_old))]
  for (.f in head(.fp_ord, 20L))
    cat(sprintf("    %s  %s\n",
                format(file.mtime(.f), "%Y-%m-%d %H:%M"), .f))
  if (length(.fp_ord) > 20L)
    cat("    ... and ", length(.fp_ord) - 20L, " more.\n", sep = "")
  .fp_stop("the pass did not rewrite every artefact the manuscript reads.")
} else {
  cat("\n  all ", length(.fp_f), " artefacts were written this session.\n",
      sep = "")
}
rm(.fp_dirs, .fp_f, .fp_old, .fp_fte)
if (exists(".fp_ord")) rm(.fp_ord)
if (exists(".f")) rm(.f)

.fp_say("done. Elapsed ",
        format(round(difftime(Sys.time(), FP_T0, units = "mins"), 1)))
cat("  Next: compile the manuscript. Keep this session's run_logs: they are\n",
    "  the only evidence that the PDF and the estimates share a vintage.\n",
    sep = "")
