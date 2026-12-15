# =============================================================================
# config.R
#
# The settings a replicator may need to change, in one place. run_all.R
# sources this file first. Each pipeline stage then runs in its own R process
# and inherits the environment variables set here.
#
# Layout. The scripts sit in R/, grouped by role: data/, shared/, stages/,
# exhibits/, checks/ and drivers/. They source one another by bare file name,
# as in the authors' project folder, so they must run from one flat folder.
# This file copies every script from R/ into run/, and the pipeline runs
# there. The panels, outputs, registry and logs it writes stay in run/, apart
# from the code. 00_contract.R resolves every path from PROJ_ROOT, which it
# reads from the HILDA_ROOT environment variable; this file points HILDA_ROOT
# at run/, and stops if HILDA_ROOT already names another folder.
#
# Edit scripts in R/, not in run/: each run copies R/ over run/. A copy in
# run/ that was edited after its source stops the run instead of being lost.
# =============================================================================

# Namespace protection (avoid MASS/stats masking dplyr verbs)
select    <- dplyr::select;    filter    <- dplyr::filter
mutate    <- dplyr::mutate;    slice     <- dplyr::slice
recode    <- dplyr::recode;    rename    <- dplyr::rename
summarise <- dplyr::summarise; summarize <- dplyr::summarize
arrange   <- dplyr::arrange;   count     <- dplyr::count
lag       <- dplyr::lag

REPO_ROOT    <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
CODE_DIR     <- file.path(REPO_ROOT, "R")
PIPELINE_DIR <- file.path(REPO_ROOT, "run")
if (!file.exists(file.path(CODE_DIR, "shared", "00_contract.R")))
  stop("config.R: no R/shared/00_contract.R under ", REPO_ROOT, ". Source config.R from ",
       "the repository root, as run_all.R does.", call. = FALSE)

# ── Assemble the run folder ──────────────────────────────────────────────────
# Copies every script under R/ into run/. Two scripts with one name in
# different subfolders would collide there, so that stops the run, and so
# does a copy in run/ that differs from its source and is newer than it.
stage_scripts <- function() {
  src <- list.files(CODE_DIR, pattern = "\\.[Rr]$", recursive = TRUE, full.names = TRUE)
  dup <- unique(basename(src)[duplicated(basename(src))])
  if (length(dup))
    stop("config.R: two scripts under R/ share a name: ", paste(dup, collapse = ", "),
         ". They would overwrite each other in run/.", call. = FALSE)
  dir.create(PIPELINE_DIR, showWarnings = FALSE, recursive = TRUE)
  dst <- file.path(PIPELINE_DIR, basename(src))
  edited <- rep(FALSE, length(src))
  ex <- file.exists(dst)
  if (any(ex))
    edited[ex] <- file.mtime(dst[ex]) > file.mtime(src[ex]) &
      unname(tools::md5sum(dst[ex])) != unname(tools::md5sum(src[ex]))
  if (any(edited))
    stop("config.R: run/ holds edited copies of ", paste(basename(dst[edited]), collapse = ", "),
         ".\n  Edit scripts in R/. Move these edits into R/, or delete the copies in run/, ",
         "then run again.", call. = FALSE)
  ok <- file.copy(src, dst, overwrite = TRUE, copy.date = TRUE)
  if (!all(ok))
    stop("config.R: could not copy ", paste(basename(src[!ok]), collapse = ", "), " into run/.",
         call. = FALSE)
  stale <- setdiff(list.files(PIPELINE_DIR, pattern = "\\.[Rr]$"), basename(src))
  if (length(stale))
    message("config.R: run/ also holds scripts that R/ no longer has: ",
            paste(stale, collapse = ", "), ". Delete them if they are not yours.")
  length(src)
}

# ── Data mode ────────────────────────────────────────────────────────────────
# "synthetic" (default): 00b_make_synthetic_hilda.R writes a synthetic panel
#   with the real panel's schema, so the pipeline runs without the restricted
#   HILDA release. Results are illustrative and are NOT the paper's estimates.
# "real": the panel comes from the restricted release through
#   01_build_panel.R. Only approved HILDA users can run this mode.
# Override without editing: DATA_MODE=real Rscript run_all.R
DATA_MODE <- tolower(Sys.getenv("DATA_MODE", unset = "synthetic"))
if (!DATA_MODE %in% c("synthetic", "real"))
  stop(sprintf("config.R: DATA_MODE must be 'synthetic' or 'real', not '%s'.", DATA_MODE),
       call. = FALSE)
Sys.setenv(DATA_MODE = DATA_MODE)

# ── Project root for the pipeline's contract ─────────────────────────────────
# 00_contract.R stops when the working directory holds 00_contract.R but
# PROJ_ROOT names another folder. run_all.R always runs the stages from run/,
# so a HILDA_ROOT that names another folder cannot work, and it is stopped
# here, before the generator could write a panel into that folder.
.hr <- Sys.getenv("HILDA_ROOT")
if (!nzchar(.hr)) {
  Sys.setenv(HILDA_ROOT = PIPELINE_DIR)
} else if (!identical(tolower(sub("/+$", "", normalizePath(.hr, winslash = "/", mustWork = FALSE))),
                      tolower(sub("/+$", "", PIPELINE_DIR)))) {
  stop("config.R: HILDA_ROOT is set to ", .hr, ", not this repository's run/ folder (",
       PIPELINE_DIR, ").\n  run_all.R runs the pipeline from run/, and ",
       "00_contract.R stops when the two differ.\n  Unset HILDA_ROOT, or run ",
       "the copy of run_all.R whose run/ folder it names.", call. = FALSE)
}
rm(.hr)

# ── Raw HILDA release (real mode only) ───────────────────────────────────────
# The folder holding the General Release 24 Stata files. The loader reads it
# from HILDA_DATA_DIR; data/raw/ in this repository is the default.
HILDA_DATA_DIR <- Sys.getenv("HILDA_DATA_DIR",
                             unset = file.path(REPO_ROOT, "data", "raw"))
Sys.setenv(HILDA_DATA_DIR = HILDA_DATA_DIR)
# w24_calendar_check.R reads the raw Wave 24 file from HILDA_W24_FILE.
if (!nzchar(Sys.getenv("HILDA_W24_FILE")))
  Sys.setenv(HILDA_W24_FILE = file.path(HILDA_DATA_DIR, "Combined_x240c.dta"))
if (DATA_MODE == "real" && !dir.exists(HILDA_DATA_DIR))
  message("config.R: no raw data folder at ", HILDA_DATA_DIR,
          ". Set HILDA_DATA_DIR before the loader runs.")

# ── Synthetic panel size and seed ────────────────────────────────────────────
# Passed to 00b_make_synthetic_hilda.R. Larger panels run slower but give the
# designs more treated parents in each cohort.
if (!nzchar(Sys.getenv("N_PERSONS")))  Sys.setenv(N_PERSONS = "6000")
if (!nzchar(Sys.getenv("SYNTH_SEED"))) Sys.setenv(SYNTH_SEED = "20261021")

# ── Synthetic run options ────────────────────────────────────────────────────
# SYNTH_FULL=1 runs the slow steps at the published settings: 03c's twenty
# DML arms with random forests instead of a quick lasso pass, and the
# bootstraps in the employer checks, 05, couple clustering, 06 and 07 at
# their published sizes instead of 49 replicates.
# SYNTH_KEEP_GOING=1 runs every stage even after one fails.
SYNTH_FULL       <- identical(Sys.getenv("SYNTH_FULL"), "1")
SYNTH_KEEP_GOING <- identical(Sys.getenv("SYNTH_KEEP_GOING"), "1")

# ── Threads ──────────────────────────────────────────────────────────────────
# The pipeline reads MASTER_HH_THREADS (or SLURM_CPUS_PER_TASK) and otherwise
# caps itself at four threads.

cat(sprintf("config.R: DATA_MODE = %s | HILDA_ROOT = %s\n", DATA_MODE,
            Sys.getenv("HILDA_ROOT")))
cat(sprintf("config.R: copied %d scripts from R/ into run/\n", stage_scripts()))
if (DATA_MODE == "real") cat(sprintf("config.R: HILDA_DATA_DIR = %s\n", HILDA_DATA_DIR))
