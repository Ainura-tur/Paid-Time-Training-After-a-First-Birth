# =====================================================================
# 01_build_panel.R builds the analysis panel from HILDA General Release 24, Waves 12
# to 24: one row per person and wave, ages 20 to 55, 412 columns. The paper uses
# about ninety of them, mostly on training, work and births. The loader was written
# for a wider set of questions, and its other columns do no harm.
#
# It reads the raw files wave by wave, joins the waves, corrects parenthood and
# education over each person's history, applies the restrictions that the survey's
# own changes call for, checks the training items and saves the panel.
#
# First it clears the workspace, and the flags that tell later scripts their
# setup already ran. It leaves the workspace alone when another script's log is
# open, because it is then running inside that script's session.
# LOADER_STANDALONE overrides this either way.
.ld_standalone <- if (exists("LOADER_STANDALONE"))
  isTRUE(LOADER_STANDALONE) else sink.number() == 0L

.LD_SENTINELS <- c(".TD03_COMMON_DONE", ".TD03_FINISH_DONE",
                   ".TD_LOGGING_OPEN", ".t_owns_sink", ".guard_used")

if (.ld_standalone) {
  .ld_flags <- .LD_SENTINELS[vapply(.LD_SENTINELS, exists,
                                    logical(1), envir = globalenv())]
  rm(list = setdiff(ls(), c(".ld_standalone", ".LD_SENTINELS", ".ld_flags")))
  if (length(.ld_flags)) {
    rm(list = .ld_flags, envir = globalenv())
    cat("Workspace cleared, including the state flags: ",
        paste(.ld_flags, collapse = ", "), "\n",
        "  Left set, they would tell the next script that objects this\n",
        "  line has just deleted are still present.\n", sep = "")
  }
  rm(.ld_flags)
  gc()
} else {
  cat("01_build_panel.R: another transcript is open, so this looks like a\n",
      "  run inside someone else's session and the workspace is LEFT ALONE.\n",
      "  Output will also be written into that transcript, because the log\n",
      "  below opens with split = TRUE. Set LOADER_STANDALONE <- TRUE to\n",
      "  clear the workspace anyway, but read the note above first.\n",
      sep = "")
}

# RE-ENTRANCY. A second entry while the first is still on the stack is
# always a caller bug, so it stops rather than warns.
if (isTRUE(get0(".LD_RUNNING", envir = globalenv(), ifnotfound = FALSE)))
  stop("01_build_panel.R is already running in this session. Something ",
       "sourced it from inside itself, or a guard that should have been ",
       "satisfied by the first run re-fired.", call. = FALSE)
assign(".LD_RUNNING", TRUE, envir = globalenv())

# ---------------------------------------------------------------------------
# Where this script writes: every output path goes through .out_path(), which
# uses PROJ_ROOT when it is set and the working directory otherwise.
.out_path <- function(f) {
  .root <- if (exists("PROJ_ROOT", envir = globalenv()))
             get("PROJ_ROOT", envir = globalenv())
           else getwd()
  file.path(.root, f)
}

# ---- build tag ----
# Read by every warning and stop in this file.
BUILD_TAG <- "v21.56"

# DROP THE WAVE-PREFIXED SOURCE COLUMNS AT THE END OF EACH WAVE.
DROP_WAVE_PREFIXED_RAWS <- TRUE

# FORCE A FULL RE-EXTRACTION WITHOUT TOUCHING PROVENANCE.
FORCE_REEXTRACT <- FALSE

WAVES <- 12:24   # full analysis window; wave 12 = 2012

# ---- Tier 1 age window ----
# Kept wide: the estimation stages, not the loader, choose the analysis window.
AGE_MIN <- 20
AGE_MAX <- 55

# ---- Self-employment and business income ----
# HILDA's names for the detailed employment type, and for the business income of the
# financial year, whose positive and negative parts are two variables.
V7_EMPTYPE  <- "esempdt"
V7_BUSINC   <- c("bifip", "bifin")

# Which categories of V7_EMPTYPE denote an EMPLOYEE.
EMPTYPE_EMPLOYEE <- c(1)

# Codes treated as SELF-EMPLOYED under the narrow, employer/own-account
# definition, excluding the employee-of-own-business legal form.
EMPTYPE_SELFEMP_NARROW <- c(4, 5)

# Unpaid family workers: in work but with no earnings. 0.2% of the
# employed, but they belong in neither category and would distort a
# binary employee/self-employed split, so they are flagged separately.
EMPTYPE_UNPAID_FAMILY <- c(6)

# THE RAW HILDA RELEASE. HILDA_DATA_DIR names the folder that holds the
# Combined_*.dta files. Without it the loader looks in dta_files/, below
# HILDA_PROJECT_DIR or the working directory.
project_dir <- if (nzchar(Sys.getenv("HILDA_PROJECT_DIR")))
  Sys.getenv("HILDA_PROJECT_DIR") else getwd()
data_dir <- if (nzchar(Sys.getenv("HILDA_DATA_DIR"))) Sys.getenv("HILDA_DATA_DIR") else
  file.path(project_dir, "dta_files")

# =====================================================================
# LOG: the loader writes its own log to run_logs/.
.ld_t0  <- Sys.time()
.ld_dir <- "run_logs"
if (!dir.create(.ld_dir, showWarnings = FALSE, recursive = TRUE) &&
    !dir.exists(.ld_dir)) {
  .ld_dir <- tempdir()   # never fail a rebuild over logging
  message("could not create run_logs/; logging to ", .ld_dir)
}
.ld_file <- file.path(.ld_dir, sprintf("01_build_panel_%s.log",
                                       format(.ld_t0, "%Y%m%d_%H%M%S")))
.ld_con <- file(.ld_file, open = "wt")
.ld_sk_out <- sink.number(); .ld_sk_msg <- sink.number(type = "message")
if (.ld_sk_out > 0L)
  cat("NOTE: ", .ld_sk_out, " output sink(s) already open. This run will be\n",
      "  written into the log below AND into whatever is already recording.\n",
      "  If that was not intended, a script errored before closing its\n",
      "  transcript; run sink() until sink.number() reaches 0.\n", sep = "")
sink(.ld_con, split = TRUE)
sink(.ld_con, type = "message")

.ld_close <- function(status = "finished") {
  if (isTRUE(get0(".ld_closed", envir = globalenv(), ifnotfound = FALSE)))
    return(invisible(NULL))
  assign(".ld_closed", TRUE, envir = globalenv())
  el <- round(as.numeric(difftime(Sys.time(), .ld_t0, units = "secs")))
  cat("\n", strrep("=", 78), "\n", sep = "")
  cat(sprintf("01_build_panel.R  %s in %dm %ds\n", status, el %/% 60, el %% 60))
  cat(sprintf("  log written to: %s\n",
              normalizePath(.ld_file, winslash = "/", mustWork = FALSE)))
  cat(strrep("=", 78), "\n", sep = "")
  # Unwind to the depth found, not to zero: a caller may hold sinks of its
  # own and they are not this script's to remove.
  while (sink.number(type = "message") > .ld_sk_msg) sink(type = "message")
  while (sink.number() > .ld_sk_out) sink()
  try(close(.ld_con), silent = TRUE)
}
.ld_closed <- FALSE
reg.finalizer(globalenv(), function(e) {
  if (!isTRUE(get0(".ld_closed", envir = globalenv(), ifnotfound = FALSE)))
    try(.ld_close(), silent = TRUE)
}, onexit = TRUE)

cat(strrep("=", 78), "\n", sep = "")
cat(sprintf("01_build_panel.R  started %s\n", format(.ld_t0, "%Y-%m-%d %H:%M:%S")))
cat(sprintf("  log: %s\n", normalizePath(.ld_file, winslash = "/",
                                         mustWork = FALSE)))
cat(sprintf("  wd : %s\n", getwd()))
cat(strrep("=", 78), "\n\n", sep = "")


library(tidyverse)
library(haven)
# The loader draws no random numbers, so its output is fully determined by the data.

# Namespace protection (avoid MASS/stats masking dplyr verbs)
select    <- dplyr::select;     filter    <- dplyr::filter
mutate    <- dplyr::mutate;     slice     <- dplyr::slice
recode    <- dplyr::recode;     rename    <- dplyr::rename
summarise <- dplyr::summarise;  summarize <- dplyr::summarize
arrange   <- dplyr::arrange;    count     <- dplyr::count
lag       <- dplyr::lag


# =====================================================================
# THE WAGE PRICE INDEX of the ABS (A2705194A), financial years, with Wave 24 as the
# base.
# =====================================================================
wpi_data <- data.frame(
  wave     = 12:24,
  deflator = 149.6 / c(110.9, 114.6, 117.6,                       # W12-14: ABS-confirmed
                       120.4, 123.0, 125.4, 127.9, 130.9,
                       133.7, 135.7, 138.9, 143.7, 149.6)
)
# =====================================================================
# WAVE FILE LOCATION
find_wave_file <- function(wave_letter, wave_num = NULL) {
  cand <- list.files(data_dir,
                     pattern = paste0("^Combined_", wave_letter,
                                      "[0-9]{2,3}c\\.dta$"),
                     full.names = TRUE)
  if (length(cand)) sort(cand, decreasing = TRUE)[1] else NULL
}

# =====================================================================
# TWO HELPER FUNCTIONS FOR DIFFERENT VARIABLE TYPES
# =====================================================================

# Function 1: For variables where zero is INVALID (wages, hours, codes)
safe_numeric <- function(data, varname) {
  if(varname %in% names(data)) {
    val <- as.numeric(data[[varname]])
    val[val >= -10 & val <= -1] <- NA  # HILDA missing codes
    return(val)
  } else {
    return(rep(NA_real_, nrow(data)))
  }
}

# Function 1b: dates. safe_numeric() would destroy one, because a Stata date
# arrives either as a Date, as a numeric count of days from 1960-01-01, or as a
# character, and as.numeric() on the third gives NA while on the second it
# gives a plausible-looking integer that is not a year.
safe_date <- function(data, varname) {
  if (!varname %in% names(data)) return(rep(as.Date(NA), nrow(data)))
  x <- data[[varname]]
  if (inherits(x, "Date")) return(x)
  if (is.numeric(x) || (haven::is.labelled(x) && is.numeric(unclass(x)))) {
    v <- as.numeric(x)
    v[v >= -10 & v <= -1] <- NA
    # Stata epoch. A count of days from 1960 puts this window near 19,000
    # to 24,000; anything far outside that is not a Stata day count and is
    # left as NA rather than silently converted into a date in 1971.
    v[!is.na(v) & (v < 10000 | v > 30000)] <- NA
    return(as.Date(v, origin = "1960-01-01"))
  }
  ch <- trimws(as.character(x))
  ch[ch %in% c("", "-1", "-2", "-3", "-4", "-5", "-6", "-7", "-8", "-9",
               "-10")] <- NA
  for (f in c("%Y-%m-%d", "%d/%m/%Y", "%d%b%Y", "%m/%d/%Y", "%Y%m%d")) {
    d <- suppressWarnings(as.Date(ch, format = f))
    if (sum(!is.na(d)) > 0.5 * sum(!is.na(ch))) return(d)
  }
  as.Date(rep(NA, length(ch)))
}

# The date PARTS, extracted defensively.
.date_part <- function(d, fmt) {
  if (!inherits(d, "Date"))
    d <- suppressWarnings(as.Date(d, origin = "1970-01-01"))
  as.integer(format(d, fmt))
}

# One line that reports how hhidate is stored.
.report_date_type <- local({
  .done <- FALSE
  function(data, varname) {
    if (.done || is.null(varname) || !varname %in% names(data)) return(invisible())
    x <- data[[varname]]
    cat(sprintf(paste("  hhidate storage: class=%s typeof=%s; first",
                      "non-missing value: %s\n"),
                paste(class(x), collapse = "/"), typeof(x),
                { nn <- x[!is.na(x)]
                if (!length(nn)) "none" else paste(utils::head(nn, 1)) }))
    .done <<- TRUE
    invisible()
  }
})

# Function 2: For variables where zero is VALID (counts, tenure, experience)
safe_numeric_zero <- function(data, varname) {
  if(varname %in% names(data)) {
    val <- as.numeric(data[[varname]])
    val[val >= -10 & val <= -1] <- NA  # HILDA missing codes only
    # Keep zeros as valid values
    return(val)
  } else {
    return(rep(NA_real_, nrow(data)))
  }
}

# Function 3: NA-PRESERVING "any of these flags is set".
flag_any_set <- function(..., set_code = 1) {
  m <- cbind(...)
  if (is.null(dim(m)) || ncol(m) == 0L) return(NA_real_)
  observed <- rowSums(!is.na(m)) > 0
  hit      <- rowSums(m == set_code, na.rm = TRUE) > 0
  ifelse(observed, as.numeric(hit), NA_real_)
}

# Function 4: one E12 aim item as 0/1. NA where the item itself is
# missing, and NA where the trainee answered don't know or refused to the whole
# battery.
aim_item <- function(raw, nonresponse) {
  ifelse(is.na(raw) | dplyr::coalesce(nonresponse == 1, FALSE),
         NA_real_, as.numeric(raw == 1))
}
# =====================================================================
# THE VARIABLES WHOSE PRESENCE IS REPORTED, wave by wave.
# --- Present in all thirteen waves -------------------------------------
V17_CONFIRMED_STEMS <- c(
  "lebth",                                   # SCQ B23e birth/adoption
  "lebthq1", "lebthq2", "lebthq3", "lebthq4", "lebthna",
  "leprgq1", "leprgq2", "leprgq3", "leprgq4", "leprgna",
  "nlreapm",                                 # not looking: pregnancy/maternity leave
  "edcqen", "edfts",                         # current enrolment, full-time student
  "jttrcst", "jttrdsg", "jttrisc", "jttrpfj",# training cost and aims
  "jttrdk", "jttrrf",                        # aims: don't know, refused
  "jttrwrk",                                 # E6, the gate of the module
  "jbmo62", "jbmo6s",                        # 2-digit ANZSCO, AUSEI06 status
  "lshrerr", "lshrod", "rcstepg"             # errands, outdoor tasks, step children
)

# --- Candidate sets: mnemonic UNVERIFIED against this release --------
TIME_USE_STEMS   <- c("lshrcar", "lshrchd")
COMMUTE_STEMS    <- c("lshrcom")
VOLUNTEER_STEMS  <- c("lshrvol")
SUPER_STEMS      <- c("hwsupei")
JOBEXIT_STEMS <- c("jbmplej", "jbmploj", "jbmpgj", "capj", "alup")

# HILDA splits a signed wealth quantity into a non-negative positive
# part and a non-negative negative part; the quantity is the
# DIFFERENCE. The positive part alone would overstate the wealth of every
# household in debt.
NETWORTH_POS_STEMS <- c("hwnwip")
NETWORTH_NEG_STEMS <- c("hwnwin")

# Employer non-cash benefits.
NONCASH_STEMS <- c("nbcm", "nbcmi", "nbcmf", "nbcmany",
                   "nbco", "nbcoi", "nbcof",
                   "nbcmcca", "nbcmccr")

# Discriminator thresholds for the own-child care labelling.
CARE_RATIO_MIN  <- 3    # winner: mean with a child under 5 over mean for never-parents
CARE_MARGIN_MIN <- 2    # and it must beat the other item by this factor

# Determination rule for the nlreapm reason code.
NLF_FEMALE_MIN <- 0.90
NLF_MIN_N      <- 50

# --- Firm-size instrument break -----------------
# HILDA swaps jbmemsz for jbmems2 at wave 22.
TRAINING_GATE_POSITION_BREAK_WAVE <- 20L

# THE ORIGIN-OCCUPATION COVERAGE BREAK, at the same wave. pjoo62 and pjoo6s,
# the job-change route into occ2_origin, are absent from waves 20 to 24.
# Coverage of the coalesced column falls from about 6.8% of person-waves to
# about 3.1%, so the variable is observed for a materially different population
# either side.
OCC_ORIGIN_BREAK_WAVE <- 20L

FIRM_SIZE_BREAK_WAVE <- 22L
# Two separate questions. The two code frames agree. The coverage need not: up to
# wave 21 HILDA asked jbmemsz only where the employer has several workplaces, and
# the size of the other firms comes from the size of their one workplace.
FIRM_SIZE_FRAMES_VERIFIED     <- TRUE    # from the value labels
FIRM_SIZE_COVERAGE_COMPARABLE <- FALSE   # TRUE only if the shares agree at waves 21 and 22
FIRM_SIZE_VERIFIED <- FIRM_SIZE_FRAMES_VERIFIED && FIRM_SIZE_COVERAGE_COMPARABLE
# Warn if the small-firm share moves by more than this across the break.
FIRM_SIZE_SHARE_TOL  <- 0.05

# --- analysis-stage restrictions ---------------------------------
# Constants for the other restrictions.
STUDY_ITEM_BREAK_WAVE        <- 24L
# Waves whose education COMPOSITION is a break rather than a trend.
EDUC_COMPOSITION_BREAK_WAVES <- 24L
# The wealth module inside this window. Anything wealth-valued outside
# these waves is a mapping error, not an observation.
WEALTH_MODULE_WAVES          <- c(14L, 18L, 22L)
# The ehto/ehtuj/ehtjb LEVELS are anchored on a retrospective report
# taken at panel entry, so they are comparable within a person and not
# across entry cohorts: 4.93 years out of the labour force for the
# original and 2011 intakes against 1.72 for the 2019-plus intake. The
# flows differences that out.
OLF_LEVEL_COMPARABLE         <- FALSE
# hwsupei is a household aggregate. Determined from the data rather than
# assumed; the partner-identical share is printed after combination and
# recorded in .v21_facts.
SUPER_IS_HOUSEHOLD           <- TRUE
# Minimum observed components before precarious_score is defined.
# Three of five keeps the employed with an item non-response and excludes
# the non-employed, for whom none of the five is defined.
PRECARIOUS_MIN_COMPONENTS    <- 3L
# Orphan quarter flags tolerated as a note rather than a warning. Four
# are known on each item across W12-W24; the headroom is there so a real
# regression in the event filter still surfaces.
ORPHAN_QUARTER_MAX           <- 10L

# --- Columns to test for entrant routing ---------------------
# An NPQ item is put to entrants alone, so a column built on one is
# missing for everyone else and its counts are entrant counts wearing
# panel clothes. The label prefix is what nominates a column for this
# list; the cross-tabulation after combination is what decides.
ENTRANT_TEST_COLS <- c("enrolled_in_course",
                       "has_nursing_any", "has_nursing_strict",
                       "has_teaching_any",
                       "has_trade_any", "has_technical_any",
                       "years_npq_total",
                       # HILDA's routing table classifies ujljo62 as "DV via NPQ"
                       # and pjoto62/pjoo62 as "DV via CPQ".
                       "occ2_origin_nonemp", "occstat_origin_nonemp",
                       "occ2_origin_unemp", "occ2_origin_jobchange",
                       "occ2_origin")
# Above this share of continuing person-waves observed, the column is not
# routed. Below it, with entrants materially higher, it is.
ENTRANT_ROUTED_MAX_CONTINUING <- 10
ENTRANT_ROUTED_MIN_RATIO      <- 5

# A COALESCED COLUMN INHERITS ITS COMPONENTS' ROUTING, and the ratio test alone
# will not see it. occ2_origin came back "not routed" at ratio 4.4 against a
# threshold of 5, while occ2_origin_nonemp, one of the three sources it
# coalesces, is ENTRANT-ONLY at 12.5% against 0.0%.
COALESCED_PARENTS <- list(
  occ2_origin    = c("occ2_origin_unemp", "occ2_origin_nonemp",
                     "occ2_origin_jobchange"),
  occstat_origin = c("occstat_origin_unemp", "occstat_origin_nonemp",
                     "occstat_origin_jobchange"),
  occstat_change = c("occstat_origin_unemp", "occstat_origin_nonemp",
                     "occstat_origin_jobchange")
)

# --- Known wave shapes ---------------------------------------
# A column empty in some waves and populated in others is either a module
# item, which is a fact about the instrument, or a defect. Naming the
# shapes that are facts leaves a short list that is not. The names are
# the module's, the values are the waves inside THIS window.
KNOWN_WAVE_SHAPES <- list(
  "wealth module"        = c(14L, 18L, 22L),
  "fertility module"     = c(15L, 19L, 23L),
  "3-yearly (16/20/24)"  = c(16L, 20L, 24L),
  "pre-break only"       = 12:21,
  "post-break only"      = 22:24,
  "wave 24 only"         = 24L,
  "wave 23 only"         = 23L,
  # pjoo62 and pjoo6s are collected in waves 12 to 19 and not after, so every
  # column resting on them carries this profile.
  "job-change route (12-19)" = 12:19
)
# Printed cap for the unexplained list. The explained ones are counted
# rather than listed, since a module shape is not news.
WAVE_HOLE_PRINT_N <- 40L

# --- Columns that are EMPTY BY CONSTRUCTION ------------------
# An all-NA column is normally a missing variable. Two columns are exceptions.
# firm_size_comparable is filled after this sweep runs. has_business_any is
# empty because ASCED has no business field in the edqo* battery: the CATEGORY
# does not exist, which is a different thing from a mnemonic that failed to
# resolve and should not be reported as one.
EXPECTED_EMPTY_COLS <- c("firm_size_comparable", "has_business_any")
# The non-cash items are not on the list, so the sweep reports one that is empty.

# --- Degenerate-column audit -----------------------------------
# Any derived indicator that is constant across the whole panel is almost
# always an absent mnemonic rather than a finding: has_business_any read
# exactly 0 across 134,131 person-waves because edqobc resolves to nothing and
# coalesce(NA == 1, FALSE) is FALSE.
DEGENERATE_CHECK_COLS <- c(
  "has_nursing_any", "has_nursing_strict",
  "has_teaching_any", "has_business_any",
  "has_trade_any", "has_technical_any",
  "nlf_reason_maternity", "enrolled_in_course", "full_time_student",
  "training_self_funded", "training_self_funded_z",
  "training_aim_general", "training_aim_current",
  "training_aim_future", "in_wealth_module",
  # Constant 0 here would mean jttrdk and jttrrf resolved and never
  # fired over thirteen waves, which is likelier a coding problem than a
  # population that always knew why it trained.
  "training_aim_nonresponse",
  # jttpewt_any and jttpeot_any cannot be all-NA by construction,
  # so a mnemonic that fails to resolve shows up here as a constant zero
  # and nowhere else. training_module_asked constant at 1 means the gate
  # collapsed to its fallback and is not gating anything.
  "training_module_asked", "training_any_reported",
  "jttpewt_any", "jttpeot_any", "jttpewt_obs", "jttpeot_obs",
  "birth_undated", "preg_undated",
  # Same reasoning as jttpewt_any: noncash_any_value cannot be
  # all-NA by construction, so a failure of nbcmi to resolve shows up as
  # a constant 0 and nowhere else. employer_childcare is on the list
  # because a constant here means the receipt item collapsed, and a
  # constant 0 on a rare item looks like a substantive finding.
  "noncash_any_value", "noncash_any", "employer_childcare",
  "noncash_module_asked",
  "birth_quarter_orphan", "preg_quarter_orphan",
  "earnings_total_includes_business", "fy_business_income_nonzero",
  "fy_benefits", "real_fy_benefits", "total_unpaid_hours_capped"
)

# Columns that are constant by construction, exempt from the degenerate-column
# audit.
EXPECTED_CONSTANT_COLS <- c(
  "earnings_total_includes_business", "earnings_source_flag",
  "birth_q_declined_dated", "preg_q_declined_dated",
  # The one entry that CAN vary, so it bends the rule above.
  "training_aim_refused_raw"
)

# --- E6 against the place items ------------------------------
# jttrwrk is the gate question and the four place-and-time items are the
# follow-ups, so a mention of any follow-up implies a yes on the gate.
TRAINING_GATE_RAW  <- "jttrwrk_raw"
TRAINING_PLACE_RAW <- c("jttpewt_raw", "jttpeot_raw",
                        "jttopwt_raw", "jttopot_raw")
# Share of ASKED person-waves that may carry the impossible pair before
# the loader complains. Survey data is not arithmetic and a handful of
# keying errors in 108,000 answers is expected; a percent of them is a
# routing or a coding problem, not respondent noise.
TRAINING_E6_CONTRADICTION_MAX <- 0.005

# Above this observed rate among the NON-EMPLOYED WHO WERE ASKED, the
# structural zero stops being a true zero and becomes a downward-biased
# imputation. jttpewt is a past-twelve-months item and employment is a status
# at interview, so a non-employed person-wave CAN legitimately carry workplace
# training; the question is how often, and it has to be measured rather than
# assumed.
TRAINING_STRUCTURAL_ZERO_MAX <- 0.01

# Ceiling on the share of person-waves, among those where the aim battery's
# don't-know and refused flags are observed, that mention either.
TRAINING_AIM_NONRESPONSE_MAX <- 0.05

JOBEXIT_STEMS <- c("jbmplej", "jbmploj", "jbmpgj")   # percent-chance items, C25-C27

V17_CANDIDATE_STEMS <- unique(c(TIME_USE_STEMS, COMMUTE_STEMS,
                                VOLUNTEER_STEMS, SUPER_STEMS,
                                NETWORTH_POS_STEMS, NETWORTH_NEG_STEMS,
                                NONCASH_STEMS, JOBEXIT_STEMS))

V17_REPORT_STEMS <- c(V17_CONFIRMED_STEMS, V17_CANDIDATE_STEMS)

# --- Quarter-flag coding: thresholds for the empirical determination --
# The rule: among respondents who report the event, exactly one quarter
# flag should be set. Whichever (event code, flag code) pair delivers
# that is the coding.
Q_MIN_EVENTS    <- 25     # below this a wave is reported, not judged
Q_SHARE_MIN     <- 0.90   # winner must reach this share of one-flag cases
Q_MARGIN_MIN    <- 0.25   # and beat the runner-up by this much

# --- Per-wave presence accumulator -----------------------------------
.v17_presence <- new.env(parent = emptyenv())
.v17_presence$rows <- list()
.v17_presence$qcode <- list()

# --- facts determined inside process_all_waves and needed after it
.v21_facts <- new.env(parent = emptyenv())
.v21_facts$super_partner_identical <- NA_real_
.v21_facts$super_couple_waves      <- NA_integer_
# which waves actually ran this session. Every per-wave audit is
# written by process_wave_complete(), and a wave restored from checkpoint
# never calls it, so without this the audits cannot tell "absent from the
# release" from "not looked at today".
.v21_facts$waves_processed          <- integer(0)
.v21_facts$waves_cached             <- integer(0)
# set inside process_all_waves so the fingerprint block can name
# the cache state the panel was built under without re-deriving it.
.v21_facts$force_reextract          <- NA
.v21_facts$checkpoint_version       <- NA_character_

# --- First-resolving-candidate reader --------------------------------
# Returns the first candidate stem present in the data, cleaned by the
# usual HILDA missing-code rule, and records which stem was used.
pick_first_numeric <- function(data, v, stems, zero_valid = TRUE,
                               label = NULL) {
  for (st in stems) {
    nm <- v[[st]]
    if (!is.null(nm) && !is.na(nm) && nm %in% names(data)) {
      if (!is.null(label))
        .v17_presence$rows[[paste0("pick_", label)]] <- st
      return(if (zero_valid) safe_numeric_zero(data, nm)
             else safe_numeric(data, nm))
    }
  }
  rep(NA_real_, nrow(data))
}

# VARIABLE MAP (shared by the processor and the checkpoint hash)
get_wave_vars <- function(wave_letter) {
  
  v <- list(
    
    capj    = paste0(wave_letter, "capj"),    # Calendar DV: % of last financial year in jobs
    
    # Demographics
    hgage = paste0(wave_letter, "hgage"),
    hgsex = paste0(wave_letter, "hgsex"),
    mrcurr = paste0(wave_letter, "mrcurr"),
    
    # Employment
    esdtl = paste0(wave_letter, "esdtl"),
    wscei = paste0(wave_letter, "wscei"),
    # wscei leaves out salary sacrifice and wsces includes it.
    wsces = paste0(wave_letter, "wsces"),   # current, all jobs, INC sacrifice
    # Imputation flags for the main outcome.
    wscef = paste0(wave_letter, "wscef"),   # imputation flag, wscei
    wscsf = paste0(wave_letter, "wscsf"),   # imputation flag, wsces
    wsfef = paste0(wave_letter, "wsfef"),   # imputation flag, wsfei
    # Employer non-cash benefits.
    nbcm    = paste0(wave_letter, "nbcm"),    # weekly value, main job, pre-imp
    nbcmi   = paste0(wave_letter, "nbcmi"),   # same, imputed
    nbcmf   = paste0(wave_letter, "nbcmf"),   # imputation flag
    # nbcmany is the has-any indicator. It is
    # NOT in the manual's Table 4.24, so it is asserted rather than
    # verified; noncash_any_value below derives the same margin from the
    # DV and does not depend on it resolving.
    nbcmany = paste0(wave_letter, "nbcmany"), # has any non-cash benefit
    # wscei covers all jobs and nbcm the main job only. nbco is the same item for
    # the other jobs, and weekly_compensation uses the sum of the two.
    nbco    = paste0(wave_letter, "nbco"),    # weekly value, other jobs
    nbcoi   = paste0(wave_letter, "nbcoi"),   # same, imputed
    nbcof   = paste0(wave_letter, "nbcof"),   # imputation flag
    # Employer child care.
    nbcmcca = paste0(wave_letter, "nbcmcca"), # employer child care, amount
    nbcmccr = paste0(wave_letter, "nbcmccr"), # employer child care, receipt
    jbhruc = paste0(wave_letter, "jbhruc"),  # Hours/week usually worked, ALL JOBS
    
    # Financial year income
    wsfei = paste0(wave_letter, "wsfei"),   # FY gross wages & salary
    # wsfes is the SAME wages & salary including salary sacrifice, NOT
    # self-employment income. Available from wave 10 onward only, so the
    # construction below falls back to wsfei where it is absent.
    wsfes = paste0(wave_letter, "wsfes"),   # FY wages & salary inc salary sacrifice
    ccactci = paste0(wave_letter, "ccactci"),   # annual childcare cost
    
    # ---- Broader income aggregates ----
    bnfapti = paste0(wave_letter, "bnfapti"), # FY Australian public transfers, imputed
    # THE p/n PAIR RULE: the positive and negative halves are read together, as
    # for business income.
    tifditn = paste0(wave_letter, "tifditn"),
    tifefn  = paste0(wave_letter, "tifefn"),
    hifditn = paste0(wave_letter, "hifditn"),
    tifditp = paste0(wave_letter, "tifditp"), # FY total income, disposable, +ve
    tifefp  = paste0(wave_letter, "tifefp"),  # FY total income, gross, +ve
    hifditp = paste0(wave_letter, "hifditp"), # HH FY disposable income, +ve
    hifefn  = paste0(wave_letter, "hifefn"),
    hifefp  = paste0(wave_letter, "hifefp"),  # HH FY gross regular, p half
    
    # ---- employment-history decomposition ----
    # HILDA's history stocks partition time since leaving full-time education:
    # ehtse time since leaving FT education [THE DENOMINATOR] ehtjb time in
    # paid work (already mapped above) ehtuj time unemployed AND looking for
    # work ehto time not working and NOT looking (the OLF component) ehttot
    # NPQ:A28 manual total, cross-check only Identity: ehtse ~ ehtjb + ehtuj +
    # ehto. ehtse is NOT a self-employment stock; the "se" is "since
    # education".
    ehtse   = paste0(wave_letter, "ehtse"),   # Time since FT education (DENOM)
    ehtuj   = paste0(wave_letter, "ehtuj"),   # Total years unemployed, looking
    ehto    = paste0(wave_letter, "ehto"),    # Total years not working, not looking
    ehttot  = paste0(wave_letter, "ehttot"),  # Total years since leaving FT education
    alup    = paste0(wave_letter, "alup"),    # Days of unpaid leave, last 12 months (W5+)
    
    # ---- main-job hours (all-jobs hours is jbhruc, mapped above) ----
    # Hours in a second job are jbhruc - jbmhruc.
    jbmhruc = paste0(wave_letter, "jbmhruc"), # Hours per week, MAIN job
    
    # Education - Main
    edhigh1 = paste0(wave_letter, "edhigh1"),
    edhists = paste0(wave_letter, "edhists"),
    edsscmp = paste0(wave_letter, "edsscmp"),  # CPQ school completion
    
    # Education - Completed (edqro*)
    edqrodc = paste0(wave_letter, "edqrodc"),  # Doctorate completed
    edqroms = paste0(wave_letter, "edqroms"),  # Masters completed
    edqrogd = paste0(wave_letter, "edqrogd"),  # Graduate diploma completed
    edqrogc = paste0(wave_letter, "edqrogc"),  # Graduate certificate completed
    edqrohd = paste0(wave_letter, "edqrohd"),  # Honours bachelor completed
    edqrobd = paste0(wave_letter, "edqrobd"),  # Bachelor completed
    edqroad = paste0(wave_letter, "edqroad"),  # Associate degree completed
    edqroav = paste0(wave_letter, "edqroav"),  # Advanced diploma completed
    edqrodp = paste0(wave_letter, "edqrodp"),  # Diploma completed
    edqrodn = paste0(wave_letter, "edqrodn"),  # Diploma nursing completed
    edqroc4 = paste0(wave_letter, "edqroc4"),  # Certificate IV completed
    edqroc3 = paste0(wave_letter, "edqroc3"),  # Certificate III completed
    edqroc2 = paste0(wave_letter, "edqroc2"),  # Certificate II completed
    edqroc1 = paste0(wave_letter, "edqroc1"),  # Certificate I completed
    edqrocd = paste0(wave_letter, "edqrocd"),  # Certificate unknown level completed
    edqrosh = paste0(wave_letter, "edqrosh"),  # Secondary school highest completed
    edqrosl = paste0(wave_letter, "edqrosl"),  # Secondary school lower completed
    
    # Education - Obtained (edqo*)
    edqodc = paste0(wave_letter, "edqodc"),   # Doctorate obtained
    edqoms = paste0(wave_letter, "edqoms"),   # Masters obtained
    edqogd = paste0(wave_letter, "edqogd"),   # Graduate diploma obtained
    edqogc = paste0(wave_letter, "edqogc"),   # Graduate certificate obtained
    edqohd = paste0(wave_letter, "edqohd"),   # Honours bachelor obtained
    edqobd = paste0(wave_letter, "edqobd"),   # Bachelor obtained
    edqoad = paste0(wave_letter, "edqoad"),   # Associate degree obtained
    edqoav = paste0(wave_letter, "edqoav"),   # Advanced diploma obtained
    edqodp = paste0(wave_letter, "edqodp"),   # Diploma obtained
    edqodn = paste0(wave_letter, "edqodn"),   # Diploma nursing obtained
    edqoc4 = paste0(wave_letter, "edqoc4"),   # Certificate IV obtained
    edqoc3 = paste0(wave_letter, "edqoc3"),   # Certificate III obtained
    edqoc2 = paste0(wave_letter, "edqoc2"),   # Certificate II obtained
    edqoc1 = paste0(wave_letter, "edqoc1"),   # Certificate I obtained
    edqocd = paste0(wave_letter, "edqocd"),   # Certificate unknown level obtained
    edqota = paste0(wave_letter, "edqota"),   # Trade certificate obtained
    edqotc = paste0(wave_letter, "edqotc"),   # Technical certificate obtained
    edqonq = paste0(wave_letter, "edqonq"),   # Nursing qualification obtained
    edqotq = paste0(wave_letter, "edqotq"),   # Teaching qualification obtained
    # The edqo* battery has no business field.
    edqosh = paste0(wave_letter, "edqosh"),   # Secondary school highest obtained
    edqosl = paste0(wave_letter, "edqosl"),   # Secondary school lower obtained 
    
    # Nursing-specific qualifications
    ednrsdc = paste0(wave_letter, "ednrsdc"), # Nursing doctorate
    ednrsms = paste0(wave_letter, "ednrsms"), # Nursing masters
    ednrsgd = paste0(wave_letter, "ednrsgd"), # Nursing graduate diploma
    ednrsbd = paste0(wave_letter, "ednrsbd"), # Nursing bachelor
    ednrshd = paste0(wave_letter, "ednrshd"), # Nursing honours
    ednrsav = paste0(wave_letter, "ednrsav"), # Nursing advanced diploma
    ednrsdp = paste0(wave_letter, "ednrsdp"), # Nursing diploma
    ednrsc3 = paste0(wave_letter, "ednrsc3"), # Nursing certificate III
    ednrstd = paste0(wave_letter, "ednrstd"), # Registered Nurse qualification
    
    # Teaching-specific qualifications  
    edtchdc = paste0(wave_letter, "edtchdc"), # Teaching doctorate
    edtchms = paste0(wave_letter, "edtchms"), # Teaching masters
    edtchgd = paste0(wave_letter, "edtchgd"), # Teaching graduate diploma
    edtchgc = paste0(wave_letter, "edtchgc"), # Teaching graduate certificate
    edtchhd = paste0(wave_letter, "edtchhd"), # Teaching honours
    edtchbd = paste0(wave_letter, "edtchbd"), # Teaching bachelor
    edtchts = paste0(wave_letter, "edtchts"), # Trained Secondary Teachers Cert
    edtchtp = paste0(wave_letter, "edtchtp"), # Primary Teaching Cert
    edtchdp = paste0(wave_letter, "edtchdp"), # Teaching diploma
    edtchav = paste0(wave_letter, "edtchav"), # Teaching advanced diploma
    
    #Training
    jttdays  = paste0(wave_letter, "jttdays"),   # Number of days attended training course
    jtthrs   = paste0(wave_letter, "jtthrs"),    # Average number of training hours per course day
    jttnum   = paste0(wave_letter, "jttnum"),    # Number of different training courses attended last 12 months
    jttopot  = paste0(wave_letter, "jttopot"),   # Job-related training at some other place - in your own time
    jttopwt  = paste0(wave_letter, "jttopwt"),   # Job-related training at some other place - during paid work time
    jttpeot  = paste0(wave_letter, "jttpeot"),   # Job-related training at place of employment - in your own time
    jttpewt  = paste0(wave_letter, "jttpewt"),    # Job-related training at place of employment - during paid work time
    # E6, the gate the whole module hangs off. Everything above is
    # asked only of respondents who answer this one, so its missingness
    # is the difference between "did not train" and "was never asked",
    # and without it the seven items above cannot tell the two apart.
    jttrwrk  = paste0(wave_letter, "jttrwrk"),   # E6 Taken part in any work related training in past 12 months
    
    # Experience and tenure
    ehtjb = paste0(wave_letter, "ehtjb"),
    jbempt = paste0(wave_letter, "jbempt"),
    jbocct = paste0(wave_letter, "jbocct"),
    
    # Job characteristics
    jbcasab = paste0(wave_letter, "jbcasab"),
    jbmhl = paste0(wave_letter, "jbmhl"),
    jbmsl = paste0(wave_letter, "jbmsl"),
    jbmsch = paste0(wave_letter, "jbmsch"),
    jbmday = paste0(wave_letter, "jbmday"),
    jbhrcpr = paste0(wave_letter, "jbhrcpr"),
    jbpmfhr = paste0(wave_letter, "jbpmfhr"),
    jbmtuea = paste0(wave_letter, "jbmtuea"),
    jbmmply = paste0(wave_letter, "jbmmply"),
    jbmemsz = paste0(wave_letter, "jbmemsz"),
    jbmems2 = paste0(wave_letter, "jbmems2"),
    jbmmwp  = paste0(wave_letter, "jbmmwp"),     # 2 = employer has one workplace (to wave 21)
    jbmwps  = paste0(wave_letter, "jbmwps"),     # people at the workplace (waves 5 to 21)
    jbptrea = paste0(wave_letter, "jbptrea"),
    
    # Occupation and Industry
    jbmo61 = paste0(wave_letter, "jbmo61"),
    jbmi61 = paste0(wave_letter, "jbmi61"),
    edpsfdn = paste0(wave_letter, "edpsfdn"),
    
    # Children - household counts
    hhd0_4 = paste0(wave_letter, "hhd0_4"),
    hhd5_9 = paste0(wave_letter, "hhd5_9"),
    hhd1014 = paste0(wave_letter, "hhd1014"),
    hhd1524 = paste0(wave_letter, "hhd1524"),
    ncchk = paste0(wave_letter, "ncchk"),
    ncany = paste0(wave_letter, "ncany"),
    
    # ---- Fertility history (tc* prefix) ----
    # tchad: History variable — total children ever had (bio + adopted)
    #   Available most waves as History or PQ/NPQ. Absorbing: once > 0, stays > 0.
    tchad   = paste0(wave_letter, "tchad"),     # History: Total children ever had
    tchadn  = paste0(wave_letter, "tchadn"),    # Total children ever had (NPQ version)
    tchave  = paste0(wave_letter, "tchave"),     # Number of children (CPQ version)
    tchch   = paste0(wave_letter, "tchch"),      # Check G1: has ever had children (fertility module waves)
    
    # Own children counts (DV — available ALL waves)
    tcr     = paste0(wave_letter, "tcr"),        # DV: Number of own resident children
    tcnr    = paste0(wave_letter, "tcnr"),       # DV: Number of own non-resident children
    tcyng   = paste0(wave_letter, "tcyng"),      # DV: Age youngest own child (excl step/foster/grand)
    tcdied  = paste0(wave_letter, "tcdied"),     # History: Total children since died
    
    # Own resident children by age group (DV — all waves)
    tcr04   = paste0(wave_letter, "tcr04"),      # Resident own + step/foster/grand aged 0-4
    tcr514  = paste0(wave_letter, "tcr514"),     # Same, aged 5-14
    tcr1524 = paste0(wave_letter, "tcr1524"),    # Same, aged 15-24
    tcr25   = paste0(wave_letter, "tcr25"),      # Same, aged 25+
    
    # Own non-resident children by age group (DV — all waves)
    # tcn*, not tcnr*. The total IS tcnr, above, but HILDA drops
    # the r for the age bands. All four are thirteen waves at 74.9%.
    tcn04   = paste0(wave_letter, "tcn04"),      # Non-resident own children aged 0-4
    tcn514  = paste0(wave_letter, "tcn514"),     # Same, aged 5-14
    tcn1524 = paste0(wave_letter, "tcn1524"),    # Same, aged 15-24
    tcn25   = paste0(wave_letter, "tcn25"),      # Same, aged 25+
    
    # Step/foster/grandchildren
    rcstepg = paste0(wave_letter, "rcstepg"),    # responsible for a resident step/foster/grandchild
    rcstepn = paste0(wave_letter, "rcstepn"),    # N resident step/foster/grandchildren, no parent in HH
    
    # Child ages (for computing age at first birth)
    rcage1  = paste0(wave_letter, "rcage1"),     # Age of resident child 1
    rcage2  = paste0(wave_letter, "rcage2"),     # Age of resident child 2
    rcage3  = paste0(wave_letter, "rcage3"),     # Age of resident child 3
    ncage1  = paste0(wave_letter, "ncage1"),     # Age of non-resident child 1
    ncage2  = paste0(wave_letter, "ncage2"),     # Age of non-resident child 2
    
    # ---- Parenting attitudes ----
    paresp  = paste0(wave_letter, "paresp"),     # Has parenting responsibilities, children <= 17
    pahard  = paste0(wave_letter, "pahard"),      # "Being a parent is harder than I thought"
    patird  = paste0(wave_letter, "patird"),      # "I often feel tired/exhausted from children's needs"
    patrap  = paste0(wave_letter, "patrap"),      # "I feel trapped by my responsibilities as a parent"
    pashare = paste0(wave_letter, "pashare"),     # "Do fair share of looking after children"
    
    # ---- Pregnancy (fertility module waves: 15, 19, 23 in our panel) ----
    ftcpg   = paste0(wave_letter, "ftcpg"),      # Currently pregnant
    ftcppg  = paste0(wave_letter, "ftcppg"),     # Partner currently pregnant
    ftipg   = paste0(wave_letter, "ftipg"),      # Check if self or partner currently pregnant
    ftcpgm  = paste0(wave_letter, "ftcpgm"),     # Expected birth month
    ftcpgy  = paste0(wave_letter, "ftcpgy"),     # Expected birth year
    
    # ---- Other parent / partner info ----
    ncesop  = paste0(wave_letter, "ncesop"),     # Employment status of the other parent
    prlpli  = paste0(wave_letter, "prlpli"),     # Living with partner when last interviewed
    hhrhid  = paste0(wave_letter, "hhrhid"),     # Household ID (changes when people move)
    hhpxid  = paste0(wave_letter, "hhpxid"),     # Partner's cross-wave person ID (direct link)
    
    # ---- Job satisfaction & workplace quality ----
    # jbmsall, not josat. "C33f Overall job satisfaction",
    # thirteen waves, asked of the employed.
    jbmsall = paste0(wave_letter, "jbmsall"),     # Overall job satisfaction
    jompf   = paste0(wave_letter, "jompf"),       # "I get paid fairly for things I do"
    jomini  = paste0(wave_letter, "jomini"),      # "My job requires me to take initiative"
    jomsf   = paste0(wave_letter, "jomsf"),       # "I have a secure future in my job"
    jomwf   = paste0(wave_letter, "jomwf"),       # "I worry about the future of my job"
    jomls_say = paste0(wave_letter, "jomls"),     # "I have a lot of say about what happens on my job"
    jbnewjs = paste0(wave_letter, "jbnewjs"),     # Looked for new job in last 4 weeks
    jbmplej = paste0(wave_letter, "jbmplej"),   # C25 % chance leave job voluntarily, 12 months
    jbmploj = paste0(wave_letter, "jbmploj"),   # C26 % chance lose job, 12 months
    jbmpgj  = paste0(wave_letter, "jbmpgj"),    # C27 % chance find and accept a job at least as good
    
    # ---- Life-satisfaction domains (SCQ, all waves; 0-10 scale) ----
    # losat is the overall measure.
    losat   = paste0(wave_letter, "losat"),       # Overall life satisfaction
    losateo = paste0(wave_letter, "losateo"),     # Employment opportunities
    losatfs = paste0(wave_letter, "losatfs"),     # Financial situation
    losatft = paste0(wave_letter, "losatft"),     # Amount of free time
    losathl = paste0(wave_letter, "losathl"),     # The home you live in
    losatlc = paste0(wave_letter, "losatlc"),     # Feeling part of local community
    losatnl = paste0(wave_letter, "losatnl"),     # The neighbourhood
    losatsf = paste0(wave_letter, "losatsf"),     # How safe you feel
    losatyh = paste0(wave_letter, "losatyh"),     # Your health
    
    # ---- Life events (asked annually — all waves) ----
    leprg   = paste0(wave_letter, "leprg"),      # Life event: pregnancy/birth of new child
    lemar   = paste0(wave_letter, "lemar"),      # Life event: got married
    lesep   = paste0(wave_letter, "lesep"),      # Life event: separated from spouse
    lejob   = paste0(wave_letter, "lejob"),      # Life event: changed jobs
    lefrd   = paste0(wave_letter, "lefrd"),      # Life event: fired/made redundant
    lemvd   = paste0(wave_letter, "lemvd"),      # Life event: moved residence
    
    # ---- the birth event, its quarter flags, and leave ----
    # HILDA carries two life events here: leprg is SCQ B23d, pregnancy, and lebth
    # is SCQ B23e, birth or adoption of a new child.
    lebth    = paste0(wave_letter, "lebth"),
    lebthq1  = paste0(wave_letter, "lebthq1"),
    lebthq2  = paste0(wave_letter, "lebthq2"),
    lebthq3  = paste0(wave_letter, "lebthq3"),
    lebthq4  = paste0(wave_letter, "lebthq4"),
    lebthna  = paste0(wave_letter, "lebthna"),   # reported, quarter declined
    leprgq1  = paste0(wave_letter, "leprgq1"),
    leprgq2  = paste0(wave_letter, "leprgq2"),
    leprgq3  = paste0(wave_letter, "leprgq3"),
    leprgq4  = paste0(wave_letter, "leprgq4"),
    leprgna  = paste0(wave_letter, "leprgna"),
    
    # Leave, study, and the cost and aims of training
    nlreapm  = paste0(wave_letter, "nlreapm"),   # not looking: pregnancy/maternity leave
    edcqen   = paste0(wave_letter, "edcqen"),    # currently enrolled in a course
    edfts    = paste0(wave_letter, "edfts"),     # DV: full-time student
    jttrcst  = paste0(wave_letter, "jttrcst"),   # contributed to the cost
    jttrdsg  = paste0(wave_letter, "jttrdsg"),   # aim: develop skills generally
    jttrisc  = paste0(wave_letter, "jttrisc"),   # aim: improve skills, current job
    jttrpfj  = paste0(wave_letter, "jttrpfj"),   # aim: prepare for a future job
    # The rest of the aim items (E12). jttros, jttrdk and jttrrf are other,
    # don't know and refused, and carry no aim.
    jttrhgs  = paste0(wave_letter, "jttrhgs"),   # aim: help getting started
    jttrmps  = paste0(wave_letter, "jttrmps"),   # aim: maintain professional status
    jttrhsc  = paste0(wave_letter, "jttrhsc"),   # aim: health and safety
    # Don't know and refused on the same battery, read so that a
    # trainee who could not say what the training was for is missing on
    # the aims rather than zero on all six. jttros, "other", stays unread:
    # a zero on a listed aim is correct for a trainee whose aim was
    # something else.
    jttrdk   = paste0(wave_letter, "jttrdk"),    # aims: don't know
    jttrrf   = paste0(wave_letter, "jttrrf"),    # aims: refused
    
    # Occupation below one digit: jbmo62 is 2-digit ANZSCO, jbmo6s the AUSEI06 score.
    jbmo62   = paste0(wave_letter, "jbmo62"),
    jbmo6s   = paste0(wave_letter, "jbmo6s"),
    
    # ---- paid parental leave (PPL) inside the pay measures ----
    wscplre  = paste0(wave_letter, "wscplre"),   # F30d PPL inside current wages
    wsfplre  = paste0(wave_letter, "wsfplre"),   # F61e PPL inside FY income
    # The release has no imputed version of either item.
    # Entitlement to paid parental leave, and its receipt.
    jowppml  = paste0(wave_letter, "jowppml"),   # SCQ:D3a paid maternity entitlement
    jowpppl  = paste0(wave_letter, "jowpppl"),   # SCQ:D3b paid paternity entitlement
    bncppl   = paste0(wave_letter, "bncppl"),    # F30a PPL received, current
    bncppla  = paste0(wave_letter, "bncppla"),   # F30b amount of latest payment
    bncpplw  = paste0(wave_letter, "bncpplw"),   # F30c weeks that payment covered
    bnfppl   = paste0(wave_letter, "bnfppl"),    # F61a PPL received, financial year
    bnfppla  = paste0(wave_letter, "bnfppla"),   # F61c annual amount
    # THE HOW-ANSWERED FLAG for each receipt item.
    bnfpplh  = paste0(wave_letter, "bnfpplh"),   # F61cd how answered, FY
    # THE INTERVIEW DATE, and it does more than date a birth. Every
    # reference-period item in this panel is anchored on it.
    hhidate  = paste0(wave_letter, "hhidate"),   # PQ date of interview, the person's own
    hhhqivw  = paste0(wave_letter, "hhhqivw"),   # HQ date of interview, the household's
    bnfpplw  = paste0(wave_letter, "bnfpplw"),   # F61b weeks received
    # alop IS NOT PARENTAL LEAVE.
    alop     = paste0(wave_letter, "alop"),      # DV: days of ALL paid
    # The origin occupation of a move.
    pjoto62  = paste0(wave_letter, "pjoto62"),   # CPQ:D30 prev job if unemployed
    pjoto6s  = paste0(wave_letter, "pjoto6s"),   # ... AUSEI06 status
    ujljo62  = paste0(wave_letter, "ujljo62"),   # NPQ:D29 last job if not in work
    ujljo6s  = paste0(wave_letter, "ujljo6s"),   # ... AUSEI06 status
    pjoo62   = paste0(wave_letter, "pjoo62"),    # CPQ:C52 prev job if job changed
    pjoo6s   = paste0(wave_letter, "pjoo6s"),    # ... AUSEI06 status. Eight waves.
    
    # ---- time use beyond housework, and wealth -------------------
    lshrcar  = paste0(wave_letter, "lshrcar"),   # hours: caring for disabled spouse/relative
    lshrchd  = paste0(wave_letter, "lshrchd"),   # hours: playing with your children
    lshrcom  = paste0(wave_letter, "lshrcom"),   # hours: travelling to and from work
    lshrvol  = paste0(wave_letter, "lshrvol"),   # hours: volunteer or charity work
    # Wealth module runs every four waves: 14, 18 and 22 inside 12-24.
    hwsupei  = paste0(wave_letter, "hwsupei"),
    hwnwip   = paste0(wave_letter, "hwnwip"),
    hwnwin   = paste0(wave_letter, "hwnwin"),
    
    # Housework and care
    lshrhw = paste0(wave_letter, "lshrhw"),
    lshrerr = paste0(wave_letter, "lshrerr"),    # hours per week, household errands
    lshrod  = paste0(wave_letter, "lshrod"),     # hours per week, outdoor tasks
    
    # ---- Social capital / networking ----
    lsclub  = paste0(wave_letter, "lsclub"),     # Active member of sporting/community/professional org (1=Yes)
    lssocal = paste0(wave_letter, "lssocal"),    # Social gathering frequency (1=every day ... 7=never)
    
    # Flexibility
    jomflex = paste0(wave_letter, "jomflex"),
    jowpfx = paste0(wave_letter, "jowpfx"),
    
    # Commute
    jbmlkr = paste0(wave_letter, "jbmlkr"),
    
    # Parental background
    fmmsch = paste0(wave_letter, "fmmsch"),
    fmfsch = paste0(wave_letter, "fmfsch"),
    
    # ---- self-employment and business income ----
    # Where a name is NA, safe_numeric returns NA columns and the derived variables
    # are NA throughout.
    emptype = if (is.na(V7_EMPTYPE)) NA_character_
    else paste0(wave_letter, V7_EMPTYPE),
    # INDEPENDENT cross-check on the employment-status measure.
    bifhave = paste0(wave_letter, "bifhave"),
    businc  = if (all(is.na(V7_BUSINC))) NA_character_
    else paste0(wave_letter, V7_BUSINC),
    
    # Geography and weights
    hhstate = paste0(wave_letter, "hhstate"),
    hhsos = paste0(wave_letter, "hhsos"),
    hhwtrps = paste0(wave_letter, "hhwtrps"),
    hhwtrp = paste0(wave_letter, "hhwtrp"),
    lnwtrp = paste0(wave_letter, "lnwtrp")    # DV: Responding person longitudinal weight
  )
  
  v
}


# =====================================================================
# MAIN PROCESSING FUNCTION WITH ALL VARIABLES
# =====================================================================

process_wave_complete <- function(wave_num, data_dir, wpi_data) {
  
  wave_letter <- letters[wave_num]
  year_val <- 2000 + wave_num
  cat("\n===========================================\n")
  cat("Processing Wave", wave_num, "(", wave_letter, ") - Year", year_val, "\n")
  cat("===========================================\n")
  
  # Find file. HILDA names embed the RELEASE, not the wave:
  # Combined_<waveletter><release>0c.dta (e.g. wave 12 in Release 24 is
  # Combined_l240c.dta). Match any release for this wave letter and take
  # the most recent if several releases coexist in the folder.
  file_path <- find_wave_file(wave_letter, wave_num)
  if (!is.null(file_path)) cat("  Found file:", basename(file_path), "\n")
  
  if(is.null(file_path)) {
    cat("  ERROR: No file found for wave", wave_num, "\n")
    return(NULL)
  }
  
  # The file is read after the variable map `v` below, so that only the columns this
  # script uses are loaded from the ~6,000-column Combined file.
  
  # Get WPI deflator for this wave
  wave_deflator <- wpi_data$deflator[wpi_data$wave == wave_num]
  
  # ============================
  # COMPLETE VARIABLE MAPPING
  # ============================
  
  # the map is built by the shared get_wave_vars() so the
  # checkpoint hash fingerprints exactly what the loader reads.
  v <- get_wave_vars(wave_letter)
  
  # ============================
  # STEP 1: CORE VARIABLES
  # ============================
  
  cat("  Step 1: Core variables...\n")
  
  # Load data (column-restricted): reading only the mapped columns plus the
  # cross-wave id cuts read time and peak memory by roughly an order of
  # magnitude versus reading the full Combined file. any_of() tolerates
  # variables absent in a given wave; the safe_numeric helpers return NA columns
  # for those.
  needed_cols <- unique(c("xwaveid", unlist(v)))
  needed_cols <- needed_cols[!is.na(needed_cols)]
  raw <- haven::read_dta(file_path, col_select = dplyr::any_of(needed_cols))
  # Report once how hhidate is stored.
  .report_date_type(raw, v$hhidate)
  # How far the date of the household questionnaire is from the person's own interview.
  .gap <- abs(as.numeric(safe_date(raw, v$hhidate) - safe_date(raw, v$hhhqivw)))
  if (any(!is.na(.gap)))
    cat(sprintf(paste("  Interview dates: the household's differs from the person's",
                      "for %.1f%%, by more than 30 days for %.1f%%\n"),
                100 * mean(.gap > 0, na.rm = TRUE), 100 * mean(.gap > 30, na.rm = TRUE)))
  rm(.gap)
  cat("  Loaded:", format(nrow(raw), big.mark = ","), "observations,",
      ncol(raw), "of", length(needed_cols), "mapped columns\n")
  
  # ---- FULL-MAP PRESENCE AUDIT ---------------------------------
  .absent_now <- setdiff(needed_cols, names(raw))
  .v17_presence$mapabsent[[paste0("w", wave_num)]] <- data.frame(
    wave = wave_num, mnemonic = .absent_now,
    stem = sub(paste0("^", wave_letter), "", .absent_now),
    stringsAsFactors = FALSE
  )
  if (length(.absent_now))
    cat(sprintf("  Mapped but ABSENT from this file: %d (%s%s)\n",
                length(.absent_now),
                paste(utils::head(.absent_now, 12), collapse = ", "),
                if (length(.absent_now) > 12) ", ..." else ""))
  
  # ---- HARD RESOLUTION CHECK ------------------------------------
  v7_named <- c(emptype = v$emptype, businc = v$businc)
  v7_named <- v7_named[!is.na(v7_named)]
  if (length(v7_named)) {
    v7_absent <- v7_named[!(v7_named %in% names(raw))]
    if (length(v7_absent)) {
      stop("mnemonic(s) named but ABSENT from ", basename(file_path), ": ",
           paste(sprintf("%s -> '%s'", names(v7_absent), v7_absent),
                 collapse = "; "),
           ". Confirm the name in the data dictionary. ",
           "Set the constant to NA_character_ to build without it.",
           call. = FALSE)
    }
    cat("  mnemonics resolved:",
        paste(v7_named, collapse = ", "), "\n")
  }
  
  # ---- PRESENCE REPORT (per wave, printed) ---------------------
  # Not a stop. A wave that lacks an item should degrade, not halt, but it must be
  # visible.
  .v17_row <- data.frame(
    wave = wave_num,
    stem = V17_REPORT_STEMS,
    name = vapply(V17_REPORT_STEMS,
                  function(st) { nm <- v[[st]]
                  if (is.null(nm)) NA_character_ else as.character(nm) },
                  character(1)),
    stringsAsFactors = FALSE
  )
  .v17_row$present <- !is.na(.v17_row$name) & .v17_row$name %in% names(raw)
  .v17_row$nonmissing <- vapply(seq_len(nrow(.v17_row)), function(i) {
    if (!.v17_row$present[i]) return(NA_real_)
    mean(!is.na(safe_numeric(raw, .v17_row$name[i])))
  }, numeric(1))
  .v17_presence$rows[[paste0("w", wave_num)]] <- .v17_row
  
  cat(sprintf("  presence, wave %d: %d of %d mnemonics present\n",
              wave_num, sum(.v17_row$present), nrow(.v17_row)))
  for (i in seq_len(nrow(.v17_row))) {
    cat(sprintf("    %-9s %-10s %-7s %s\n",
                .v17_row$stem[i],
                ifelse(is.na(.v17_row$name[i]), "-", .v17_row$name[i]),
                ifelse(.v17_row$present[i], "PRESENT", "ABSENT"),
                ifelse(is.na(.v17_row$nonmissing[i]), "",
                       sprintf("non-missing %5.1f%%",
                               100 * .v17_row$nonmissing[i]))))
  }
  .v17_conf <- .v17_row[.v17_row$stem %in% V17_CONFIRMED_STEMS, ]
  if (any(!.v17_conf$present))
    cat(sprintf("    NOTE: %d confirmed-present mnemonic(s) missing this wave: %s\n",
                sum(!.v17_conf$present),
                paste(.v17_conf$stem[!.v17_conf$present], collapse = ", ")))
  
  # ---- QUARTER-FLAG CODING, DETERMINED RATHER THAN ASSUMED -----
  # The flags are four separate binaries, not one categorical.
  .q_families <- list(
    lebth = c("lebthq1", "lebthq2", "lebthq3", "lebthq4"),
    leprg = c("leprgq1", "leprgq2", "leprgq3", "leprgq4")
  )
  q_code <- list()
  for (fam in names(.q_families)) {
    ev_nm  <- v[[fam]]
    fl_nms <- unlist(v[.q_families[[fam]]], use.names = FALSE)
    fl_ok  <- !is.na(fl_nms) & fl_nms %in% names(raw)
    if (is.null(ev_nm) || is.na(ev_nm) || !(ev_nm %in% names(raw)) ||
        sum(fl_ok) < 4L) {
      q_code[[fam]] <- list(event = NA_integer_, flag = NA_integer_,
                            share = NA_real_, n = 0L)
      cat(sprintf("    [quarter] %s: event or flags absent; coding undetermined\n",
                  fam))
      next
    }
    ev <- safe_numeric(raw, ev_nm)
    fl <- vapply(fl_nms, function(n) safe_numeric(raw, n),
                 numeric(nrow(raw)))
    grid <- expand.grid(event = c(1L, 2L), flag = c(1L, 2L),
                        KEEP.OUT.ATTRS = FALSE)
    grid$n <- NA_integer_
    grid$share_one <- NA_real_
    for (i in seq_len(nrow(grid))) {
      sel <- which(!is.na(ev) & ev == grid$event[i])
      grid$n[i] <- length(sel)
      if (!length(sel)) next
      k <- rowSums(fl[sel, , drop = FALSE] == grid$flag[i], na.rm = TRUE)
      grid$share_one[i] <- mean(k == 1L)
    }
    cat(sprintf("    [quarter] %s coding grid, wave %d:\n", fam, wave_num))
    for (i in seq_len(nrow(grid)))
      cat(sprintf("        event==%d, flag==%d : n=%6d  one-flag share=%s\n",
                  grid$event[i], grid$flag[i], grid$n[i],
                  ifelse(is.na(grid$share_one[i]), "   n/a",
                         sprintf("%6.3f", grid$share_one[i]))))
    elig <- grid[!is.na(grid$share_one) & grid$n >= Q_MIN_EVENTS, ]
    if (!nrow(elig)) {
      q_code[[fam]] <- list(event = NA_integer_, flag = NA_integer_,
                            share = NA_real_, n = max(grid$n))
      cat(sprintf("        too few events (max n=%d < %d); reported, not judged\n",
                  max(grid$n), Q_MIN_EVENTS))
      next
    }
    elig <- elig[order(-elig$share_one), ]
    best <- elig[1, ]
    runner <- if (nrow(elig) > 1) elig$share_one[2] else 0
    if (best$share_one < Q_SHARE_MIN ||
        (best$share_one - runner) < Q_MARGIN_MIN) {
      stop("quarter-flag coding could not be determined for '", fam,
           "' in wave ", wave_num, ". Best pair (event==", best$event,
           ", flag==", best$flag, ") gives a one-flag share of ",
           sprintf("%.3f", best$share_one), " against a runner-up of ",
           sprintf("%.3f", runner), ", failing the thresholds (share >= ",
           Q_SHARE_MIN, ", margin >= ", Q_MARGIN_MIN,
           "). Inspect the grid above before deriving any quarter.",
           call. = FALSE)
    }
    q_code[[fam]] <- list(event = best$event, flag = best$flag,
                          share = best$share_one, n = best$n)
    cat(sprintf("        determined: event==%d is yes, flag==%d is set (share %.3f, n=%d)\n",
                best$event, best$flag, best$share_one, best$n))
  }
  .v17_presence$qcode[[paste0("w", wave_num)]] <- data.frame(
    wave = wave_num, family = names(q_code),
    event_code = vapply(q_code, function(z) z$event, integer(1)),
    flag_code  = vapply(q_code, function(z) z$flag,  integer(1)),
    one_flag_share = vapply(q_code, function(z) z$share, numeric(1)),
    n_events = vapply(q_code, function(z) as.integer(z$n), integer(1)),
    stringsAsFactors = FALSE, row.names = NULL
  )
  
  # Event yes-codes. The determination above is preferred; the life-event
  # family's documented 2 = yes is the fallback when a wave carried too
  # few events to judge. A DISAGREEMENT is printed, never absorbed.
  .yes_lebth <- if (!is.na(q_code$lebth$event)) q_code$lebth$event else 2L
  .yes_leprg <- if (!is.na(q_code$leprg$event)) q_code$leprg$event else 2L
  .set_lebth <- if (!is.na(q_code$lebth$flag))  q_code$lebth$flag  else NA_integer_
  .set_leprg <- if (!is.na(q_code$leprg$flag))  q_code$leprg$flag  else NA_integer_
  if (!is.na(q_code$lebth$event) && q_code$lebth$event != 2L)
    cat("    [quarter] WARNING: lebth yes-code determined as",
        q_code$lebth$event, "not the documented 2.\n")
  if (!is.na(q_code$leprg$event) && q_code$leprg$event != 2L)
    cat("    [quarter] WARNING: leprg yes-code determined as",
        q_code$leprg$event, "not the documented 2.\n")
  
  wave_data <- raw %>%
    mutate(
      # Identifiers
      person_id = as.character(xwaveid),
      wave = wave_num,
      year = year_val,
      
      # Demographics
      age = safe_numeric(., v$hgage),
      age_sq = age^2,
      # Release 24 has two codes, 1 for male and 2 for female. Wave 25 adds code 3,
      # "Another term", which must not count as male.
      female = case_when(safe_numeric(., v$hgsex) == 2 ~ 1,
                         safe_numeric(., v$hgsex) == 1 ~ 0),
      # NA-propagating: missing mrcurr must not be coded as unmarried.
      mrcurr_raw = safe_numeric(., v$mrcurr),
      married = ifelse(is.na(mrcurr_raw), NA_real_,
                       as.numeric(mrcurr_raw %in% c(1, 2))),
      
      # Employment
      esdtl_raw = safe_numeric(., v$esdtl),
      # NA-propagating: a missing esdtl must NOT be coded as non-employed
      # (%in% alone would map NA to 0). Code 7 is employed with usual hours
      # unknown (esbrd is 1), so full-time and part-time stay missing for it.
      employed = ifelse(is.na(esdtl_raw), NA_real_,
                        as.numeric(esdtl_raw %in% c(1, 2, 7))),
      fulltime = ifelse(esdtl_raw %in% 7, NA_real_,
                        ifelse(esdtl_raw == 1, 1, 0)),
      # numeric copies, for use in formulas
      married_num  = as.numeric(married),
      fulltime_num = as.numeric(fulltime),
      parttime = ifelse(esdtl_raw %in% 7, NA_real_,
                        ifelse(esdtl_raw == 2, 1, 0)),
      # fulltime is esdtl_raw == 1, so it is 0 for the unemployed and for those
      # out of the labour force as well as for part-time workers.
      fulltime_emp = ifelse(is.na(employed) | employed != 1, NA_real_,
                            fulltime),
      
      fy_share_employed = safe_numeric(., v$capj) / 100,
      fy_share_employed = ifelse(fy_share_employed > 1, NA_real_, fy_share_employed),
      # ---- annual earnings, single variable ----
      # wsfei and wsfes are the SAME quantity on two definitions (the latter
      # includes salary sacrifice), so they must NOT be summed. wsfes is preferred where available (wave 10 onward) because salary
      # sacrifice is part of compensation; wsfei is the fallback for earlier
      # waves and for person-waves where wsfes is missing.
      fy_wages        = safe_numeric_zero(., v$wsfei),
      fy_wages_inc_ss = safe_numeric_zero(., v$wsfes),
      annual_income   = coalesce(fy_wages_inc_ss, fy_wages),
      # Which definition annual_income came from. wsfes is unavailable
      # before wave 10, and salary sacrifice is concentrated among higher
      # earners, so a switch of source across waves would introduce a
      # level break. The panel starts at wave 12, so this should be
      # "inc_salary_sacrifice" almost everywhere.
      earnings_source_flag = case_when(
        !is.na(fy_wages_inc_ss) ~ "inc_salary_sacrifice",
        !is.na(fy_wages)        ~ "wages_only_fallback",
        TRUE                    ~ NA_character_
      ),
      # Salary sacrifice component, where both definitions are observed.
      salary_sacrifice = ifelse(
        is.na(fy_wages_inc_ss) | is.na(fy_wages), NA_real_,
        pmax(0, fy_wages_inc_ss - fy_wages)
      ),
      
      # ---- other income aggregates ----
      fy_benefits          = safe_numeric_zero(., v$bnfapti),
      # THE THREE INCOME AGGREGATES DISAGREE ON THREE THINGS, and the column
      # names hide all three.
      .fy_disp_p = safe_numeric_zero(., v$tifditp),
      .fy_disp_n = safe_numeric_zero(., v$tifditn),
      .fy_greg_p = safe_numeric_zero(., v$tifefp),
      .fy_greg_n = safe_numeric_zero(., v$tifefn),
      fy_income_disposable = ifelse(
        is.na(.fy_disp_p) & is.na(.fy_disp_n), NA_real_,
        dplyr::coalesce(.fy_disp_p, 0) - dplyr::coalesce(.fy_disp_n, 0)),
      fy_income_gross_regular = ifelse(
        is.na(.fy_greg_p) & is.na(.fy_greg_n), NA_real_,
        dplyr::coalesce(.fy_greg_p, 0) - dplyr::coalesce(.fy_greg_n, 0)),
      fy_income_gross      = fy_income_gross_regular,   # the same column under a shorter name
      # How many person-waves the negative half moves.
      fy_disposable_negative = .fy_disp_n,
      
      # ---- employment type and business income ----
      # emptype_raw is the raw code; is_employee / is_self_employed are derived
      # from EMPTYPE_EMPLOYEE. Check that code against the value labels of each
      # release: the CPQ and PQ versions of the question number the categories
      # differently.
      fy_business_income = if (length(v$businc) >= 2) {
        bi_pos <- safe_numeric_zero(., v$businc[1])
        bi_neg <- safe_numeric_zero(., v$businc[2])
        ifelse(is.na(bi_pos) & is.na(bi_neg), NA_real_,
               coalesce(bi_pos, 0) - coalesce(bi_neg, 0))
      } else {
        safe_numeric_zero(., v$businc)
      },
      
      emptype_raw = safe_numeric(., v$emptype),
      is_employee = ifelse(is.na(emptype_raw), NA_real_,
                           as.numeric(emptype_raw %in% EMPTYPE_EMPLOYEE)),
      
      # BROAD (economic) definition: in work and not an employee, so codes 2-6.
      is_self_employed = ifelse(is.na(emptype_raw) | is.na(employed), NA_real_,
                                as.numeric(employed == 1 & is_employee == 0)),
      
      # NARROW definition: employer/own-account proper (codes 4-5),
      # excluding the employee-of-own-business legal form. Carried so
      # the definitional choice is explicit in the output rather than
      # buried here; any result that turns on which is used should say
      # so.
      is_selfemp_narrow = ifelse(is.na(emptype_raw) | is.na(employed), NA_real_,
                                 as.numeric(employed == 1 &
                                              emptype_raw %in% EMPTYPE_SELFEMP_NARROW)),
      
      # Unpaid family workers (code 6): in work, no earnings. A small
      # group, but they belong in neither category and would distort a
      # binary split, so they are identifiable and can be excluded.
      is_unpaid_family = ifelse(is.na(emptype_raw), NA_real_,
                                as.numeric(emptype_raw %in% EMPTYPE_UNPAID_FAMILY)),
      unpaid_leave_days = safe_numeric(., v$alup),
      
      # Cross-check: own business last financial year (F42), coded 1 = Yes, 2 =
      # No.
      bifhave_raw = safe_numeric(., v$bifhave),
      had_business_lfy = ifelse(is.na(bifhave_raw), NA_real_,
                                as.numeric(bifhave_raw == 1)),
      .hh_disp_p = safe_numeric_zero(., v$hifditp),
      .hh_disp_n = safe_numeric_zero(., v$hifditn),
      hh_income_disposable = ifelse(
        is.na(.hh_disp_p) & is.na(.hh_disp_n), NA_real_,
        dplyr::coalesce(.hh_disp_p, 0) - dplyr::coalesce(.hh_disp_n, 0)),
      .hh_greg_p = safe_numeric_zero(., v$hifefp),
      .hh_greg_n = safe_numeric_zero(., v$hifefn),
      hh_income_gross      = ifelse(
        is.na(.hh_greg_p) & is.na(.hh_greg_n), NA_real_,
        dplyr::coalesce(.hh_greg_p, 0) - dplyr::coalesce(.hh_greg_n, 0)),
      
      # Wages and hours
      # wscei: "DV: Current WEEKLY gross wages & salary - ALL JOBS".
      weekly_earnings = safe_numeric_zero(., v$wscei),
      # the sacrifice-inclusive twin and the difference between them.
      weekly_earnings_inc_ss = safe_numeric_zero(., v$wsces),
      salary_sacrificed_weekly = ifelse(
        is.na(weekly_earnings) | is.na(weekly_earnings_inc_ss), NA_real_,
        weekly_earnings_inc_ss - weekly_earnings),
      wage_imputed      = safe_numeric(., v$wscef),
      wage_ss_imputed   = safe_numeric(., v$wscsf),
      fy_wage_imputed   = safe_numeric(., v$wsfef),
      
      # ---- EMPLOYER NON-CASH BENEFITS -------------------------
      # safe_numeric_zero, not safe_numeric. These are DVs and zero is the
      # correct and common answer: an employee with no car and no phone has
      # nbcm = 0, and the non-employed have 0 as well.
      noncash_benefits_weekly        = safe_numeric_zero(., v$nbcmi),
      noncash_benefits_weekly_preimp = safe_numeric(., v$nbcm),
      noncash_imputed             = safe_numeric(., v$nbcmf),
      # Other jobs, so the total sits on the same all-jobs base as wscei.
      noncash_other_jobs_weekly     = safe_numeric_zero(., v$nbcoi),
      noncash_other_jobs_weekly_preimp = safe_numeric(., v$nbco),
      noncash_other_imputed         = safe_numeric(., v$nbcof),
      # The all-jobs total. NA only where NEITHER part is observed: an
      # absent other-jobs column should not destroy a main-job value that
      # is present, which is what a bare sum would do.
      noncash_total_weekly = ifelse(
        is.na(noncash_benefits_weekly) & is.na(noncash_other_jobs_weekly),
        NA_real_,
        dplyr::coalesce(noncash_benefits_weekly, 0) +
          dplyr::coalesce(noncash_other_jobs_weekly, 0)),
      # THE HAS-ANY MARGIN, TWICE, and the two are not redundant.
      # noncash_any_value is arithmetic on the DV and cannot be wrong about the
      # coding because there is no coding in it. noncash_any reads the nbcmany
      # indicator through the == 1 rule, which is an ASSUMPTION about this
      # release and is audited after combination like every other binary in
      # this file.
      noncash_any_value = ifelse(is.na(noncash_total_weekly), NA_real_,
                                 as.numeric(noncash_total_weekly > 0)),
      noncash_any_raw = safe_numeric(., v$nbcmany),
      noncash_any = case_when(
        noncash_any_raw == 1 ~ 1L,
        noncash_any_raw == 2 ~ 0L,
        noncash_any_raw == 0 ~ 0L,
        TRUE ~ NA_integer_),
      # ---- THE GATE, and why the DV cannot supply it ----------
      # nbcmany is question F10, put to employees about the current main job.
      # nbcmi is a DV and is complete, because HILDA fills the non-employed
      # with a zero.
      noncash_module_asked = as.integer(!is.na(noncash_any_raw)),
      noncash_benefits_weekly_z = ifelse(noncash_module_asked == 0L,
                                         NA_real_, noncash_benefits_weekly),
      noncash_total_weekly_z = ifelse(noncash_module_asked == 0L,
                                      NA_real_, noncash_total_weekly),
      noncash_any_value_z = ifelse(noncash_module_asked == 0L,
                                   NA_real_, noncash_any_value),
      # ---- EMPLOYER CHILD CARE ---------------------------------
      employer_childcare_weekly = safe_numeric_zero(., v$nbcmcca),
      employer_childcare_raw    = safe_numeric(., v$nbcmccr),
      employer_childcare = case_when(
        employer_childcare_raw == 1 ~ 1L,
        employer_childcare_raw == 2 ~ 0L,
        employer_childcare_raw == 0 ~ 0L,
        TRUE ~ NA_integer_),
      # jbhruc covers all jobs, as wscei does, and is the measure of hours throughout.
      hours_worked          = safe_numeric(., v$jbhruc),   # all jobs
      hours_worked_main_job = safe_numeric(., v$jbmhruc),  # main job
      hours_worked_clean = case_when(
        is.na(hours_worked) ~ NA_real_,
        hours_worked <= 0 ~ NA_real_,
        hours_worked > 100 ~ NA_real_,
        TRUE ~ hours_worked
      ),
      
      hourly_wage = ifelse(
        !is.na(weekly_earnings) & !is.na(hours_worked_clean) & hours_worked_clean > 0,
        weekly_earnings / hours_worked_clean,
        NA_real_
      ),
      
      hourly_wage_clean = case_when(
        is.na(hourly_wage) ~ NA_real_,
        hourly_wage < 10 ~ NA_real_,
        hourly_wage > 500 ~ NA_real_,
        TRUE ~ hourly_wage
      ),
      
      ln_hourly_wage = ifelse(hourly_wage_clean > 0, log(hourly_wage_clean), NA_real_),
      
      # ---- TOTAL COMPENSATION ---------------------------------
      # Built on weekly_earnings_inc_ss, which includes salary sacrifice, and not on
      # weekly_earnings, which leaves it out.
      weekly_compensation = ifelse(
        is.na(weekly_earnings_inc_ss) & is.na(noncash_total_weekly),
        NA_real_,
        dplyr::coalesce(weekly_earnings_inc_ss, 0) +
          dplyr::coalesce(noncash_total_weekly, 0)),
      noncash_share_of_comp = ifelse(
        !is.na(weekly_compensation) & weekly_compensation > 0 &
          !is.na(noncash_total_weekly),
        noncash_total_weekly / weekly_compensation, NA_real_),
      
      # REAL WAGE (WPI adjusted)
      deflator = wave_deflator,
      real_hourly_wage = hourly_wage_clean * wave_deflator,
      ln_hourly_wage_real = ifelse(real_hourly_wage > 0, log(real_hourly_wage), NA_real_),
      
      # ---- the same columns for compensation, trimmed at the wage's bounds ----
      hourly_compensation = ifelse(
        !is.na(weekly_compensation) & !is.na(hours_worked_clean) &
          hours_worked_clean > 0,
        weekly_compensation / hours_worked_clean, NA_real_),
      hourly_compensation_clean = case_when(
        is.na(hourly_compensation) ~ NA_real_,
        hourly_compensation < 10  ~ NA_real_,
        hourly_compensation > 500 ~ NA_real_,
        TRUE ~ hourly_compensation),
      real_hourly_compensation = hourly_compensation_clean * wave_deflator,
      ln_hourly_compensation_real = ifelse(
        real_hourly_compensation > 0, log(real_hourly_compensation), NA_real_),
      real_weekly_compensation = weekly_compensation * wave_deflator,
      real_noncash_benefits_weekly = noncash_total_weekly * wave_deflator,
      
      # ---- REAL EARNINGS (WPI adjusted) ----
      # The hourly wage is observed only for the employed; earnings are defined
      # at zero for everyone.
      real_weekly_earnings = weekly_earnings * wave_deflator,
      real_annual_income   = annual_income   * wave_deflator,
      real_fy_benefits     = fy_benefits     * wave_deflator,
      real_hh_income_disposable = hh_income_disposable * wave_deflator,
      real_fy_business_income   = fy_business_income   * wave_deflator,
      
      # ---- TOTAL EARNINGS = wages + business income ----
      # wsfei/wsfes are wages and salary ONLY, so a mother who moves from employment into her own
      # business reads as an earnings drop to zero on annual_income even though
      # she is still earning. fy_income_gross (tifefp) is NOT the substitute.
      fy_earnings_total = ifelse(
        is.na(annual_income) & is.na(fy_business_income), NA_real_,
        coalesce(annual_income, 0) + coalesce(fy_business_income, 0)
      ),
      earnings_total_includes_business = ifelse(
        is.na(fy_earnings_total), NA_real_,
        as.numeric(!is.na(fy_business_income))
      ),
      fy_business_income_nonzero = ifelse(
        is.na(fy_business_income), NA_real_,
        as.numeric(fy_business_income != 0)
      ),
      real_fy_earnings_total = fy_earnings_total * wave_deflator,
      
      # Inverse hyperbolic sine. Do NOT log the earnings measures: a large
      # share of mothers have zero earnings in the post-birth years and
      # log(0) drops exactly those observations.
      # IHS is defined at zero and behaves like a log away from it.
      ihs_weekly_earnings = ifelse(
        is.na(real_weekly_earnings), NA_real_,
        log(real_weekly_earnings + sqrt(real_weekly_earnings^2 + 1))
      ),
      # IHS of total earnings, on the same footing as ihs_annual_income:
      # defined at zero, so a mother out of work stays in the sample.
      ihs_earnings_total = ifelse(
        is.na(real_fy_earnings_total), NA_real_,
        log(real_fy_earnings_total + sqrt(real_fy_earnings_total^2 + 1))
      ),
      earnings_total_is_zero = ifelse(
        is.na(real_fy_earnings_total), NA_real_,
        as.numeric(real_fy_earnings_total == 0)
      ),
      # business losses make total earnings genuinely negative for a small
      # group, so the zero flag alone does not describe the distribution.
      earnings_total_is_negative = ifelse(
        is.na(real_fy_earnings_total), NA_real_,
        as.numeric(real_fy_earnings_total < 0)
      ),
      ihs_annual_income = ifelse(
        is.na(real_annual_income), NA_real_,
        log(real_annual_income + sqrt(real_annual_income^2 + 1))
      ),
      
      # Zero-earnings flags. A zero here should be a true zero (person not
      # employed), not a missing value silently coerced. Verify downstream
      # that earnings_is_zero agrees with employed == 0.
      earnings_is_zero        = ifelse(is.na(real_weekly_earnings), NA_real_,
                                       as.numeric(real_weekly_earnings == 0)),
      annual_income_is_zero   = ifelse(is.na(real_annual_income), NA_real_,
                                       as.numeric(real_annual_income == 0)),
      
      # Weekly-vs-annual reconciliation.
      implied_annual_from_weekly = real_weekly_earnings * 52,
      weekly_annual_gap = ifelse(
        is.na(real_annual_income) | is.na(implied_annual_from_weekly) |
          real_annual_income <= 0,
        NA_real_,
        (real_annual_income - implied_annual_from_weekly) / real_annual_income
      ),
      # Second-job margin: all-jobs hours minus main-job hours. Positive
      # for multiple-job holders, zero otherwise.
      second_job_hours = ifelse(
        is.na(hours_worked) | is.na(hours_worked_main_job), NA_real_,
        pmax(0, hours_worked - hours_worked_main_job)
      )
    )
  
  cat("    - Core variables created\n")
  
  # ============================
  # STEP 2: ALL EDUCATION VARIABLES EXTRACTION
  # ============================
  
  cat("  Step 2: Extracting all education variables...\n")
  
  wave_data <- wave_data %>%
    mutate(
      
      childcare_cost = safe_numeric_zero(., v$ccactci),
      
      # Main education variables
      edhists_raw = safe_numeric(., v$edhists),
      edhigh1_raw = safe_numeric(., v$edhigh1),
      edsscmp_raw = safe_numeric(., v$edsscmp),
      
      # ALL completed qualifications (edqro*)
      edqrodc_raw = safe_numeric(., v$edqrodc),
      edqroms_raw = safe_numeric(., v$edqroms),
      edqrogd_raw = safe_numeric(., v$edqrogd),
      edqrogc_raw = safe_numeric(., v$edqrogc),
      edqrohd_raw = safe_numeric(., v$edqrohd),
      edqrobd_raw = safe_numeric(., v$edqrobd),
      edqroad_raw = safe_numeric(., v$edqroad),
      edqroav_raw = safe_numeric(., v$edqroav),
      edqrodp_raw = safe_numeric(., v$edqrodp),
      edqrodn_raw = safe_numeric(., v$edqrodn),
      edqroc4_raw = safe_numeric(., v$edqroc4),
      edqroc3_raw = safe_numeric(., v$edqroc3),
      edqroc2_raw = safe_numeric(., v$edqroc2),
      edqroc1_raw = safe_numeric(., v$edqroc1),
      edqrocd_raw = safe_numeric(., v$edqrocd),
      edqrosh_raw = safe_numeric(., v$edqrosh),
      edqrosl_raw = safe_numeric(., v$edqrosl),
      
      # ALL obtained qualifications (edqo*)
      edqodc_raw = safe_numeric(., v$edqodc),
      edqoms_raw = safe_numeric(., v$edqoms),
      edqogd_raw = safe_numeric(., v$edqogd),
      edqogc_raw = safe_numeric(., v$edqogc),
      edqohd_raw = safe_numeric(., v$edqohd),
      edqobd_raw = safe_numeric(., v$edqobd),
      edqoad_raw = safe_numeric(., v$edqoad),
      edqoav_raw = safe_numeric(., v$edqoav),
      edqodp_raw = safe_numeric(., v$edqodp),
      edqodn_raw = safe_numeric(., v$edqodn),
      edqoc4_raw = safe_numeric(., v$edqoc4),
      edqoc3_raw = safe_numeric(., v$edqoc3),
      edqoc2_raw = safe_numeric(., v$edqoc2),
      edqoc1_raw = safe_numeric(., v$edqoc1),
      edqocd_raw = safe_numeric(., v$edqocd),
      edqota_raw = safe_numeric(., v$edqota),
      edqotc_raw = safe_numeric(., v$edqotc),
      edqonq_raw = safe_numeric(., v$edqonq),
      edqotq_raw = safe_numeric(., v$edqotq),
      # NA, because the battery has no business field.
      edqobc_raw = NA_real_,
      edqosh_raw = safe_numeric(., v$edqosh),
      edqosl_raw = safe_numeric(., v$edqosl),
      
      # Nursing-specific
      ednrsdc_raw = safe_numeric(., v$ednrsdc),
      ednrsms_raw = safe_numeric(., v$ednrsms),
      ednrsgd_raw = safe_numeric(., v$ednrsgd),
      ednrsbd_raw = safe_numeric(., v$ednrsbd),
      ednrshd_raw = safe_numeric(., v$ednrshd),
      ednrsav_raw = safe_numeric(., v$ednrsav),
      ednrsdp_raw = safe_numeric(., v$ednrsdp),
      ednrsc3_raw = safe_numeric(., v$ednrsc3),
      ednrstd_raw = safe_numeric(., v$ednrstd),
      
      # Teaching-specific
      edtchdc_raw = safe_numeric(., v$edtchdc),
      edtchms_raw = safe_numeric(., v$edtchms),
      edtchgd_raw = safe_numeric(., v$edtchgd),
      edtchgc_raw = safe_numeric(., v$edtchgc),
      edtchhd_raw = safe_numeric(., v$edtchhd),
      edtchbd_raw = safe_numeric(., v$edtchbd),
      edtchts_raw = safe_numeric(., v$edtchts),
      edtchtp_raw = safe_numeric(., v$edtchtp),
      edtchdp_raw = safe_numeric(., v$edtchdp),
      edtchav_raw = safe_numeric(., v$edtchav),
      
      # Job-related training variables
      jttdays_raw  = safe_numeric(., v$jttdays),
      jtthrs_raw   = safe_numeric(., v$jtthrs),
      jttnum_raw   = safe_numeric(., v$jttnum),
      jttopot_raw  = safe_numeric(., v$jttopot),
      jttopwt_raw  = safe_numeric(., v$jttopwt),
      jttpeot_raw  = safe_numeric(., v$jttpeot),
      jttpewt_raw  = safe_numeric(., v$jttpewt),
      jttrwrk_raw  = safe_numeric(., v$jttrwrk),   # PQ E1 w7-19, E6 w20-24
      
    )
  
  cat("    - All education variables extracted\n")
  
  
  
  # ============================
  # STEP 3: COMPREHENSIVE EDUCATION YEARS AND PATHWAYS
  # ============================
  
  cat("  Step 3: Creating detailed education variables...\n")
  
  wave_data <- wave_data %>%
    mutate(
      # Extract school years from history for granularity
      school_years_from_hist = case_when(
        edhists_raw == 1 ~ 12,  # Year 12
        edhists_raw == 2 ~ 11,  # Year 11
        edhists_raw == 3 ~ 10,  # Year 10
        edhists_raw == 4 ~ 9,   # Year 9
        edhists_raw == 5 ~ 8,   # Year 8
        edhists_raw == 6 ~ 7,   # Year 7
        edhists_raw == 7 ~ 6,   # Finished primary
        edhists_raw == 8 ~ 5,   # Attended but didn't finish primary
        TRUE ~ NA_real_
      ),
      
      # Create detailed education years with maximum granularity. After the waves are
      # joined, this per-wave value is kept as educ_years_ref and educ_years becomes
      # the person's running maximum.
      educ_years = case_when(
        # === DOCTORATE LEVEL (19-20 years) ===
        edqrodc_raw == 1 | edqodc_raw == 1 ~ 20,
        ednrsdc_raw == 1 ~ 19.5,  # Nursing doctorate
        edtchdc_raw == 1 ~ 19.5,  # Teaching doctorate
        
        # === MASTERS LEVEL (18-18.5 years) ===
        edqroms_raw == 1 | edqoms_raw == 1 ~ 18,
        ednrsms_raw == 1 ~ 18,    # Nursing masters
        edtchms_raw == 1 ~ 18,    # Teaching masters
        
        # === GRADUATE DIPLOMA/CERTIFICATE (17 years) ===
        edqrogd_raw == 1 | edqogd_raw == 1 ~ 17,
        ednrsgd_raw == 1 ~ 17,    # Nursing grad diploma
        edtchgd_raw == 1 ~ 17,    # Teaching grad diploma
        edqrogc_raw == 1 | edqogc_raw == 1 ~ 17,
        edtchgc_raw == 1 ~ 17,    # Teaching grad certificate
        
        # === BACHELOR LEVEL (16-16.5 years) ===
        edqrohd_raw == 1 | edqohd_raw == 1 ~ 16.5,  # Honours
        ednrshd_raw == 1 ~ 16.5,  # Nursing honours
        edtchhd_raw == 1 ~ 16.5,  # Teaching honours
        edqrobd_raw == 1 | edqobd_raw == 1 ~ 16,    # Ordinary bachelor
        ednrsbd_raw == 1 ~ 16,    # Nursing bachelor
        edtchbd_raw == 1 ~ 16,    # Teaching bachelor
        
        # === ADVANCED DIPLOMA LEVEL (15 years) ===
        edqroav_raw == 1 | edqoav_raw == 1 ~ 15,
        ednrsav_raw == 1 ~ 15,    # Nursing advanced diploma
        edtchav_raw == 1 ~ 15,    # Teaching advanced diploma
        edtchts_raw == 1 ~ 15,    # Secondary teaching cert
        
        # === DIPLOMA LEVEL (14-14.5 years) ===
        edqrodp_raw == 1 | edqodp_raw == 1 ~ 14.5,
        ednrsdp_raw == 1 ~ 14.5,  # Nursing diploma
        edtchdp_raw == 1 ~ 14.5,  # Teaching diploma
        edqroad_raw == 1 | edqoad_raw == 1 ~ 14.5,  # Associate degree
        edqrodn_raw == 1 | edqodn_raw == 1 ~ 14.5,  # Diploma nursing/unknown
        ednrstd_raw == 1 ~ 14,    # Registered Nurse diploma
        edtchtp_raw == 1 ~ 14,    # Primary teaching cert
        
        # === CERTIFICATE IV (13.5 years) ===
        edqroc4_raw == 1 | edqoc4_raw == 1 ~ 13.5,
        
        # === CERTIFICATE III/TRADE (13 years) ===
        edqroc3_raw == 1 | edqoc3_raw == 1 ~ 13,
        ednrsc3_raw == 1 ~ 13,    # Nursing cert III
        edqota_raw == 1 ~ 13,     # Trade certificate
        edqotc_raw == 1 ~ 13,     # Technical certificate
        
        # === CERTIFICATE II (12.5 years) ===
        edqroc2_raw == 1 | edqoc2_raw == 1 ~ 12.5,
        edqrocd_raw == 1 | edqocd_raw == 1 ~ 12.5,  # Cert unknown level
        
        # === CERTIFICATE I (12 years) ===
        edqroc1_raw == 1 | edqoc1_raw == 1 ~ 12,
        
        # === SECONDARY SCHOOL COMPLETION ===
        edqrosh_raw == 1 | edqosh_raw == 1 ~ 12,  # Year 12
        
        # === FROM edhigh1 (if not captured above) ===
        edhigh1_raw == 1 ~ 18,    # Postgrad
        edhigh1_raw == 2 ~ 17,    # Grad diploma/cert
        edhigh1_raw == 3 ~ 16,    # Bachelor
        edhigh1_raw == 4 ~ 15,    # Advanced diploma
        edhigh1_raw == 5 ~ 13,    # Cert III/IV
        edhigh1_raw == 8 ~ 12,    # Year 12
        
        # Use detailed school years when edhigh1 indicates below Year 12
        edhigh1_raw == 9 & !is.na(school_years_from_hist) ~ school_years_from_hist,
        edhigh1_raw == 9 & is.na(school_years_from_hist) ~ 10,  # Default to Year 10
        edhigh1_raw == 10 & !is.na(school_years_from_hist) ~ school_years_from_hist,
        
        # === FROM edsscmp (CPQ school completion) ===
        edsscmp_raw == 1 ~ 12,  # Year 12
        edsscmp_raw == 2 ~ 11,  # Year 11
        edsscmp_raw == 3 ~ 10,  # Year 10
        edsscmp_raw == 4 ~ 9,   # Year 9
        
        # === FROM edqrosl/edqosl (lower secondary) ===
        edqrosl_raw == 1 | edqosl_raw == 1 ~ 10,
        
        # === FALLBACK to school history ===
        !is.na(school_years_from_hist) ~ school_years_from_hist,
        
        # === DEFAULT ===
        TRUE ~ NA_real_
      ),
      # A degree that HILDA records in edhigh1 counts even when the person has
      # finished a lower qualification since the last interview.
      educ_years = pmax(educ_years,
                        case_when(edhigh1_raw == 1 ~ 18,
                                  edhigh1_raw == 2 ~ 17,
                                  edhigh1_raw == 3 ~ 16,
                                  TRUE ~ NA_real_),
                        na.rm = TRUE),
      
      # Create field indicators for enriched pathways. flag_any_set() returns NA where
      # no component is observed.
      has_nursing_any = flag_any_set(
        ednrsdc_raw, ednrsms_raw, ednrsgd_raw,
        ednrsbd_raw, ednrshd_raw, ednrsav_raw,
        ednrsdp_raw, ednrsc3_raw, ednrstd_raw,
        edqrodn_raw, edqodn_raw, edqonq_raw),
      
      # The nine genuine nursing-qualification items plus the one
      # genuine nursing entry in the qualifications-obtained battery.
      # Note that dropping edqrodn removes the ONLY CPQ input in any of
      # the four field flags, so this column is purely NPQ and should
      # read entrant-only where has_nursing_any may not.
      has_nursing_strict = flag_any_set(
        ednrsdc_raw, ednrsms_raw, ednrsgd_raw,
        ednrsbd_raw, ednrshd_raw, ednrsav_raw,
        ednrsdp_raw, ednrsc3_raw, ednrstd_raw,
        edqonq_raw),
      
      has_teaching_any = flag_any_set(
        edtchdc_raw, edtchms_raw, edtchgd_raw,
        edtchgc_raw, edtchhd_raw, edtchbd_raw,
        edtchts_raw, edtchtp_raw, edtchdp_raw,
        edtchav_raw, edqotq_raw),
      
      has_business_any  = flag_any_set(edqobc_raw),
      has_trade_any     = flag_any_set(edqota_raw),
      has_technical_any = flag_any_set(edqotc_raw),
      
      # Create detailed education pathway
      education_pathway = case_when(
        # === DOCTORATE PATHWAYS ===
        educ_years >= 19 & has_nursing_any ~ "Doctorate_Nursing",
        educ_years >= 19 & has_teaching_any ~ "Doctorate_Teaching",
        educ_years >= 19 & has_business_any ~ "Doctorate_Business",
        educ_years >= 19 ~ "Doctorate_General",
        
        # === MASTERS PATHWAYS ===
        educ_years >= 18 & has_nursing_any ~ "Masters_Nursing",
        educ_years >= 18 & has_teaching_any ~ "Masters_Teaching",
        educ_years >= 18 & has_business_any ~ "Masters_Business",
        educ_years >= 18 ~ "Masters_General",
        
        # === GRADUATE DIPLOMA/CERT PATHWAYS ===
        educ_years >= 17 & has_nursing_any ~ "GradDipCert_Nursing",
        educ_years >= 17 & has_teaching_any ~ "GradDipCert_Teaching",
        educ_years >= 17 & has_business_any ~ "GradDipCert_Business",
        educ_years >= 17 ~ "GradDipCert_General",
        
        # === BACHELOR PATHWAYS ===
        educ_years >= 16.5 & has_nursing_any ~ "Bachelor_Honours_Nursing",
        educ_years >= 16.5 & has_teaching_any ~ "Bachelor_Honours_Teaching",
        educ_years >= 16.5 & has_business_any ~ "Bachelor_Honours_Business",
        educ_years >= 16.5 ~ "Bachelor_Honours_General",
        
        educ_years >= 16 & has_nursing_any ~ "Bachelor_Nursing",
        educ_years >= 16 & has_teaching_any ~ "Bachelor_Teaching",
        educ_years >= 16 & has_business_any ~ "Bachelor_Business",
        educ_years >= 16 ~ "Bachelor_General",
        
        # === SPECIAL PROFESSIONAL CERTIFICATES ===
        ednrstd_raw == 1 ~ "Registered_Nurse",
        edtchts_raw == 1 ~ "Secondary_Teaching_Cert",
        edtchtp_raw == 1 ~ "Primary_Teaching_Cert",
        
        # === ADVANCED DIPLOMA PATHWAYS ===
        educ_years >= 15 & has_nursing_any ~ "AdvDiploma_Nursing",
        educ_years >= 15 & has_teaching_any ~ "AdvDiploma_Teaching",
        educ_years >= 15 & has_trade_any ~ "AdvDiploma_Trade",
        educ_years >= 15 & has_technical_any ~ "AdvDiploma_Technical",
        educ_years >= 15 ~ "Advanced_Diploma",
        
        # === DIPLOMA PATHWAYS ===
        educ_years >= 14 & has_nursing_any ~ "Diploma_Nursing",
        educ_years >= 14 & has_teaching_any ~ "Diploma_Teaching",
        educ_years >= 14 & has_trade_any ~ "Diploma_Trade",
        educ_years >= 14 & has_technical_any ~ "Diploma_Technical",
        educ_years >= 14 & has_business_any ~ "Diploma_Business",
        educ_years >= 14 ~ "Diploma",
        
        # === CERTIFICATE IV PATHWAYS ===
        educ_years >= 13.5 & has_trade_any ~ "Cert_IV_Trade",
        educ_years >= 13.5 & has_technical_any ~ "Cert_IV_Technical",
        educ_years >= 13.5 & has_nursing_any ~ "Cert_IV_Nursing",
        educ_years >= 13.5 ~ "Certificate_IV",
        
        # === CERTIFICATE III/TRADE PATHWAYS ===
        educ_years >= 13 & has_trade_any ~ "Cert_III_Trade",
        educ_years >= 13 & has_technical_any ~ "Cert_III_Technical",
        educ_years >= 13 & has_nursing_any ~ "Cert_III_Nursing",
        educ_years >= 13 ~ "Certificate_III",
        
        # === CERTIFICATE II ===
        educ_years >= 12.5 ~ "Certificate_II",
        
        # === CERTIFICATE I ===
        educ_years > 12 & educ_years < 12.5 ~ "Certificate_I",
        
        # === SECONDARY SCHOOL ===
        educ_years == 12 ~ "Year_12",
        educ_years == 11 ~ "Year_11",
        educ_years == 10 ~ "Year_10",
        educ_years == 9 ~ "Year_9",
        educ_years == 8 ~ "Year_8",
        educ_years == 7 ~ "Year_7",
        educ_years == 6 ~ "Primary_Complete",
        educ_years == 5 ~ "Primary_Incomplete",
        
        # === NO EDUCATION DATA ===
        is.na(educ_years) ~ "No_Education_Data",
        TRUE ~ "Other"
      ),
      
      # Education squared for non-linear effects
      educ_sq = educ_years^2,
      
      # Create education level categories
      education_level = case_when(
        educ_years >= 19 ~ "Doctorate",
        educ_years >= 18 ~ "Masters",
        educ_years >= 17 ~ "Graduate_Diploma_Certificate",
        educ_years >= 16.5 ~ "Bachelor_Honours",
        educ_years >= 16 ~ "Bachelor",
        educ_years >= 15 ~ "Advanced_Diploma",
        educ_years >= 14 ~ "Diploma",
        educ_years >= 13.5 ~ "Certificate_IV",
        educ_years >= 13 ~ "Certificate_III",
        educ_years >= 12.5 ~ "Certificate_II",
        educ_years > 12 ~ "Certificate_I",
        educ_years == 12 ~ "Year_12",
        educ_years == 11 ~ "Year_11",
        educ_years == 10 ~ "Year_10",
        educ_years < 10 & !is.na(educ_years) ~ "Below_Year_10",
        TRUE ~ "Missing"
      ),
      
      # Binary indicators for analysis
      has_degree = (educ_years >= 16),
      has_postsecondary = (educ_years > 12),
      has_diploma_plus = (educ_years >= 14),
      has_postgrad = (educ_years >= 17),
      
      # Data quality indicator
      education_data_source = case_when(
        edqrodc_raw == 1 | edqroms_raw == 1 | edqrogd_raw == 1 | edqrogc_raw == 1 ~ "Specific_Postgrad",
        edqrohd_raw == 1 | edqrobd_raw == 1 ~ "Specific_Bachelor",
        edqroav_raw == 1 | edqrodp_raw == 1 | edqroad_raw == 1 ~ "Specific_Diploma",
        edqroc1_raw == 1 | edqroc2_raw == 1 | edqroc3_raw == 1 | edqroc4_raw == 1 ~ "Specific_Certificate",
        !is.na(edhigh1_raw) ~ "General_Highest",
        !is.na(edhists_raw) ~ "School_History",
        !is.na(edsscmp_raw) ~ "CPQ_School",
        TRUE ~ "No_Data"
      )
    )
  
  # Education diagnostics
  cat("    - Education variables created\n")
  cat("    - Education coverage:", 
      round(100 * sum(!is.na(wave_data$educ_years)) / nrow(wave_data), 1), "%\n")
  cat("    - Mean education years:", round(mean(wave_data$educ_years, na.rm = TRUE), 2), "\n")
  cat("    - Nursing professionals:", sum(wave_data$has_nursing_any, na.rm = TRUE), "\n")
  cat("    - Teaching professionals:", sum(wave_data$has_teaching_any, na.rm = TRUE), "\n")
  cat("    - With degrees (16+):", sum(wave_data$has_degree, na.rm = TRUE), "\n")
  cat("    - With postgrad (17+):", sum(wave_data$has_postgrad, na.rm = TRUE), "\n")
  
  # ============================
  # STEP 4: EXPERIENCE AND JOB CHARACTERISTICS
  # ============================
  
  cat("  Step 4: Experience and job characteristics...\n")
  
  wave_data <- wave_data %>%
    mutate(
      # Experience
      # Use HILDA's cumulative employment history variable (ehtjb): total years
      # in paid work since leaving full-time education, constructed from the
      # employment history interview and updated each wave from the labour
      # market activity calendar.
      actual_experience    = safe_numeric_zero(., v$ehtjb),
      # ---- non-employment history ----
      years_since_education = safe_numeric_zero(., v$ehtse),
      years_unemployed     = safe_numeric_zero(., v$ehtuj),
      years_not_in_lf      = safe_numeric_zero(., v$ehto),
      years_npq_total      = safe_numeric_zero(., v$ehttot),
      # NA-propagating: a missing age or educ_years gives a missing
      # potential_experience.
      potential_experience = pmax(0, age - educ_years - 5),
      experience_years     = pmin(
        coalesce(actual_experience, potential_experience),
        pmax(0, age - 13)            # biological ceiling: implied start age >= 13
      ),
      experience_years     = ifelse(experience_years < 0, 0, experience_years),
      # ---- experience provenance ----
      # experience_years is ehtjb where available and potential experience (age less
      # years of education less five) otherwise.
      experience_source = case_when(
        !is.na(actual_experience)                       ~ "ehtjb_actual",
        is.na(actual_experience) & !is.na(potential_experience) ~ "mincer_proxy",
        TRUE                                            ~ NA_character_
      ),
      experience_is_proxy = ifelse(is.na(experience_source), NA_real_,
                                   as.numeric(experience_source == "mincer_proxy")),
      # Binding ceiling flag: experience_years was truncated by age-13.
      experience_ceiling_bound = ifelse(
        is.na(actual_experience) | is.na(age), NA_real_,
        as.numeric(actual_experience > (age - 13))
      ),
      # ---- career exposure and interruption SHARES ----
      # ehtse (time since leaving FT education) is the natural exposure
      # denominator, and a better one than age - educ_years - 5, because it is
      # reported rather than imputed.
      olf_share = ifelse(
        is.na(years_not_in_lf) | is.na(years_since_education) |
          years_since_education <= 0,
        NA_real_, years_not_in_lf / years_since_education
      ),
      unemp_share = ifelse(
        is.na(years_unemployed) | is.na(years_since_education) |
          years_since_education <= 0,
        NA_real_, years_unemployed / years_since_education
      ),
      employment_share = ifelse(
        is.na(actual_experience) | is.na(years_since_education) |
          years_since_education <= 0,
        NA_real_, actual_experience / years_since_education
      ),
      
      # Non-employment years: unemployment, and time out of the labour force
      # (ehto), which is where mothers' interruptions lie.
      nonemployment_years = ifelse(
        is.na(years_unemployed) & is.na(years_not_in_lf), NA_real_,
        coalesce(years_unemployed, 0) + coalesce(years_not_in_lf, 0)
      ),
      has_interruption = ifelse(is.na(nonemployment_years), NA_real_,
                                as.numeric(nonemployment_years > 0)),
      has_olf_spell = ifelse(is.na(years_not_in_lf), NA_real_,
                             as.numeric(years_not_in_lf > 0)),
      
      # ---- do the components add up? ----
      # The three components should exhaust the denominator: ehtjb + ehtuj + ehto is
      # about ehtse, and history_residual is the time left over.
      # Missing when one of the three is missing, so that it does not count as 0.
      history_components = actual_experience + years_unemployed + years_not_in_lf,
      history_residual = ifelse(
        is.na(history_components) | is.na(years_since_education), NA_real_,
        years_since_education - history_components
      ),
      # Secondary cross-check against the NPQ manual total. ehttot is an
      # NPQ item rather than a History DV, so it is available for fewer
      # person-waves and is a weaker check than history_residual.
      npq_total_discrepancy = ifelse(
        is.na(years_since_education) | is.na(years_npq_total), NA_real_,
        years_since_education - years_npq_total
      ),
      experience_sq        = experience_years^2,
      
      # Total number of training days across all types.
      # UNGATED. A missing count reads as zero, both for a trainee
      # who gave none and for anyone never asked. total_training_days_z below is
      # the gated twin.
      total_training_days = coalesce(jttdays_raw, 0),
      
      # Average hours per course day (already available as jtthrs_raw)
      avg_training_hours = jtthrs_raw,
      
      # Total number of courses attended in last 12 months.
      # UNGATED as well. total_courses_z below is the gated twin, which the
      # estimates for courses use.
      total_courses = coalesce(jttnum_raw, 0),
      
      # Indicators for training done in own time or paid work time
      # (pooled over place of employment + some other place)
      training_own_time = ifelse(
        coalesce(jttopot_raw, 0) == 1 | coalesce(jttpeot_raw, 0) == 1, 1, 0),
      training_paid_time = ifelse(
        coalesce(jttopwt_raw, 0) == 1 | coalesce(jttpewt_raw, 0) == 1, 1, 0),
      
      # PLACE OF EMPLOYMENT ONLY, the paper's two outcomes:
      # jttpewt = at place of employment, during paid work time
      # jttpeot = at place of employment, in own time
      jttpewt_any = ifelse(coalesce(jttpewt_raw, 0) == 1, 1, 0),
      jttpeot_any = ifelse(coalesce(jttpeot_raw, 0) == 1, 1, 0),
      jttopwt_any = ifelse(coalesce(jttopwt_raw, 0) == 1, 1, 0),
      jttopot_any = ifelse(coalesce(jttopot_raw, 0) == 1, 1, 0),
      
      # ---- THE MODULE GATE -------------------------------------
      # The four indicators above coalesce a missing answer to 0, so they are
      # never NA and three states arrive as the same zero: asked and did not
      # train, asked and trained elsewhere, and never asked.
      training_module_asked = as.integer(
        !is.na(jttrwrk_raw)  | !is.na(jttdays_raw) | !is.na(jtthrs_raw) |
          !is.na(jttnum_raw)   | !is.na(jttopot_raw) | !is.na(jttopwt_raw) |
          !is.na(jttpeot_raw)  | !is.na(jttpewt_raw)),
      # E6 itself, NA-propagating. == 1 matches the convention used for
      # every other mentioned-style item here and is verified after
      # combination rather than asserted.
      training_any_reported = ifelse(is.na(jttrwrk_raw), NA_real_,
                                     as.numeric(jttrwrk_raw == 1)),
      # The gated twins. Same value as the _any columns wherever the
      # module was asked, NA where it was not. THESE ARE THE COLUMNS TO
      # USE. A design that wants the structural zero can still read the
      # _any pair, but it then has to say that it is treating "never
      # asked" as "did not train".
      jttpewt_obs = ifelse(training_module_asked == 1L, jttpewt_any, NA_real_),
      jttpeot_obs = ifelse(training_module_asked == 1L, jttpeot_any, NA_real_),
      training_own_time_obs  = ifelse(training_module_asked == 1L,
                                      training_own_time,  NA_real_),
      training_paid_time_obs = ifelse(training_module_asked == 1L,
                                      training_paid_time, NA_real_),
      
      # ---- training INTENSITY, not just incidence ----
      # jttdays x jtthrs is total hours of work-related training in the last 12
      # months.
      total_training_hours = ifelse(
        is.na(jttdays_raw) | is.na(jtthrs_raw), NA_real_,
        jttdays_raw * jtthrs_raw
      ),
      any_training = ifelse(
        is.na(training_own_time) & is.na(training_paid_time), NA_real_,
        as.numeric(coalesce(training_own_time, 0) == 1 |
                     coalesce(training_paid_time, 0) == 1)
      ),
      
      # THE DOSAGE MARGIN, WITH ITS STRUCTURAL ZEROS. total_training_hours
      # above is jttdays x jtthrs, and both items are put only to people who
      # reported training, so it is NA for everyone who trained none.
      total_training_hours_z = ifelse(
        training_module_asked == 0L, NA_real_,
        ifelse(!is.na(any_training) & any_training == 0, 0,
               total_training_hours)
      ),

      # DAYS AND COURSES ON THE SAME FOUR STATES AS HOURS.
      #   never asked                     -> NA, not known
      #   asked, did not train            -> 0, a measured zero
      #   asked, trained, count given     -> the count
      #   asked, trained, count missing   -> NA, item non-response
      # "Did not train" is any_training == 0, exactly as in the hours
      # column, so the three dosage margins agree about who trained. The
      # dosage diagnostic after combination counts the person-waves where
      # that test overrides a reported count.
      total_training_days_z = ifelse(
        training_module_asked == 0L, NA_real_,
        ifelse(!is.na(any_training) & any_training == 0, 0, jttdays_raw)),
      total_courses_z = ifelse(
        training_module_asked == 0L, NA_real_,
        ifelse(!is.na(any_training) & any_training == 0, 0, jttnum_raw)),
      
      # Tenure
      tenure_employer = safe_numeric_zero(., v$jbempt),
      tenure_occupation = safe_numeric_zero(., v$jbocct),
      
      # Employment type 
      # NA OFF THE POPULATION, NOT ZERO.
      .jbcasab_num = safe_numeric(., v$jbcasab),
      casual = ifelse(is.na(.jbcasab_num) | .jbcasab_num < 0, NA_real_,
                      as.numeric(.jbcasab_num == 1)),
      permanent = ifelse(is.na(.jbcasab_num) | .jbcasab_num < 0, NA_real_,
                         as.numeric(.jbcasab_num == 2)),
      
      # Leave
      has_holiday_leave = ifelse(safe_numeric(., v$jbmhl) == 1, 1, 0),
      has_sick_leave = ifelse(safe_numeric(., v$jbmsl) == 1, 1, 0),
      leave_none = ifelse(has_holiday_leave == 0 & has_sick_leave == 0, 1, 0),
      
      # Schedule
      jbmsch_raw = safe_numeric(., v$jbmsch),
      # GUARD BEFORE MEMBERSHIP: %in% returns FALSE, not NA, for a missing
      # value.
      has_standard_hours  = ifelse(is.na(jbmsch_raw), NA_real_,
                                   as.numeric(jbmsch_raw == 1)),
      has_shift_work      = ifelse(is.na(jbmsch_raw), NA_real_,
                                   as.numeric(jbmsch_raw %in% c(2,3,4,5))),
      has_irregular_hours = ifelse(is.na(jbmsch_raw), NA_real_,
                                   as.numeric(jbmsch_raw %in% c(6,7))),
      
      # Hours preferences
      jbhrcpr_raw = safe_numeric(., v$jbhrcpr),
      underemployed = ifelse(jbhrcpr_raw == 3, 1, 0),
      overemployed = ifelse(jbhrcpr_raw == 1, 1, 0),
      
      # Union and sector
      union_member = ifelse(safe_numeric(., v$jbmtuea) == 1, 1, 0),
      # The same guard before membership.
      .jbmmply_num = safe_numeric(., v$jbmmply),
      public_sector = ifelse(is.na(.jbmmply_num), NA_real_,
                             as.numeric(.jbmmply_num %in% c(2,5))),
      
      # Part-time reason
      jbptrea_raw = safe_numeric(., v$jbptrea),
      pt_childcare = ifelse(parttime == 1 & jbptrea_raw == 2, 1, 0),
      pt_involuntary = ifelse(parttime == 1 & jbptrea_raw == 6, 1, 0)
    )
  
  # FIRM SIZE - SEPARATE MUTATE FOR CLARITY
  wave_data <- wave_data %>%
    mutate(
      # First extract the raw firm size variable
      firm_size_raw = if(wave_num <= FIRM_SIZE_BREAK_WAVE - 1L) {
        safe_numeric(., v$jbmemsz)
      } else {
        safe_numeric(., v$jbmems2)
      },
      firm_size_instrument = if (wave_num <= FIRM_SIZE_BREAK_WAVE - 1L)
        "jbmemsz" else "jbmems2"
    ) %>%
    mutate(
      # Then map to categories: under 20, 20 to 499, and 500 or more people.
      # Codes 8 and 9 of jbmemsz and codes 12 and 13 of jbmems2 are "don't know
      # but fewer than 100" and "don't know but 100 or more". Neither fits one
      # category, so both are missing here; firm_size_raw keeps them.
      firm_size = case_when(
        # Old waves <=21
        wave_num <= 21 & firm_size_raw == 1 ~ "Small",
        wave_num <= 21 & firm_size_raw %in% 2:3 ~ "Medium",
        wave_num <= 21 & firm_size_raw %in% 4:7 ~ "Large",
        # An employer with one workplace (jbmmwp code 2) has the size of the
        # workplace. Code 10 of jbmwps is "don't know, but fewer than 20". Code 11,
        # "don't know, but 20 or more", fits no single category.
        wave_num <= 21 & safe_numeric(., v$jbmmwp) == 2 &
          safe_numeric(., v$jbmwps) %in% c(1:4, 10) ~ "Small",
        wave_num <= 21 & safe_numeric(., v$jbmmwp) == 2 &
          safe_numeric(., v$jbmwps) %in% 5:8 ~ "Medium",
        wave_num <= 21 & safe_numeric(., v$jbmmwp) == 2 &
          safe_numeric(., v$jbmwps) == 9 ~ "Large",
        
        # New waves >=22
        wave_num >= 22 & firm_size_raw %in% 1:4 ~ "Small",
        wave_num >= 22 & firm_size_raw %in% 5:6 ~ "Medium",
        wave_num >= 22 & firm_size_raw %in% 7:10 ~ "Large",
        wave_num >= 22 & firm_size_raw == 11 ~ "Small",   # don't know but fewer than 20
        
        TRUE ~ NA_character_
      ),
      # A placeholder: the column is filled after the waves are joined.
      firm_size_comparable = if (isTRUE(FIRM_SIZE_VERIFIED))
        firm_size else NA_character_,
      
      # Commute
      job_distance_cat = safe_numeric(., v$jbmlkr),
      job_distance_km = case_when(
        job_distance_cat == 0 ~ 0,
        job_distance_cat == 1 ~ 2.5,
        job_distance_cat == 2 ~ 7,
        job_distance_cat == 3 ~ 12,
        job_distance_cat == 4 ~ 17,
        job_distance_cat == 5 ~ 24.5,
        job_distance_cat == 6 ~ 39.5,
        job_distance_cat == 7 ~ 74.5,
        job_distance_cat == 8 ~ 124.5,
        job_distance_cat == 9 ~ 150,
        TRUE ~ NA_real_
      )
    )
  
  # Add diagnostic output for firm size
  cat("    - Firm size distribution (instrument: ",
      wave_data$firm_size_instrument[1], ")\n", sep = "")
  firm_dist <- table(wave_data$firm_size, useNA = "ifany")
  print(firm_dist)
  
  # the raw code frame, which is what actually has to be compared
  # across the wave-22 break. Value labels are printed where haven
  # carried them, so the two frames can be aligned from the log without
  # opening the data dictionary.
  .fs_nm <- if (wave_num <= FIRM_SIZE_BREAK_WAVE - 1L) v$jbmemsz else v$jbmems2
  if (!is.null(.fs_nm) && !is.na(.fs_nm) && .fs_nm %in% names(raw)) {
    cat("    - Raw", .fs_nm, "codes (valid only):\n")
    print(table(wave_data$firm_size_raw, useNA = "no"))
    .lab <- attr(raw[[.fs_nm]], "labels")
    if (!is.null(.lab)) {
      .lab <- .lab[.lab >= 0]
      if (length(.lab)) {
        cat("    - Value labels:\n")
        print(data.frame(code = as.integer(.lab), label = names(.lab),
                         row.names = NULL))
      }
    }
    cat(sprintf("    - Classified %d of %d employed (%.1f%%)\n",
                sum(!is.na(wave_data$firm_size)),
                sum(wave_data$employed == 1, na.rm = TRUE),
                100 * sum(!is.na(wave_data$firm_size)) /
                  max(1, sum(wave_data$employed == 1, na.rm = TRUE))))
  } else {
    cat("    - Firm-size mnemonic ABSENT this wave; firm_size is NA.\n")
  }
  
  # ============================
  # STEP 5: OCCUPATION AND INDUSTRY
  # ============================
  
  cat("  Step 5: Occupation and industry...\n")
  
  wave_data <- wave_data %>%
    mutate(
      # Occupation
      occupation_major_code = safe_numeric(., v$jbmo61),
      occupation_major = case_when(
        occupation_major_code == 1 ~ "Managers",
        occupation_major_code == 2 ~ "Professionals",
        occupation_major_code == 3 ~ "Technicians_Trades",
        occupation_major_code == 4 ~ "Community_Service",
        occupation_major_code == 5 ~ "Clerical_Admin",
        occupation_major_code == 6 ~ "Sales",
        occupation_major_code == 7 ~ "Machinery_Operators",
        occupation_major_code == 8 ~ "Labourers",
        TRUE ~ NA_character_
      ),
      
      # Industry
      industry_major_code = safe_numeric(., v$jbmi61),
      industry_major = case_when(
        industry_major_code == 1 ~ "Agriculture",
        industry_major_code == 2 ~ "Mining",
        industry_major_code == 3 ~ "Manufacturing",
        industry_major_code == 4 ~ "Utilities",
        industry_major_code == 5 ~ "Construction",
        industry_major_code == 6 ~ "Wholesale",
        industry_major_code == 7 ~ "Retail",
        industry_major_code == 8 ~ "Hospitality",
        industry_major_code == 9 ~ "Transport",
        industry_major_code == 10 ~ "Information",
        industry_major_code == 11 ~ "Finance",
        industry_major_code == 12 ~ "Real_Estate",
        industry_major_code == 13 ~ "Professional",
        industry_major_code == 14 ~ "Administrative",
        industry_major_code == 15 ~ "Public_Admin",
        industry_major_code == 16 ~ "Education",
        industry_major_code == 17 ~ "Health",
        industry_major_code == 18 ~ "Arts",
        industry_major_code == 19 ~ "Other_Services",
        TRUE ~ NA_character_
      ),
      
      # Field of education
      occupation_field_code = safe_numeric(., v$edpsfdn)
    )
  
  # ============================
  # STEP 6: CHILDREN, FERTILITY HISTORY, AND FLEXIBILITY
  # ============================
  
  cat("  Step 6: Children, fertility history, flexibility, and care...\n")
  
  wave_data <- wave_data %>%
    mutate(
      # -----------------------------------------------------------
      # 6A. HOUSEHOLD CHILDREN COUNTS
      # -----------------------------------------------------------
      num_children_0to4 = safe_numeric_zero(., v$hhd0_4),
      num_children_5to9 = safe_numeric_zero(., v$hhd5_9),
      num_children_10to14 = safe_numeric_zero(., v$hhd1014),
      num_children_15to24 = safe_numeric_zero(., v$hhd1524),
      
      num_dependent_children = rowSums(
        cbind(num_children_0to4, num_children_5to9, 
              num_children_10to14, num_children_15to24),
        na.rm = TRUE
      ),
      
      num_children_under15 = rowSums(
        cbind(num_children_0to4, num_children_5to9, num_children_10to14),
        na.rm = TRUE
      ),
      
      # Non-resident children
      ncchk_raw = safe_numeric(., v$ncchk),
      ncany_raw = safe_numeric(., v$ncany),
      has_nonresident_children_under18 = (ncchk_raw %in% 1:2),
      has_any_nonresident_children = (ncany_raw == 1),
      
      # -----------------------------------------------------------
      # 6B. FERTILITY HISTORY (tc* prefix)
      # -----------------------------------------------------------
      
      # tchad: "Total children ever had" — History variable, absorbing
      #   Available most waves as History or PQ/NPQ
      tchad_raw  = safe_numeric_zero(., v$tchad),
      tchadn_raw = safe_numeric_zero(., v$tchadn),
      tchave_raw = safe_numeric_zero(., v$tchave),
      tchch_raw  = safe_numeric(., v$tchch),       # Has ever had children check (fertility module waves)
      
      # Best available total children ever had (prefer tchad, fallback tchadn, tchave)
      total_children_ever_had = coalesce(tchad_raw, tchadn_raw, tchave_raw),
      
      # Own children counts — DV, available ALL waves (most reliable)
      num_own_resident_children    = safe_numeric_zero(., v$tcr),
      num_own_nonresident_children = safe_numeric_zero(., v$tcnr),
      # rowSums(..., na.rm = TRUE) returns 0 when every component is missing, so that
      # case is set to NA here.
      total_own_children = ifelse(
        is.na(num_own_resident_children) & is.na(num_own_nonresident_children),
        NA_real_,
        dplyr::coalesce(num_own_resident_children, 0) +
          dplyr::coalesce(num_own_nonresident_children, 0)),
      # The same count with a missing part read as zero.
      total_own_children_narm0 = rowSums(
        cbind(num_own_resident_children, num_own_nonresident_children),
        na.rm = TRUE
      ),
      
      # Age of youngest own child (DV, all waves)
      age_youngest_own_child = safe_numeric(., v$tcyng),
      
      # Children since died
      total_children_died = safe_numeric_zero(., v$tcdied),
      
      # Resident own children + step/foster/grand by age group (DV, all waves)
      own_res_children_0to4   = safe_numeric_zero(., v$tcr04),
      own_res_children_5to14  = safe_numeric_zero(., v$tcr514),
      own_res_children_15to24 = safe_numeric_zero(., v$tcr1524),
      own_res_children_25plus = safe_numeric_zero(., v$tcr25),
      
      # Non-resident own children by age group (DV, all waves)
      own_nonres_children_0to4   = safe_numeric_zero(., v$tcn04),
      own_nonres_children_5to14  = safe_numeric_zero(., v$tcn514),
      own_nonres_children_15to24 = safe_numeric_zero(., v$tcn1524),
      own_nonres_children_25plus = safe_numeric_zero(., v$tcn25),
      
      # Step/foster/grandchildren with no parent in HH. Only people who are
      # responsible for such a child get the question; the others have code 2 in
      # rcstepg. Code 97 of rcstepn is "None".
      num_step_foster_grand = case_when(
        safe_numeric_zero(., v$rcstepg) == 2 ~ 0,
        safe_numeric_zero(., v$rcstepn) == 97 ~ 0,
        TRUE ~ safe_numeric_zero(., v$rcstepn)),
      
      # Child ages (for estimating age at first birth)
      age_resident_child_1    = safe_numeric(., v$rcage1),
      age_resident_child_2    = safe_numeric(., v$rcage2),
      age_resident_child_3    = safe_numeric(., v$rcage3),
      age_nonresident_child_1 = safe_numeric(., v$ncage1),
      age_nonresident_child_2 = safe_numeric(., v$ncage2),
      
      # -----------------------------------------------------------
      # 6C. ABSORBING EVER-PARENT INDICATOR
      
      ever_parent = case_when(
        total_children_ever_had > 0 ~ 1L,
        total_own_children > 0 ~ 1L,
        num_children_under15 > 0 ~ 1L,
        has_any_nonresident_children == TRUE ~ 1L,
        # If tchad is NA but all other sources are 0, assume childless
        is.na(total_children_ever_had) & total_own_children == 0 & 
          num_children_under15 == 0 & (is.na(has_any_nonresident_children) | has_any_nonresident_children == FALSE) ~ 0L,
        # If all available and zero
        total_children_ever_had == 0 & total_own_children == 0 ~ 0L,
        TRUE ~ NA_integer_
      ),
      
      # Gender-specific ever-parent
      ever_mother = ifelse(female == 1, ever_parent, NA_integer_),
      ever_father = ifelse(female == 0, ever_parent, NA_integer_),
      
      # -----------------------------------------------------------
      # 6D. THREE-WAY MOTHERHOOD CLASSIFICATION
      # -----------------------------------------------------------
      # never_mother:  ever_parent == 0 (never had children by any measure)
      # active_mother: ever_parent == 1 AND has children under 15 in HH now
      # post_mother:   ever_parent == 1 AND NO children under 15 in HH now
      
      motherhood_status = case_when(
        female == 0 ~ NA_character_,
        ever_parent == 1 & num_children_under15 > 0 ~ "active_mother",
        ever_parent == 1 & num_children_under15 == 0 ~ "post_mother",
        ever_parent == 0 ~ "never_mother",
        TRUE ~ NA_character_
      ),
      
      # Fatherhood equivalent
      fatherhood_status = case_when(
        female == 1 ~ NA_character_,
        ever_parent == 1 & num_children_under15 > 0 ~ "active_father",
        ever_parent == 1 & num_children_under15 == 0 ~ "post_father",
        ever_parent == 0 ~ "never_father",
        TRUE ~ NA_character_
      ),
      
      # Approximate age at first birth (from oldest known child)
      age_oldest_child = pmax(age_resident_child_1, age_resident_child_2,
                              age_resident_child_3, age_nonresident_child_1,
                              age_nonresident_child_2, na.rm = TRUE),
      approx_age_at_first_birth = ifelse(!is.na(age_oldest_child) & ever_parent == 1,
                                         age - age_oldest_child, NA_real_),
      
      # -----------------------------------------------------------
      # 6E. CHILDREN IN THE HOUSEHOLD NOW
      # -----------------------------------------------------------
      has_young_children = ifelse(num_children_0to4 > 0, 1, 0),
      active_caregiver = ifelse(num_dependent_children > 0, 1, 0),
      is_mother = ifelse(female == 1 & num_dependent_children > 0, 1, 0),
      is_father = ifelse(female == 0 & num_dependent_children > 0, 1, 0),
      
      # -----------------------------------------------------------
      # 6F. PARENTING ATTITUDES
      # -----------------------------------------------------------
      parenting_resp      = safe_numeric(., v$paresp),    # Has responsibilities, kids <= 17
      parenting_hard      = safe_numeric(., v$pahard),    # "Harder than I thought"
      parenting_tired     = safe_numeric(., v$patird),    # "Often tired/exhausted"
      parenting_trapped   = safe_numeric(., v$patrap),    # "Feel trapped"
      parenting_fairshare = safe_numeric(., v$pashare),   # "Do fair share"
      
      # -----------------------------------------------------------
      # 6G. PREGNANCY (fertility module waves: 15, 19, 23 in our panel)
      # Will be NA for non-fertility-module waves — this is expected
      # -----------------------------------------------------------
      currently_pregnant       = safe_numeric(., v$ftcpg),
      partner_pregnant         = safe_numeric(., v$ftcppg),
      self_or_partner_pregnant = safe_numeric(., v$ftipg),
      expected_birth_month     = safe_numeric(., v$ftcpgm),
      expected_birth_year      = safe_numeric(., v$ftcpgy),
      
      # -----------------------------------------------------------
      # 6H. LIFE EVENTS (asked annually — all waves)
      event_pregnancy = safe_numeric(., v$leprg),   # SCQ B23d pregnancy
      event_child     = safe_numeric(., v$lebth),   # SCQ B23e birth/adoption
      event_married   = safe_numeric(., v$lemar),   # Got married
      event_separated = safe_numeric(., v$lesep),   # Separated from spouse
      event_job_change= safe_numeric(., v$lejob),   # Changed jobs
      event_fired     = safe_numeric(., v$lefrd),   # Fired/made redundant
      event_moved     = safe_numeric(., v$lemvd),   # Moved residence
      
      # Binary indicators for life events (HILDA coding: 1=No, 2=Yes)
      had_pregnancy_this_wave = ifelse(event_pregnancy == .yes_leprg, 1L, 0L),
      had_child_this_wave     = ifelse(event_child     == .yes_lebth, 1L, 0L),
      
      # --- quarter flags, under the empirically determined code ---
      # lebthna is CARRIED, not collapsed into missing: a respondent who
      # reports the event and declines to date it is a different case
      # from one who did not report it.
      birth_q1 = as.integer(safe_numeric(., v$lebthq1) == .set_lebth),
      birth_q2 = as.integer(safe_numeric(., v$lebthq2) == .set_lebth),
      birth_q3 = as.integer(safe_numeric(., v$lebthq3) == .set_lebth),
      birth_q4 = as.integer(safe_numeric(., v$lebthq4) == .set_lebth),
      # Before the declined flag, because mutate() evaluates in order.
      birth_q_n_set = rowSums(cbind(birth_q1, birth_q2, birth_q3, birth_q4),
                              na.rm = TRUE),
      # lebthna is set for everyone who did not report the event, so it is read
      # only for those who did.
      birth_q_declined = as.integer(safe_numeric(., v$lebthna) == .set_lebth &
                                      event_child == .yes_lebth),
      birth_undated = as.integer(event_child == .yes_lebth &
                                   birth_q_n_set == 0L),
      birth_q_declined_dated = as.integer(birth_q_declined == 1L &
                                            birth_q_n_set > 0L),
      birth_quarter = dplyr::case_when(
        is.na(.set_lebth)     ~ NA_integer_,
        birth_q_n_set != 1L   ~ NA_integer_,
        birth_q1 == 1L        ~ 1L,
        birth_q2 == 1L        ~ 2L,
        birth_q3 == 1L        ~ 3L,
        birth_q4 == 1L        ~ 4L,
        TRUE                  ~ NA_integer_
      ),
      birth_quarter_multi = as.integer(birth_q_n_set > 1L),
      # four person-waves in W12-W24 carry a single quarter flag while
      # had_child_this_wave is not 1. birth_quarter keeps them and
      # birth_quarter_event does not.
      birth_quarter_event = ifelse(event_child == .yes_lebth,
                                   birth_quarter, NA_integer_),
      birth_quarter_orphan = as.integer(!is.na(birth_quarter) &
                                          (is.na(event_child) |
                                             event_child != .yes_lebth)),
      
      preg_q1 = as.integer(safe_numeric(., v$leprgq1) == .set_leprg),
      preg_q2 = as.integer(safe_numeric(., v$leprgq2) == .set_leprg),
      preg_q3 = as.integer(safe_numeric(., v$leprgq3) == .set_leprg),
      preg_q4 = as.integer(safe_numeric(., v$leprgq4) == .set_leprg),
      # The same columns as for the birth item.
      preg_q_n_set = rowSums(cbind(preg_q1, preg_q2, preg_q3, preg_q4),
                             na.rm = TRUE),
      preg_q_declined = as.integer(safe_numeric(., v$leprgna) == .set_leprg &
                                     event_pregnancy == .yes_leprg),
      preg_undated = as.integer(event_pregnancy == .yes_leprg &
                                  preg_q_n_set == 0L),
      preg_q_declined_dated = as.integer(preg_q_declined == 1L &
                                           preg_q_n_set > 0L),
      preg_quarter = dplyr::case_when(
        is.na(.set_leprg)    ~ NA_integer_,
        preg_q_n_set != 1L   ~ NA_integer_,
        preg_q1 == 1L        ~ 1L,
        preg_q2 == 1L        ~ 2L,
        preg_q3 == 1L        ~ 3L,
        preg_q4 == 1L        ~ 4L,
        TRUE                 ~ NA_integer_
      ),
      preg_quarter_multi = as.integer(preg_q_n_set > 1L),
      # same restriction as the birth item, and the same four
      # orphan person-waves appear here, which is consistent with the
      # same respondents leaving both event boxes blank while dating
      # both.
      preg_quarter_event = ifelse(event_pregnancy == .yes_leprg,
                                  preg_quarter, NA_integer_),
      preg_quarter_orphan = as.integer(!is.na(preg_quarter) &
                                         (is.na(event_pregnancy) |
                                            event_pregnancy != .yes_leprg)),
      
      # --- Leave and study -----------------------------------------
      # the yes-code is NOT assumed.
      nlf_reason_code      = safe_numeric(., v$nlreapm),
      enrolled_in_course   = safe_numeric(., v$edcqen),
      full_time_student    = safe_numeric(., v$edfts),
      # The raw codes are kept for the coding check after the waves are joined.
      training_self_funded_raw = safe_numeric(., v$jttrcst),
      training_aim_general_raw = safe_numeric(., v$jttrdsg),
      training_aim_current_raw = safe_numeric(., v$jttrisc),
      training_aim_future_raw  = safe_numeric(., v$jttrpfj),
      # DON'T KNOW AND REFUSED. Both are flags on the same E12 battery.
      training_aim_dk_raw      = safe_numeric(., v$jttrdk),
      training_aim_refused_raw = safe_numeric(., v$jttrrf),
      training_aim_nonresponse = ifelse(
        is.na(training_aim_dk_raw) & is.na(training_aim_refused_raw),
        NA_real_,
        as.numeric(dplyr::coalesce(training_aim_dk_raw, 0) == 1 |
                     dplyr::coalesce(training_aim_refused_raw, 0) == 1)),
      # The cost item is a separate question and is NOT blanked.
      training_self_funded = ifelse(
        is.na(training_self_funded_raw), NA_real_,
        as.numeric(training_self_funded_raw == 1)),
      training_aim_general = aim_item(training_aim_general_raw,
                                      training_aim_nonresponse),
      training_aim_current = aim_item(training_aim_current_raw,
                                      training_aim_nonresponse),
      training_aim_future  = aim_item(training_aim_future_raw,
                                      training_aim_nonresponse),
      training_aim_getstarted_raw = safe_numeric(., v$jttrhgs),
      training_aim_maintain_raw   = safe_numeric(., v$jttrmps),
      training_aim_safety_raw     = safe_numeric(., v$jttrhsc),
      # through aim_item(), so don't know and refused are NA here
      # as well as on the first three.
      training_aim_getstarted = aim_item(training_aim_getstarted_raw,
                                         training_aim_nonresponse),
      training_aim_maintain   = aim_item(training_aim_maintain_raw,
                                         training_aim_nonresponse),
      training_aim_safety     = aim_item(training_aim_safety_raw,
                                         training_aim_nonresponse),
      # The mapping from the aims to these two names is a choice.
      promotion_training   = training_aim_future,
      maintenance_training = training_aim_maintain,
      # ---- THE AIM-BATTERY GATE ---------------------------
      # E12 is put only to people who reported training, so every aim column
      # above is NA for everyone who trained none.
      aim_battery_asked = as.integer(
        !is.na(training_aim_future_raw)    | !is.na(training_aim_current_raw) |
          !is.na(training_aim_general_raw)   | !is.na(training_aim_getstarted_raw) |
          !is.na(training_aim_maintain_raw)  | !is.na(training_aim_safety_raw)),
      # ---- THE WIDE VARIANTS ------------------------------
      promotion_training_wide = ifelse(
        is.na(training_aim_future) & is.na(training_aim_getstarted), NA_real_,
        as.numeric(coalesce(training_aim_future, 0) == 1 |
                     coalesce(training_aim_getstarted, 0) == 1)),
      maintenance_training_wide = ifelse(
        is.na(training_aim_maintain) & is.na(training_aim_safety), NA_real_,
        as.numeric(coalesce(training_aim_maintain, 0) == 1 |
                     coalesce(training_aim_safety, 0) == 1)),
      # ---- THE UNCONDITIONAL TWINS ------------------------
      # THIS IS THE PAIR AN EVENT STUDY SHOULD USE.
      promotion_training_z = ifelse(
        training_module_asked == 0L, NA_real_,
        ifelse(!is.na(any_training) & any_training == 0, 0,
               ifelse(aim_battery_asked == 0L, NA_real_, promotion_training))),
      maintenance_training_z = ifelse(
        training_module_asked == 0L, NA_real_,
        ifelse(!is.na(any_training) & any_training == 0, 0,
               ifelse(aim_battery_asked == 0L, NA_real_, maintenance_training))),
      promotion_training_wide_z = ifelse(
        training_module_asked == 0L, NA_real_,
        ifelse(!is.na(any_training) & any_training == 0, 0,
               ifelse(aim_battery_asked == 0L, NA_real_, promotion_training_wide))),
      maintenance_training_wide_z = ifelse(
        training_module_asked == 0L, NA_real_,
        ifelse(!is.na(any_training) & any_training == 0, 0,
               ifelse(aim_battery_asked == 0L, NA_real_, maintenance_training_wide))),
      training_aim_current_z = ifelse(
        training_module_asked == 0L, NA_real_,
        ifelse(!is.na(any_training) & any_training == 0, 0,
               ifelse(aim_battery_asked == 0L, NA_real_, training_aim_current))),

      # The gated twin of the cost item. jttrcst is "contributed to the cost of
      # job-related training", asked only of people who trained.
      training_self_funded_z = ifelse(
        training_module_asked == 0L, NA_real_,
        ifelse(!is.na(any_training) & any_training == 0, 0,
               ifelse(aim_battery_asked == 0L, NA_real_, training_self_funded))),
      training_aim_general_z = ifelse(
        training_module_asked == 0L, NA_real_,
        ifelse(!is.na(any_training) & any_training == 0, 0,
               ifelse(aim_battery_asked == 0L, NA_real_, training_aim_general))),
      occupation_2digit    = safe_numeric(., v$jbmo62),
      occupation_status_score = safe_numeric(., v$jbmo6s),
      
      # ---- THE ORIGIN OCCUPATION OF A MOVE ---------------
      # Three sources for one concept. pjoto* is CPQ and asks the unemployed;
      # ujljo* is NPQ and asks anyone not in paid work; pjoo* is CPQ and asks
      # job-changers.
      occ2_origin_unemp     = safe_numeric(., v$pjoto62),
      occ2_origin_nonemp    = safe_numeric(., v$ujljo62),
      occ2_origin_jobchange = safe_numeric(., v$pjoo62),
      occstat_origin_unemp     = safe_numeric(., v$pjoto6s),
      occstat_origin_nonemp    = safe_numeric(., v$ujljo6s),
      occstat_origin_jobchange = safe_numeric(., v$pjoo6s),
      occ2_origin = coalesce(occ2_origin_unemp, occ2_origin_nonemp,
                             occ2_origin_jobchange),
      occstat_origin = coalesce(occstat_origin_unemp, occstat_origin_nonemp,
                                occstat_origin_jobchange),
      occ_origin_source = case_when(
        !is.na(occ2_origin_unemp)     ~ "cpq_unemployed",
        !is.na(occ2_origin_nonemp)    ~ "npq_not_in_work",
        !is.na(occ2_origin_jobchange) ~ "cpq_job_change",
        TRUE                          ~ NA_character_),
      # The move itself, only where both ends are observed. NA elsewhere rather
      # than zero: no observed origin is not "no move".
      occstat_change = ifelse(
        is.na(occstat_origin) | is.na(occupation_status_score), NA_real_,
        occupation_status_score - occstat_origin),
      
      # ---- IS PPL INSIDE THE EARNINGS MEASURE? -----------
      # Read as _raw because the coding is unverified against this
      # release. The audit after combination reports the code sets; until
      # it has run, do not read these as 0/1.
      ppl_in_wages_raw     = safe_numeric(., v$wscplre),
      ppl_in_fy_income_raw = safe_numeric(., v$wsfplre),
      
      # ---- LEAVE AGAINST SEPARATION ----------------------
      # Entitlement and receipt arrive as _raw for the same reason. The
      # amounts and week counts are numeric quantities and are safe to
      # take directly.
      ppl_entitled_mat_raw = safe_numeric(., v$jowppml),
      ppl_entitled_pat_raw = safe_numeric(., v$jowpppl),
      ppl_received_cur_raw = safe_numeric(., v$bncppl),
      ppl_received_fy_raw  = safe_numeric(., v$bnfppl),
      ppl_amount_cur       = safe_numeric(., v$bncppla),
      ppl_weeks_cur        = safe_numeric(., v$bncpplw),
      ppl_amount_fy        = safe_numeric(., v$bnfppla),
      # The interview date and its parts. ref_window_start is the anchor for every "past 12 months" item,
      # including the training gate; an event is inside that item's
      # reference period iff it falls between it and the interview.
      # The date is the person's own, not that of the household questionnaire.
      interview_date  = safe_date(., v$hhidate),
      interview_year  = .date_part(safe_date(., v$hhidate), "%Y"),
      interview_month = .date_part(safe_date(., v$hhidate), "%m"),
      interview_doy   = .date_part(safe_date(., v$hhidate), "%j"),
      ref_window_start = safe_date(., v$hhidate) - 365,
      ppl_howanswered_fy   = safe_numeric(., v$bnfpplh),
      # The current-payment receipt item bncppl has no how-answered companion.
      ppl_weeks_fy         = safe_numeric(., v$bnfpplw),
      # Every kind of paid leave but annual leave, so not family leave alone.
      paid_nonannual_leave_days = safe_numeric(., v$alop),
      
      # The 0/1 versions, on the == 1 rule, exactly as the training items are
      # built.
      ppl_in_wages     = ifelse(is.na(ppl_in_wages_raw), NA_real_,
                                as.numeric(ppl_in_wages_raw == 1)),
      ppl_in_fy_income = ifelse(is.na(ppl_in_fy_income_raw), NA_real_,
                                as.numeric(ppl_in_fy_income_raw == 1)),
      ppl_entitled_mat = ifelse(is.na(ppl_entitled_mat_raw), NA_real_,
                                as.numeric(ppl_entitled_mat_raw == 1)),
      ppl_entitled_pat = ifelse(is.na(ppl_entitled_pat_raw), NA_real_,
                                as.numeric(ppl_entitled_pat_raw == 1)),
      ppl_received_cur = ifelse(is.na(ppl_received_cur_raw), NA_real_,
                                as.numeric(ppl_received_cur_raw == 1)),
      ppl_received_fy  = ifelse(is.na(ppl_received_fy_raw), NA_real_,
                                as.numeric(ppl_received_fy_raw == 1)),
      
      got_married_this_wave   = ifelse(event_married == 2, 1L, 0L),
      separated_this_wave     = ifelse(event_separated == 2, 1L, 0L),
      changed_job_this_wave   = ifelse(event_job_change == 2, 1L, 0L),
      
      # -----------------------------------------------------------
      # 6I. OTHER PARENT / PARTNER INFO
      # -----------------------------------------------------------
      other_parent_employment = safe_numeric(., v$ncesop),
      living_with_partner_last = safe_numeric(., v$prlpli),
      # Household and partner linkage
      household_id = if (v$hhrhid %in% names(.)) as.character(.[[v$hhrhid]]) else NA_character_,
      partner_id   = if (v$hhpxid %in% names(.)) as.character(.[[v$hhpxid]]) else NA_character_,
      
      # -----------------------------------------------------------
      # 6J. JOB SATISFACTION & WORKPLACE QUALITY
      # -----------------------------------------------------------
      job_satisfaction    = safe_numeric(., v$jbmsall),   # C33f overall job satisfaction
      pay_fairness        = safe_numeric(., v$jompf),     # "Paid fairly"
      job_initiative      = safe_numeric(., v$jomini),    # "Job requires initiative"
      job_security        = safe_numeric(., v$jomsf),     # "Secure future in my job"
      job_worry_future    = safe_numeric(., v$jomwf),     # "Worry about future of my job"
      job_autonomy        = safe_numeric(., v$jomls_say), # "Have a lot of say"
      looking_for_new_job = safe_numeric(., v$jbnewjs),   # Looked for new job last 4 weeks
      chance_leave_job = safe_numeric(., v$jbmplej),
      chance_lose_job  = safe_numeric(., v$jbmploj),
      chance_find_job  = safe_numeric(., v$jbmpgj),
      chance_leave_job = ifelse(chance_leave_job > 100, NA_real_, chance_leave_job),
      chance_lose_job  = ifelse(chance_lose_job  > 100, NA_real_, chance_lose_job),
      chance_find_job  = ifelse(chance_find_job  > 100, NA_real_, chance_find_job),
      
      # -----------------------------------------------------------
      # 6J-bis. LIFE SATISFACTION DOMAINS (SCQ, 0-10 scale)
      # -----------------------------------------------------------
      losat   = safe_numeric(., v$losat),    # Overall life satisfaction
      losateo = safe_numeric(., v$losateo),  # Employment opportunities
      losatfs = safe_numeric(., v$losatfs),  # Financial situation
      losatft = safe_numeric(., v$losatft),  # Amount of free time
      losathl = safe_numeric(., v$losathl),  # The home you live in
      losatlc = safe_numeric(., v$losatlc),  # Feeling part of local community
      losatnl = safe_numeric(., v$losatnl),  # The neighbourhood
      losatsf = safe_numeric(., v$losatsf),  # How safe you feel
      losatyh = safe_numeric(., v$losatyh),  # Your health
      
      # -----------------------------------------------------------
      # 6K. SOCIAL CAPITAL / NETWORKING 
      # -----------------------------------------------------------
      # lsclub: "Are you an active member of a sporting, hobby or community-based
      #          club or association?" 1=Yes, 2=No → recode to 0/1
      club_member_raw = safe_numeric(., v$lsclub),
      club_member = case_when(
        club_member_raw == 1 ~ 1L,
        club_member_raw == 2 ~ 0L,
        TRUE ~ NA_integer_
      ),
      # lssocal: "How often do you get together socially with friends/relatives
      #           not living with you?" 1=Every day, 2=Several times/week, ..., 7=Never
      #           REVERSE so higher = more social (1=never → 7=every day)
      social_freq_raw = safe_numeric(., v$lssocal),
      social_freq = case_when(
        social_freq_raw >= 1 & social_freq_raw <= 7 ~ 8L - as.integer(social_freq_raw),
        TRUE ~ NA_integer_
      ),
      social_freq_01 = ifelse(!is.na(social_freq), (social_freq - 1) / 6, NA_real_),
      high_social = ifelse(!is.na(social_freq), as.integer(social_freq >= 5), NA_integer_),
      
      # -----------------------------------------------------------
      # 6L. CARE AND FLEXIBILITY
      # -----------------------------------------------------------
      
      # Housework hours, at most 100. Despite its name, care_intensity does not
      # measure care: see care_own_children_hours and care_other_hours.
      housework_hours = safe_numeric_zero(., v$lshrhw),
      care_intensity = case_when(
        is.na(housework_hours) ~ NA_real_,
        housework_hours < 0 ~ 0,
        housework_hours > 100 ~ 100,
        TRUE ~ housework_hours
      ),
      
      # -----------------------------------------------------------
      # 6L-b. TIME USE BEYOND HOUSEWORK, AND WEALTH
      hours_lshrcar   = pick_first_numeric(., v, "lshrcar",
                                           label = "lshrcar"),
      hours_lshrchd   = pick_first_numeric(., v, "lshrchd",
                                           label = "lshrchd"),
      commute_hours   = pick_first_numeric(., v, COMMUTE_STEMS,
                                           label = "commute"),
      volunteer_hours = pick_first_numeric(., v, VOLUNTEER_STEMS,
                                           label = "volunteer"),
      errands_hours       = safe_numeric_zero(., v$lshrerr),
      outdoor_tasks_hours = safe_numeric_zero(., v$lshrod),
      
      # Wealth module: waves 2, 6, 10, 14, 18, 22. Inside 12-24 that is
      # waves 14, 18 and 22, so three observations per person. Net
      # worth is carried as its two components; the difference is taken
      # after combination, where the split can be verified.
      super_balance    = pick_first_numeric(., v, SUPER_STEMS,
                                            label = "super"),
      hh_net_worth_pos = pick_first_numeric(., v, NETWORTH_POS_STEMS,
                                            label = "networth_pos"),
      hh_net_worth_neg = pick_first_numeric(., v, NETWORTH_NEG_STEMS,
                                            label = "networth_neg"),
      in_wealth_module = as.integer(any(!is.na(super_balance)) |
                                      any(!is.na(hh_net_worth_pos))),
      
      # Flexibility (treatment)
      jomflex_raw = safe_numeric(., v$jomflex),
      jowpfx_raw = safe_numeric(., v$jowpfx),
      has_flex_perception = ifelse(jomflex_raw >= 5, 1, 0),
      has_flex_entitlement = ifelse(jowpfx_raw == 1, 1, 0),
      flexibility_any = ifelse(has_flex_perception == 1 | has_flex_entitlement == 1, 1, 0),
      treatment = flexibility_any
    )
  
  # Fertility diagnostics
  cat("    - Fertility history variables extracted\n")
  cat("    - tchad coverage:", 
      round(100 * sum(!is.na(wave_data$total_children_ever_had)) / nrow(wave_data), 1), "%\n")
  cat("    - tcr+tcnr coverage:", 
      round(100 * sum(!is.na(wave_data$num_own_resident_children)) / nrow(wave_data), 1), "%\n")
  cat("    - ever_parent == 1:", sum(wave_data$ever_parent == 1, na.rm = TRUE), 
      "(", round(100 * mean(wave_data$ever_parent == 1, na.rm = TRUE), 1), "%)\n")
  cat("    - ever_parent == 0:", sum(wave_data$ever_parent == 0, na.rm = TRUE), "\n")
  cat("    - ever_parent NA:", sum(is.na(wave_data$ever_parent)), "\n")
  
  # ============================
  # STEP 7: PRECARIOUSNESS AND FINAL VARIABLES
  # ============================
  
  cat("  Step 7: Final variables...\n")
  
  wave_data <- wave_data %>%
    mutate(
      # Precariousness score: an available-case mean of its components.
      .prec_n = (!is.na(casual)) + (!is.na(permanent)) +
        (!is.na(leave_none)) + (!is.na(has_irregular_hours)) +
        (!is.na(underemployed)),
      precarious_score = ifelse(
        .prec_n < PRECARIOUS_MIN_COMPONENTS, NA_real_,
        (coalesce(casual, 0) + coalesce(1 - permanent, 0) +
           coalesce(leave_none, 0) + coalesce(has_irregular_hours, 0) +
           coalesce(underemployed, 0)) * 5 / pmax(.prec_n, 1)),
      precarious_n_components = .prec_n,
      
      # NA propagates, and the cutpoints are HALF-OPEN INTERVALS rather than
      # equality tests.
      precarious_category = case_when(
        is.na(precarious_score)  ~ NA_character_,
        precarious_score <  0.5  ~ "Secure",
        precarious_score <  1.5  ~ "Mostly_Secure",
        precarious_score <  2.5  ~ "Somewhat_Precarious",
        TRUE                     ~ "Highly_Precarious"
      ),
      
      # Parental education
      mother_educ_years = case_when(
        safe_numeric(., v$fmmsch) == 1 ~ 0,
        safe_numeric(., v$fmmsch) == 2 ~ 6,
        safe_numeric(., v$fmmsch) == 3 ~ 10,
        safe_numeric(., v$fmmsch) == 4 ~ 11,
        safe_numeric(., v$fmmsch) == 5 ~ 12,
        TRUE ~ NA_real_
      ),
      
      father_educ_years = case_when(
        safe_numeric(., v$fmfsch) == 1 ~ 0,
        safe_numeric(., v$fmfsch) == 2 ~ 6,
        safe_numeric(., v$fmfsch) == 3 ~ 10,
        safe_numeric(., v$fmfsch) == 4 ~ 11,
        safe_numeric(., v$fmfsch) == 5 ~ 12,
        TRUE ~ NA_real_
      ),
      
      # State
      state_code = safe_numeric(., v$hhstate),
      state = case_when(
        state_code == 1 ~ "NSW",
        state_code == 2 ~ "VIC",
        state_code == 3 ~ "QLD",
        state_code == 4 ~ "SA",
        state_code == 5 ~ "WA",
        state_code == 6 ~ "TAS",
        state_code == 7 ~ "NT",
        state_code == 8 ~ "ACT",
        TRUE ~ NA_character_
      ),
      
      # Weights
      analysis_weight = safe_numeric(., v$hhwtrps),
      population_weight = safe_numeric(., v$hhwtrp),
      longitudinal_weight = safe_numeric(., v$lnwtrp)  # For FE/panel analysis
    )
  
  # Networking index (composite of club_member + social_freq)
  # scale() requires full column, so computed after mutate
  wave_data <- wave_data %>%
    mutate(
      networking_index = {
        cm_z <- if (sd(club_member, na.rm = TRUE) > 0) as.numeric(scale(club_member)) else 0
        sf_z <- if (sd(social_freq, na.rm = TRUE) > 0) as.numeric(scale(social_freq)) else 0
        ifelse(!is.na(club_member) & !is.na(social_freq), cm_z + sf_z, NA_real_)
      }
    )
  
  cat("    - Networking: club_member non-NA =",
      sum(!is.na(wave_data$club_member)), 
      ", social_freq non-NA =", 
      sum(!is.na(wave_data$social_freq)), "\n")
  
  # Clean up raw data
  rm(raw)
  gc()
  
  # ============================
  # APPLY FILTERS — TWO-TIER APPROACH
  # ============================
  # 
  # Tier 1: everyone in the age range with valid demographics, including the
  #   unemployed, people out of the labour force and people without a wage. The panel
  #   holds all of them.
  #
  # Tier 2: employed with a valid wage, flagged as in_wage_sample == 1.
  
  cat("  Applying filters...\n")
  
  # Calculate wage quantiles (from employed only)
  wage_q005 <- quantile(wave_data$hourly_wage_clean, 0.005, na.rm = TRUE)
  wage_q995 <- quantile(wave_data$hourly_wage_clean, 0.995, na.rm = TRUE)
  
  # ---- TIER 1: Broad sample (includes non-employed) ----
  wave_broad <- wave_data %>%
    filter(
      # Demographics available
      !is.na(age), 
      age >= AGE_MIN, 
      age <= AGE_MAX,
      !is.na(female),
      !is.na(educ_years),
      !is.na(state)
    ) %>%
    mutate(
      # Flags for narrower age windows.
      in_age_30_49 = as.numeric(age >= 30 & age <= 49),
      in_age_25_52 = as.numeric(age >= 25 & age <= 52),
      in_age_21_52 = as.numeric(age >= 21 & age <= 52)
    )
  
  cat("  Broad sample (Tier 1):", format(nrow(wave_broad), big.mark = ","), "observations\n")
  
  # ---- TIER 2: Wage sample flag within broad ----
  wave_broad <- wave_broad %>%
    mutate(
      in_wage_sample = case_when(
        # Must be employed
        !(esdtl_raw %in% c(1, 2)) ~ 0L,
        # Must have valid wages
        is.na(ln_hourly_wage_real) ~ 0L,
        hourly_wage_clean < wage_q005 | hourly_wage_clean > wage_q995 ~ 0L,
        # Must have valid hours
        is.na(hours_worked_clean) | hours_worked_clean <= 0 | hours_worked_clean > 100 ~ 0L,
        # Must have valid experience
        is.na(experience_years) | experience_years < 0 ~ 0L,
        # Must have weights
        is.na(analysis_weight) | analysis_weight <= 0 ~ 0L,
        # All conditions met
        TRUE ~ 1L
      )
    )
  
  # ---- TIER 2b: EARNINGS sample flag ----
  # The wage sample conditions on employment; the earnings sample does not.
  wave_broad <- wave_broad %>%
    mutate(
      in_earnings_sample = case_when(
        is.na(real_annual_income) & is.na(real_weekly_earnings) ~ 0L,
        is.na(experience_years) | experience_years < 0 ~ 0L,
        is.na(analysis_weight) | analysis_weight <= 0 ~ 0L,
        TRUE ~ 1L
      )
    )
  
  n_wage <- sum(wave_broad$in_wage_sample == 1)
  n_nonwage <- sum(wave_broad$in_wage_sample == 0)
  cat("  Earnings sample (Tier 2b):",
      format(sum(wave_broad$in_earnings_sample == 1), big.mark = ","),
      "observations\n")
  cat("  Zero-earnings share (earnings sample):",
      round(100 * mean(wave_broad$earnings_is_zero[wave_broad$in_earnings_sample == 1],
                       na.rm = TRUE), 1), "%\n")
  cat("  Experience from Mincer proxy:",
      round(100 * mean(wave_broad$experience_is_proxy, na.rm = TRUE), 1), "%\n")
  cat("  Wage sample (Tier 2):", format(n_wage, big.mark = ","), "observations\n")
  cat("  Non-wage (available for selection):", format(n_nonwage, big.mark = ","), "observations\n")
  cat("  Employment rate in broad sample:", 
      round(100 * mean(wave_broad$esdtl_raw %in% c(1, 2, 7), na.rm = TRUE), 1), "%\n")
  cat("  Retention (wage/total):", round(100 * n_wage / nrow(wave_data), 1), "%\n")
  
  # Clean up
  rm(wave_data)
  gc()
  
  # ---- DROP intermediate columns to save memory ----
  RAW_COLS_KEEP <- c("esdtl_raw",      # selection diagnostics
                     "emptype_raw",    # employment status
                     "bifhave_raw",    # own-business cross-check
                     # the five training codes, kept so the coding audit after
                     # combination reads the release rather than the derived
                     # 0/1 columns.
                     "training_aim_getstarted_raw",
                     "training_aim_maintain_raw",
                     "training_aim_safety_raw",
                     # the other aims and the cost item, for the same check.
                     "training_aim_future_raw", "training_aim_current_raw",
                     "training_aim_general_raw", "training_self_funded_raw",
                     # the battery's don't-know and refused flags.
                     "training_aim_dk_raw", "training_aim_refused_raw",
                     "ppl_in_wages_raw", "ppl_in_fy_income_raw",
                     "ppl_entitled_mat_raw", "ppl_entitled_pat_raw",
                     "ppl_received_cur_raw", "ppl_received_fy_raw",
                     # the two non-cash binaries, kept for the same reason and
                     # dropped at the same place.
                     "noncash_any_raw", "employer_childcare_raw",
                     "jttrwrk_raw", "jttpewt_raw", "jttpeot_raw",
                     "jttopwt_raw", "jttopot_raw",
                     "firm_size_raw")  # the uncollapsed code, needed
  # to reconcile jbmemsz against
  # jbmems2 across the wave-22 break
  raw_cols <- grep("_raw$", names(wave_broad), value = TRUE)
  raw_cols <- setdiff(raw_cols, RAW_COLS_KEEP)
  wave_broad <- wave_broad %>% dplyr::select(-any_of(raw_cols))
  
  # Fail here rather than 400 lines downstream if a kept column is gone.
  keep_missing <- setdiff(RAW_COLS_KEEP, names(wave_broad))
  if (length(keep_missing))
    stop("RAW_COLS_KEEP column(s) absent after the _raw drop: ",
         paste(keep_missing, collapse = ", "),
         ". They were never created, or were dropped earlier.", call. = FALSE)
  
  # The wave-prefixed source columns, dropped exactly.
  if (isTRUE(DROP_WAVE_PREFIXED_RAWS)) {
    .src_read <- stats::na.omit(unlist(v, use.names = FALSE))
    .src_drop <- setdiff(intersect(.src_read, names(wave_broad)),
                         RAW_COLS_KEEP)
    .n_before <- ncol(wave_broad)
    wave_broad <- wave_broad %>% dplyr::select(-any_of(.src_drop))
    # Same discipline as the _raw drop above: fail here, not downstream.
    .still <- setdiff(RAW_COLS_KEEP, names(wave_broad))
    if (length(.still))
      stop("RAW_COLS_KEEP column(s) removed by the wave-prefixed drop: ",
           paste(.still, collapse = ", "),
           ". Add them to the setdiff() or set ",
           "DROP_WAVE_PREFIXED_RAWS <- FALSE.", call. = FALSE)
    cat(sprintf("  Wave-prefixed source columns dropped: %d (%d -> %d)\n",
                length(.src_drop), .n_before, ncol(wave_broad)))
    rm(.src_read, .src_drop, .n_before, .still)
  }
  cat("  Columns retained:", ncol(wave_broad), "\n")
  cat("  Memory:", format(object.size(wave_broad), units = "MB"), "\n")
  
  return(wave_broad)
}

# =====================================================================
# PROCESS ALL WAVES
# =====================================================================

process_all_waves <- function(data_dir, wpi_data) {
  
  cat("\n############################################\n")
  cat(sprintf("# HILDA DATA PROCESSING, WAVES %d TO %d        #\n", min(WAVES), max(WAVES)))
  cat("############################################\n")
  
  # ------------------------------------------------------------------
  # CHECKPOINT VERSION: bump this string whenever the wave processing logic
  # changes (variable construction, recoding, new variables).
  CHECKPOINT_TAG <- "v21_56"
  # Content-determining inputs. get_wave_vars() is called for a fixed
  # wave letter purely to enumerate the map deterministically; the
  # NAMES and the mnemonic SUFFIXES are what matter, not the letter.
  .ckpt_inputs <- tryCatch({
    vmap <- get_wave_vars("x")
    paste(
      # Names: which SLOTS exist in the map.
      paste(sort(names(vmap)), collapse = ","),
      # Mnemonics: strip the leading wave letter so the fingerprint is
      # wave-invariant. unlist() FIRST, because businc holds two
      # elements and list-level subsetting would misalign against an
      # unlisted NA mask.
      paste(sort(substring(stats::na.omit(unlist(vmap, use.names = FALSE)), 2)),
            collapse = ","),
      paste(V7_EMPTYPE, collapse = ","),
      paste(V7_BUSINC, collapse = ","),
      paste(EMPTYPE_EMPLOYEE, collapse = ","),
      paste(EMPTYPE_SELFEMP_NARROW, collapse = ","),
      paste(EMPTYPE_UNPAID_FAMILY, collapse = ","),
      AGE_MIN, AGE_MAX, paste(range(WAVES), collapse = "-"),
      # in the hash because it changes what a checkpoint HOLDS.
      # Without it, flipping the switch would leave the earlier caches looking
      # valid and the combined frame would carry whichever columns each
      # wave happened to be written with.
      paste0("dropraw=", DROP_WAVE_PREFIXED_RAWS),
      sep = "|"
    )
  }, error = function(e) NA_character_)
  
  # Short hash. Uses digest if available, otherwise a base-R fallback so
  # the loader never fails for want of an optional package.
  .ckpt_hash <- if (is.na(.ckpt_inputs)) {
    "nohash"
  } else if (requireNamespace("digest", quietly = TRUE)) {
    substr(digest::digest(.ckpt_inputs, algo = "md5"), 1, 8)
  } else {
    # Deterministic 32-bit rolling hash over the raw bytes.
    b <- utf8ToInt(.ckpt_inputs)
    h <- 5381
    for (ch in b) h <- (h * 33 + ch) %% 4294967296
    sprintf("%08x", h)
  }
  
  CHECKPOINT_VERSION <- paste0(CHECKPOINT_TAG, "_", .ckpt_hash)
  
  temp_dir <- file.path(data_dir, "wave_checkpoints")
  dir.create(temp_dir, showWarnings = FALSE, recursive = TRUE)
  cat("  Checkpoint directory:", temp_dir, "\n")
  cat("  Checkpoint version:  ", CHECKPOINT_VERSION, "\n")
  cat("    tag ", CHECKPOINT_TAG, " (manual: bump after changing derived-column logic)\n")
  cat("    hash", .ckpt_hash,
      if (identical(.ckpt_hash, "nohash"))
        "(variable map unavailable; cache NOT auto-invalidating)"
      else "(auto: variable map, constants, code sets, age window)", "\n")
  if (identical(.ckpt_hash, "nohash"))
    warning("Checkpoint hash could not be computed, so the cache will ",
            "not invalidate automatically. Bump CHECKPOINT_TAG by hand ",
            "after any change to the variable map.", call. = FALSE)
  
  # FORCED RE-EXTRACTION. Retire the directory rather than delete it: the
  # previous build stays recoverable and stays available as a diff target for
  # the fingerprint comparison at the end of the file.
  .force <- isTRUE(get0("FORCE_REEXTRACT", ifnotfound = FALSE))
  if (.force) {
    .existing <- list.files(temp_dir, pattern = "\\.rds$", full.names = TRUE)
    if (length(.existing)) {
      .retired <- file.path(
        data_dir,
        paste0("wave_checkpoints_retired_", CHECKPOINT_VERSION, "_",
               format(Sys.time(), "%Y%m%d_%H%M%S")))
      .ok <- file.rename(temp_dir, .retired)
      if (!.ok) {
        # Rename can fail across a mount or with a file open. Say so and
        # stop rather than half-forcing, because a half-forced run is the
        # partial extraction the absence audit cannot survive.
        stop(BUILD_TAG, ": FORCE_REEXTRACT could not rename ", temp_dir,
             ". Close anything holding a checkpoint open, or move the ",
             "directory by hand, then rerun. A partial re-extract would ",
             "produce a misleading absence audit, so this does not ",
             "proceed on a best-effort basis.", call. = FALSE)
      }
      dir.create(temp_dir, showWarnings = FALSE, recursive = TRUE)
      cat("\n  *** FORCE_REEXTRACT is ON. All", length(.existing),
          "checkpoint file(s) retired to:\n")
      cat("      ", .retired, "\n", sep = "")
      cat("      The tag has NOT moved and the hash has NOT moved. This is\n")
      cat("      a forced extraction, not a logic change, and the panel it\n")
      cat("      produces must match the previous one. See the fingerprint\n")
      cat("      comparison at the end of the run.\n")
      cat("      TURN THE SWITCH OFF AFTERWARDS.\n\n")
    } else {
      cat("\n  FORCE_REEXTRACT is ON but the directory is already empty,\n")
      cat("  so every wave extracts anyway and nothing was retired.\n\n")
    }
    rm(.existing)
  }
  .v21_facts$force_reextract    <- .force
  .v21_facts$checkpoint_version <- CHECKPOINT_VERSION

  # Warn if stale (unversioned) checkpoints exist from a previous run
  stale <- list.files(temp_dir, pattern = "^wave_\\d+\\.rds$", full.names = TRUE)
  if (length(stale) > 0) {
    cat("  WARNING:", length(stale), "unversioned checkpoint(s) found and will be ignored.\n")
    cat("  Delete them manually if you no longer need them:\n")
    cat("    unlink(list.files(\'" , temp_dir, "\', pattern=\'wave_\\\\d+\\.rds$\', full.names=TRUE))\n")
  }
  
  # Report checkpoints from other versions. They are ignored, and naming them says
  # why a rebuild is running.
  others <- setdiff(
    list.files(temp_dir, pattern = "^wave_\\d+_.+\\.rds$"),
    paste0("wave_", WAVES, "_", CHECKPOINT_VERSION, ".rds")
  )
  if (length(others) > 0) {
    other_vers <- unique(sub("^wave_\\d+_(.+)\\.rds$", "\\1", others))
    cat("  Checkpoints from", length(other_vers), "other version(s) present and IGNORED:\n")
    for (ov in head(other_vers, 5)) cat("    ", ov, "\n")
    if (length(other_vers) > 5)
      cat("     ... and", length(other_vers) - 5, "more\n")
    cat("  These will be REPROCESSED under the current version.\n")
  }
  
  wave_files <- c()
  
  for(w in WAVES) {
    temp_file <- file.path(temp_dir, paste0("wave_", w, "_", CHECKPOINT_VERSION, ".rds"))
    
    # RESUME: skip only if a checkpoint with the CURRENT version tag exists
    if (file.exists(temp_file)) {
      cat(sprintf("  Wave %d: checkpoint found (%s), skipping processing\n", w, CHECKPOINT_VERSION))
      wave_files <- c(wave_files, temp_file)
      # recorded, because the per-wave audits are built during
      # extraction and a skipped wave contributes nothing to them.
      .v21_facts$waves_cached <- c(.v21_facts$waves_cached, w)
      next
    }
    
    wave_result <- process_wave_complete(w, data_dir, wpi_data)
    
    if(!is.null(wave_result)) {
      # Save to disk immediately, free memory
      saveRDS(wave_result, temp_file)
      wave_files <- c(wave_files, temp_file)
      .v21_facts$waves_processed <- c(.v21_facts$waves_processed, w)
      rm(wave_result)
    }
    
    gc()
    cat("  Memory freed. Files saved:", length(wave_files), "\n\n")
  }
  
  # Combine by reading back one at a time
  cat("\n===========================================\n")
  cat("Combining all waves from disk...\n")
  cat("===========================================\n")
  
  combined_data <- NULL
  for(f in wave_files) {
    cat("  Reading:", basename(f), "...")
    wave_chunk <- readRDS(f)
    if(is.null(combined_data)) {
      combined_data <- wave_chunk
    } else {
      combined_data <- dplyr::bind_rows(combined_data, wave_chunk)
    }
    rm(wave_chunk)
    gc()
    cat(" Total rows:", format(nrow(combined_data), big.mark = ","), "\n")
  }
  
  # Versioned checkpoints are retained for resume capability.
  # To force full reprocessing, either bump CHECKPOINT_VERSION above
  # or delete the checkpoint folder:
  #   unlink(file.path(data_dir, "wave_checkpoints"), recursive = TRUE)
  cat("  Versioned checkpoints retained in:", temp_dir, "\n")
  cat("  (Bump CHECKPOINT_VERSION or delete folder to force reprocessing)\n")
  
  # ================================================================
  # PARENTHOOD FROM OWN CHILDREN ONLY, AND EDUCATION AS A RUNNING MAXIMUM. The
  # values these replace are kept as ever_parent_ref and educ_years_ref.
  cat("\n--- Parenthood from own children; education as a running maximum ---\n")
  .v49_need <- c("person_id", "wave", "female", "age", "ever_parent",
                 "total_children_ever_had", "total_own_children",
                 "has_any_nonresident_children", "num_children_under15",
                 "educ_years", "actual_experience", "education_pathway",
                 "has_nursing_any", "has_teaching_any", "has_business_any",
                 "has_trade_any", "has_technical_any")
  .v49_gone <- setdiff(.v49_need, names(combined_data))
  if (length(.v49_gone))
    stop(BUILD_TAG, ": the parenthood and education rules need column(s) the combined ",
         "frame lacks: ", paste(.v49_gone, collapse = ", "),
         ". A wave cache written before they existed would explain it.",
         call. = FALSE)
  rm(.v49_need, .v49_gone)

  # Both run within person and forward in time.
  combined_data <- combined_data[order(combined_data$person_id,
                                       combined_data$wave), ]

  # ---- Parenthood -------------------------------------------------
  # The wave mutate's rule (6C) without source 3, the household count of
  # children under 15.
  .ep_ref <- combined_data$ever_parent
  .ep_new <- with(combined_data, dplyr::case_when(
    total_children_ever_had > 0             ~ 1L,
    total_own_children > 0                  ~ 1L,
    has_any_nonresident_children %in% TRUE  ~ 1L,
    total_children_ever_had == 0            ~ 0L,
    total_own_children == 0                 ~ 0L,
    TRUE                                    ~ NA_integer_))

  cat("  Per-wave status before the cummax, with household children counted (rows)\n",
      "  against own children only (columns):\n", sep = "")
  print(table(household_too = .ep_ref, own_only = .ep_new, useNA = "ifany"))
  .hh_only <- .ep_ref %in% 1L & .ep_new %in% 0L &
    dplyr::coalesce(combined_data$num_children_under15 > 0, FALSE)
  cat(sprintf(paste0("  A household child under 15 was the only sign of a child on ",
                     "%s person-waves\n  (%s persons).\n"),
              format(sum(.hh_only), big.mark = ","),
              format(length(unique(combined_data$person_id[.hh_only])),
                     big.mark = ",")))
  cat(sprintf(paste0("  Unknown from own children: %s person-waves. They stay ",
                     "missing\n  until a wave reports a child.\n"),
              format(sum(is.na(.ep_new)), big.mark = ",")))

  # ever_parent_ref is made absorbing exactly as the cummax below does it.
  combined_data$ever_parent_ref <- as.integer(ave(
    as.numeric(dplyr::coalesce(.ep_ref, 0L)),
    combined_data$person_id, FUN = cummax))
  combined_data$ever_parent <- .ep_new

  # The wave mutate built approx_age_at_first_birth from the per-wave
  # flag, so it is rebuilt here.
  if (all(c("approx_age_at_first_birth", "age_oldest_child") %in%
          names(combined_data))) {
    .aafb_was <- combined_data$approx_age_at_first_birth
    combined_data$approx_age_at_first_birth <- ifelse(
      !is.na(combined_data$age_oldest_child) & .ep_new %in% 1L,
      combined_data$age - combined_data$age_oldest_child, NA_real_)
    cat(sprintf("  approx_age_at_first_birth set to missing on %s person-waves.\n",
                format(sum(!is.na(.aafb_was) &
                             is.na(combined_data$approx_age_at_first_birth)),
                       big.mark = ",")))
    rm(.aafb_was)
  }

  # Lifetime status under each rule, built the way the lifetime block
  # below builds ever_parent_life: the maximum over waves of the flag
  # and of tchad above 0.
  .tche49   <- as.numeric(dplyr::coalesce(
    as.numeric(combined_data$total_children_ever_had), 0) > 0)
  .life_ref <- ave(pmax(as.numeric(combined_data$ever_parent_ref), .tche49),
                   combined_data$person_id, FUN = max)
  .life_new <- ave(pmax(as.numeric(dplyr::coalesce(.ep_new, 0L)), .tche49),
                   combined_data$person_id, FUN = max)
  .lost <- !duplicated(combined_data$person_id) &
    .life_ref == 1 & .life_new == 0
  cat(sprintf(paste0("  Lifetime parents by the household count alone, never-parents ",
                     "here: %s\n  (men %s, women %s).\n"),
              format(sum(.lost), big.mark = ","),
              format(sum(.lost & combined_data$female %in% 0), big.mark = ","),
              format(sum(.lost & combined_data$female %in% 1), big.mark = ",")))
  rm(.ep_ref, .ep_new, .hh_only, .tche49, .life_ref, .life_new, .lost)

  # ---- Education --------------------------------------------------
  # A completed qualification cannot be lost, so educ_years becomes the
  # highest level the person has reported up to that wave. Missing stays
  # missing: the maximum fills no gap and reaches no wave before the
  # first report, so the Tier 1 sample does not move.
  .run_max49 <- function(x) {
    .k <- !is.na(x)
    if (any(.k)) x[.k] <- cummax(x[.k])
    x
  }
  combined_data$educ_years_ref <- combined_data$educ_years
  combined_data$educ_years <- ave(combined_data$educ_years_ref,
                                  combined_data$person_id, FUN = .run_max49)
  .up <- which(!is.na(combined_data$educ_years_ref) &
                 combined_data$educ_years > combined_data$educ_years_ref)
  cat(sprintf(paste0("\n  educ_years raised to an earlier level on %s person-waves ",
                     "(%.2f%%)\n  across %s persons.\n"),
              format(length(.up), big.mark = ","),
              100 * length(.up) / nrow(combined_data),
              format(length(unique(combined_data$person_id[.up])),
                     big.mark = ",")))

  # The wave mutate's rules for the columns built from educ_years, copied from
  # Step 3 and Step 4.
  .lvl49 <- function(e) dplyr::case_when(
    e >= 19   ~ "Doctorate",
    e >= 18   ~ "Masters",
    e >= 17   ~ "Graduate_Diploma_Certificate",
    e >= 16.5 ~ "Bachelor_Honours",
    e >= 16   ~ "Bachelor",
    e >= 15   ~ "Advanced_Diploma",
    e >= 14   ~ "Diploma",
    e >= 13.5 ~ "Certificate_IV",
    e >= 13   ~ "Certificate_III",
    e >= 12.5 ~ "Certificate_II",
    e > 12    ~ "Certificate_I",
    e == 12   ~ "Year_12",
    e == 11   ~ "Year_11",
    e == 10   ~ "Year_10",
    e < 10 & !is.na(e) ~ "Below_Year_10",
    TRUE      ~ "Missing")
  .path49 <- function(e, stored, nur, tch, bus, trd, tec) dplyr::case_when(
    e >= 19 & nur ~ "Doctorate_Nursing",
    e >= 19 & tch ~ "Doctorate_Teaching",
    e >= 19 & bus ~ "Doctorate_Business",
    e >= 19       ~ "Doctorate_General",
    e >= 18 & nur ~ "Masters_Nursing",
    e >= 18 & tch ~ "Masters_Teaching",
    e >= 18 & bus ~ "Masters_Business",
    e >= 18       ~ "Masters_General",
    e >= 17 & nur ~ "GradDipCert_Nursing",
    e >= 17 & tch ~ "GradDipCert_Teaching",
    e >= 17 & bus ~ "GradDipCert_Business",
    e >= 17       ~ "GradDipCert_General",
    e >= 16.5 & nur ~ "Bachelor_Honours_Nursing",
    e >= 16.5 & tch ~ "Bachelor_Honours_Teaching",
    e >= 16.5 & bus ~ "Bachelor_Honours_Business",
    e >= 16.5       ~ "Bachelor_Honours_General",
    e >= 16 & nur ~ "Bachelor_Nursing",
    e >= 16 & tch ~ "Bachelor_Teaching",
    e >= 16 & bus ~ "Bachelor_Business",
    e >= 16       ~ "Bachelor_General",
    stored %in% "Registered_Nurse"        ~ "Registered_Nurse",
    stored %in% "Secondary_Teaching_Cert" ~ "Secondary_Teaching_Cert",
    stored %in% "Primary_Teaching_Cert"   ~ "Primary_Teaching_Cert",
    e >= 15 & nur ~ "AdvDiploma_Nursing",
    e >= 15 & tch ~ "AdvDiploma_Teaching",
    e >= 15 & trd ~ "AdvDiploma_Trade",
    e >= 15 & tec ~ "AdvDiploma_Technical",
    e >= 15       ~ "Advanced_Diploma",
    e >= 14 & nur ~ "Diploma_Nursing",
    e >= 14 & tch ~ "Diploma_Teaching",
    e >= 14 & trd ~ "Diploma_Trade",
    e >= 14 & tec ~ "Diploma_Technical",
    e >= 14 & bus ~ "Diploma_Business",
    e >= 14       ~ "Diploma",
    e >= 13.5 & trd ~ "Cert_IV_Trade",
    e >= 13.5 & tec ~ "Cert_IV_Technical",
    e >= 13.5 & nur ~ "Cert_IV_Nursing",
    e >= 13.5       ~ "Certificate_IV",
    e >= 13 & trd ~ "Cert_III_Trade",
    e >= 13 & tec ~ "Cert_III_Technical",
    e >= 13 & nur ~ "Cert_III_Nursing",
    e >= 13       ~ "Certificate_III",
    e >= 12.5 ~ "Certificate_II",
    e > 12 & e < 12.5 ~ "Certificate_I",
    e == 12 ~ "Year_12",
    e == 11 ~ "Year_11",
    e == 10 ~ "Year_10",
    e == 9  ~ "Year_9",
    e == 8  ~ "Year_8",
    e == 7  ~ "Year_7",
    e == 6  ~ "Primary_Complete",
    e == 5  ~ "Primary_Incomplete",
    is.na(e) ~ "No_Education_Data",
    TRUE ~ "Other")
  .in49  <- c("educ_years", "age", "actual_experience", "education_pathway",
              "has_nursing_any", "has_teaching_any", "has_business_any",
              "has_trade_any", "has_technical_any")
  .out49 <- intersect(c("educ_sq", "education_level", "education_pathway",
                        "has_degree", "has_postsecondary", "has_diploma_plus",
                        "has_postgrad", "potential_experience",
                        "experience_years", "experience_sq"),
                      names(combined_data))
  .rebuild49 <- function(rows) {
    d   <- combined_data[rows, .in49, drop = FALSE]
    e   <- d$educ_years
    pot <- pmax(0, d$age - e - 5)
    ex  <- pmin(dplyr::coalesce(d$actual_experience, pot), pmax(0, d$age - 13))
    ex  <- ifelse(ex < 0, 0, ex)
    list(
      educ_sq = e^2,
      education_level = .lvl49(e),
      education_pathway = .path49(e, d$education_pathway,
                                  d$has_nursing_any, d$has_teaching_any,
                                  d$has_business_any, d$has_trade_any,
                                  d$has_technical_any),
      has_degree = (e >= 16), has_postsecondary = (e > 12),
      has_diploma_plus = (e >= 14), has_postgrad = (e >= 17),
      potential_experience = pot, experience_years = ex,
      experience_sq = ex^2)[.out49]
  }
  # Elementwise "differs", with missing against observed counted as a
  # difference. Logicals compare as 0/1.
  .diff49 <- function(a, b) {
    if (is.logical(a)) a <- as.numeric(a)
    if (is.logical(b)) b <- as.numeric(b)
    d <- xor(is.na(a), is.na(b))
    k <- !is.na(a) & !is.na(b)
    d[k] <- if (is.numeric(a) && is.numeric(b)) abs(a[k] - b[k]) > 1e-9
            else as.character(a[k]) != as.character(b[k])
    d
  }

  # The check. Where the maximum did not move, the copies must give back
  # exactly what the wave mutate stored.
  .same <- which(!is.na(combined_data$educ_years_ref) &
                   combined_data$educ_years == combined_data$educ_years_ref)
  .chk  <- .rebuild49(.same)
  .mis  <- vapply(names(.chk), function(.nm)
    as.numeric(sum(.diff49(.chk[[.nm]], combined_data[[.nm]][.same]))),
    numeric(1))
  if (any(.mis > 0)) {
    cat("  *** The copied rules disagree with the wave mutate on unchanged\n",
        "      person-waves, by column:\n", sep = "")
    print(.mis[.mis > 0])
    warning(BUILD_TAG, ": the copies of the Step 3 and Step 4 rules ",
            "no longer reproduce the wave mutate (",
            paste(names(.mis)[.mis > 0], collapse = ", "), "). A rule ",
            "changed in the wave mutate and not in the copy, or a cached ",
            "wave is stale. The raised person-waves were rebuilt with the ",
            "copies.", call. = FALSE)
  } else {
    cat(sprintf(paste0("  The copied rules reproduce the wave mutate on all %s ",
                       "unchanged person-waves\n  (%d columns).\n"),
                format(length(.same), big.mark = ","), length(.mis)))
  }

  if (length(.up)) {
    .e <- combined_data$educ_years[.up]
    .o <- combined_data$educ_years_ref[.up]
    cat("  Size of the raise, years:\n")
    print(summary(.e - .o))
    cat(sprintf("  has_degree switches on for %s person-waves, has_postgrad for %s.\n",
                format(sum(.e >= 16 & .o < 16), big.mark = ","),
                format(sum(.e >= 17 & .o < 17), big.mark = ",")))
    cat("  Earlier level (rows) against the level read at that wave (columns):\n")
    print(table(earlier = .e, read = .o))
    .exp_was <- combined_data$experience_years[.up]
    .new <- .rebuild49(.up)
    for (.nm in names(.new)) combined_data[[.nm]][.up] <- .new[[.nm]]
    .moved <- .diff49(.exp_was, combined_data$experience_years[.up])
    cat(sprintf(paste0("  Rebuilt on the raised person-waves: %s.\n",
                       "  experience_years moved on %s of them; %s of those have ",
                       "ehtjb (expect 0).\n"),
                paste(names(.new), collapse = ", "),
                format(sum(.moved), big.mark = ","),
                format(sum(.moved & !is.na(combined_data$actual_experience[.up])),
                       big.mark = ",")))
    rm(.e, .o, .exp_was, .new, .nm, .moved)
  }
  rm(.run_max49, .up, .lvl49, .path49, .in49, .out49, .rebuild49, .diff49,
     .same, .chk, .mis)
  gc()

  # ================================================================
  # ONCE A PARENT, ALWAYS A PARENT: the running maximum of ever_parent
  
  cat("\n--- Enforcing ever_parent monotonicity with cummax() ---\n")
  n_before <- sum(combined_data$ever_parent == 1, na.rm = TRUE)
  
  # Sort by person + wave (required for cummax to work forward in time)
  combined_data <- combined_data[order(combined_data$person_id, combined_data$wave), ]
  
  # Base R cummax via ave() — no tibble copies, minimal memory
  # A wave without an answer on children stays unknown, unless an earlier wave
  # reported a child.
  .ep_unknown <- is.na(combined_data$ever_parent)
  combined_data$ever_parent <- as.integer(ave(
    as.numeric(coalesce(combined_data$ever_parent, 0L)),
    combined_data$person_id,
    FUN = cummax
  ))
  combined_data$ever_parent[.ep_unknown & combined_data$ever_parent == 0L] <- NA_integer_
  rm(.ep_unknown)
  gc()
  
  n_after <- sum(combined_data$ever_parent == 1, na.rm = TRUE)
  cat(sprintf("  ever_parent == 1: %s -> %s (gained %d from cummax)\n",
              format(n_before, big.mark = ","),
              format(n_after, big.mark = ","),
              n_after - n_before))
  
  # The variables built from ever_parent, from its running maximum
  combined_data$ever_mother <- ifelse(combined_data$female == 1, combined_data$ever_parent, NA_integer_)
  combined_data$ever_father <- ifelse(combined_data$female == 0, combined_data$ever_parent, NA_integer_)
  
  combined_data$motherhood_status <- with(combined_data, case_when(
    female == 0 ~ NA_character_,
    ever_parent == 1 & num_children_under15 > 0 ~ "active_mother",
    ever_parent == 1 & num_children_under15 == 0 ~ "post_mother",
    ever_parent == 0 ~ "never_mother",
    TRUE ~ NA_character_
  ))
  
  combined_data$fatherhood_status <- with(combined_data, case_when(
    female == 1 ~ NA_character_,
    ever_parent == 1 & num_children_under15 > 0 ~ "active_father",
    ever_parent == 1 & num_children_under15 == 0 ~ "post_father",
    ever_parent == 0 ~ "never_father",
    TRUE ~ NA_character_
  ))
  
  # ================================================================
  # LIFETIME COUNTERPARTS: ever_parent_life and the _life statuses
  # THE CUMMAX ABOVE MAKES ever_parent ABSORBING, NOT CONSTANT.
  if (!"total_children_ever_had" %in% names(combined_data)) {
    cat("  *** total_children_ever_had is absent from the combined frame.\n",
        "      The lifetime status falls back to max(ever_parent), which is\n",
        "      narrower: it misses parents whose children never appear in the\n",
        "      household roster.\n",
        "      Bump CHECKPOINT_TAG and rebuild the wave caches.\n", sep = "")
    .tche <- rep(0, nrow(combined_data))
  } else {
    .tche <- as.numeric(coalesce(combined_data$total_children_ever_had, 0L) > 0)
  }
  .ep_any <- pmax(as.numeric(coalesce(combined_data$ever_parent, 0L)),
                  .tche, na.rm = TRUE)
  combined_data$ever_parent_life <- as.integer(ave(
    .ep_any, combined_data$person_id, FUN = function(x) max(x, na.rm = TRUE)))
  # Unknown for a person whose status is unknown in every wave.
  .ep_known <- ave(as.numeric(!is.na(combined_data$ever_parent)),
                   combined_data$person_id, FUN = max) == 1
  combined_data$ever_parent_life[!.ep_known & combined_data$ever_parent_life == 0L] <- NA_integer_
  rm(.ep_any, .tche, .ep_known)

  combined_data$ever_mother_life <-
    ifelse(combined_data$female == 1, combined_data$ever_parent_life, NA_integer_)
  combined_data$ever_father_life <-
    ifelse(combined_data$female == 0, combined_data$ever_parent_life, NA_integer_)

  # FOUR LEVELS, NOT THREE, and the fourth is the whole point. A woman observed
  # before her first birth is not a never-mother, and she is not a post-mother
  # either.
  combined_data$motherhood_status_life <- with(combined_data, case_when(
    female == 0              ~ NA_character_,
    ever_parent_life == 0    ~ "never_mother",
    is.na(ever_parent)       ~ NA_character_,
    ever_parent == 0         ~ "pre_mother",
    num_children_under15 > 0 ~ "active_mother",
    TRUE                     ~ "post_mother"
  ))

  combined_data$fatherhood_status_life <- with(combined_data, case_when(
    female == 1              ~ NA_character_,
    ever_parent_life == 0    ~ "never_father",
    is.na(ever_parent)       ~ NA_character_,
    ever_parent == 0         ~ "pre_father",
    num_children_under15 > 0 ~ "active_father",
    TRUE                     ~ "post_father"
  ))

  # The size of the reclassification: how many person-waves a cross-section on the
  # wave-varying column would misplace.
  .n_moved <- sum(combined_data$female == 1 &
                    combined_data$motherhood_status == "never_mother" &
                    combined_data$motherhood_status_life != "never_mother",
                  na.rm = TRUE)
  .p_moved <- length(unique(combined_data$person_id[
    combined_data$female == 1 &
      combined_data$motherhood_status == "never_mother" &
      combined_data$motherhood_status_life != "never_mother"]))
  cat("\n--- Lifetime parenthood counterparts ---\n")
  cat(sprintf("  never_mother person-waves: %s wave-varying -> %s lifetime\n",
              format(sum(combined_data$motherhood_status == "never_mother",
                         na.rm = TRUE), big.mark = ","),
              format(sum(combined_data$motherhood_status_life == "never_mother",
                         na.rm = TRUE), big.mark = ",")))
  cat(sprintf("  moved out: %s person-waves across %s women. These are\n",
              format(.n_moved, big.mark = ","), format(.p_moved, big.mark = ",")))
  cat("  future mothers' pre-birth waves. The wave-varying column places\n")
  cat("  them in the comparison group; the lifetime one gives them their\n")
  cat("  own pre_mother level so they are neither a control nor pooled\n")
  cat("  with post-mothers.\n")
  rm(.n_moved, .p_moved)

  # Verify: no back-switching should remain
  n_bad <- sum(ave(
    as.numeric(combined_data$ever_parent),
    combined_data$person_id,
    FUN = function(x) any(diff(x) < 0, na.rm = TRUE)
  ) > 0) / max(table(combined_data$person_id))  # rough count
  # Cleaner check:
  ep_check <- tapply(combined_data$ever_parent, combined_data$person_id,
                     function(x) any(diff(x) < 0, na.rm = TRUE))
  n_bad_persons <- sum(ep_check, na.rm = TRUE)
  cat(sprintf("  Back-switching after fix: %d individuals (should be 0)\n", n_bad_persons))
  if (n_bad_persons > 0) warning("cummax() did not eliminate all back-switching!")
  
  # Report updated group counts
  cat("\n  Updated group counts after cummax:\n")
  cat("  ever_parent == 1:", sum(combined_data$ever_parent == 1, na.rm = TRUE), "\n")
  
  # ================================================================
  # AFTER THE WAVES ARE JOINED: PRESENCE, THE DIRECTION OF THE QUARTER
  # FLAGS, AND THE SHARE OF THE REFERENCE YEAR AFTER A BIRTH
  # ================================================================
  cat("\n===========================================\n")
  cat("PRESENCE OF THE VARIABLES, ALL WAVES\n")
  cat("===========================================\n")
  # state which waves ran BEFORE reporting anything built during
  # extraction. When every wave comes from a checkpoint, the audits in this
  # section have no input.
  .n_proc <- length(.v21_facts$waves_processed)
  .n_cach <- length(.v21_facts$waves_cached)
  cat(sprintf("  Waves extracted this run: %d%s\n", .n_proc,
              if (.n_proc) paste0(" (", paste(.v21_facts$waves_processed,
                                              collapse = ", "), ")") else ""))
  cat(sprintf("  Waves restored from checkpoint: %d%s\n", .n_cach,
              if (.n_cach) paste0(" (", paste(.v21_facts$waves_cached,
                                              collapse = ", "), ")") else ""))
  if (.n_proc == 0L) {
    cat("  NOTE: the presence table and the absence audit below are built\n")
    cat("        during extraction, which did not run. They describe THIS\n")
    cat("        RUN and not the panel, and absence of a report here is\n")
    cat("        NOT evidence that a mnemonic failed to resolve. The\n")
    cat("        degenerate-column sweep further down reads the panel and\n")
    cat("        is the audit to believe on a cached run. To re-evaluate\n")
    cat("        these, delete wave_checkpoints/ and rerun.\n")
  }
  if (length(.v17_presence$rows)) {
    .pres <- do.call(rbind, Filter(is.data.frame, .v17_presence$rows))
    .tab <- tapply(.pres$present, list(.pres$stem, .pres$wave),
                   function(z) if (isTRUE(z[1])) "Y" else ".")
    print(as.data.frame(.tab))
    .cov <- tapply(.pres$present, .pres$stem, function(z) sum(z))
    .nw  <- length(unique(.pres$wave))
    cat("\n  Waves carrying each new mnemonic (of", .nw, "):\n")
    for (nmz in names(.cov))
      cat(sprintf("    %-10s %2d/%2d  %s\n", nmz, .cov[[nmz]], .nw,
                  ifelse(.cov[[nmz]] == 0, "ABSENT FROM RELEASE",
                         ifelse(.cov[[nmz]] < .nw, "partial coverage", ""))))
    .never <- names(.cov)[.cov == 0 & names(.cov) %in% V17_CONFIRMED_STEMS]
    if (length(.never))
      warning(BUILD_TAG, ": mnemonic(s) recorded as confirmed-present are absent ",
              "from every wave: ", paste(.never, collapse = ", "),
              ". The variable map is wrong, not the release.", call. = FALSE)
  }
  if (length(.v17_presence$qcode)) {
    cat("\n  Quarter-flag coding by wave:\n")
    print(do.call(rbind, .v17_presence$qcode), row.names = FALSE)
  }
  # ---- MATRIX-COLUMN GUARD --------------------------------
  # A data frame may legally hold a MATRIX as a column, and dplyr will create
  # one without complaint if a mutate() assigns cbind().
  .guard_df <- if (exists("combined_data")) combined_data else
    if (exists("analysis_sample")) analysis_sample else NULL
  .mat_cols <- if (is.null(.guard_df)) character(0) else
    names(.guard_df)[vapply(.guard_df,
                            function(x) is.matrix(x) || is.array(x),
                            logical(1))]
  if (length(.mat_cols)) {
    stop(BUILD_TAG, ": matrix or array column(s) on the combined frame: ",
         paste(.mat_cols, collapse = ", "),
         ". A cbind() inside mutate() creates these. Sum term by term ",
         "instead, and remember the checkpoint tag: a cached wave built ",
         "before the fix still carries the matrix.", call. = FALSE)
  }
  rm(.mat_cols, .guard_df)
  
  # ---- FULL-MAP ABSENCE AUDIT ---------------------------------
  cat("\n===========================================\n")
  cat("VARIABLES THAT THE MAP NAMES AND THE FILES LACK\n")
  cat("===========================================\n")
  if (!length(.v17_presence$mapabsent) && .n_proc == 0L)
    cat("  Not evaluated: every wave was restored from checkpoint, so no\n",
        "  wave reported its absent names this run. This is not a clean\n",
        "  result; it is no result.\n", sep = "")
  # A PARTIAL RE-EXTRACT MAKES THIS AUDIT WRONG, NOT WEAK. .nw_all counts the
  # waves on the COMBINED frame, which is all of them however many extracted,
  # while .ab carries rows only for the waves that ran.
  .partial <- .n_proc > 0L && .n_proc < length(WAVES)
  if (.partial) {
    cat("  PARTIAL RUN:", .n_proc, "of", length(WAVES), "waves extracted.\n")
    cat("  The ALL-waves against SOME-waves split below cannot be formed,\n")
    cat("  because the absent-name rows exist only for the waves that ran\n")
    cat("  while the wave count comes from the combined frame. Names are\n")
    cat("  listed with the waves that reported them and are NOT classified.\n")
    cat("  Set FORCE_REEXTRACT <- TRUE for an audit that can be read.\n")
  }
  if (length(.v17_presence$mapabsent)) {
    .ab <- do.call(rbind, Filter(is.data.frame, .v17_presence$mapabsent))
    if (nrow(.ab) && .partial) {
      .cnt <- sort(table(.ab$stem), decreasing = TRUE)
      cat(sprintf("\n  Mapped stems reported absent by at least one of the %d\n  waves that ran: %d\n",
                  .n_proc, length(.cnt)))
      print(as.data.frame(.cnt))
      cat("\n  Unclassified by design. See the note above.\n")
    } else if (nrow(.ab)) {
      .nw_all <- length(unique(combined_data$wave))
      .cnt <- sort(table(.ab$stem), decreasing = TRUE)
      .always <- names(.cnt)[.cnt >= .nw_all]
      .sometimes <- names(.cnt)[.cnt < .nw_all]
      cat(sprintf("  Mapped stems absent from ALL %d waves: %d\n",
                  .nw_all, length(.always)))
      if (length(.always))
        cat(strwrap(paste(sort(.always), collapse = ", "),
                    width = 72, prefix = "    "), sep = "\n")
      cat(sprintf("\n  Mapped stems absent from SOME waves: %d\n",
                  length(.sometimes)))
      if (length(.sometimes)) {
        .st <- .ab[.ab$stem %in% .sometimes, ]
        print(as.data.frame(tapply(rep(TRUE, nrow(.st)),
                                   list(.st$stem, .st$wave),
                                   function(z) "absent")))
      }
      cat("\n  Any derived column resting solely on a stem in the first\n")
      cat("  list is empty by construction. Remove it from the map or\n")
      cat("  find the correct mnemonic; do not leave it to surface as a\n")
      cat("  zero in a table.\n")
    } else {
      cat("  Every mapped mnemonic resolved in every wave.\n")
    }
  }
  
  # ---- DEGENERATE-COLUMN AUDIT --------------------------------
  .wv_lev <- sort(unique(combined_data$wave))
  .grp    <- factor(combined_data$wave, levels = .wv_lev)
  .nm_w   <- vapply(combined_data, function(x)
    as.integer(rowsum(as.integer(!is.na(x)), .grp, reorder = TRUE)),
    integer(length(.wv_lev)))
  rownames(.nm_w) <- as.character(.wv_lev)
  .obs_n  <- colSums(.nm_w)
  
  # ---- WAVE-PREFIXED SOURCE COLUMNS ---------------------------
  # About four columns in five on combined_data are raw HILDA source columns
  # still carrying their wave letter: ledcqen, medcqen, nedcqen and so on,
  # thirteen names for one variable, each populated in the single wave whose
  # letter it carries.
  .all_nm  <- colnames(.nm_w)
  .wv_ltr  <- letters[.wv_lev]
  .first   <- substring(.all_nm, 1, 1)
  .stem    <- substring(.all_nm, 2)
  .is_wl   <- .first %in% .wv_ltr
  .stem_ct <- table(.stem[.is_wl])
  .has_sib <- .is_wl &
    !is.na(.stem_ct[.stem]) & as.integer(.stem_ct[.stem]) > 1L
  .only_ltr <- vapply(seq_along(.all_nm), function(j) {
    p <- which(.nm_w[, j] > 0L)
    if (length(p) == 1L) letters[.wv_lev[p]] else NA_character_
  }, character(1))
  .src_nm <- .all_nm[.is_wl &
                       (.has_sib |
                          (!grepl("_", .all_nm, fixed = TRUE) &
                             !is.na(.only_ltr) & .only_ltr == .first))]
  .is_src <- function(nm) nm %in% .src_nm
  
  # A constant test that makes one pass over each column.
  .is_const <- function(x) {
    if (is.numeric(x)) {
      # No subset: range() takes one pass and allocates nothing, where
      # x[!is.na(x)] allocates a copy of up to 134,131 values for every column
      # scanned.
      r <- suppressWarnings(range(x, na.rm = TRUE))
      isTRUE(r[1] == r[2])
    } else {
      y <- x[!is.na(x)]
      length(y) > 0L && length(unique(y)) <= 1L
    }
  }
  cat("\n--- degenerate columns: full-panel sweep ---\n")
  .n_rows <- nrow(combined_data)
  .empty <- character(0); .const <- character(0)
  for (.cn in names(combined_data)) {
    .x <- combined_data[[.cn]]
    if (is.list(.x)) next
    .obs <- .obs_n[[.cn]]
    if (.obs == 0L) {
      .empty <- c(.empty, .cn)
    } else if (.is_const(.x)) {
      .const <- c(.const, sprintf("%s = %s (%s obs)", .cn,
                                  format(.x[!is.na(.x)][1]),
                                  format(.obs, big.mark = ",")))
    }
  }
  cat(sprintf("  Columns scanned: %d over %s rows\n",
              ncol(combined_data), format(.n_rows, big.mark = ",")))
  cat(sprintf("    wave-prefixed source columns: %d (dropped at the final select)\n",
              length(.src_nm)))
  cat(sprintf("    derived and carried columns:  %d\n",
              ncol(combined_data) - length(.src_nm)))
  # the two populations are reported apart. A source column that
  # is all-NA or constant is a fact about one wave of the release; a
  # DERIVED column that is either is a defect in this file.
  .const_nm  <- sub(" =.*$", "", .const)
  .empty_src <- .empty[.is_src(.empty)]
  .empty_drv <- .empty[!.is_src(.empty)]
  .const_src <- .const[.is_src(.const_nm)]
  .const_drv <- .const[!.is_src(.const_nm)]
  cat(sprintf("\n  ALL-NA columns: %d derived, %d source\n",
              length(.empty_drv), length(.empty_src)))
  if (length(.empty_drv))
    cat(strwrap(paste(sort(.empty_drv), collapse = ", "), width = 72,
                prefix = "    "), sep = "\n")
  cat(sprintf("\n  CONSTANT columns: %d derived, %d source\n",
              length(.const_drv), length(.const_src)))
  if (length(.const_drv)) for (.c in sort(.const_drv)) cat("    ", .c, "\n", sep = "")
  if (length(.const_src))
    cat(sprintf(paste0("    (%d source column(s) are constant within their ",
                       "one wave, several\n     at the HILDA missing code ",
                       "because a raw remnant never passes\n     through ",
                       "safe_numeric. Not listed: none of them is read.)\n"),
                length(.const_src)))
  # split the derived constants the same way the all-NA list is
  # split. A provenance flag that cannot vary is a passed test, not a
  # defect.
  .const_expected   <- .const_drv[.const_nm[!.is_src(.const_nm)] %in%
                                    EXPECTED_CONSTANT_COLS]
  .const_unexpected <- .const_drv[!(.const_nm[!.is_src(.const_nm)] %in%
                                      EXPECTED_CONSTANT_COLS)]
  if (length(.const_expected))
    cat("\n  Of those, constant BY CONSTRUCTION (a passed test, not a\n",
        "  defect): ", paste(sort(sub(" =.*$", "", .const_expected)),
                             collapse = ", "), "\n", sep = "")
  # separate the columns that are empty BY CONSTRUCTION from the
  # ones that are empty because something did not resolve.
  .empty_expected   <- intersect(.empty_drv, EXPECTED_EMPTY_COLS)
  .empty_unexpected <- setdiff(.empty_drv, EXPECTED_EMPTY_COLS)
  if (length(.empty_expected))
    cat("\n  Of those, empty BY CONSTRUCTION (not a defect): ",
        paste(sort(.empty_expected), collapse = ", "), "\n", sep = "")
  if (length(.empty_unexpected) || length(.const_unexpected)) {
    cat("\n  Cross-reference each against the absence audit above. A\n")
    cat("  column that is all-NA because its mnemonic is absent from\n")
    cat("  the release is a MISSING VARIABLE, not a zero, and anything\n")
    cat("  reading it is reading nothing.\n")
    warning(BUILD_TAG, ": ", length(.empty_unexpected),
            " unexpected all-NA and ", length(.const_unexpected),
            " unexpected constant DERIVED column(s) on the panel. See the ",
            "sweep above. Wave-prefixed source columns and the ",
            "constant-by-construction flags are counted separately and are ",
            "not part of this figure.",
            call. = FALSE)
  } else {
    cat("\n  No unexplained all-NA or constant DERIVED column on the panel.\n")
  }
  # Targeted re-check of the indicators most likely to be read as
  # incidence rates, printed separately so they are not lost in the
  # sweep.
  .watch <- intersect(DEGENERATE_CHECK_COLS, names(combined_data))
  .hit <- .watch[.watch %in% .empty |
                   vapply(.watch, function(z)
                     any(startsWith(.const, paste0(z, " "))), logical(1))]
  if (length(.hit))
    cat("\n  Of the watched indicators, degenerate: ",
        paste(.hit, collapse = ", "), "\n", sep = "")
  
  # ---- WAVE-HOLE SWEEP --------------------------------------
  # The third kind of empty. A column with no observations in some waves and
  # observations in others passes the all-NA sweep above and the absence
  # audit's absent-from-every-wave list, then arrives in the panel
  # indistinguishable from a full series.
  cat("\n--- wave holes: empty in some waves, populated in others ---\n")
  .n_zero <- colSums(.nm_w == 0L)
  .hole   <- names(.n_zero)[.n_zero > 0L & .n_zero < length(.wv_lev)]
  .hole_src <- .hole[.is_src(.hole)]
  .hole_drv <- .hole[!.is_src(.hole)]
  cat(sprintf("  Columns scanned: %d over %d waves. With holes: %d\n",
              ncol(combined_data), length(.wv_lev), length(.hole)))
  cat(sprintf(paste0("  Of those, %d are wave-prefixed source columns, ",
                     "single-wave BY\n  CONSTRUCTION and dropped at the ",
                     "final select. Excluded below, so\n  what remains is ",
                     "%d derived and carried columns.\n"),
              length(.hole_src), length(.hole_drv)))
  .hole <- .hole_drv
  if (length(.hole)) {
    .shape_of <- function(cl) {
      pres <- .wv_lev[.nm_w[, cl] > 0L]
      hit <- names(KNOWN_WAVE_SHAPES)[vapply(KNOWN_WAVE_SHAPES,
                                             function(z) setequal(z, pres),
                                             logical(1))]
      if (length(hit)) hit[1] else NA_character_
    }
    .tab <- data.frame(
      column = .hole,
      waves_present = vapply(.hole, function(cl)
        paste(.wv_lev[.nm_w[, cl] > 0L], collapse = " "), character(1)),
      n_waves = vapply(.hole, function(cl) sum(.nm_w[, cl] > 0L), integer(1)),
      shape = vapply(.hole, .shape_of, character(1)),
      stringsAsFactors = FALSE, row.names = NULL)
    .known <- .tab[!is.na(.tab$shape), , drop = FALSE]
    .unk   <- .tab[is.na(.tab$shape), , drop = FALSE]
    .unk   <- .unk[order(.unk$n_waves, .unk$column), , drop = FALSE]
    if (nrow(.known)) {
      cat("  Matching a known module shape (a fact about the instrument):\n")
      print(as.data.frame(table(.known$shape)), row.names = FALSE)
    }
    cat(sprintf("  Not matching any known shape: %d%s\n", nrow(.unk),
                if (nrow(.unk) > WAVE_HOLE_PRINT_N)
                  sprintf(", showing the %d sparsest", WAVE_HOLE_PRINT_N)
                else ""))
    if (nrow(.unk))
      print(utils::head(.unk[, c("column", "n_waves", "waves_present")],
                        WAVE_HOLE_PRINT_N), row.names = FALSE, right = FALSE)
    cat("  A module shape here is not a defect; it is a variable that\n")
    cat("  cannot carry a thirteen-wave profile and must not be averaged\n")
    cat("  into one. Wealth carries wealth_module_wave for exactly this\n")
    cat("  reason. Anything in the unexplained list is either a mnemonic\n")
    cat("  that arrived partway through the window or a derived column\n")
    cat("  resting on one; check it against the absence audit above.\n")
    rm(.tab, .known, .unk, .shape_of)
  }
  rm(.wv_lev, .grp, .nm_w, .n_zero, .hole, .hole_src, .hole_drv)
  rm(.obs_n, .all_nm, .wv_ltr, .first, .stem, .is_wl, .stem_ct,
     .has_sib, .only_ltr, .src_nm, .is_src, .is_const)
  
  # ---- Quarter DIRECTION: which flag is nearest the interview? -----
  cat("\n--- quarter direction diagnostic ---\n")
  Q_DIRECTION <- NA_character_
  if (all(c("birth_quarter", "had_pregnancy_this_wave") %in%
          names(combined_data))) {
    .qd <- combined_data[!is.na(combined_data$birth_quarter), ]
    if (nrow(.qd) >= 4 * Q_MIN_EVENTS) {
      .rate <- tapply(.qd$had_pregnancy_this_wave, .qd$birth_quarter,
                      function(z) mean(z, na.rm = TRUE))
      .n    <- tapply(.qd$had_pregnancy_this_wave, .qd$birth_quarter, length)
      for (q in names(.rate))
        cat(sprintf("    quarter %s: n=%5d  same-wave pregnancy rate %.3f\n",
                    q, .n[[q]], .rate[[q]]))
      if (all(c("1", "4") %in% names(.rate)) &&
          !is.na(.rate[["1"]]) && !is.na(.rate[["4"]])) {
        .gap <- .rate[["1"]] - .rate[["4"]]
        if (abs(.gap) < 0.05) {
          cat("    q1 and q4 differ by", sprintf("%.3f", .gap),
              "which is too little to call. Q_DIRECTION left NA;\n",
              "    the post-birth window share will be NA until it is set by hand.\n")
        } else {
          Q_DIRECTION <- if (.gap > 0) "q1_nearest" else "q4_nearest"
          cat("    determined: ", Q_DIRECTION,
              sprintf(" (q1 minus q4 = %+.3f)\n", .gap), sep = "")
        }
      }
    } else {
      cat("    too few dated births to determine direction.\n")
    }
  }
  
  # ---- Post-birth share of the twelve-month reference window -------
  # The training items ask about the twelve months before the same interview
  # the quarter flags are measured against.
  combined_data$post_birth_window_share <- NA_real_
  if (!is.na(Q_DIRECTION) &&
      "birth_quarter_event" %in% names(combined_data)) {
    # birth_quarter_event, NOT birth_quarter. The raw column dates
    # four person-waves that never reported a birth, which must not get a
    # share of the reference year after one.
    .q <- combined_data$birth_quarter_event
    .k <- if (identical(Q_DIRECTION, "q1_nearest")) .q else (5L - .q)
    # k = 1 is the quarter nearest the interview. Using quarter
    # midpoints, a birth in quarter k leaves (k - 0.5)/4 of the window
    # after it.
    combined_data$post_birth_window_share <- (.k - 0.5) / 4
    cat("  post_birth_window_share built under", Q_DIRECTION, ":",
        sum(!is.na(combined_data$post_birth_window_share)),
        "person-waves dated (reported births only).\n")
  } else {
    cat("  post_birth_window_share left NA: quarter direction undetermined.\n")
  }
  
  # ---- Pregnancy and birth in the same wave ------------------------
  cat("\n  Pregnancy (rows) and birth (columns) reported in the same wave:\n")
  if (all(c("had_pregnancy_this_wave", "had_child_this_wave") %in%
          names(combined_data)))
    print(table(pregnancy = combined_data$had_pregnancy_this_wave,
                birth     = combined_data$had_child_this_wave,
                useNA = "ifany"))
  
  # ================================================================
  # CORRECTIONS AND DIAGNOSTICS
  
  # ---- 1. Quarter-declined: acceptance check ----------------------
  .q_recon <- function(dat, label, reported, dated, multi, undated,
                       declined, both) {
    # every cell is computed OVER REPORTERS ONLY.
    .rep  <- which(dat[[reported]] == 1)
    .nb   <- length(.rep)
    .ndat <- sum(!is.na(dat[[dated]][.rep]))
    .nmul <- sum(dat[[multi]][.rep]    == 1, na.rm = TRUE)
    .nund <- sum(dat[[undated]][.rep]  == 1, na.rm = TRUE)
    .ndec <- sum(dat[[declined]][.rep] == 1, na.rm = TRUE)
    .nbth <- sum(dat[[both]][.rep]     == 1, na.rm = TRUE)
    # Flags on non-reporters: not part of the identity, but if this is
    # ever non-zero the quarter items are being read outside the filter.
    .nonrep <- sum(!is.na(dat[[dated]])) - .ndat
    cat(sprintf("\n  %s\n", label))
    cat(sprintf("    reported %d = dated %d + multiple flags %d + undated %d\n",
                .nb, .ndat, .nmul, .nund))
    cat(sprintf("    identity residual %d (must be 0 by construction)\n",
                .nb - .ndat - .nmul - .nund))
    cat(sprintf("    NA box ticked %d, of which also carrying a quarter %d\n",
                .ndec, .nbth))
    cat(sprintf("    NA box ticked and no quarter %d, undated %d, gap %d\n",
                .ndec - .nbth, .nund, .nund - (.ndec - .nbth)))
    cat(sprintf("    quarter flags on NON-reporters %d (expect 0)\n", .nonrep))
    if (.nb - .ndat - .nmul - .nund != 0L)
      stop(BUILD_TAG, ": the four quarter cells do not exhaust the reports ",
           "for ", label, ". The flags are not mutually exclusive as derived.",
           call. = FALSE)
    # The non-reporter count is the orphan count: dated person-waves that never
    # reported the event. A block below splits them into contradictions and blank
    # reports, and *_quarter_event and post_birth_window_share leave them out.
    if (.nonrep != 0L && .nonrep <= ORPHAN_QUARTER_MAX)
      cat(sprintf(paste0("    NOTE: %d orphan quarter flag(s) on ",
                         "non-reporters of %s. Known,\n",
                         "          benign at this scale, and excluded from ",
                         "*_quarter_event and\n",
                         "          from post_birth_window_share. Split below.\n"),
                  .nonrep, label))
    if (.nonrep > ORPHAN_QUARTER_MAX)
      warning(BUILD_TAG, ": ", .nonrep, " quarter flag(s) set on person-waves ",
              "that did not report ", label, ", against ", ORPHAN_QUARTER_MAX,
              " tolerated. The quarter items are being read outside the ",
              "event filter.", call. = FALSE)
    if (.nund - (.ndec - .nbth) != 0L)
      cat("    NOTE: some undated reports do NOT tick the NA box. Those\n",
          "         are item non-response rather than a refusal to date;\n",
          "         both are undated and both are handled by *_undated.\n",
          sep = "")
    invisible(c(reported = .nb, dated = .ndat, multi = .nmul,
                undated = .nund, declined = .ndec, both = .nbth))
  }
  cat("\n--- quarter reconciliation (mutually exclusive cells) ---\n")
  cat("  Two distinct objects, both retained:\n")
  cat("    *_q_declined  the respondent ticked the cannot-say box\n")
  cat("    *_undated     the report carries no quarter at all\n")
  cat("  Event dating must use *_undated.\n")
  .q_recon(combined_data, "births (lebth)",
           "had_child_this_wave", "birth_quarter", "birth_quarter_multi",
           "birth_undated", "birth_q_declined", "birth_q_declined_dated")
  .q_recon(combined_data, "pregnancies (leprg)",
           "had_pregnancy_this_wave", "preg_quarter", "preg_quarter_multi",
           "preg_undated", "preg_q_declined", "preg_q_declined_dated")
  
  # Cross-tabulation of the NA box against the number of quarter flags,
  # restricted to reporters. This is the table that decides what the
  # flag means; the summary counts above are derived from it.
  cat("\n  lebthna against number of quarter flags, birth reporters only:\n")
  .xt <- combined_data[which(combined_data$had_child_this_wave == 1), ]
  print(table(NA_box   = ifelse(is.na(.xt$birth_q_declined), 0L,
                                .xt$birth_q_declined),
              n_quarter_flags = pmin(.xt$birth_q_n_set, 2L)))
  cat("  Column 0 with NA_box 1 is the well-formed declined group.\n")
  cat("  Columns 1 and 2 with NA_box 1 are the double-coded cases.\n")
  rm(.xt)
  
  # ---- ORPHAN QUARTERS ----------------------------------------
  # A quarter flag on a person-wave that did not report the event.
  cat("\n--- orphan quarters (dated, event not reported) ---\n")
  for (.fam in list(c("births", "birth_quarter_orphan", "event_child",
                      "had_child_this_wave"),
                    c("pregnancies", "preg_quarter_orphan", "event_pregnancy",
                      "had_pregnancy_this_wave"))) {
    if (!all(.fam[2:4] %in% names(combined_data))) next
    .o <- combined_data[which(combined_data[[.fam[2]]] == 1L), ]
    cat(sprintf("  %-12s orphan quarters: %d\n", .fam[1], nrow(.o)))
    if (nrow(.o)) {
      .blank <- sum(is.na(.o[[.fam[4]]]))
      cat(sprintf("    event box BLANK (recoverable as a report): %d\n", .blank))
      cat(sprintf("    event answered NO  (contradiction, excluded): %d\n",
                  nrow(.o) - .blank))
      cat("    waves: ", paste(sort(unique(.o$wave)), collapse = ", "), "\n",
          sep = "")
    }
  }
  cat("  Excluded from *_quarter_event and from post_birth_window_share\n")
  cat("  either way. If the blank count is the larger, consider treating\n")
  cat("  a dated quarter as its own report and rebuilding.\n")
  
  # ---- 2. Which time-use item is own-child care -------------------
  # Own-child care should be near zero for people who never had a
  # child and high where a child under five is present. Care for a
  # disabled or elderly relative should do neither.
  cat("\n--- care-item discriminator ---\n")
  .tu <- intersect(paste0("hours_", TIME_USE_STEMS), names(combined_data))
  care_child_col <- NA_character_
  .stat <- NULL
  if (length(.tu)) {
    .b <- combined_data[!is.na(combined_data$ever_parent), ]
    .stat <- do.call(rbind, lapply(.tu, function(cl) {
      x <- .b[[cl]]
      m0 <- mean(x[.b$ever_parent == 0], na.rm = TRUE)
      m1 <- mean(x[.b$ever_parent == 1 & .b$num_children_0to4 > 0],
                 na.rm = TRUE)
      m2 <- mean(x[.b$ever_parent == 1 & .b$num_children_0to4 == 0],
                 na.rm = TRUE)
      data.frame(column = cl,
                 never_parent = round(m0, 2),
                 parent_child_under5 = round(m1, 2),
                 parent_no_child_under5 = round(m2, 2),
                 ratio = round(m1 / max(m0, 1e-8), 2),
                 stringsAsFactors = FALSE)
    }))
    .stat$ratio[!is.finite(.stat$ratio)] <- 0
    print(.stat, row.names = FALSE)
    .o <- order(-.stat$ratio)
    .win <- .stat[.o[1], ]
    .oth <- if (nrow(.stat) > 1) .stat$ratio[.o[2]] else 0
    if (isTRUE(.win$ratio >= CARE_RATIO_MIN) &&
        isTRUE(.win$ratio >= CARE_MARGIN_MIN * max(.oth, 1e-8))) {
      care_child_col <- .win$column
      cat("  determined: ", care_child_col,
          " is own-child care (ratio ", sprintf("%.2f", .win$ratio),
          " against ", sprintf("%.2f", .oth), ")\n", sep = "")
    } else {
      cat("  NOT determined: neither item separates on parenthood by the\n")
      cat("  required margin. Both stay under their mnemonic and nothing\n")
      cat("  is labelled child care.\n")
    }
  }
  combined_data$care_own_children_hours <-
    if (!is.na(care_child_col)) combined_data[[care_child_col]] else NA_real_
  .oth_col <- if (!is.na(care_child_col)) setdiff(.tu, care_child_col) else character(0)
  combined_data$care_other_hours <-
    if (length(.oth_col)) combined_data[[.oth_col[1]]] else NA_real_
  
  # ---- 3. Total unpaid hours: scoped and clamped ------------------
  # The five activities of the HILDA Statistical Report 2024, Box 2.4: errands,
  # housework, outdoor tasks, care of own children, and care of a disabled or
  # elderly relative. Commute and volunteering are excluded deliberately:
  # neither is household production. Components are clamped to the week.
  cat("\n--- total unpaid hours ---\n")
  # Clamp each component, and the sum, to the 168-hour week.
  .clamp <- function(x) ifelse(is.na(x), NA_real_, pmin(pmax(x, 0), 168))
  .cmp <- cbind(.clamp(combined_data$errands_hours),
                .clamp(combined_data$housework_hours),
                .clamp(combined_data$outdoor_tasks_hours),
                .clamp(combined_data$care_own_children_hours),
                .clamp(combined_data$care_other_hours))
  # The total needs all of its parts, so that a missing part does not count as zero.
  .allc <- rowSums(is.na(.cmp)) == 0
  .raw_total <- ifelse(.allc, rowSums(.cmp), NA_real_)
  combined_data$total_unpaid_hours_raw    <- .raw_total
  combined_data$total_unpaid_hours_capped <- as.integer(.raw_total > 168)
  combined_data$total_unpaid_hours <- .clamp(.raw_total)
  cat(sprintf("  components: errands, housework, outdoor tasks%s%s\n",
              if (!is.na(care_child_col)) ", own-child care" else "",
              if (length(.oth_col)) ", other care" else ""))
  if (any(.allc)) {
    cat(sprintf("  observed %s person-waves, median %.1f, p99 %.1f\n",
                format(sum(.allc), big.mark = ","),
                stats::median(combined_data$total_unpaid_hours, na.rm = TRUE),
                stats::quantile(combined_data$total_unpaid_hours, 0.99,
                                na.rm = TRUE)))
    cat(sprintf("  uncapped total exceeded the 168h week in %d person-waves; %d after the cap\n",
                sum(combined_data$total_unpaid_hours_capped == 1, na.rm = TRUE),
                sum(combined_data$total_unpaid_hours > 168, na.rm = TRUE)))
    cat("  Those rows are flagged by total_unpaid_hours_capped and the\n")
    cat("  pre-cap value is kept in total_unpaid_hours_raw. Drop them or\n")
    cat("  inspect them; do not read a capped 168 as a measurement.\n")
    if (sum(combined_data$total_unpaid_hours_capped == 1, na.rm = TRUE) >
        0.001 * sum(.allc))
      warning(BUILD_TAG, ": more than 0.1% of unpaid-hours totals exceed a week ",
              "before capping; check the component units.", call. = FALSE)
  } else {
    cat("  no component observed; total_unpaid_hours is NA throughout.\n")
  }
  
  # ---- 4. Net worth from its two components -----------------------
  cat("\n--- net-worth components ---\n")
  combined_data$hh_net_worth <- NA_real_
  if (all(c("hh_net_worth_pos", "hh_net_worth_neg") %in% names(combined_data))) {
    .m <- !is.na(combined_data$hh_net_worth_pos) |
      !is.na(combined_data$hh_net_worth_neg)
    .both <- sum(combined_data$hh_net_worth_pos > 0 &
                   combined_data$hh_net_worth_neg > 0, na.rm = TRUE)
    cat(sprintf("  module person-waves %s, both components strictly positive %s\n",
                format(sum(.m), big.mark = ","),
                format(.both, big.mark = ",")))
    combined_data$hh_net_worth <- ifelse(
      .m,
      dplyr::coalesce(combined_data$hh_net_worth_pos, 0) -
        dplyr::coalesce(combined_data$hh_net_worth_neg, 0),
      NA_real_)
    if (any(.m)) {
      .q <- stats::quantile(combined_data$hh_net_worth[.m],
                            c(0.1, 0.5, 0.9), na.rm = TRUE)
      cat(sprintf("  net worth p10 %s, p50 %s, p90 %s; negative %.1f%%\n",
                  format(round(.q[1]), big.mark = ","),
                  format(round(.q[2]), big.mark = ","),
                  format(round(.q[3]), big.mark = ","),
                  100 * mean(combined_data$hh_net_worth[.m] < 0, na.rm = TRUE)))
    }
    cat("  A negative share of exactly zero would mean the two are not a\n")
    cat("  positive/negative split and the difference is the wrong object.\n")
  }
  
  # ---- 4b. The other totals ---------------------------------------
  # total_unpaid_hours and history_components are missing when one of their parts
  # is missing. The other totals below would count a missing part as 0. In
  # Release 24 their parts are always missing together, so every count is 0.
  .parts <- list(
    noncash_total_weekly   = c("noncash_benefits_weekly", "noncash_other_jobs_weekly"),
    weekly_compensation    = c("weekly_earnings_inc_ss", "noncash_total_weekly"),
    fy_earnings_total      = c("annual_income", "fy_business_income"),
    nonemployment_years    = c("years_unemployed", "years_not_in_lf"),
    history_components     = c("actual_experience", "years_unemployed", "years_not_in_lf"),
    hh_net_worth           = c("hh_net_worth_pos", "hh_net_worth_neg"),
    total_own_children     = c("num_own_resident_children", "num_own_nonresident_children"),
    num_children_under15   = c("num_children_0to4", "num_children_5to9", "num_children_10to14"),
    num_dependent_children = c("num_children_0to4", "num_children_5to9",
                               "num_children_10to14", "num_children_15to24"))
  .hidden <- do.call(rbind, lapply(names(.parts), function(.nm) {
    .p <- .parts[[.nm]]
    if (!all(c(.nm, .p) %in% names(combined_data)))
      return(data.frame(total = .nm, known = NA_integer_, part_missing = NA_integer_))
    .k <- !is.na(combined_data[[.nm]])
    .g <- Reduce(`|`, lapply(.p, function(.c) is.na(combined_data[[.c]])))
    data.frame(total = .nm, known = sum(.k), part_missing = sum(.k & .g))
  }))
  cat("\n--- totals in which a missing part counts as 0 (person-waves) ---\n")
  print(.hidden, row.names = FALSE)
  if (any(.hidden$part_missing > 0, na.rm = TRUE))
    cat("  *** A total with a count above 0 hides a missing part. Make it missing\n",
        "  there, as history_components is.\n", sep = "") else
    cat("  None: no total hides a missing part.\n")
  rm(.parts, .hidden)

  # ---- 5. nlreapm: which code is the maternity reason -------------
  cat("\n--- nlreapm coding ---\n")
  combined_data$nlf_reason_maternity <- NA_integer_
  if ("nlf_reason_code" %in% names(combined_data)) {
    .t <- table(code = combined_data$nlf_reason_code,
                female = combined_data$female)
    if (nrow(.t) && all(c("0", "1") %in% colnames(.t))) {
      .codes <- rownames(.t)
      .n     <- rowSums(.t)
      .fem   <- .t[, "1"] / pmax(.n, 1)
      for (i in seq_along(.codes))
        cat(sprintf("    code %-6s n = %6d   female share %.3f\n",
                    .codes[i], .n[i], .fem[i]))
      .ok <- which(.n >= NLF_MIN_N & .fem >= NLF_FEMALE_MIN)
      if (length(.ok) == 1L) {
        .c <- as.numeric(.codes[.ok])
        combined_data$nlf_reason_maternity <-
          as.integer(combined_data$nlf_reason_code == .c)
        cat("  determined: code ", .c,
            " is the pregnancy/maternity reason (",
            sum(combined_data$nlf_reason_maternity == 1, na.rm = TRUE),
            " person-waves)\n", sep = "")
      } else {
        cat("  NOT determined: no single code is at least ",
            round(100 * NLF_FEMALE_MIN), "% female with n >= ", NLF_MIN_N,
            ". nlf_reason_maternity left NA; use nlf_reason_code.\n", sep = "")
      }
    } else {
      cat("  nlf_reason_code carries no usable values this build.\n")
    }
  }
  
  # ---- 6. Is superannuation individual or a household aggregate? --
  # If partners report the same value, the item is a household total.
  cat("\n--- superannuation: individual or household? ---\n")
  if (all(c("super_balance", "partner_id", "person_id", "wave") %in%
          names(combined_data))) {
    .s <- combined_data %>%
      dplyr::filter(!is.na(super_balance), !is.na(partner_id),
                    partner_id != "") %>%
      dplyr::select(person_id, partner_id, wave, super_balance)
    if (nrow(.s) > 0) {
      .p <- .s %>%
        dplyr::select(person_id, wave, partner_super = super_balance)
      .j <- .s %>%
        dplyr::inner_join(.p, by = c("partner_id" = "person_id",
                                     "wave" = "wave"))
      if (nrow(.j) > 0) {
        .same <- mean(abs(.j$super_balance - .j$partner_super) < 1e-6)
        # Recorded for the restrictions below.
        .v21_facts$super_partner_identical <- .same
        .v21_facts$super_couple_waves      <- nrow(.j)
        cat(sprintf("  couple-waves with both partners observed: %s\n",
                    format(nrow(.j), big.mark = ",")))
        cat(sprintf("  partners hold an identical value: %.1f percent\n",
                    100 * .same))
        cat("  Near 100 means hwsupei is a HOUSEHOLD aggregate and cannot\n")
        cat("  carry an individual terminal-value comparison. Well below\n")
        cat("  means it is individual and the wealth line is open.\n")
      } else {
        cat("  no couple-waves with both partners in a module wave.\n")
      }
    } else {
      cat("  no observed super_balance with a partner link.\n")
    }
  }
  
  # ---- 7. Births with no same-wave pregnancy report, by sex -------
  # If that cell is overwhelmingly male, leprg is in practice a female
  # item and says nothing about fathers.
  cat("\n--- birth reports with no same-wave pregnancy report ---\n")
  .bb <- combined_data[!is.na(combined_data$had_child_this_wave) &
                         combined_data$had_child_this_wave == 1, ]
  print(table(pregnancy = .bb$had_pregnancy_this_wave,
              female = .bb$female, useNA = "ifany"))
  .fp <- mean(combined_data$female[
    !is.na(combined_data$had_pregnancy_this_wave) &
      combined_data$had_pregnancy_this_wave == 1], na.rm = TRUE)
  cat(sprintf("  female share of all pregnancy reports: %.3f\n", .fp))
  cat("  A share near 0.5 means that fathers report the partner's pregnancy.\n")
  
  gc()
  
  # Add final variables
  combined_data <- combined_data %>%
    mutate(
      # Period indicators
      period = case_when(
        year %in% 2012:2019 ~ "Pre_COVID",
        year %in% 2020:2021 ~ "COVID",
        year %in% 2022:2024 ~ "Post_COVID"
      ),
      
      # Interaction terms
      educ_female = educ_years * female,
      educ_mother = educ_years * is_mother,
      educ_treatment = educ_years * treatment,
      educ_precarious = educ_years * (precarious_score >= 2),
      
      # Interaction terms with absorbing motherhood: 0 for the other sex, and
      # missing where the status is unknown.
      educ_ever_mother = educ_years * ifelse(female == 1, ever_mother, 0L),
      educ_ever_father = educ_years * ifelse(female == 0, ever_father, 0L),
      
      # Centered education
      educ_centered = educ_years - mean(educ_years, na.rm = TRUE),
      educ_centered_sq = educ_centered^2,
      
      # ================================================================
      # GROUP CLASSIFICATIONS
      # ================================================================
      
      # Based on ever_parent: absorbing, no back-switching
      group_ever = case_when(
        female == 0 & ever_father == 1  ~ "fathers_ever",
        female == 0 & ever_father == 0  ~ "childless_men_ever",
        female == 1 & ever_mother == 1  ~ "mothers_ever",
        female == 1 & ever_mother == 0  ~ "never_mothers",
        TRUE ~ NA_character_
      ),
      
      # Based on children under 15 in the household now: varies over time
      group_current = case_when(
        female == 0 & num_children_under15 > 0 ~ "fathers",
        female == 0 & num_children_under15 == 0 ~ "childless_men",
        female == 1 & num_children_under15 > 0 ~ "mothers",
        female == 1 & num_children_under15 == 0 ~ "childless_women",
        TRUE ~ NA_character_
      ),
      
      # Three groups of women
      group_3way_women = case_when(
        female == 0 ~ NA_character_,
        motherhood_status == "never_mother"  ~ "never_mothers",
        motherhood_status == "active_mother" ~ "active_mothers",
        motherhood_status == "post_mother"   ~ "post_mothers",
        TRUE ~ NA_character_
      ),

      # LIFETIME COUNTERPARTS, built from the _life statuses, so the never-
      # categories are women and men who never become parents at all rather than
      # everyone not yet a parent at that wave.
      group_ever_life = case_when(
        female == 0 & ever_father_life == 1  ~ "fathers_ever",
        female == 0 & ever_father_life == 0  ~ "childless_men_ever",
        female == 1 & ever_mother_life == 1  ~ "mothers_ever",
        female == 1 & ever_mother_life == 0  ~ "never_mothers",
        TRUE ~ NA_character_
      ),

      # Four groups, because motherhood_status_life has a pre_ level.
      group_4way_women_life = case_when(
        female == 0 ~ NA_character_,
        motherhood_status_life == "never_mother"  ~ "never_mothers",
        motherhood_status_life == "pre_mother"    ~ "pre_mothers",
        motherhood_status_life == "active_mother" ~ "active_mothers",
        motherhood_status_life == "post_mother"   ~ "post_mothers",
        TRUE ~ NA_character_
      )
    )
  
  # ============================
  # FERTILITY HISTORY DIAGNOSTICS
  # ============================
  
  cat("\n############################################\n")
  cat("# FERTILITY HISTORY DIAGNOSTICS            #\n")
  cat("############################################\n")
  
  cat("\n=== EVER-PARENT DISTRIBUTION ===\n")
  print(table(combined_data$ever_parent, combined_data$female, useNA = "ifany",
              dnn = c("ever_parent", "female")))
  
  cat("\n=== BIRTH AND PREGNANCY EVENTS ACROSS PANEL ===\n")
  cat("  These are two different items. lebth is the birth or\n")
  cat("  adoption of a new child; leprg is pregnancy, which for a\n")
  cat("  first-time parent fires in two consecutive waves.\n")
  birth_events <- combined_data %>%
    group_by(year) %>%
    summarise(
      N_births       = sum(had_child_this_wave == 1, na.rm = TRUE),
      N_women_births = sum(had_child_this_wave == 1 & female == 1, na.rm = TRUE),
      N_men_births   = sum(had_child_this_wave == 1 & female == 0, na.rm = TRUE),
      N_pregnancy    = sum(had_pregnancy_this_wave == 1, na.rm = TRUE),
      N_births_dated = sum(!is.na(birth_quarter_event)),
      N_births_multi = sum(birth_quarter_multi == 1 &
                             had_child_this_wave == 1, na.rm = TRUE),
      N_births_orphan_q = sum(birth_quarter_orphan == 1, na.rm = TRUE),
      N_births_undated   = sum(birth_undated == 1, na.rm = TRUE),
      N_quarter_declined = sum(birth_q_declined == 1, na.rm = TRUE),
      N_declined_dated   = sum(birth_q_declined_dated == 1, na.rm = TRUE),
      # with the dated and multiple counts restricted to reporters
      # this residual is zero in every row by construction.
      Row_residual = N_births - N_births_dated - N_births_multi -
        N_births_undated,
      .groups = "drop"
    )
  print(as.data.frame(birth_events))
  
  # Summary
  cat("\n############################################\n")
  cat("# PROCESSING COMPLETE                      #\n")
  cat("############################################\n")
  cat("Total observations (broad sample):", format(nrow(combined_data), big.mark = ","), "\n")
  cat("Wage sample observations:", format(sum(combined_data$in_wage_sample == 1), big.mark = ","), "\n")
  cat("Non-wage observations:", format(sum(combined_data$in_wage_sample == 0), big.mark = ","), "\n")
  cat("Unique individuals:", format(n_distinct(combined_data$person_id), big.mark = ","), "\n")
  cat("Unique individuals in wage sample:", 
      format(n_distinct(combined_data$person_id[combined_data$in_wage_sample == 1]), big.mark = ","), "\n")
  
  return(combined_data)
}

# =====================================================================
# EXECUTE DATA PROCESSING
# =====================================================================

if (!dir.exists(data_dir))
  stop("The folder of the raw files does not exist: ", data_dir,
       "\n  Set HILDA_DATA_DIR to the folder that holds the Combined_*.dta files.",
       call. = FALSE)

# Process all waves
cat(sprintf("\nProcessing HILDA waves %d-%d...\n", min(WAVES), max(WAVES)))
analysis_sample <- process_all_waves(data_dir, wpi_data)

# =====================================================================
# SAVE OUTPUTS
# =====================================================================

panel_full <- analysis_sample   # no disk round trip


# =====================================================================
# RESTRICTIONS THAT THE SURVEY'S CHANGES CALL FOR

cat("\n=====================================================================\n")
cat("RESTRICTIONS THAT THE SURVEY'S CHANGES CALL FOR\n")
cat("=====================================================================\n")

# ---- Firm size: one regime at a time --------------------------------
# The two code frames reconcile and the category assignments agree.
panel_full$firm_size_regime <- ifelse(
  panel_full$wave < FIRM_SIZE_BREAK_WAVE,
  sprintf("w%d_%d_jbmemsz", min(WAVES), FIRM_SIZE_BREAK_WAVE - 1L),
  sprintf("w%d_%d_jbmems2", FIRM_SIZE_BREAK_WAVE, max(WAVES)))

if ("firm_size_instrument" %in% names(panel_full)) {
  .fs_mismatch <- sum(
    (panel_full$wave <  FIRM_SIZE_BREAK_WAVE &
       panel_full$firm_size_instrument != "jbmemsz") |
      (panel_full$wave >= FIRM_SIZE_BREAK_WAVE &
         panel_full$firm_size_instrument != "jbmems2"), na.rm = TRUE)
  if (.fs_mismatch > 0L)
    stop(BUILD_TAG, ": firm_size_instrument disagrees with the wave on ",
         .fs_mismatch, " person-wave(s). A checkpoint written under a ",
         "different break wave is being replayed; delete wave_checkpoints/.",
         call. = FALSE)
}

# SCRUBBED HERE AND REBUILT A FEW LINES DOWN.
panel_full$firm_size_comparable <- NA_character_

# THE TWO USABLE FIRM-SIZE COLUMNS, BUILT HERE AND NOT IN THE WAVE MUTATE.
if ("firm_size" %in% names(panel_full)) {
  .fs_pre <- panel_full$wave < FIRM_SIZE_BREAK_WAVE
  panel_full$firm_size_comparable <- ifelse(
    is.na(panel_full$firm_size), NA_character_,
    paste0(ifelse(.fs_pre, "pre_", "post_"), panel_full$firm_size))
  panel_full$firm_size_post22 <- ifelse(
    .fs_pre, NA_character_, panel_full$firm_size)

  cat("\n--- Firm size: the two derived columns ---\n")
  print(table(panel_full$firm_size_comparable, useNA = "ifany"))
  cat("  firm_size_post22 non-missing: ",
      format(sum(!is.na(panel_full$firm_size_post22)), big.mark = ","),
      " of ", format(nrow(panel_full), big.mark = ","),
      " person-waves (waves ", FIRM_SIZE_BREAK_WAVE, "-", max(WAVES), ").\n",
      sep = "")
  # Check here that firm_size_comparable is not all NA, which the earlier sweep
  # cannot see.
  if (all(is.na(panel_full$firm_size_comparable)))
    stop(BUILD_TAG, ": firm_size_comparable is all-NA after the fill. ",
         "Something between the scrub and here has emptied it, or ",
         "firm_size is itself empty. A run that prints the table above ",
         "and saves an empty column is the failure this stop() exists ",
         "for.", call. = FALSE)
  if (sum(!is.na(panel_full$firm_size_comparable)) !=
      sum(!is.na(panel_full$firm_size)))
    stop(BUILD_TAG, ": firm_size_comparable and firm_size disagree on ",
         "coverage. The tagging is a relabelling and must not add or ",
         "drop an observation.", call. = FALSE)

  rm(.fs_pre)
}

# ---- Wave 24 education: a break, not a trend ------------------------
# Wave 24 combines a sample refresher with an instrument change on edcqen and
# edfts, and observed coverage of the two study items roughly triples.
panel_full$study_item_regime <- ifelse(
  panel_full$wave >= STUDY_ITEM_BREAK_WAVE,
  sprintf("w%d_refreshed_instrument", STUDY_ITEM_BREAK_WAVE),
  sprintf("w%d_%d", min(WAVES), STUDY_ITEM_BREAK_WAVE - 1L))
panel_full$educ_trend_comparable <-
  as.integer(!panel_full$wave %in% EDUC_COMPOSITION_BREAK_WAVES)

# which side of the E1/E6 move a person-wave sits on. Not a
# correction and not a comparability flag in the firm-size sense, because
# the item is the same item; it is a regime key, so a design can interact
# on it or restrict to one side and has to decide which.
panel_full$occ_origin_regime <- ifelse(
  panel_full$wave < OCC_ORIGIN_BREAK_WAVE, "three_routes_w12_w19",
  "two_routes_w20_w24")

panel_full$training_gate_regime <- ifelse(
  panel_full$wave < TRAINING_GATE_POSITION_BREAK_WAVE, "E1_w7_w19", "E6_w20_w24")

.study_cols <- intersect(c("enrolled_in_course", "full_time_student"),
                         names(panel_full))
for (.cl in .study_cols)
  panel_full[[paste0(.cl, "_comparable")]] <-
  ifelse(panel_full$wave >= STUDY_ITEM_BREAK_WAVE, NA_real_,
         as.numeric(panel_full[[.cl]]))

rm(.study_cols)

# ---- The history stocks as yearly changes ---------------------------
# ehtse, ehtjb, ehtuj and ehto are History stocks anchored on a retrospective
# NPQ report taken at panel entry and rolled forward.
panel_full <- panel_full %>%
  dplyr::arrange(person_id, wave) %>%
  dplyr::group_by(person_id) %>%
  dplyr::mutate(
    entry_wave       = min(wave, na.rm = TRUE),
    d_wave           = wave - dplyr::lag(wave),
    d_paid_years     = actual_experience     - dplyr::lag(actual_experience),
    d_unemp_years    = years_unemployed      - dplyr::lag(years_unemployed),
    d_olf_years      = years_not_in_lf       - dplyr::lag(years_not_in_lf),
    d_exposure_years = years_since_education - dplyr::lag(years_since_education)
  ) %>%
  dplyr::ungroup() %>%
  dplyr::mutate(
    dplyr::across(c(d_paid_years, d_unemp_years, d_olf_years,
                    d_exposure_years),
                  ~ ifelse(is.na(d_wave) | d_wave != 1L, NA_real_, .x)),
    history_flow_sum = d_paid_years + d_unemp_years + d_olf_years,
    olf_year         = ifelse(is.na(d_olf_years), NA_integer_,
                              as.integer(d_olf_years > 0.5)),
    olf_flow_valid   = as.integer(!is.na(d_olf_years)),
    # entry_wave is entry into THIS window, so the first group is everyone
    # already in the panel at wave 12: the original intake and the 2011 top-up
    # together. The labels name the waves they contain.
    entry_cohort     = dplyr::case_when(
      entry_wave <= min(WAVES) ~ "in_panel_at_w12",
      entry_wave <= 19L        ~ "entry_w13_w19",
      TRUE                     ~ "entry_w20_plus")
  )

# ---- Superannuation: no individual comparison -----------------------
# hwsupei is a household aggregate, determined from the couple cross-check above rather than assumed.
if ("super_balance" %in% names(panel_full)) {
  panel_full <- dplyr::rename(panel_full, hh_super_balance = super_balance)
  cat("\nSuperannuation. super_balance renamed hh_super_balance.\n")
}
.sp <- .v21_facts$super_partner_identical
if (!is.na(.sp)) {
  cat(sprintf("  Partners hold an identical value on %.1f%% of %s couple-waves.\n",
              100 * .sp, format(.v21_facts$super_couple_waves, big.mark = ",")))
  if (.sp < 0.5 && isTRUE(SUPER_IS_HOUSEHOLD))
    warning(BUILD_TAG, ": partners hold an identical superannuation value on ",
            sprintf("%.1f%%", 100 * .sp), " of couple-waves, which is not the ",
            "signature of a household aggregate. SUPER_IS_HOUSEHOLD is still ",
            "TRUE; re-read the couple cross-check before leaving it there.",
            call. = FALSE)
} else {
  cat("  The couple cross-check did not run this build, so the household\n")
  cat("  reading rests on SUPER_IS_HOUSEHOLD alone.\n")
}
cat("  No individual superannuation comparison is available from this\n")
cat("  release. Household-level description is.\n")
rm(.sp)

# ---- Wealth: waves 14, 18 and 22 ------------------------------------
# The module runs every four years, so inside this window it is three
# observations per person. A wealth value outside those waves is a
# mapping error rather than an observation, and averaging one into a
# trend is the failure this stop exists to prevent.
panel_full$wealth_module_wave <-
  as.integer(panel_full$wave %in% WEALTH_MODULE_WAVES)
.wealth_cols <- intersect(c("hh_super_balance", "hh_net_worth",
                            "hh_net_worth_pos", "hh_net_worth_neg"),
                          names(panel_full))
if (length(.wealth_cols)) {
  .off <- vapply(.wealth_cols, function(cl)
    sum(!is.na(panel_full[[cl]]) & panel_full$wealth_module_wave == 0L),
    numeric(1))
  .inn <- vapply(.wealth_cols, function(cl)
    sum(!is.na(panel_full[[cl]]) & panel_full$wealth_module_wave == 1L),
    numeric(1))
  cat(sprintf("\nWealth module waves: %s\n",
              paste(WEALTH_MODULE_WAVES, collapse = ", ")))
  print(data.frame(column = .wealth_cols,
                   obs_in_module_waves = .inn,
                   obs_outside         = .off,
                   row.names = NULL), row.names = FALSE)
  if (any(.off > 0))
    stop(BUILD_TAG, ": wealth values observed OUTSIDE waves ",
         paste(WEALTH_MODULE_WAVES, collapse = ", "), ": ",
         paste(sprintf("%s = %d", .wealth_cols[.off > 0], .off[.off > 0]),
               collapse = ", "),
         ". Either WEALTH_MODULE_WAVES is wrong for this release or the ",
         "mnemonic is not the module item it is taken for.", call. = FALSE)
  rm(.off, .inn)
}
if ("in_wealth_module" %in% names(panel_full)) {
  .wdis <- sum(panel_full$in_wealth_module != panel_full$wealth_module_wave,
               na.rm = TRUE)
  cat(sprintf("  in_wealth_module (data-derived) disagrees with the wave list on %s rows.\n",
              format(.wdis, big.mark = ",")))
  if (.wdis > 0)
    warning(BUILD_TAG, ": in_wealth_module and wealth_module_wave disagree on ",
            .wdis, " person-wave(s). One of the two is not measuring module ",
            "membership.", call. = FALSE)
  rm(.wdis)
}
rm(.wealth_cols)

# ---- Is the enrolment item routed to new entrants? ------------------
if (all(c("enrolled_in_course", "entry_wave") %in% names(panel_full))) {
  # First, what does NA mean here?
  .vals <- sort(unique(panel_full$enrolled_in_course[
    !is.na(panel_full$enrolled_in_course)]))
  cat("\nEnrolment item: what is behind the wave-", STUDY_ITEM_BREAK_WAVE,
      " coverage jump?\n", sep = "")
  cat("  Observed codes: ", paste(utils::head(.vals, 6), collapse = ", "),
      if (length(.vals) > 6) " ..." else "",
      sprintf("  (%d distinct)\n", length(.vals)), sep = "")
  .one_code <- length(.vals) <= 1L
  
  .rt <- panel_full %>%
    dplyr::filter(wave > min(WAVES)) %>%
    dplyr::mutate(new_entrant = wave == entry_wave) %>%
    dplyr::group_by(new_entrant) %>%
    dplyr::summarise(
      person_waves   = dplyr::n(),
      pct_edcqen_obs = round(100 * mean(!is.na(enrolled_in_course)), 1),
      pct_edfts_obs  = if ("full_time_student" %in% names(panel_full))
        round(100 * mean(!is.na(full_time_student)), 1) else NA_real_,
      .groups = "drop")
  print(as.data.frame(.rt), row.names = FALSE)
  .p_new <- .rt$pct_edcqen_obs[.rt$new_entrant]
  .p_old <- .rt$pct_edcqen_obs[!.rt$new_entrant]
  
  if (length(.p_new) == 1L && length(.p_old) == 1L) {
    .ratio <- if (.p_old > 0) .p_new / .p_old else Inf
    .v21_facts$edcqen_entrant_rates <- c(new = .p_new, continuing = .p_old)
    cat(sprintf("  New entrants %.1f%% against continuing %.1f%%, ratio %s.\n",
                .p_new, .p_old,
                if (is.finite(.ratio)) sprintf("%.1f", .ratio) else "infinite"))
    if (.one_code) {
      cat("  ONE CODE, so this is an enrolment rate and not a coverage\n")
      cat("  rate. The entrant gap above is then age and composition, not\n")
      cat("  routing: new entrants are younger and enrol more. On this\n")
      cat("  reading nothing about the item changed at wave ",
          STUDY_ITEM_BREAK_WAVE, " and the\n  refresher is what has to be ",
          "controlled for. Confirm against the\n  continuing-sample ",
          "comparison in the education diagnostic above.\n", sep = "")
    } else if (.p_old < 10 && .ratio >= 5) {
      cat("  ROUTED. Two codes and a near-zero continuing rate: the item is\n")
      cat("  put to new entrants, so its coverage is the entrant share and\n")
      cat("  wave ", STUDY_ITEM_BREAK_WAVE, " is a refresher intake rather ",
          "than a break. The column\n  then describes NEW ENTRANTS in every ",
          "wave, which is a stronger\n  restriction than this build ",
          "imposes: do not read it as a sample\n  enrolment rate anywhere. ",
          "full_time_student (edfts) is derived for\n  everyone in every ",
          "wave and is the study measure that works today,\n  and edccenr ",
          "(CPQ:A17b) is the continuing-person counterpart to read\n  ",
          "beside edcqen; see the candidate list beside the variable map.\n",
          sep = "")
      # No comparable enrolment series exists, so the comparable column is
      # emptied for the whole panel.
      .v21_facts$edcqen_routed <- TRUE
      if ("enrolled_in_course_comparable" %in% names(panel_full)) {
        panel_full$enrolled_in_course_comparable <- NA_real_
        cat("  enrolled_in_course_comparable is now NA on the WHOLE panel,\n")
        cat("  not at wave ", STUDY_ITEM_BREAK_WAVE, " alone. The raw column ",
            "is kept and is\n  usable for a statement about new entrants, ",
            "which is what it measures.\n", sep = "")
      }
    } else if (.p_old >= 30) {
      .v21_facts$edcqen_routed <- FALSE
      cat("  NOT ROUTED. The continuing rate is substantial, so coverage\n")
      cat("  does not track entrant status and the wave-", STUDY_ITEM_BREAK_WAVE,
          " jump is the\n  instrument or the composition after all. The ",
          "*_comparable columns\n  are aimed correctly.\n", sep = "")
    } else {
      cat("  PARTIAL. Neither reading is clean at these rates. Read the\n")
      cat("  ratio above beside the continuing-sample comparison in the\n")
      cat("  education diagnostic; a ratio well above one with a small\n")
      cat("  continuing rate is still routing, only leakier.\n")
    }
    rm(.ratio)
  }
  
  # ---- 0/1 indicators beside the raw codes ------------------
  # Both study items are raw questionnaire codes. edcqen carries 1 and 2,
  # so mean() of it is near 1.75 and sum() of it counts nothing. The
  # indicator is built as == 1 after the code set is printed, which is
  # right for a 1/2 item and for a 0/1 one, and the raw columns stay.
  for (.cl in intersect(c("enrolled_in_course", "full_time_student"),
                        names(panel_full))) {
    .codes <- sort(unique(panel_full[[.cl]][!is.na(panel_full[[.cl]])]))
    panel_full[[paste0(.cl, "_yes")]] <-
      ifelse(is.na(panel_full[[.cl]]), NA_integer_,
             as.integer(panel_full[[.cl]] == 1))
    cat(sprintf("  %-20s codes %s -> %s_yes is 1 on %.1f%% of observed\n",
                .cl, paste(utils::head(.codes, 5), collapse = "/"), .cl,
                100 * mean(panel_full[[paste0(.cl, "_yes")]], na.rm = TRUE)))
    if (!all(.codes %in% c(0, 1, 2)))
      warning(BUILD_TAG, ": ", .cl, " carries code(s) outside 0, 1 and 2: ",
              paste(setdiff(.codes, c(0, 1, 2)), collapse = ", "),
              ". The == 1 indicator may be wrong for this release.",
              call. = FALSE)
    rm(.codes)
  }
  
  rm(.rt, .p_new, .p_old, .vals, .one_code)
}

# ---- Training module: coding and coverage -------------------
.tr_code_cols <- intersect(c("jttrwrk_raw", "jttpewt_raw", "jttpeot_raw",
                             "jttopwt_raw", "jttopot_raw",
                             "training_aim_dk_raw",
                             "training_aim_refused_raw"),
                           names(panel_full))
if (length(.tr_code_cols)) {
  cat("\n--- Training item coding, by wave ---\n")
  .tc <- do.call(rbind, lapply(.tr_code_cols, function(cl) {
    do.call(rbind, lapply(sort(unique(panel_full$wave)), function(w) {
      x <- panel_full[[cl]][panel_full$wave == w]
      u <- sort(unique(x[!is.na(x)]))
      data.frame(item = cl, wave = w,
                 n_obs = sum(!is.na(x)),
                 codes = if (length(u)) paste(u, collapse = "/") else "",
                 stringsAsFactors = FALSE)
    }))
  }))
  .cs <- tapply(.tc$codes, .tc$item, function(z) unique(z[nzchar(z)]))
  for (nm in names(.cs))
    cat(sprintf("  %-12s code set(s) across waves: %s\n", nm,
                paste(.cs[[nm]], collapse = "  |  ")))
  # Bare filename, matching every other artefact this loader writes.
  write.csv(.tc, .out_path("loader_training_item_codes.csv"), row.names = FALSE)
  
  .bad_code <- unique(unlist(lapply(.tr_code_cols, function(cl) {
    u <- unique(panel_full[[cl]][!is.na(panel_full[[cl]])])
    if (all(u %in% c(0, 1, 2))) character(0) else cl
  })))
  if (length(.bad_code))
    stop(BUILD_TAG, ": training item(s) carry a code outside 0, 1 and 2: ",
         paste(.bad_code, collapse = ", "),
         ". The == 1 rule in the training indicators is wrong for this ",
         "release. Read loader_training_item_codes.csv before changing it.",
         call. = FALSE)
  
  # A mixed coding is the dangerous case, because both codings are
  # individually legal and == 1 survives each on its own.
  .mixed <- names(.cs)[vapply(.cs, function(z) {
    has01 <- any(vapply(z, function(s) "0" %in% strsplit(s, "/")[[1]],
                        logical(1)))
    has2  <- any(vapply(z, function(s) "2" %in% strsplit(s, "/")[[1]],
                        logical(1)))
    has01 && has2
  }, logical(1))]
  if (length(.mixed))
    stop(BUILD_TAG, ": training item(s) mix a 0/1 and a 1/2 coding across ",
         "waves: ", paste(.mixed, collapse = ", "),
         ". == 1 means a different thing on each side of the change, so ",
         "the pooled series is not one quantity. Split the window or ",
         "recode per wave; see loader_training_item_codes.csv.",
         call. = FALSE)
  cat("  Coding check passed: every item is 0/1/2 and consistent across waves.\n")
  rm(.tc, .cs, .bad_code, .mixed)
}
rm(.tr_code_cols)

# ---- CODING CHECK FOR THE OTHER BINARY ITEMS -----------------
# As in the training block above.
.ppl_code_cols <- intersect(
  c("ppl_in_wages_raw", "ppl_in_fy_income_raw", "ppl_entitled_mat_raw",
    "ppl_entitled_pat_raw", "ppl_received_cur_raw", "ppl_received_fy_raw",
    # the aims, whose 0/1 versions use the == 1 rule.
    "training_aim_getstarted_raw", "training_aim_maintain_raw",
    "training_aim_safety_raw",
    # the other aims and the cost item.
    "training_aim_future_raw", "training_aim_current_raw",
    "training_aim_general_raw", "training_self_funded_raw",
    # the two non-cash items, whose coding the manual does not give.
    "noncash_any_raw", "employer_childcare_raw"),
  names(panel_full))
if (length(.ppl_code_cols)) {
  cat("\n--- Coding of the other binary items, by wave ---\n")
  .pc <- do.call(rbind, lapply(.ppl_code_cols, function(cl) {
    do.call(rbind, lapply(sort(unique(panel_full$wave)), function(w) {
      x <- panel_full[[cl]][panel_full$wave == w]
      u <- sort(unique(x[!is.na(x)]))
      data.frame(item = cl, wave = w,
                 codes = if (length(u)) paste(u, collapse = "/") else "none",
                 n_obs = sum(!is.na(x)),
                 pct_obs = round(100 * mean(!is.na(x)), 1),
                 stringsAsFactors = FALSE)
    }))
  }))
  for (cl in .ppl_code_cols) {
    .sets <- unique(.pc$codes[.pc$item == cl & .pc$codes != "none"])
    .cov  <- range(.pc$pct_obs[.pc$item == cl])
    cat(sprintf("  %-22s code set(s): %-12s coverage %.1f-%.1f%%\n",
                cl, paste(.sets, collapse = " | "), .cov[1], .cov[2]))
  }
  write.csv(.pc, .out_path("loader_other_item_codes.csv"), row.names = FALSE)
  # Anything outside 0/1/2 means the == 1 rule is reading something else.
  .pbad <- unique(.pc$item[vapply(seq_len(nrow(.pc)), function(i) {
    if (.pc$codes[i] == "none") return(FALSE)
    any(!(as.numeric(strsplit(.pc$codes[i], "/")[[1]]) %in% c(0, 1, 2)))
  }, logical(1))])
  if (length(.pbad))
    stop(BUILD_TAG, ": item(s) carry a code outside 0, 1 and 2: ",
         paste(.pbad, collapse = ", "),
         ". The == 1 rule is wrong for this release. Read ",
         "loader_other_item_codes.csv and fix the derivation before using ",
         "the 0/1 columns.", call. = FALSE)
  # A code set that CHANGES across waves is the dangerous case: both
  # codings are individually valid and the derived column then means two
  # different things in one series.
  .pmix <- vapply(.ppl_code_cols, function(cl) {
    length(unique(.pc$codes[.pc$item == cl & .pc$codes != "none"])) > 1L
  }, logical(1))
  if (any(.pmix))
    stop(BUILD_TAG, ": item(s) are coded DIFFERENTLY in different ",
         "waves: ", paste(.ppl_code_cols[.pmix], collapse = ", "),
         ". A single == 1 rule cannot be right in every wave. See ",
         "loader_other_item_codes.csv.", call. = FALSE)
  cat("  Coding check passed: every item is 0/1/2 and consistent\n")
  cat("  across waves, so the == 1 rule reads the same thing everywhere.\n")
  cat("  Coverage is the other half: an item observed on a few per cent\n")
  cat("  of person-waves is a statement about that few per cent.\n")
  rm(.pc, .pbad, .pmix)
}
rm(.ppl_code_cols)

# ---- AIM BATTERY: DON'T KNOW AND REFUSED ---------------------
# A trainee who answered don't know or refused is NA on the six aim items, not
# zero. This counts them, stops if the == 1 rule looks inverted, and checks that
# no one gave a listed aim alongside either flag.
if (all(c("training_aim_nonresponse", "training_aim_dk_raw",
          "training_aim_refused_raw", "aim_battery_asked") %in%
        names(panel_full))) {
  cat("\n--- Aim battery: don't know and refused ---\n")
  .anr  <- panel_full$training_aim_nonresponse
  .aput <- !is.na(.anr)
  if (!any(.aput)) {
    cat("  *** jttrdk and jttrrf did not resolve, so no aim is set to missing:\n",
        "      a trainee who did not say still scores zero on all six aims.\n",
        "      The arrival contract stops the build on this.\n", sep = "")
  } else {
    .ais  <- .aput & .anr == 1
    .ashr <- sum(.ais) / sum(.aput)
    .araw <- intersect(c("training_aim_general_raw", "training_aim_current_raw",
                         "training_aim_future_raw", "training_aim_getstarted_raw",
                         "training_aim_maintain_raw", "training_aim_safety_raw"),
                       names(panel_full))
    .aany <- if (length(.araw))
      rowSums(as.matrix(as.data.frame(panel_full[, .araw, drop = FALSE])) == 1,
              na.rm = TRUE) > 0 else rep(FALSE, nrow(panel_full))
    cat(sprintf("  Flags observed on %s person-waves.\n",
                format(sum(.aput), big.mark = ",")))
    cat(sprintf("  Don't know %s, refused %s, either %s (%.2f%%).\n",
                format(sum(panel_full$training_aim_dk_raw == 1, na.rm = TRUE),
                       big.mark = ","),
                format(sum(panel_full$training_aim_refused_raw == 1,
                           na.rm = TRUE), big.mark = ","),
                format(sum(.ais), big.mark = ","), 100 * .ashr))
    cat(sprintf(paste0("  %s of them had aim items observed. They read NA ",
                       "on all six,\n  not zero.\n"),
                format(sum(.ais & panel_full$aim_battery_asked == 1L),
                       big.mark = ",")))
    cat(sprintf(paste0("  %s also mention a listed aim. Expect 0, since don't ",
                       "know and refused\n  are exclusive answers. Any other ",
                       "count means the fix also blanks a\n  stated aim for ",
                       "those trainees.\n"),
                format(sum(.ais & .aany), big.mark = ",")))
    if (.ashr > TRAINING_AIM_NONRESPONSE_MAX)
      stop(BUILD_TAG, ": don't know or refused reads as mentioned on ",
           sprintf("%.1f%%", 100 * .ashr), " of the person-waves where ",
           "the flags are observed, against a ceiling of ",
           sprintf("%.0f%%", 100 * TRAINING_AIM_NONRESPONSE_MAX), ". ",
           "That is the signature of an inverted code: the == 1 rule is ",
           "reading 'not mentioned' as 'mentioned' and blanks the aims for ",
           "almost every trainee. Read loader_training_item_codes.csv and the ",
           "value labels of jttrdk and jttrrf before rebuilding.",
           call. = FALSE)
    rm(.ais, .ashr, .araw, .aany)
  }
  rm(.anr, .aput)
}

# ---- TRAINING DOSAGE: UNGATED AGAINST GATED ------------------
# The ungated days and courses columns read a missing count as zero; the
# gated twins do not. This shows where the two differ among the employed,
# the sample that the training estimates use.
.dose <- list(days    = c("total_training_days",  "total_training_days_z"),
              courses = c("total_courses",        "total_courses_z"),
              hours   = c("total_training_hours", "total_training_hours_z"))
if (all(c(unlist(.dose), "training_module_asked", "any_training",
          "employed") %in% names(panel_full))) {
  cat("\n--- Training dosage: ungated against gated ---\n")
  .de  <- !is.na(panel_full$employed) & panel_full$employed == 1
  .ask <- panel_full$training_module_asked == 1L
  .tr1 <- .ask & !is.na(panel_full$any_training) & panel_full$any_training == 1
  .tr0 <- .ask & !is.na(panel_full$any_training) & panel_full$any_training == 0
  cat(sprintf(paste0("  Employed person-waves: %s. Never asked the module: %s.\n",
                     "  Those read zero on ungated days and courses and NA on ",
                     "the gated twins.\n"),
              format(sum(.de), big.mark = ","),
              format(sum(.de & !.ask), big.mark = ",")))
  .dt <- do.call(rbind, lapply(names(.dose), function(nm) {
    u <- panel_full[[.dose[[nm]][1]]]
    g <- panel_full[[.dose[[nm]][2]]]
    data.frame(margin           = nm,
               trainee_no_count = sum(.de & .tr1 & is.na(g)),
               override_to_zero = sum(.de & .tr0 & !is.na(u) & u > 0),
               mean_ungated     = round(mean(u[.de], na.rm = TRUE), 3),
               mean_gated       = round(mean(g[.de], na.rm = TRUE), 3),
               pct_gated_obs    = round(100 * mean(!is.na(g[.de])), 1),
               stringsAsFactors = FALSE)
  }))
  print(.dt, row.names = FALSE)
  cat("  trainee_no_count: trained and gave no count. Zero on ungated days\n")
  cat("  and courses, NA on the twins. mean_ungated for hours is a mean over\n")
  cat("  trainees only, because that column was never zero-filled.\n")
  .ov0 <- max(.dt$override_to_zero)
  if (.ov0 > 0) {
    cat(sprintf(paste0("  override_to_zero: up to %s employed person-waves ",
                       "report a positive\n  count while no place-and-time ",
                       "item is mentioned, so any_training is 0.\n  All three ",
                       "twins code them zero. If the count is material, test\n  'did ",
                       "not train' on E6\n  (training_any_reported) for all ",
                       "three instead.\n"),
                format(.ov0, big.mark = ",")))
  } else {
    cat("  override_to_zero is 0 for all three: no asked person-wave reports\n")
    cat("  a count without a place-and-time item, so the shared test of\n")
    cat("  'did not train' discards nothing.\n")
  }
  rm(.de, .ask, .tr1, .tr0, .dt, .ov0)
}
rm(.dose)

# ---- The event-study sample -------------------------------------------
# Everyone with a known parenthood history, by first and last observed status. A
# person who is a parent when first observed has no observed birth and leaves the
# sample. 03_common.R draws the same sample from the saved panel.
.sample <- panel_full %>%
  dplyr::filter(!is.na(ever_parent)) %>%
  dplyr::arrange(person_id, wave) %>%
  dplyr::group_by(person_id) %>%
  dplyr::summarise(female = dplyr::first(female), age = dplyr::first(age),
                   at_first = dplyr::first(ever_parent), at_last = dplyr::last(ever_parent),
                   .groups = "drop") %>%
  dplyr::mutate(status = dplyr::case_when(at_first == 1 ~ "parent when first observed",
                                          at_last == 1  ~ "first birth observed",
                                          TRUE          ~ "no birth observed"))
cat("\n--- The event-study sample ---\n")
cat(sprintf("  %s treated + %s never-treated = %s. Parents when first observed, left out: %s.\n",
            format(sum(.sample$status == "first birth observed"), big.mark = ","),
            format(sum(.sample$status == "no birth observed"), big.mark = ","),
            format(sum(.sample$at_first == 0), big.mark = ","),
            format(sum(.sample$at_first == 1), big.mark = ",")))
cat("  Percent of each sex who are parents when first observed:\n")
print(as.data.frame(.sample %>% dplyr::group_by(female) %>%
        dplyr::summarise(people = dplyr::n(), percent = round(100 * mean(at_first == 1), 1),
                         .groups = "drop")), row.names = FALSE)
cat("  Mean age when first observed:\n")
print(as.data.frame(.sample %>% dplyr::group_by(status) %>%
        dplyr::summarise(people = dplyr::n(), mean_age = round(mean(age, na.rm = TRUE), 1),
                         .groups = "drop")), row.names = FALSE)
rm(.sample)

# ---- THE FIELDWORK WINDOW, BY WAVE ---------------------------
if ("interview_date" %in% names(panel_full)) {
  cat("\n--- Fieldwork window, by wave ---\n")
  .fw <- panel_full %>%
    dplyr::filter(!is.na(interview_date)) %>%
    dplyr::group_by(wave) %>%
    dplyr::summarise(
      n         = dplyr::n(),
      # as.Date() first, for the same reason as .date_part: if the column
      # arrives without its class, min/max still work but the subtraction
      # gives a bare number and span_days silently means something else.
      first     = min(as.Date(interview_date)),
      med       = stats::median(as.Date(interview_date)),
      last      = max(as.Date(interview_date)),
      span_days = as.integer(difftime(max(as.Date(interview_date)),
                                      min(as.Date(interview_date)),
                                      units = "days")),
      .groups   = "drop")
  .cov <- sum(!is.na(panel_full$interview_date))
  if (!nrow(.fw) || .cov == 0) {
    cat("  *** NO DATES PARSED. hhidate resolved but safe_date() could not\n")
    cat("      read it, so every column derived from it is NA. Check its\n")
    cat("      storage type before using any of them.\n")
  } else {
    print(as.data.frame(.fw), row.names = FALSE)
    write.csv(.fw, .out_path("loader_fieldwork_window.csv"), row.names = FALSE)
    cat(sprintf("\n  Dated: %s of %s person-waves (%.1f%%).\n",
                format(.cov, big.mark = ","),
                format(nrow(panel_full), big.mark = ","),
                100 * .cov / nrow(panel_full)))
    # interview_doy is already an integer from .date_part, so nothing here
    # depends on Date dispatch.
    .md <- panel_full %>%
      dplyr::filter(!is.na(interview_doy)) %>%
      dplyr::group_by(wave) %>%
      dplyr::summarise(m = stats::median(interview_doy), .groups = "drop")
    .w20 <- .md$m[.md$wave == 20]
    .oth <- stats::median(.md$m[.md$wave != 20])
    if (length(.w20)) {
      cat(sprintf(paste("\n  Median interview day-of-year: wave 20 = %d,",
                        "other waves = %d,\n  a shift of %+d days.\n"),
                  as.integer(.w20), as.integer(.oth),
                  as.integer(.w20 - .oth)))
      if (abs(.w20 - .oth) > 21)
        cat("  *** WAVE-20 FIELDWORK IS SHIFTED BY MORE THAN THREE WEEKS,\n",
            "      so the twelve months its reference-period items ask\n",
            "      about is not the window the other waves ask about. The\n",
            "      wave-20 step in the training series now has a THIRD\n",
            "      candidate explanation, and unlike the other two this\n",
            "      one is measured.\n", sep = "")
      else
        cat("  Wave-20 timing is close to the others, so the reference\n",
            "  window is NOT a third explanation for the step.\n", sep = "")
    }
    cat(sprintf(paste("\n  Widest fieldwork span in a wave: %d days. Two",
                      "respondents that far apart\n  answer 'the past 12",
                      "months' about windows overlapping by about %d\n",
                      " of those 12 months.\n"),
                max(.fw$span_days), max(0L, 12L - max(.fw$span_days) %/% 30L)))
    .v21_facts$fieldwork <- list(pct_dated = 100 * .cov / nrow(panel_full),
                                 max_span_days = max(.fw$span_days))
    rm(.md, .w20, .oth)
  }
  rm(.fw, .cov)
}

# ---- THE PARTNER LINK, MEASURED ------------------------------
# partner_id is not perfectly reciprocal: in a few couple-waves only one partner's row
# is in the panel.
if (all(c("person_id", "partner_id", "wave") %in% names(panel_full))) {
  .pl <- panel_full[!is.na(panel_full$partner_id) &
                      panel_full$partner_id != "",
                    c("person_id", "partner_id", "wave")]
  .key  <- paste(.pl$person_id, .pl$wave)
  .back <- paste(.pl$partner_id, .pl$wave)
  .recip <- .back %in% .key
  .v21_facts$partner_link <- list(
    n_with_partner_id = nrow(.pl),
    n_reciprocal      = sum(.recip),
    n_one_sided       = sum(!.recip),
    pct_one_sided     = 100 * mean(!.recip))
  cat(sprintf(paste("\nPartner link. %s person-waves name a partner; %s of",
                    "them (%.2f%%) name\n  someone who does not appear in",
                    "the same wave. A couple-wave is therefore\n  NOT",
                    "always two person-waves, and a design that assumes it",
                    "is will\n  silently drop or double-count those rows.\n"),
              format(nrow(.pl), big.mark = ","),
              format(sum(!.recip), big.mark = ","), 100 * mean(!.recip)))
  rm(.pl, .key, .back, .recip)
}

# .emp is defined here rather than inside the coverage block, because the E6
# consistency block below needs the same mask and two definitions of "employed"
# thirty lines apart is how they come to disagree.
.emp <- if ("employed" %in% names(panel_full))
  !is.na(panel_full$employed) & panel_full$employed == 1 else NULL
if (is.null(.emp))
  cat("\nNOTE: employed is not on the panel, so the training coverage and\n",
      "E6 blocks below are skipped rather than run on an all-NA mask.\n",
      sep = "")

if (!is.null(.emp) &&
    all(c("training_module_asked", "jttpewt_any", "jttpeot_any") %in%
        names(panel_full))) {
  # EVERY COLUMN NAMES ITS BASE.
  cat("\n--- Training module coverage, by wave ---\n")
  cat("  Bases: n_all is every person-wave in the wave, n_emp the\n")
  cat("  employed ones, and n_all - n_emp the rest. Each column below\n")
  cat("  carries its base in its name. Printed as two tables because\n")
  cat("  twelve columns do not fit a console line, written as one CSV.\n\n")
  cat("  WHO WAS ASKED\n")
  cat("  asked_all     % of n_all put the module\n")
  cat("  asked_emp     % of n_emp put the module\n")
  cat("  asked_non     % of the NON-employed put the module. This is the\n")
  cat("                mixing weight: where it is below 100, an\n")
  cat("                unconditional training series is part measured\n")
  cat("                answer and part assumed zero.\n")
  cat("  gap_all       count of n_all never asked, reading jttpewt_any = 0\n")
  cat("  gap_emp       the part of gap_all inside an employed-only\n")
  cat("                estimation sample. asked_emp rounds to 100.0 while\n")
  cat("                this is still non-zero, so read the count, not the\n")
  cat("                percentage.\n\n")
  cat("  WHAT THEY ANSWERED\n")
  cat("  rate_any_emp  paid-time rate over n_emp, coalesced column\n")
  cat("  rate_obs_emp  and gated column. They differ by the gap_emp rows.\n")
  cat("  rate_any_non  the same pair over the NON-employed. rate_obs_non\n")
  cat("  rate_obs_non  is the one that settles whether the structural\n")
  cat("                zero is TRUE or merely ASSUMED: it is measured on\n")
  cat("                the non-employed who WERE asked. rate_any_non is\n")
  cat("                what an unconditional specification actually\n")
  cat("                reads, with the never-asked imputed to zero, so\n")
  cat("                the gap between the two IS the imputation.\n")
  .mc <- do.call(rbind, lapply(sort(unique(panel_full$wave)), function(w) {
    i  <- panel_full$wave == w
    ie <- i & .emp
    io <- i & !.emp
    data.frame(wave = w, n_all = sum(i), n_emp = sum(ie),
               asked_all = round(100 * mean(panel_full$training_module_asked[i]), 1),
               asked_emp = if (sum(ie)) round(100 * mean(panel_full$training_module_asked[ie]), 1) else NA_real_,
               asked_non = if (sum(io)) round(100 * mean(panel_full$training_module_asked[io]), 1) else NA_real_,
               gap_all   = sum(panel_full$training_module_asked[i] == 0L),
               gap_emp   = sum(panel_full$training_module_asked[ie] == 0L),
               rate_any_emp = if (sum(ie)) round(mean(panel_full$jttpewt_any[ie], na.rm = TRUE), 3) else NA_real_,
               rate_obs_emp = if (sum(ie)) round(mean(panel_full$jttpewt_obs[ie], na.rm = TRUE), 3) else NA_real_,
               rate_any_non = if (sum(io)) round(mean(panel_full$jttpewt_any[io], na.rm = TRUE), 3) else NA_real_,
               rate_obs_non = if (sum(io)) round(mean(panel_full$jttpewt_obs[io], na.rm = TRUE), 3) else NA_real_,
               stringsAsFactors = FALSE)
  }))
  cat("\n")
  print(.mc[, c("wave", "n_all", "n_emp", "asked_all", "asked_emp",
                "asked_non", "gap_all", "gap_emp")], row.names = FALSE)
  cat("\n")
  print(.mc[, c("wave", "rate_any_emp", "rate_obs_emp",
                "rate_any_non", "rate_obs_non")], row.names = FALSE)
  write.csv(.mc, .out_path("loader_module_coverage.csv"), row.names = FALSE)
  cat("\n  Written to loader_module_coverage.csv, all twelve columns.\n")
  
  .gap_n <- sum(panel_full$training_module_asked == 0L)
  cat(sprintf(paste0("\n  %s of %s person-waves (%.1f%%) were never put the ",
                     "training module\n  and read as jttpewt_any = 0. Of ",
                     "those, %s are employed person-waves,\n  which is the ",
                     "part that lands inside the estimation sample.\n"),
              format(.gap_n, big.mark = ","),
              format(nrow(panel_full), big.mark = ","),
              100 * mean(panel_full$training_module_asked == 0L),
              format(sum(panel_full$training_module_asked == 0L & .emp),
                     big.mark = ",")))
  # The gate has to bite differently on the employed and the non-employed,
  # or it is not measuring what it claims to. If it does not, the module
  # was put to everyone and the coalesce was harmless.
  .a_emp <- mean(panel_full$training_module_asked[.emp])
  .a_non <- mean(panel_full$training_module_asked[!.emp])
  cat(sprintf("  Module asked: %.1f%% of employed against %.1f%% of non-employed.\n",
              100 * .a_emp, 100 * .a_non))
  if (abs(.a_emp - .a_non) < 0.05) {
    cat("  The two are within five points, so the module is NOT an\n")
    cat("  employment-routed item in this release and the structural zero\n")
    cat("  is small. jttpewt_any and jttpewt_obs will agree closely; say so\n")
    cat("  rather than switching columns for no reason.\n")
  } else {
    cat("  The module IS employment-routed, so the zeros in jttpewt_any\n")
    cat("  carry the extensive margin as well as the training decision.\n")
    cat("  For an EMPLOYED-ONLY design the two column families are the\n")
    cat("  same column up to gap_emp rows, and rate_any_emp against\n")
    cat("  rate_obs_emp above says by how much.\n")
    .r_obs_non <- mean(panel_full$jttpewt_obs[!.emp], na.rm = TRUE)
    .r_any_non <- mean(panel_full$jttpewt_any[!.emp], na.rm = TRUE)
    .n_non_gap <- sum(panel_full$training_module_asked == 0L & !.emp)
    .implied   <- .n_non_gap * .r_obs_non
    cat("  For an UNCONDITIONAL design, DO NOT switch to jttpewt_obs.\n")
    cat("  Dropping the non-employed to NA rebuilds the employed-only\n")
    cat("  sample under another name, which is the comparison the design\n")
    cat("  exists to make. Keep the zero and declare what it is.\n")
    cat(sprintf(paste0("  What it is: %.1f%% of the non-employed were ",
                       "asked, and among\n  those the MEASURED rate is ",
                       "%.3f. The remaining %s are\n  imputed to zero, ",
                       "which the coalesce does silently.\n"),
                100 * .a_non, .r_obs_non,
                format(.n_non_gap, big.mark = ",")))
    if (.r_obs_non > TRAINING_STRUCTURAL_ZERO_MAX) {
      cat(sprintf(paste0("  THE STRUCTURAL ZERO IS NOT A TRUE ZERO. A ",
                         "non-employed person-wave\n  that WAS asked ",
                         "reports paid-time training %.1f%% of the ",
                         "time,\n  so imputing zero to the %s never asked ",
                         "understates them by\n  roughly %s person-waves. ",
                         "rate_any_non reads %.3f against a\n  measured ",
                         "%.3f, and that gap is the imputation, not ",
                         "behaviour.\n"),
                  100 * .r_obs_non, format(.n_non_gap, big.mark = ","),
                  format(round(.implied), big.mark = ","),
                  .r_any_non, .r_obs_non))
      cat("  Declare the direction as well as the existence of the zero.\n")
    } else {
      cat(sprintf(paste0("  The measured rate among the asked non-employed ",
                         "is %.3f, below\n  the %.3f tolerance, so the ",
                         "assumed zero is supported by the\n  measured one ",
                         "and the imputation costs little.\n"),
                  .r_obs_non, TRAINING_STRUCTURAL_ZERO_MAX))
    }
    cat(sprintf(paste0("  Either way the mix is not constant: a mother ",
                       "employed at k = -1 is\n  asked, and she may not be ",
                       "once she is out of work at k = 0, so her\n  outcome ",
                       "can change from an answer to an assumption at the ",
                       "wave the\n  event study reads it. The share asked, ",
                       "%.3f, is over all person-waves\n  out of work. It is ",
                       "not the share among mothers at k = 0, which\n  ",
                       "check_text_numbers.R computes.\n"), .a_non))
    warning(BUILD_TAG, ": the training module is employment-routed (",
            sprintf("%.1f%% vs %.1f%%", 100 * .a_emp, 100 * .a_non),
            "). An unconditional specification on jttpewt_any reads ",
            sprintf("%.1f%%", 100 * .a_non), " measured answers and ",
            sprintf("%.1f%%", 100 * (1 - .a_non)), " imputed zeros among ",
            "the non-employed, and the mix moves with the outcome. ",
            if (.r_obs_non > TRAINING_STRUCTURAL_ZERO_MAX)
              paste0("The imputed zero is WRONG on average: the measured ",
                     "rate among asked non-employed is ",
                     sprintf("%.3f", .r_obs_non), ", so the series is ",
                     "understated by roughly ",
                     format(round(.implied), big.mark = ","),
                     " person-waves. ")
            else
              paste0("The measured rate among asked non-employed is ",
                     sprintf("%.3f", .r_obs_non), ", so the imputation is ",
                     "close to harmless. "),
            "Keep the structural zero, declare it, and do not substitute ",
            "jttpewt_obs, which drops those rows rather than fixing them.",
            call. = FALSE)
  }
  .v21_facts$training_gate <- list(
    n_not_asked = .gap_n,
    n_not_asked_employed = sum(panel_full$training_module_asked == 0L & .emp),
    n_not_asked_nonemployed = sum(panel_full$training_module_asked == 0L & !.emp),
    pct_asked_employed = 100 * .a_emp,
    pct_asked_nonemployed = 100 * .a_non,
    # the measured numbers behind the note below, so a downstream
    # script can re-derive the sentence rather than trust it.
    rate_obs_nonemployed = if (exists(".r_obs_non")) .r_obs_non else NA_real_,
    rate_any_nonemployed = if (exists(".r_any_non")) .r_any_non else NA_real_,
    implied_understatement = if (exists(".implied")) round(.implied) else NA_real_,
    # the sentence that 03a prints about the imputed zero, with the rate
    # measured on this panel.
    structural_zero_note = paste0(
      "jttpewt_any and jttpeot_any read a never-asked person-wave as 0. ",
      "The module is employment-routed, so that zero is IMPUTED for the ",
      format(sum(panel_full$training_module_asked == 0L & !.emp),
             big.mark = ","),
      " non-employed person-waves never asked and MEASURED for the ",
      sprintf("%.1f%%", 100 * .a_non), " who were. Among the latter the ",
      "observed rate is ",
      if (exists(".r_obs_non")) sprintf("%.3f", .r_obs_non) else "not measured",
      ", so the imputation ",
      if (exists(".r_obs_non") && .r_obs_non > TRAINING_STRUCTURAL_ZERO_MAX)
        paste0("understates the non-employed by roughly ",
               format(round(.implied), big.mark = ","), " person-waves. ")
      else "costs little. ",
      "Do not convert the zero to NA: that rebuilds the employed-only ",
      "sample. The mixing proportion moves with employment and therefore ",
      "with event time."))
  rm(.mc, .gap_n, .a_emp, .a_non)
  if (exists(".r_obs_non")) rm(.r_obs_non, .r_any_non, .n_non_gap, .implied)
}

# ---- E6 against the place items -----------------------------
if (!is.null(.emp) &&
    all(c(TRAINING_GATE_RAW, "training_module_asked") %in% names(panel_full)) &&
    length(intersect(TRAINING_PLACE_RAW, names(panel_full)))) {
  cat("\n--- E6 against the place items ---\n")
  .pl_cols <- intersect(TRAINING_PLACE_RAW, names(panel_full))
  if (length(.pl_cols) < length(TRAINING_PLACE_RAW))
    cat("  NOTE: only ", length(.pl_cols), " of the four place items are on\n",
        "  the panel (", paste(.pl_cols, collapse = ", "), "), so the\n",
        "  containment test is weaker than it should be.\n", sep = "")
  
  # Any place-and-time item mentioned. NA-propagating in the sense that
  # a person-wave with no place item answered at all reads FALSE for
  # "mentioned" and is counted separately below rather than pooled with
  # a genuine no.
  .pl_mat  <- as.matrix(as.data.frame(panel_full[, .pl_cols, drop = FALSE]))
  .pl_any  <- rowSums(.pl_mat == 1, na.rm = TRUE) > 0
  .pl_seen <- rowSums(!is.na(.pl_mat)) > 0
  .e6      <- panel_full[[TRAINING_GATE_RAW]]
  
  # The population for the test: the module was put AND E6 was answered.
  .test <- panel_full$training_module_asked == 1L & !is.na(.e6)
  .n_test <- sum(.test)
  
  cat(sprintf("  Population: %s person-waves where the module was put and\n  E6 was answered (%s of %s on the panel).\n",
              format(.n_test, big.mark = ","),
              sprintf("%.1f%%", 100 * .n_test / nrow(panel_full)),
              format(nrow(panel_full), big.mark = ",")))
  
  .xt <- table(E6 = ifelse(.e6[.test] == 1, "E6 yes", "E6 no"),
               place = ifelse(.pl_any[.test], "place mentioned",
                              ifelse(.pl_seen[.test], "no place mentioned",
                                     "no place item answered")))
  cat("\n")
  print(.xt)
  
  # The impossible cell.
  .bad   <- .test & .e6 != 1 & .pl_any
  .n_bad <- sum(.bad)
  .p_bad <- if (.n_test) .n_bad / .n_test else NA_real_
  # The same cell for training in paid time at the workplace, the paper's main
  # outcome.
  .n_bad_pewt <- if ("jttpewt_raw" %in% names(panel_full))
    sum(.test & .e6 != 1 &
          !is.na(panel_full$jttpewt_raw) & panel_full$jttpewt_raw == 1) else NA_integer_
  # The legal off-diagonal, printed so it is not mistaken for the other
  # one. Training reported at the gate and placed nowhere the four items
  # cover is a real answer: a course run by someone other than the
  # employer, or a follow-up left blank.
  .n_gap <- sum(.test & .e6 == 1 & !.pl_any)
  
  cat(sprintf("\n  E6 = no with a place item mentioned: %s (%.3f%% of the\n  population above). Of those, %s mention jttpewt, the column the\n  training designs read.\n",
              format(.n_bad, big.mark = ","), 100 * .p_bad,
              format(.n_bad_pewt, big.mark = ",")))
  cat(sprintf("  E6 = yes with no place item mentioned: %s. This is LEGAL,\n  not a contradiction: training placed outside the four items, or a\n  follow-up left blank. It is the gap between the E6 rate and the\n  place-item rate below.\n",
              format(.n_gap, big.mark = ",")))
  
  if (!is.na(.p_bad) && .p_bad > TRAINING_E6_CONTRADICTION_MAX) {
    warning(BUILD_TAG, ": ", format(.n_bad, big.mark = ","), " person-wave(s), ",
            sprintf("%.2f%%", 100 * .p_bad), " of those asked, answer E6 as ",
            "NO and still mention a place-and-time item. The two cannot ",
            "both be right. Either the == 1 rule is wrong for one of the ",
            "items in this release, or the follow-ups are not gated on E6 ",
            "the way the module documentation says. Read ",
            "loader_training_e6_consistency.csv before trusting either ",
            "column.", call. = FALSE)
  } else {
    cat(sprintf("  Below the %.1f%% tolerance: E6 and the place items are\n  consistent, so the == 1 rule reads the same thing at the gate and\n  at the follow-ups.\n",
                100 * TRAINING_E6_CONTRADICTION_MAX))
  }
  
  # Per-wave, because a coding change confined to one wave averages away
  # over thirteen and this is exactly the shape the mixed-coding stop
  # upstream is built to catch.
  .e6w <- do.call(rbind, lapply(sort(unique(panel_full$wave)), function(w) {
    i  <- panel_full$wave == w & .test
    ie <- panel_full$wave == w & .test & .emp
    io <- panel_full$wave == w & .test & !.emp
    data.frame(wave = w,
               n_asked      = sum(i),
               e6_rate      = if (sum(i)) round(mean(.e6[i] == 1), 3) else NA_real_,
               e6_rate_emp  = if (sum(ie)) round(mean(.e6[ie] == 1), 3) else NA_real_,
               # printed rather than backed out of the other two.
               # The non-employed who WERE asked are the group that
               # settles whether the structural zero is a true zero.
               n_asked_non  = sum(io),
               e6_rate_non  = if (sum(io)) round(mean(.e6[io] == 1), 3) else NA_real_,
               place_rate_emp = if (sum(ie)) round(mean(.pl_any[ie]), 3) else NA_real_,
               contradictions = sum(panel_full$wave == w & .bad),
               stringsAsFactors = FALSE)
  }))
  cat("\n  By wave. e6_rate is over the asked; the _emp columns are over\n")
  cat("  the asked AND employed, which is the base rate_any_emp uses; the\n")
  cat("  _non columns are over the asked AND NOT employed, which is the\n")
  cat("  group the structural-zero question turns on.\n\n")
  print(.e6w, row.names = FALSE)
  write.csv(.e6w, .out_path("loader_training_e6_consistency.csv"), row.names = FALSE)
  
  # The denominator that makes the paid-time rate readable.
  .emp_test <- .test & .emp
  .e6_emp   <- if (sum(.emp_test)) mean(.e6[.emp_test] == 1) else NA_real_
  .pewt_emp <- if (sum(.emp_test) && "jttpewt_any" %in% names(panel_full))
    mean(panel_full$jttpewt_any[.emp_test]) else NA_real_
  .share    <- if (is.na(.e6_emp) || .e6_emp == 0) NA_real_ else .pewt_emp / .e6_emp
  if (is.na(.share)) {
    cat("\n  The employed-and-asked base rate is unavailable, so the\n")
    cat("  paid-time rate has no denominator to be a share of.\n")
  } else {
    cat(sprintf(paste0("\n  Among the employed who were asked: %.1f%% report ",
                       "training of any\n  kind, %.1f%% report it at the ",
                       "place of employment in paid work\n  time. The second ",
                       "is %.0f%% of the first, so the paid-time rate ",
                       "is\n  a SHARE OF TRAINEES and should be reported ",
                       "against this base.\n"),
                100 * .e6_emp, 100 * .pewt_emp, 100 * .share))
  }
  
  if (!is.null(.v21_facts$training_gate)) {
    .v21_facts$training_gate$e6_n_tested       <- .n_test
    .v21_facts$training_gate$e6_rate_employed  <- .e6_emp
    .v21_facts$training_gate$e6_contradictions <- .n_bad
    .v21_facts$training_gate$e6_contradiction_share <- .p_bad
    .v21_facts$training_gate$employer_share_of_trainees <- .share
  }
  rm(.pl_cols, .pl_mat, .pl_any, .pl_seen, .e6, .test, .n_test, .xt,
     .bad, .n_bad, .p_bad, .n_bad_pewt, .n_gap, .e6w, .emp_test,
     .e6_emp, .pewt_emp, .share)
}
rm(.emp)

# ---- Which columns are entrant-only? --------------------------------
# The enrolment test above, run over every column a label prefix nominates.
.et_cols <- intersect(ENTRANT_TEST_COLS, names(panel_full))
if (length(.et_cols) && "entry_wave" %in% names(panel_full)) {
  .z  <- panel_full[panel_full$wave > min(WAVES), , drop = FALSE]
  .ne <- .z$wave == .z$entry_wave
  .et <- do.call(rbind, lapply(.et_cols, function(cl) {
    pn <- round(100 * mean(!is.na(.z[[cl]][.ne])), 1)
    pc <- round(100 * mean(!is.na(.z[[cl]][!.ne])), 1)
    data.frame(column = cl, pct_obs_entrant = pn, pct_obs_continuing = pc,
               ratio = if (pc > 0) round(pn / pc, 1) else Inf,
               stringsAsFactors = FALSE)
  }))
  .et$verdict <- ifelse(
    .et$pct_obs_continuing < ENTRANT_ROUTED_MAX_CONTINUING &
      (is.infinite(.et$ratio) | .et$ratio >= ENTRANT_ROUTED_MIN_RATIO),
    "ENTRANT-ONLY", "not routed")
  cat("\nEntrant routing, measured rather than read off a label prefix\n")
  print(.et, row.names = FALSE, right = FALSE)
  .entrant_only <- .et$column[.et$verdict == "ENTRANT-ONLY"]
  # inheritance, before the fact is recorded, so a parent that
  # inherits is on the list every downstream guard reads.
  .inh <- character(0)
  for (.par in names(COALESCED_PARENTS)) {
    .kids <- intersect(COALESCED_PARENTS[[.par]], .entrant_only)
    if (length(.kids) && !.par %in% .entrant_only) {
      .inh <- c(.inh, .par)
      cat(sprintf(paste("\n  INHERITS ENTRANT ROUTING: %s coalesces %s,",
                        "which %s\n  ENTRANT-ONLY above. Its own ratio",
                        "did not clear the threshold because a\n  mixture",
                        "of routed and unrouted sources sits between the",
                        "two\n  verdicts. It is added to the entrant-only",
                        "list on the STRUCTURE,\n  not on the ratio.\n"),
                  .par, paste(.kids, collapse = ", "),
                  if (length(.kids) == 1L) "is" else "are"))
    }
  }
  if (length(.inh)) {
    cat(sprintf("  Coalesces checked: %d. Inheriting: %s.\n",
                length(COALESCED_PARENTS), paste(.inh, collapse = ", ")))
    cat("  occ_origin_source separates the routes, so a design can use the\n")
    cat("  CPQ pair alone and lose the not-in-paid-work group, or use all\n")
    cat("  three and declare the mixture. It cannot do neither.\n")
    .entrant_only <- sort(unique(c(.entrant_only, .inh)))
  } else if (length(COALESCED_PARENTS)) {
    cat(sprintf(paste("\n  Coalesces checked: %d. None inherits entrant",
                      "routing.\n"), length(COALESCED_PARENTS)))
  }
  rm(.inh)
  .v21_facts$entrant_only_cols <- .entrant_only
  if (length(.entrant_only)) {
    cat("  ENTRANT-ONLY: ", paste(.entrant_only, collapse = ", "), "\n",
        sep = "")
    cat("  These are missing for most of the panel and their counts are\n")
    cat("  entrant counts, not panel counts. The four field flags cannot\n")
    cat("  be repaired by adding the CPQ battery: edqro* carries ASCED\n")
    cat("  LEVELS and no nursing, teaching or trade category, so the\n")
    cat("  fields exist only in the entrant instrument. Use them for a\n")
    cat("  statement about entrants or not at all; 00compat.R stops them\n")
    cat("  entering a specification without that declaration.\n")
    if (any(c("has_nursing_any", "has_teaching_any", "has_trade_any",
              "has_technical_any") %in% .entrant_only) &&
        "education_pathway" %in% names(panel_full)) {
      .enr <- grepl("_(Nursing|Teaching|Trade|Technical)$",
                    as.character(panel_full$education_pathway))
      cat(sprintf(paste0("  education_pathway carries an enriched label on ",
                         "%.2f%% of person-waves;\n  those branches are ",
                         "reachable for entrants only. The generic labels ",
                         "are\n  unaffected and the column as a whole is ",
                         "not entrant-only.\n"),
                  100 * mean(.enr, na.rm = TRUE)))
      rm(.enr)
    }
  }
  rm(.z, .ne, .et, .entrant_only)
}
rm(.et_cols)

# ---- The manifest ---------------------------------------------------
# Written to the console and attached to the saved panels, so a rebuild carries
# its own rules and a downstream script can read them off the data rather than
# from a version of this file it may not have.
RESTRICTIONS <- data.frame(
  restriction = c("firm_size", "education_w24", "entrant_only",
                  "interruption", "superannuation", "wealth",
                  "training_gate", "experience_level",
                  "training_gate_position", "occ_origin_coverage",
                  "income_aggregates", "compensation_base"),
  rule = c(
    sprintf("do not pool across wave %d", FIRM_SIZE_BREAK_WAVE),
    sprintf("wave %d is a break, not a trend", STUDY_ITEM_BREAK_WAVE),
    "NPQ items: entrant counts, not panel counts",
    "use the within-person flow, not the level",
    "household aggregate; no individual comparison",
    sprintf("waves %s only",
            paste(WEALTH_MODULE_WAVES, collapse = "/")),
    "_any imputes a zero where never asked; _obs DROPS those rows",
    "carries the entry-cohort recall vintage; absorb it or share it",
    sprintf(paste("whole training module moves five questions later at",
                  "wave %d (gate E1 -> E6); confounded with 2020"),
            TRAINING_GATE_POSITION_BREAK_WAVE),
    sprintf("job-change route ends at wave %d; coverage halves",
            OCC_ORIGIN_BREAK_WAVE - 1L),
    paste("gross REGULAR vs disposable, one imputed one not, all",
          "positive-only: do not difference or ratio them"),
    paste("wage, wage+sacrifice and wage+sacrifice+non-cash are THREE",
          "outcomes: name which one, and do not mix them across tables")),
  panel_key = c("firm_size_regime", "study_item_regime / educ_trend_comparable",
                "entrant_only_cols attribute",
                "d_olf_years / olf_year / olf_flow_valid",
                "hh_super_balance", "wealth_module_wave",
                "training_module_asked / training_gate_cols attribute",
                "experience_level_cols attribute",
                "training_gate_regime",
                "occ_origin_regime / occ_origin_source",
                "fy_income_gross_regular / fy_income_disposable",
                "weekly_earnings / weekly_earnings_inc_ss / weekly_compensation"),
  stringsAsFactors = FALSE)
cat("\nRestrictions written into this panel:\n")
print(RESTRICTIONS, row.names = FALSE, right = FALSE)
cat("00compat.R holds the guards that enforce them in the stages.\n")


# =====================================================================
# NAME-BASED VARIABLE SELECTION
# =====================================================================
# Using dplyr::select with any_of() for variables that may not exist
# in every release.

analysis_sample <- panel_full %>%
  dplyr::select(
    # === Identifiers & panel structure ===
    person_id, any_of("xwaveid"), wave, year,
    
    # === Demographics ===
    age, age_sq, female, married,
    
    # === Wages (outcome) ===
    ln_hourly_wage, ln_hourly_wage_real,
    hourly_wage_clean, real_hourly_wage, deflator,
    # hours_worked is HILDA's answer. hours_worked_clean drops 0 and values
    # above 100.
    weekly_earnings, hours_worked, hours_worked_clean,
    annual_income, childcare_cost,
    
    # === Earnings ===
    real_weekly_earnings, real_annual_income,
    ihs_weekly_earnings, ihs_annual_income,
    earnings_is_zero, annual_income_is_zero,
    earnings_source_flag, salary_sacrifice,
    
    # === self-employment and total earnings ===
    emptype_raw, is_employee, is_self_employed, any_of("fy_share_employed"),
    any_of("unpaid_leave_days"), is_selfemp_narrow, is_unpaid_family,
    bifhave_raw, had_business_lfy,
    fy_business_income, real_fy_business_income,
    fy_earnings_total, real_fy_earnings_total, ihs_earnings_total,
    earnings_total_is_zero, earnings_total_is_negative,
    earnings_total_includes_business, fy_business_income_nonzero,
    fy_wages, fy_wages_inc_ss,
    hours_worked_main_job, second_job_hours, weekly_annual_gap,
    
    # === Other income ===
    fy_benefits, real_fy_benefits,
    fy_income_disposable, fy_income_gross, fy_income_gross_regular,
    hh_income_disposable, hh_income_gross, real_hh_income_disposable,
    
    # === Education ===
    # educ_years is the person's running maximum; educ_years_ref
    # is the per-wave value it replaced.
    educ_years, educ_years_ref, educ_sq, education_level, education_pathway,
    has_degree, has_postsecondary, has_diploma_plus, has_postgrad,
    has_nursing_any, has_nursing_strict, has_teaching_any, has_business_any,
    has_trade_any, has_technical_any,
    education_data_source,
    
    # === Experience & tenure ===
    experience_years, experience_sq, actual_experience,
    tenure_employer, tenure_occupation,
    
    # === Experience provenance and non-employment history ===
    potential_experience, experience_source, experience_is_proxy,
    experience_ceiling_bound,
    years_since_education, years_unemployed, years_not_in_lf,
    years_npq_total,
    olf_share, unemp_share, employment_share,
    nonemployment_years, history_components, history_residual,
    npq_total_discrepancy, has_interruption, has_olf_spell,
    # Yearly changes within the person. The levels above compare only within a
    # person, because the base stock rests on the recall of each entry cohort.
    entry_wave, entry_cohort, d_wave,
    d_paid_years, d_unemp_years, d_olf_years, d_exposure_years,
    history_flow_sum, olf_year, olf_flow_valid,
    
    # === Employment characteristics ===
    employed, fulltime, parttime, married_num, fulltime_num,
    # fulltime is esdtl_raw == 1, so it is 0 off the employed as
    # well as for part-timers. fulltime_emp is the conditional rate, NA
    # off the employed. fulltime itself is unchanged.
    fulltime_emp,
    any_of("esdtl_raw"),
    in_wage_sample, in_earnings_sample,
    in_age_30_49, in_age_25_52, in_age_21_52,
    casual, permanent,
    public_sector, union_member,
    firm_size, firm_size_raw, firm_size_instrument, firm_size_comparable,
    firm_size_post22,   # three levels, one regime, NA before it
    firm_size_regime,   # the key the guard against pooling across the break reads
    
    # === Job quality ===
    has_holiday_leave, has_sick_leave, leave_none,
    has_standard_hours, has_shift_work, has_irregular_hours,
    underemployed, overemployed,
    precarious_score, precarious_category, precarious_n_components,
    flexibility_any, treatment,
    
    # === Job satisfaction & workplace quality ===
    job_satisfaction, pay_fairness, job_initiative,
    job_security, job_worry_future, job_autonomy,
    looking_for_new_job,
    
    # === Life-satisfaction domains (SCQ 0-10) ===
    losat, losateo, losatfs, losatft, losathl,
    losatlc, losatnl, losatsf, losatyh,
    
    # === Occupation & industry ===
    occupation_major, occupation_major_code,
    industry_major, industry_major_code,
    
    # === Training ===
    # Named rather than wrapped in any_of(), so that a missing column is an error.
    any_training, total_training_hours, total_training_hours_z,
    promotion_training, maintenance_training,
    training_aim_getstarted, training_aim_maintain, training_aim_safety,
    # 1 where a trainee answered don't know or refused to the aim
    # battery. Those trainees are NA on all six aim items.
    training_aim_nonresponse,
    # gate, wide variants and unconditional twins. The _z pair is
    # what an event study should use; the ungated pair is kept so a design
    # that wants to condition on training still can, but it must say so.
    aim_battery_asked,
    promotion_training_wide, maintenance_training_wide,
    promotion_training_z, maintenance_training_z,
    promotion_training_wide_z, maintenance_training_wide_z,
    training_aim_current_z, training_aim_general_z,
    total_training_days, avg_training_hours, total_courses,
    # the gated twins. Use these, not the pair above, for any
    # design that runs on everyone asked rather than on trainees alone.
    total_training_days_z, total_courses_z,
    training_own_time, training_paid_time,
    jttpewt_any, jttpeot_any,   # place-of-employment-only indicators
    # the gate and the NA-propagating twins. The _any pair above
    # is unchanged and still reads a never-asked person-wave as a zero;
    # the _obs pair is NA there. Pair a rate only with another rate on
    # the same side of that choice.
    training_module_asked, training_any_reported,
    jttpewt_obs, jttpeot_obs,
    any_of(c("jttopot_raw", "jttopwt_raw")),   # other-place items, for a measured O4
    training_own_time_obs, training_paid_time_obs,
    any_of(c("chance_leave_job", "chance_lose_job", "chance_find_job")),
    
    # === Networking / social capital ===
    any_of(c("club_member", "social_freq", "social_freq_01",
             "high_social", "networking_index")),
    
    # === Children & care (time-varying) ===
    num_dependent_children, num_children_under15,
    num_children_0to4, num_children_5to9, num_children_10to14,
    num_children_15to24,
    has_young_children, active_caregiver, is_mother, is_father,
    housework_hours, care_intensity,
    hours_lshrcar, hours_lshrchd,
    care_own_children_hours, care_other_hours, total_unpaid_hours,
    total_unpaid_hours_raw, total_unpaid_hours_capped,
    commute_hours, volunteer_hours, errands_hours, outdoor_tasks_hours,
    # hh_super_balance, not super_balance. hwsupei is a household
    # aggregate and supports no individual comparison.
    hh_super_balance, hh_net_worth, hh_net_worth_pos, hh_net_worth_neg,
    in_wealth_module, wealth_module_wave,
    
    # === Non-resident children ===
    has_nonresident_children_under18, has_any_nonresident_children,
    
    # === Fertility history (absorbing) ===
    total_children_ever_had,
    num_own_resident_children, num_own_nonresident_children, total_own_children,
    # The same count with a missing part read as zero.
    total_own_children_narm0,
    age_youngest_own_child, total_children_died,
    num_step_foster_grand,
    
    # Own children by age group
    own_res_children_0to4, own_res_children_5to14,
    own_res_children_15to24, own_res_children_25plus,
    own_nonres_children_0to4, own_nonres_children_5to14,
    own_nonres_children_15to24, own_nonres_children_25plus,
    
    # Child ages (for age at first birth)
    age_resident_child_1, age_resident_child_2, age_resident_child_3,
    age_nonresident_child_1, age_nonresident_child_2,
    
    # === Absorbing parenthood indicators ===
    # Absorbing means never switching back. It does NOT mean constant within
    # person: these are the status AT a wave, and a mother's pre-birth waves
    # are correctly 0 here. ever_parent counts own children only;
    # ever_parent_ref also counts household children under 15.
    ever_parent, ever_parent_ref, ever_mother, ever_father,
    motherhood_status, fatherhood_status,
    approx_age_at_first_birth, age_oldest_child,
    
    # === Lifetime parenthood indicators ===
    # The same facts as properties OF a person. Use these for any
    # cross-section, group mean or comparison group meant to exclude the
    # treated; use the pair above for anything indexed by event time. The
    # crosstab printed upstream gives the size of the difference.
    ever_parent_life, ever_mother_life, ever_father_life,
    motherhood_status_life, fatherhood_status_life,
    
    # === Group classifications ===
    group_ever, group_current, group_3way_women,
    group_ever_life, group_4way_women_life,
    
    # === Parenting attitudes ===
    parenting_resp, parenting_hard, parenting_tired,
    parenting_trapped, parenting_fairshare,
    
    # === Pregnancy (fertility module waves only) ===
    currently_pregnant, partner_pregnant, self_or_partner_pregnant,
    expected_birth_month, expected_birth_year,
    
    # === Life events (all waves) ===
    event_pregnancy, event_child,
    event_married, event_separated,
    event_job_change, event_fired, event_moved,
    had_pregnancy_this_wave, had_child_this_wave,
    got_married_this_wave,
    separated_this_wave, changed_job_this_wave,
    
    # === event dating within the 12-month reference window ===
    birth_q1, birth_q2, birth_q3, birth_q4, birth_q_declined,
    birth_quarter, birth_quarter_multi,
    preg_q1, preg_q2, preg_q3, preg_q4, preg_q_declined,
    preg_quarter, preg_quarter_multi,
    # the strict "reported and carries no quarter" indicators. Use
    # these for event dating, not the NA-box flags above.
    birth_undated, birth_q_declined_dated, birth_q_n_set,
    preg_undated,  preg_q_declined_dated,  preg_q_n_set,
    # *_quarter_event is the reporter-restricted quarter and is the
    # one event-time code must read. *_quarter_orphan flags the dated
    # person-waves that never reported the event.
    birth_quarter_event, birth_quarter_orphan,
    preg_quarter_event,  preg_quarter_orphan,
    any_of("post_birth_window_share"),
    
    # === Leave and study ===
    nlf_reason_code, nlf_reason_maternity,
    enrolled_in_course, full_time_student,
    # NA at wave 24, where both study items change instrument.
    enrolled_in_course_comparable, full_time_student_comparable,
    # 0/1 indicators. The two above them are raw 1/2 codes.
    enrolled_in_course_yes, full_time_student_yes,
    study_item_regime, educ_trend_comparable,
    training_gate_regime, occ_origin_regime,
    training_self_funded, training_self_funded_z,
    training_aim_general, training_aim_current,
    training_aim_future,
    occupation_2digit, occupation_status_score,
    # the origin of a move, plus which questionnaire answered.
    occ2_origin, occstat_origin, occ_origin_source, occstat_change,
    occ2_origin_unemp, occ2_origin_nonemp, occ2_origin_jobchange,
    occstat_origin_unemp, occstat_origin_nonemp, occstat_origin_jobchange,
    # paid parental leave.
    ppl_in_wages, ppl_in_fy_income,
    ppl_entitled_mat, ppl_entitled_pat,
    ppl_received_cur, ppl_received_fy,
    ppl_amount_cur, ppl_weeks_cur, ppl_amount_fy, ppl_weeks_fy,
    ppl_howanswered_fy,
    weekly_earnings_inc_ss, salary_sacrificed_weekly,
    wage_imputed, wage_ss_imputed, fy_wage_imputed,
    # employer non-cash benefits.
    noncash_benefits_weekly, noncash_benefits_weekly_preimp, noncash_imputed,
    noncash_other_jobs_weekly, noncash_other_jobs_weekly_preimp,
    noncash_other_imputed, noncash_total_weekly,
    noncash_any_value, noncash_any, noncash_share_of_comp,
    # the gate and its twins. A design on the LEVEL of non-cash
    # benefits should use the _z family; the ungated columns mix a
    # measured zero with a DV zero assigned to the non-employed.
    noncash_module_asked,
    noncash_benefits_weekly_z, noncash_total_weekly_z, noncash_any_value_z,
    weekly_compensation, real_weekly_compensation,
    real_noncash_benefits_weekly,
    hourly_compensation_clean, real_hourly_compensation,
    ln_hourly_compensation_real,
    employer_childcare_weekly, employer_childcare,
    interview_date, interview_year, interview_month, interview_doy,
    ref_window_start,
    paid_nonannual_leave_days,
    
    # === Other parent / partner ===
    other_parent_employment, living_with_partner_last,
    any_of(c("household_id", "partner_id")),
    
    # === Parental background ===
    mother_educ_years, father_educ_years,
    
    # === Geography & weights ===
    state, analysis_weight, population_weight, longitudinal_weight,
    
    # === Derived interactions ===
    educ_centered, educ_centered_sq,
    educ_female, educ_mother, educ_treatment, educ_precarious,
    educ_ever_mother, educ_ever_father,
    
    # === Period ===
    period
  )


# 
# Fix education_level to have unique categories
analysis_sample <- analysis_sample %>%
  mutate(
    education_level = case_when(
      educ_years >= 19.5 ~ "Doctorate",
      educ_years >= 18 & educ_years < 19.5 ~ "Masters",
      educ_years >= 17 & educ_years < 18 ~ "Graduate_Diploma_Certificate",
      educ_years >= 16.5 & educ_years < 17 ~ "Bachelor_Honours",
      educ_years >= 16 & educ_years < 16.5 ~ "Bachelor",
      educ_years >= 15 & educ_years < 16 ~ "Advanced_Diploma",
      educ_years >= 14.5 & educ_years < 15 ~ "Diploma",
      educ_years >= 14 & educ_years < 14.5 ~ "Diploma_Other",  # Or "Registered_Nurse" if that's what it represents
      educ_years >= 13.5 & educ_years < 14 ~ "Certificate_IV",
      educ_years >= 13 & educ_years < 13.5 ~ "Certificate_III",
      educ_years >= 12.5 & educ_years < 13 ~ "Certificate_II",
      educ_years == 12 ~ "Year_12",                # MUST precede the Cert_I band:
      educ_years > 12 & educ_years < 12.5 ~ "Certificate_I",  # first-match would
      # otherwise swallow all 12s
      educ_years == 11 ~ "Year_11",
      educ_years == 10 ~ "Year_10",
      educ_years == 9 ~ "Year_9",
      educ_years == 8 ~ "Year_8",
      educ_years == 7 ~ "Year_7",
      educ_years == 6 ~ "Primary_Complete",
      educ_years == 5 ~ "Primary_Incomplete",
      TRUE ~ "Other"
    )
  )

# Verify no duplicates
check_duplicates <- analysis_sample %>%
  group_by(education_level) %>%
  summarise(
    mean_years = mean(educ_years),
    min_years = min(educ_years),
    max_years = max(educ_years),
    n = n()
  ) %>%
  arrange(desc(mean_years))

print(check_duplicates)


education_order <- c(
  "Other",
  "Primary_Incomplete", "Primary_Complete",
  "Year_7", "Year_8", "Year_9",
  "Year_10", "Year_11", "Year_12",
  "Certificate_I", "Certificate_II", "Certificate_III", "Certificate_IV",
  "Diploma_Other", "Diploma", "Advanced_Diploma",
  "Bachelor", "Bachelor_Honours",
  "Graduate_Diploma_Certificate", "Masters", "Doctorate"
)
# guard: every produced category must be a level, or factor() silently NAs it
stopifnot(all(unique(analysis_sample$education_level) %in% education_order))

analysis_sample$education_level <- factor(
  analysis_sample$education_level,
  levels = education_order,
  ordered = TRUE
)

education_pathway_order <- c(
  "Primary_Incomplete", "Primary_Complete", "Year_7", "Year_8", "Year_9",
  "Below_Year_10", "Year_10", "Year_11", "Year_12",
  "Certificate_I", "Certificate_II",
  "Cert_III_Trade", "Cert_III_Technical", "Cert_III_Nursing", "Certificate_III",
  "Cert_IV_Trade", "Cert_IV_Technical", "Cert_IV_Nursing", "Certificate_IV",
  "Primary_Teaching_Cert", "Registered_Nurse",   # 14 years; the diplomas are 14.5
  "Diploma_Trade", "Diploma_Technical", "Diploma_Business",
  "Diploma_Teaching", "Diploma_Nursing", "Diploma",
  "Secondary_Teaching_Cert", "AdvDiploma_Trade", "AdvDiploma_Technical",
  "AdvDiploma_Teaching", "AdvDiploma_Nursing", "Advanced_Diploma",
  "Bachelor_General", "Bachelor_Business", "Bachelor_Nursing", "Bachelor_Teaching",
  "Bachelor_Honours_General", "Bachelor_Honours_Business",
  "Bachelor_Honours_Nursing", "Bachelor_Honours_Teaching",
  "GradDipCert_General", "GradDipCert_Business",
  "GradDipCert_Nursing", "GradDipCert_Teaching",
  "Masters_General", "Masters_Business", "Masters_Nursing", "Masters_Teaching",
  "Doctorate_General", "Doctorate_Business", "Doctorate_Nursing", "Doctorate_Teaching"
)
# Every other label must be a level. These two are not: they mean that the
# education is unknown, so they become missing.
.path_new <- setdiff(unique(stats::na.omit(as.character(analysis_sample$education_pathway))),
                     c(education_pathway_order, "No_Education_Data", "Other"))
if (length(.path_new))
  stop(BUILD_TAG, ": education_pathway has label(s) without a level: ",
       paste(.path_new, collapse = ", "), call. = FALSE)
rm(.path_new)


analysis_sample$education_pathway <- factor(
  analysis_sample$education_pathway,
  levels = education_pathway_order,
  ordered = TRUE
)

# =====================================================================
# WRITE ALL ANALYSIS DATASETS (single source of truth)
# =====================================================================
stopifnot(min(analysis_sample$wave) <= 12, max(analysis_sample$wave) >= 24)

# the build tag and the restriction manifest travel WITH the panel.
if (".jbcasab_num" %in% names(analysis_sample))
  analysis_sample$.jbcasab_num <- NULL

# THE AIM FAMILY, DECLARED, so a downstream script can check what
# it is getting rather than discover an absence as an all-NA column.
attr(analysis_sample, "training_aim_cols") <- list(
  items      = c("training_aim_future", "training_aim_current",
                 "training_aim_general", "training_aim_getstarted",
                 "training_aim_maintain", "training_aim_safety"),
  indices    = c("promotion_training", "maintenance_training",
                 "promotion_training_wide", "maintenance_training_wide"),
  gated      = c("promotion_training_z", "maintenance_training_z",
                 "promotion_training_wide_z", "maintenance_training_wide_z",
                 "training_aim_current_z", "training_aim_general_z"),
  gate       = "aim_battery_asked",
  nonresponse = "training_aim_nonresponse",
  not_an_aim = c("training_self_funded", "training_self_funded_z"),
  mapping    = c(promotion = "jttrpfj", promotion_wide = "jttrpfj|jttrhgs",
                 maintenance = "jttrmps", maintenance_wide = "jttrmps|jttrhsc"),
  note       = paste("Ungated columns are observed only where the person",
                     "trained and CONDITION ON THE OUTCOME. Use the _z",
                     "family for event studies. jttrisc and jttrdsg are in",
                     "neither index. training_self_funded is the cost item,",
                     "and training_self_funded_z is its gated twin: use the",
                     "_z form for a level or event-time claim about who met",
                     "the fees, and the ungated form only for a composition",
                     "share among trainees. jttrcst is the ONLY item in the",
                     "module that speaks to fees; jttpewt and jttpeot",
                     "separate training by place and time, not by payer.",
                     "From v21.48 a trainee who answered don't know or",
                     "refused to the battery (training_aim_nonresponse = 1)",
                     "is NA on all six aim items, not zero."))
stopifnot(all(c(attr(analysis_sample, "training_aim_cols")$indices,
                attr(analysis_sample, "training_aim_cols")$gated,
                attr(analysis_sample, "training_aim_cols")$gate,
                attr(analysis_sample, "training_aim_cols")$nonresponse)
              %in% names(analysis_sample)))

# the precarious scratch column is working state.
if (".prec_n" %in% names(analysis_sample)) analysis_sample$.prec_n <- NULL

# THE THREE PAY MEASURES, DECLARED: each adds one component to the one before.
attr(analysis_sample, "compensation_cols") <- list(
  published = "weekly_earnings",
  rungs     = c("weekly_earnings", "weekly_earnings_inc_ss",
                "weekly_compensation"),
  hourly    = c("ln_hourly_wage_real", "ln_hourly_compensation_real"),
  components = c(sacrifice = "salary_sacrificed_weekly",
                 noncash   = "noncash_total_weekly",
                 business  = "fy_business_income"),
  noncash_parts = c("noncash_benefits_weekly",
                    "noncash_other_jobs_weekly"),
  imputation = c("wage_imputed", "wage_ss_imputed", "noncash_imputed",
                 "noncash_other_imputed"),
  base_note = paste("weekly_earnings and weekly_earnings_inc_ss are ALL",
                    "JOBS (wscei/wsces). noncash_benefits_weekly is the",
                    "MAIN JOB (nbcmi); noncash_total_weekly adds the",
                    "other-jobs part (nbcoi) so the total sits on the",
                    "all-jobs base. Business income is ANNUAL and is not",
                    "in weekly_compensation."),
  note = paste("weekly_earnings is the published outcome and is",
               "unchanged. hourly_compensation_clean uses the SAME $10",
               "and $500 bounds as hourly_wage_clean, so any gap between",
               "the two ln series is the benefits and not a different",
               "top code. The samples are not identical; condition on",
               "both being observed for a like-for-like comparison."))
stopifnot(all(c(attr(analysis_sample, "compensation_cols")$rungs,
                attr(analysis_sample, "compensation_cols")$hourly)
              %in% names(analysis_sample)))

attr(analysis_sample, "build_tag")      <- BUILD_TAG
attr(analysis_sample, "restrictions")   <- RESTRICTIONS
# the measured verdict, so the compat guard reads what this build
# found rather than holding its own copy of the list.
attr(analysis_sample, "entrant_only_cols") <- .v21_facts$entrant_only_cols
# Two declarations a loader can make and cannot enforce.
#
# training_gate_cols names the pair that reads a never-asked person-wave
# as a zero, so that 00compat.R can ask a script to declare how it uses them.
attr(analysis_sample, "training_gate_cols") <-
  c("jttpewt_any", "jttpeot_any", "training_own_time", "training_paid_time")
# what the checks on the training items measured on this panel, with the sentence
# that 03a prints about the imputed zero.
attr(analysis_sample, "training_gate_facts") <- .v21_facts$training_gate
# experience_level_cols names every column carrying the ehtjb retrospect, which
# shows a steep entry-cohort gradient: mothers 1.72 years in the 2019 intake
# against 4.93 in the original one, part age composition and part recall
# vintage.
attr(analysis_sample, "experience_level_cols") <- c(
  "experience_years", "actual_experience", "years_since_education",
  "years_not_in_lf", "years_unemployed", "nonemployment_years")
attr(analysis_sample, "restriction_constants") <- list(
  firm_size_break_wave  = FIRM_SIZE_BREAK_WAVE,
  study_item_break_wave = STUDY_ITEM_BREAK_WAVE,
  wealth_module_waves   = WEALTH_MODULE_WAVES,
  olf_level_comparable  = OLF_LEVEL_COMPARABLE,
  super_is_household    = SUPER_IS_HOUSEHOLD)

# The panel that every stage reads.
.pan_out <- .out_path("hilda_panel_data_W12_W24_slim.rds")
saveRDS(analysis_sample, .pan_out)
cat(sprintf("Saved hilda_panel_data_W12_W24_slim.rds: %s rows (waves %d-%d)\n",
            format(nrow(analysis_sample), big.mark = ","),
            min(analysis_sample$wave), max(analysis_sample$wave)))
cat("  to ", normalizePath(.pan_out, winslash = "/", mustWork = FALSE), "\n", sep = "")
cat("  .out_path resolved through ",
    if (exists("PROJ_ROOT", envir = globalenv())) "PROJ_ROOT" else "getwd()",
    "\n", sep = "")

# =====================================================================
# PANEL FINGERPRINT, AND THE DIFF AGAINST THE PREVIOUS BUILD
.fp_one <- function(x) tryCatch({
  if (is.numeric(x))
    c(n_missing = sum(is.na(x)), summary_stat = sum(as.numeric(x), na.rm = TRUE))
  else if (is.logical(x))
    c(n_missing = sum(is.na(x)), summary_stat = sum(x, na.rm = TRUE))
  else
    c(n_missing = sum(is.na(x)), summary_stat = length(unique(x[!is.na(x)])))
}, error = function(e) c(n_missing = NA_real_, summary_stat = NA_real_))
.fp <- data.frame(
  column = names(analysis_sample),
  do.call(rbind, lapply(analysis_sample, .fp_one)),
  row.names = NULL, stringsAsFactors = FALSE)
.fp$summary_stat <- signif(.fp$summary_stat, 12)

.fp_head <- data.frame(
  key = c("build_tag", "checkpoint_version", "force_reextract",
          "waves_extracted", "waves_cached", "rows", "persons",
          "wave_min", "wave_max", "n_columns", "ever_parent_1"),
  value = c(BUILD_TAG,
            as.character(.v21_facts$checkpoint_version),
            as.character(.v21_facts$force_reextract),
            paste(.v21_facts$waves_processed, collapse = "|"),
            paste(.v21_facts$waves_cached, collapse = "|"),
            nrow(analysis_sample),
            length(unique(analysis_sample$person_id)),
            min(analysis_sample$wave), max(analysis_sample$wave),
            ncol(analysis_sample),
            sum(analysis_sample$ever_parent == 1, na.rm = TRUE)),
  stringsAsFactors = FALSE)
cat("\n--- Panel fingerprint ---\n")
print(.fp_head, row.names = FALSE)

.fp_path <- .out_path("panel_fingerprint.csv")
if (!file.exists(.fp_path)) {
  cat("  No earlier build here, so there is nothing to compare.\n")
} else {
  # A relative tolerance, because a sum over 134,000 rows carries rounding noise.
  .m <- merge(utils::read.csv(.fp_path, stringsAsFactors = FALSE), .fp, by = "column",
              all = TRUE, suffixes = c("_prev", "_now"))
  .gone  <- .m$column[is.na(.m$summary_stat_now)]
  .new   <- .m$column[is.na(.m$summary_stat_prev)]
  .both  <- .m[!is.na(.m$summary_stat_now) & !is.na(.m$summary_stat_prev), ]
  .moved <- .both[.both$n_missing_prev != .both$n_missing_now |
                    abs(.both$summary_stat_prev - .both$summary_stat_now) >
                      1e-9 * pmax(1, abs(.both$summary_stat_prev)), ]
  cat(sprintf("  Against the previous fingerprint: %d column(s) dropped, %d added,\n  %d changed of %d compared.\n",
              length(.gone), length(.new), nrow(.moved), nrow(.both)))
  if (length(.gone)) cat("    dropped: ", paste(utils::head(.gone, 20), collapse = ", "), "\n", sep = "")
  if (length(.new))  cat("    added:   ", paste(utils::head(.new, 20), collapse = ", "), "\n", sep = "")
  if (nrow(.moved))
    print(utils::head(.moved[, c("column", "n_missing_prev", "n_missing_now",
                                 "summary_stat_prev", "summary_stat_now")], 30), row.names = FALSE)
  if (length(.gone) + length(.new) + nrow(.moved))
    cat("  *** The panel has changed, so every stage has to run again.\n")
  rm(.m, .gone, .new, .both, .moved)
}
utils::write.csv(.fp, .fp_path, row.names = FALSE)
utils::write.csv(.fp_head, .out_path("panel_fingerprint_header.csv"),
                 row.names = FALSE)
cat("  fingerprint written to ", .fp_path, "\n", sep = "")
rm(.fp_one, .fp, .fp_head, .fp_path)

# Will the next stage find the panel?
.pan_seen <- unique(normalizePath(file.path(
  c(if (exists("DIR_DATA")) DIR_DATA, if (exists("PROJ_ROOT")) PROJ_ROOT, "."),
  "hilda_panel_data_W12_W24_slim.rds"), winslash = "/", mustWork = FALSE))
if (!normalizePath(.pan_out, winslash = "/", mustWork = FALSE) %in% .pan_seen) {
  cat("  *** THIS IS NOT WHERE THE CONTRACT LOOKS. TD_FRAME_FILES searches\n")
  for (.q in .pan_seen) cat("      ", .q, "\n", sep = "")
  cat("      A script in this session will still work, because the panel is\n",
      "      in memory. A separate process will read whatever is at those\n",
      "      paths, which is an older build. Copy the file across, or rerun\n",
      "      with the working directory at the contract's root.\n", sep = "")
  rm(.q)
} else {
  cat("  this is one of the paths TD_FRAME_FILES searches, so a separate\n",
      "  process will resolve it.\n", sep = "")
}
rm(.pan_out, .pan_seen)

# =====================================================================
# THE LAST CHECKS: the columns that the stages use, and the age window.
cat(sprintf("\nAge range in panel: %d-%d (expected %d-%d)\n",
            min(analysis_sample$age, na.rm = TRUE),
            max(analysis_sample$age, na.rm = TRUE), AGE_MIN, AGE_MAX))
.used <- c("person_id", "partner_id", "wave", "female", "age", "educ_years", "state", "analysis_weight",
           "ever_parent", "group_ever_life", "had_child_this_wave", "had_pregnancy_this_wave",
           "birth_quarter", "post_birth_window_share", "total_own_children",
           "employed", "fulltime", "fulltime_num", "hours_worked_clean", "underemployed",
           "public_sector", "union_member", "tenure_employer", "event_job_change",
           "is_self_employed", "fy_business_income_nonzero", "fy_wages", "real_annual_income",
           "hourly_wage_clean", "ln_hourly_wage_real", "fy_share_employed",
           "nlf_reason_maternity", "paid_nonannual_leave_days", "unpaid_leave_days",
           "chance_find_job", "chance_leave_job", "chance_lose_job", "full_time_student_yes",
           "training_module_asked", "training_any_reported", "any_training", "jttpewt_any",
           "jttpeot_any", "jttpewt_obs", "jttpeot_obs", "jttopot_raw", "training_paid_time",
           "training_own_time", "training_self_funded", "training_self_funded_z",
           "total_courses_z", "total_training_hours_z", "total_training_days_z")
.lost <- setdiff(.used, names(analysis_sample))
if (length(.lost))
  stop(BUILD_TAG, ": the panel lacks column(s) that the stages use: ",
       paste(.lost, collapse = ", "), call. = FALSE)
cat("  Every column that the stages need is on the panel (", length(.used), " checked).\n", sep = "")
rm(.used, .lost)

# =====================================================================
# INVALIDATE THE HANDOFF REGISTRY 
# This run just replaced the panel, so handoff/frame.rds holds a frame built
# from data that no longer exists.
.ld_handoff <- file.path("handoff", "frame.rds")
if (file.exists(.ld_handoff)) {
  if (isTRUE(file.remove(.ld_handoff)))
    cat("\nhandoff/frame.rds deleted: the panel was rebuilt, so the cached\n",
        "frame is stale. The next script resolves fresh.\n", sep = "")
  else
    cat("\n*** COULD NOT DELETE handoff/frame.rds. Delete it by hand before\n",
        "    running anything downstream.\n", sep = "")
} else {
  cat("\nhandoff/frame.rds absent; nothing to invalidate.\n")
}
rm(.ld_handoff)

# The re-entrancy flag is cleared here and not in .ld_close(), because a
# run that stops early should keep the flag set only until the session
# unwinds, and .ld_close() is also reached by the finalizer.
assign(".LD_RUNNING", FALSE, envir = globalenv())
.ld_close("completed")
