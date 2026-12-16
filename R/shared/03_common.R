# =====================================================================
# 03_common.R: the prelude that 03a, 03b and 03c share. It loads the contract
# and the guards, builds the event roster (ev), and defines the ledger helpers
# report() and report_manual().
# =====================================================================

# ---- contract -------------------------------------------------------
# Namespace protection and the shared helpers (mde, gap, POWER, ALPHA) moved to
# 00_contract.R.
.TD_NEEDS <- c("td_frame", "td_log_open", "td_log_close", "td_check_seals",
               "td_put", "td_get", "td_has", "mde", "gap")
.td_missing <- .TD_NEEDS[!vapply(.TD_NEEDS, exists, logical(1),
                                 mode = "function")]
if (length(.td_missing) || !exists("POWER") || !exists("ALPHA")) {
  if (!file.exists("00_contract.R"))
    stop("00_contract.R not found. It defines the dplyr aliases, mde(), ",
         "gap(), the handoff registry and td_frame(). Nothing below is ",
         "safe without it.", call. = FALSE)
  source("00_contract.R")
}
.td_still <- .TD_NEEDS[!vapply(.TD_NEEDS, exists, logical(1),
                               mode = "function")]
if (length(.td_still) || !exists("POWER") || !exists("ALPHA"))
  stop("00_contract.R was loaded but does not provide: ",
       paste(c(.td_still, setdiff(c("POWER", "ALPHA"),
                                  ls(envir = globalenv()))),
             collapse = ", "),
       ". A partially-loaded contract fails far from here.", call. = FALSE)
rm(.td_missing, .td_still)
# Logging is in 03_logging.R, which each module sources.
if (!exists(".t_owns_sink"))
  stop("03_common.R expects 03_logging.R to have run first. Source a ",
       "module (03a, 03b or 03c) rather than this file directly.",
       call. = FALSE)


suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(fixest)
})

# ---------------------------------------------------------------------
# PATHS come from the contract.
if (!exists("PROJ_ROOT"))
  stop("00_contract.R has not been loaded, or is the pre-v25 version ",
       "without PROJ_ROOT.\n  This module no longer resolves its own ",
       "paths; the contract owns them.\n  Source the patched ",
       "00_contract.R first.", call. = FALSE)

data_dir   <- if (exists("data_dir")) data_dir else DIR_DATA
OUTDIR     <- DIR_DESIGNS
PANEL_FILE <- "hilda_panel_data_W12_W24_slim.rds"

find_file <- function(fname, dirs) {
  cand <- unique(file.path(dirs, fname))
  hit  <- cand[file.exists(cand)]
  if (!length(hit)) {
    cat("\n*** PANEL NOT FOUND ***\n")
    cat("  file wanted:", fname, "\n  looked in:\n")
    for (d in unique(dirs))
      cat("   ", d, if (dir.exists(d)) "" else "[dir does not exist]", "\n")
    cat("  working dir:", getwd(), "\n")
    for (d in unique(dirs)[dir.exists(unique(dirs))]) {
      rds <- list.files(d, pattern = "\\.rds$")
      if (length(rds)) {
        cat("  .rds files in", d, ":\n"); print(utils::head(rds, 20))
      }
    }
    stop("Set HILDA_ROOT so the contract resolves PROJ_ROOT correctly, or run the loader so the slim panel exists under data/.",
         call. = FALSE)
  }
  if (length(hit) > 1) hit <- hit[which.max(file.mtime(hit))]
  hit[1]
}
PANEL <- find_file(PANEL_FILE, c(DIR_DATA, PROJ_ROOT, getwd()))

# ---------------------------------------------------------------------
# CONFIGURATION
# The event window starts at K_LO = -8, matching the figures.
K_LO <- if (exists("K_LO_OVERRIDE")) as.integer(K_LO_OVERRIDE) else -8L
K_HI <- if (exists("K_HI_OVERRIDE")) as.integer(K_HI_OVERRIDE) else  8L
cat(sprintf("  descriptive event window: k = %d to %d%s\n", K_LO, K_HI,
            if (exists("K_LO_OVERRIDE") || exists("K_HI_OVERRIDE"))
              "   (OVERRIDDEN by the caller)" else ""))
POWER   <- 0.80
ALPHA   <- 0.05
# BLIND withholds point estimates: this module is a design audit, not an
# estimator. Set BLIND <- FALSE before sourcing to see them.
if (!exists("BLIND")) BLIND <- TRUE   # withhold point estimates; SEs and MDEs always shown
MIN_N   <- 100L     # a cell below this is reported as a count, not a point

# The one exception to BLIND, and the rule it runs under, both fixed
# before any number is seen (R1). If the shifted clock is larger than the
# natural clock by more than this fraction, the twelve-month reference
# window is doing enough work that the interview month has to be
# extracted; if not, the concern is closed and Block H is unnecessary.
RELEASE_CLOCK   <- TRUE
SHIFT_MATERIAL  <- 0.15

# Manuscript quantities, printed as benchmarks only.
# The introduction once gave a third panel size, 116,729 person-waves across
# 18,203 individuals, which matched neither pair below. It now quotes the
# estimation sample, so that pair and the fingerprint line that reported it
# are gone.
MS_ROWS      <- 134131   # manuscript, Data section: the EXTRACT, pre-screen
MS_PERSONS   <- 20205    # manuscript, Data section
# The estimation sample's row and person counts, for the fingerprint.
MS_ROWS_SCREENED    <- 129544
MS_PERSONS_SCREENED <- 19661
MS_SCREEN_ON        <- isTRUE(get0("TD_SCREEN_ON", ifnotfound = FALSE))
MS_ROWS_EST     <- if (MS_SCREEN_ON) MS_ROWS_SCREENED    else MS_ROWS
MS_PERSONS_EST  <- if (MS_SCREEN_ON) MS_PERSONS_SCREENED else MS_PERSONS
# THE HEADLINE IS READ, NOT TYPED.
.ms_registered <- function(key, part = "MASTER_training_y__ledger.csv") {
  d <- if (exists("PN_DIR")) PN_DIR else
    file.path(if (exists("PROJ_ROOT")) PROJ_ROOT else getwd(), "output", "numbers")
  f <- file.path(d, part)
  r <- if (file.exists(f)) tryCatch(utils::read.csv(f, stringsAsFactors = FALSE),
                                    error = function(e) NULL)
  v <- if (is.data.frame(r) && all(c("key", "value") %in% names(r)))
    suppressWarnings(as.numeric(r$value[r$key == key]))
  if (length(v) == 1L && is.finite(v)) v else NA_real_
}
MS_HEADLINE <- .ms_registered("ledger.T1_attached.est")   # T1_attached, as the paper prints it

# T8, the DML swap. Published Panel A of the Mincer-gap table, pooled:
# his +1.193%, hers +1.453%, gap -0.260%, p = 0.016; within-couple gap
# -0.072%, p = 0.675. Sample: 84,292 stacked person-waves, 4,661
# dual-earner couples.
MS_DML_GAP_POOLED <- -0.260
MS_DML_HIS_POOLED <-  1.193
MS_DML_HER_POOLED <-  1.453
MS_DML_GAP_WITHIN <- -0.072
# Published DML sample sizes, printed for comparison only.
MS_DML_OBS        <- 84292
MS_DML_COUPLES    <- 4661
# DML settings, overridable; the defaults are the published ones.
if (!exists("DML_FOLDS"))  DML_FOLDS  <- 5L      # as published
if (!exists("DML_REPS"))   DML_REPS   <- 3L      # as published
if (!exists("DML_FAST"))   DML_FAST   <- FALSE   # TRUE swaps RF for lasso
if (!exists("DML_WITHIN")) DML_WITHIN <- TRUE    # within-couple demeaned arms
# Which T8 experience arms to run. Each arm is two DML fits, his and hers, so
# trimming this is the fastest way to shorten the block.
if (!exists("T8_ARMS"))
  T8_ARMS <- c("pub", "cal", "one_obs", "fte_obs", "fte_int")

# ANNOUNCE THE EFFECTIVE CONFIGURATION, because these five now inherit.
# v24.2's note on RUN_T8 applies verbatim: `if (!exists(x)) x <- default`
# is the right contract and it is silent, and silence is what makes it a
# trap. A DML_REPS left at 1 from an earlier iteration run would make a
# publication pass three times faster and nothing would say so.
cat("\n  DML configuration in force:\n")
for (.nm in c("DML_FOLDS", "DML_REPS", "DML_FAST", "DML_WITHIN")) {
  .v <- get(.nm)
  .d <- switch(.nm, DML_FOLDS = 5L, DML_REPS = 3L,
               DML_FAST = FALSE, DML_WITHIN = TRUE)
  cat(sprintf("    %-11s %-6s %s\n", .nm, format(.v),
              if (identical(.v, .d)) "" else "<- INHERITED, not the default"))
}
cat(sprintf("    %-11s %s%s\n", "T8_ARMS", paste(T8_ARMS, collapse = ", "),
            if (length(T8_ARMS) == 5L) "" else
              "   <- NOT the published five"))
if (!identical(DML_REPS, 3L) || !identical(DML_FOLDS, 5L) ||
    isTRUE(DML_FAST) || length(T8_ARMS) < 5L)
  cat("    THIS IS NOT A PUBLICATION PASS. The arms below are cheaper than\n",
      "    the published specification and their standard errors are not\n",
      "    comparable with Table 11.\n", sep = "")
rm(.nm, .v, .d)
# T8 is the only slow section: twelve cross-fitted random-forest fits, tens of
# minutes.
.t_flag_note <- function(nm, default) {
  if (!exists(nm, envir = globalenv())) {
    assign(nm, default, envir = globalenv()); return(invisible(NULL))
  }
  v <- get(nm, envir = globalenv())
  if (!identical(v, default))
    cat(sprintf(paste0("  NOTE: %s = %s was INHERITED from this session, not\n",
                       "        defaulted (%s). If that is not intended, rm(%s)\n",
                       "        or start a fresh session.\n"),
                nm, format(v), format(default), nm))
  invisible(NULL)
}
.t_flag_note("RUN_T8", TRUE)
# Fixed before any number is seen: how much of the pooled gap has to
# disappear in FTE units before the gap is called a units artefact.
DML_SHRINK_MATERIAL <- 0.50

# The FTE weight parameters, which MUST match 02_fte_experience.R. They are
# repeated here because T8b builds a one-sided stock that the addendum does
# not carry (F2). If 02 changes them, change them here.
FT_HOURS <- 38          # Australian standard full-time week
FTE_CAP  <- 1.25        # as in 02

# The quantile of in-panel share above which the remedy test in T8a
# recomputes the divergence (F14). 0.67 keeps the top third, which is large
# enough to re-estimate on and restrictive enough that the weight reaches
# most of the stock if it ever does.
IP_KEEP_Q <- 0.67

# Minimum divergence between the two experience treatments, as a fraction
# of the calendar treatment's own standard deviation, below which the swap
# is not run (R9, F1). Fixed before the divergence was measured. The reasoning
# is in T8a: a swap can only relocate a gap to the extent the two
# treatments differ, so this is the MDE-style gate that T8 was missing.
DML_DIV_MIN <- 0.10

# Absorb a SEX-SPECIFIC calendar path, not just a common one (R10). The
# never-treated placebo in T2 drifts upward faster for women than for men, and
# person_id + wave cannot remove that: sex is time-invariant and so is already
# inside the person effect, and a wave effect only removes what is common to
# the wave.
FE_SEX_WAVE <- TRUE
# Fixed before the comparison was run: how much post_f has to move when the
# sex-by-wave term is added before the earlier specification is treated as
# having been confounded rather than merely imprecise.
FE_MOVE_MATERIAL <- 0.15
PRE_LO       <- -3L      # window used for the pre-birth base rates (R3)
PRE_HI       <- -1L

dir.create(OUTDIR, showWarnings = FALSE, recursive = TRUE)
# Capture the message stream in the log.

# The fixed-effect block for a person-level event-study specification. Written
# once so that the sex-by-wave decision cannot be made differently in different
# sections (R10).
GUARD_PATTERNS <- c("^00[_]?compat.*\\.[Rr]$", "compat.*\\.[Rr]$")
GUARD_MUST_DEFINE <- c("compat_panel_check", "require_cols",
                       "assert_no_olf_level")
.guard_dirs <- unique(c(PROJ_ROOT, DIR_R, dirname(PANEL), getwd()))
.guard_dirs <- .guard_dirs[dir.exists(.guard_dirs)]
.guard_hits <- unique(unlist(lapply(.guard_dirs, function(d)
  unlist(lapply(GUARD_PATTERNS, function(p)
    list.files(d, pattern = p, full.names = TRUE))))))
.guard_hits <- unique(normalizePath(.guard_hits, winslash = "/",
                                    mustWork = FALSE))
if (length(.guard_hits) > 1L)
  .guard_hits <- .guard_hits[order(file.mtime(.guard_hits), decreasing = TRUE)]
# The guard probe parses each candidate file; it does not run it.
.guard_defines <- function(path, need) {
  ex <- tryCatch(parse(path), error = function(e) NULL)
  if (is.null(ex)) return(FALSE)
  defined <- character(0)
  for (e in ex) {
    if (is.call(e) && length(e) >= 3L &&
        as.character(e[[1]])[1] %in% c("<-", "=", "<<-") &&
        (is.name(e[[2]]) || is.character(e[[2]])))
      defined <- c(defined, as.character(e[[2]]))
  }
  all(need %in% defined)
}
.guard_used <- NA_character_
for (.g in .guard_hits) {
  if (isTRUE(.guard_defines(.g, GUARD_MUST_DEFINE))) {
    cat("  guards: sourcing", basename(.g), "\n")
    source(.g); .guard_used <- .g; break
  }
  cat("  skipped", basename(.g),
      ": matched the name but does not define the guards (parsed, not run).\n")
}
rm(.guard_defines)
if (is.na(.guard_used)) {
  cat("\n*** GUARD FILE NOT FOUND ***\n")
  cat("  looked for a file matching", paste(GUARD_PATTERNS, collapse = " or "),
      "\n  defining", paste(GUARD_MUST_DEFINE, collapse = ", "), "\n  in:\n")
  for (d in .guard_dirs) cat("   ", d, "\n")
  stop("A compat guard file is required. It holds the restrictions this ",
       "panel cannot express, and estimating without it is the failure it ",
       "was written to prevent.", call. = FALSE)
}
cat("Guards      :", .guard_used, "\n")
cat("  The panel itself is checked where it is READ, a few hundred lines\n")
cat("  below. Sourcing here only puts the functions in scope.\n")

fe_block <- function(extra = NULL) {
  parts <- c("person_id", "wave")
  if (FE_SEX_WAVE) parts <- c("person_id", "wave^female")
  paste(c(parts, extra), collapse = " + ")
}

# The three accumulators live in 03_logging.R.
if (!exists(".ledger") || !exists(".blind") || !exists(".decide"))
  stop("03_common.R expects 03_logging.R to have initialised .ledger, ",
       ".blind and .decide. Source a module (03a, 03b or 03c) rather ",
       "than this file directly.", call. = FALSE)

# The drift diagnostics stay here. They are written by T2c in 03a alone
# and read nowhere else, so carrying 03a's values into a later module is
# harmless and losing them would remove context from its log.
.drift_z <- NA_real_; .drift_est <- NA_real_; .drift_se <- NA_real_
note <- function(txt) .decide[[length(.decide) + 1]] <<- txt

# benchmark   is 25% of the POOLED pre-birth base, kept for comparability
#             with earlier runs of this script.
# benchmark_f is 25% of WOMEN'S OWN pre-birth base. Every post_f term is a
#             mother-specific contrast, so this is the scale the claim in
#             the text is actually made on. Both are carried; neither
#             overrides the other, and the ledger shows the two verdicts
#             side by side so a design that clears one and not the other
#             is visible rather than resolved silently.
report <- function(tag, label, m, term, unit, benchmark = NA_real_,
                   benchmark_f = NA_real_, status = "report") {
  ct <- tryCatch(fixest::coeftable(m), error = function(e) NULL)
  if (is.null(ct) || !(term %in% rownames(ct))) {
    cat(sprintf("  [%-22s] term absent: %s\n", tag, term))
    return(invisible(NULL))
  }
  se <- unname(ct[term, "Std. Error"]); es <- unname(ct[term, "Estimate"])
  .blind[[tag]] <<- ct[term, , drop = FALSE]
  grade <- function(bm) if (is.na(bm)) "" else
    if (mde(se) <= bm) "OK" else
      if (mde(se) <= 2 * bm) "LIMITED" else "NOT POSSIBLE"
  verdict <- grade(benchmark); verdict_f <- grade(benchmark_f)
  # The fixed-effect block, taken from the fitted object rather than from a
  # string, so the ledger cannot disagree with what was estimated (F5).
  fe_used <- tryCatch({
    v <- m$fixef_vars
    if (is.null(v) || !length(v)) {
      ff <- tryCatch(m$fml_all$fixef, error = function(e) NULL)
      if (!is.null(ff)) paste(deparse(ff[[length(ff)]]), collapse = "") else ""
    } else paste(v, collapse = " + ")
  }, error = function(e) NA_character_)
  if (!length(fe_used) || is.na(fe_used[1]) || !nzchar(fe_used[1]))
    fe_used <- NA_character_
  # THE ROW CARRIES THE SCRIPT THAT PRODUCED IT, stamped here rather than at
  # close.
  .ledger[[length(.ledger) + 1]] <<- data.frame(
    tag = tag, label = label, n = m$nobs, se = round(se, 5),
    mde = round(mde(se), 5),
    benchmark = benchmark, verdict = verdict,
    benchmark_f = benchmark_f, verdict_f = verdict_f,
    unit = unit, fe = fe_used, status = status,
    module = get0("TD03_LEDGER_MODULE", ifnotfound = NA_character_),
    stringsAsFactors = FALSE)
  mark  <- if (identical(status, "report")) "" else paste0("  <", status, ">")
  vshow <- if (nzchar(verdict)) paste0(" ", verdict) else ""
  vfsh  <- if (nzchar(verdict_f) && !identical(verdict_f, verdict))
    paste0(" [women's base: ", verdict_f, "]") else ""
  if (BLIND)
    cat(sprintf("  [%-22s] n=%-8s SE=%.4f MDE=%.4f %s%s%s%s\n", tag,
                format(m$nobs, big.mark = ","), se, mde(se), unit, vshow,
                vfsh, mark))
  else
    cat(sprintf("  [%-22s] n=%-8s est=%+.4f SE=%.4f MDE=%.4f %s%s%s%s\n", tag,
                format(m$nobs, big.mark = ","), es, se, mde(se), unit, vshow,
                vfsh, mark))
  invisible(se)
}

# =====================================================================
# report_manual(): a ledger row from numbers rather than from a fixest model.
report_manual <- function(tag, label, n, se, unit,
                          benchmark = NA_real_, benchmark_f = NA_real_,
                          fe = NA_character_, status = "secondary",
                          quiet = FALSE) {
  if (!is.finite(se) || se <= 0) {
    cat(sprintf("  [skip] %s: standard error is %s, so no MDE is defined.\n",
                tag, format(se)))
    return(invisible(NULL))
  }
  .m <- mde(se)
  .vd <- function(b) if (!is.finite(b)) "" else
    if (.m <= b) "OK" else if (.m <= 2 * b) "LIMITED" else "NOT POSSIBLE"
  verdict   <- .vd(benchmark)
  verdict_f <- .vd(benchmark_f)
  .ledger[[length(.ledger) + 1]] <<- data.frame(
    tag = tag, label = label, n = n, se = round(se, 5),
    mde = round(.m, 5),
    benchmark = benchmark, verdict = verdict,
    benchmark_f = benchmark_f, verdict_f = verdict_f,
    unit = unit, fe = fe, status = status,
    module = get0("TD03_LEDGER_MODULE", ifnotfound = NA_character_),
    stringsAsFactors = FALSE)
  if (!quiet) {
    mark  <- if (identical(status, "report")) "" else paste0("  <", status, ">")
    vshow <- if (nzchar(verdict)) paste0(" ", verdict) else ""
    cat(sprintf("  [%-22s] n=%-8s SE=%.4f MDE=%.4f %s%s%s\n", tag,
                format(n, big.mark = ","), se, .m, unit, vshow, mark))
  }
  invisible(.m)
}

cat("=====================================================================\n")
cat("TRAINING DESIGNS | revision 3 | blind:", BLIND, "\n")
cat("=====================================================================\n")

# The panel comes from td_frame(), so a caller's frame is used rather than
# overwritten.
panel <- td_frame(
  need_cols = c("person_id", "wave", "female", "ever_parent", "employed"),
  # The context string reaches the log and the assertion message, so it
  # names a module that exists rather than the file this was extracted from.
  context = "03_common")

# The guards were sourced far above; the panel arrives here, so this is
# where it is checked. Revision 4 first put this call beside the source()
# and it failed on the first run against an object that did not exist
# yet: a check placed by where its inputs are DEFINED rather than by
# where they are AVAILABLE.
panel <- compat_panel_check(panel)
if (!is.null(attr(panel, "restrictions"))) {
  cat("\n--- Restrictions this panel carries ---\n")
  print(attr(panel, "restrictions"), row.names = FALSE, right = FALSE)
}
.eo <- attr(panel, "entrant_only_cols")
if (length(.eo))
  cat("Entrant-only columns measured by the loader:",
      paste(.eo, collapse = ", "), "\n")
rm(.eo)

# ---------------------------------------------------------------------
# PANEL FINGERPRINT (R8). Identical block in 02_fte_experience.R. Compare
# the two logs line for line rather than inferring agreement from one
# matching derived count.
# ---------------------------------------------------------------------
fingerprint <- function(path, p) {
  cat("\n--- Panel fingerprint ---\n")
  cat("  path        :", path, "\n")
  cat("  modified    :", format(file.mtime(path)), "\n")
  cat(sprintf("  size        : %.1f MB\n", file.size(path) / 1024^2))
  md5 <- tryCatch(unname(tools::md5sum(path)), error = function(e) NA_character_)
  cat("  md5         :", ifelse(is.na(md5), "not available", md5), "\n")
  cat(sprintf("  rows        : %s   (manuscript: extract %s, estimation %s)\n",
              format(nrow(p), big.mark = ","),
              format(MS_ROWS, big.mark = ","),
              format(MS_ROWS_EST, big.mark = ",")))
  cat(sprintf("  persons     : %s   (manuscript: extract %s, estimation %s)\n",
              format(dplyr::n_distinct(p$person_id), big.mark = ","),
              format(MS_PERSONS, big.mark = ","),
              format(MS_PERSONS_EST, big.mark = ",")))
  cat(sprintf("  columns     : %d\n", ncol(p)))
  cat(sprintf("  waves       : %d to %d\n", min(p$wave), max(p$wave)))
  # COMPARE AGAINST THE ESTIMATION SAMPLE FIRST, because that is what arrives
  # here now.
  .fp_est     <- nrow(p) == MS_ROWS_EST &&
                 dplyr::n_distinct(p$person_id) == MS_PERSONS_EST
  .fp_extract <- nrow(p) == MS_ROWS &&
                 dplyr::n_distinct(p$person_id) == MS_PERSONS
  # WHICH PAIR IS THE ESTIMATION SAMPLE DEPENDS ON THE RULE IN FORCE.
  .fp_scr <- nrow(p) == MS_ROWS_SCREENED &&
             dplyr::n_distinct(p$person_id) == MS_PERSONS_SCREENED
  if (.fp_est && !MS_SCREEN_ON) {
    cat("  MATCH: the estimation sample, which is the whole extract. No\n")
    cat("  screen applies (TD_SCREEN is off), so every design below runs on\n")
    cat("  every person-wave.\n")
  } else if (.fp_est) {
    cat("  MATCH: the screened sample of the sensitivity run (TD_SCREEN=on).\n")
    cat("  The contract applied the age-minus-experience rule on resolve.\n")
  } else if (.fp_extract) {
    cat("  MATCH: the extract, UNSCREENED, although TD_SCREEN is on. The\n")
    cat("  designs below will run on the rows the screened run excludes.\n")
    cat("  Check that td_frame() resolved rather than a bare readRDS, and\n")
    cat("  that handoff/frame.rds is not a stale unscreened build.\n")
  } else if (.fp_scr) {
    cat("  *** SCREENED, although TD_SCREEN is off. This frame has the\n")
    cat("  screened run's rows, so it was cached before 14 October. Delete\n")
    cat("  handoff/frame.rds and handoff/ev.rds, or run td_forget(), and\n")
    cat("  start again.\n")
  } else {
    cat("  NOTE: this build matches neither manuscript figure. Do not quote\n")
    cat("        any number from this run alongside a published one until\n")
    cat("        the sample construction has been reconciled.\n")
    cat(sprintf("        Off the estimation sample by %+d rows, %+d persons.\n",
                nrow(p) - MS_ROWS_EST,
                dplyr::n_distinct(p$person_id) - MS_PERSONS_EST))
  }
  invisible(NULL)
}
fingerprint(PANEL, panel)


# ---------------------------------------------------------------------
# DISCOVERY ARRIVALS: columns the loader added after the discovery run, checked
# present.
# ---------------------------------------------------------------------
arrivals_check <- function(p, spec) {
  out <- do.call(rbind, lapply(seq_len(nrow(spec)), function(i) {
    cands <- trimws(strsplit(spec$candidates[i], "|", fixed = TRUE)[[1]])
    hit <- intersect(cands, names(p))
    closed <- !is.null(spec$closed) && isTRUE(spec$closed[i])
    data.frame(item = spec$item[i],
               status = if (length(hit)) "present" else
                 if (closed) "closed" else "not yet",
               column = if (length(hit)) hit[1] else "",
               unlocks = spec$unlocks[i], stringsAsFactors = FALSE)
  }))
  print(out, row.names = FALSE, right = FALSE)
  invisible(out)
}

.arrivals <- arrivals_check(panel, data.frame(
  item = c("maternity-leave reason", "full-time student (edfts)",
           "who paid for the training", "training aim, general (jttrdsg)",
           "training aim, current job (jttrisc)", "birth life event (lebth)",
           "pregnancy quarter (leprgq*)"),
  candidates = c("on_maternity_leave|on_parental_leave|nlf_reason_maternity|nlreapm",
                 paste0("full_time_student_yes|studying_now|",
                        "currently_studying|enrolled_study|",
                        "full_time_student|edfts"),
                 "training_self_funded|jttrcst",
                 # training_aim_*, not train_aim_*.
                 "training_aim_general|train_aim_general|jttrdsg",
                 "training_aim_current|train_aim_specific|jttrisc",
                 # BIRTH ONLY.
                 paste0("event_child|had_child_this_wave|",
                        "event_birth_actual|lebth"),
                 "preg_quarter|leprgq1"),
  unlocks = c("third estimand in T1, employed or on leave",
              paste0("T9, whether the training fall is substitution into ",
                     "study. NOTE this is the FT-student DV, not the ",
                     "enrolment item: edcqen is put to new entrants only"),
              "T3 measures who paid rather than who provided the time",
              "T3 becomes general against specific, not a proxy for it",
              "same",
              "dates the BIRTH; leprg dates the PREGNANCY, see T7",
              "dates the pregnancy inside the twelve-month window"),
  stringsAsFactors = FALSE))
# Conditional on the table, not printed regardless of it (F12). Revision 2
# printed the sentence unconditionally, so it would have contradicted the
# table the moment any of the columns arrived.
.arr_missing <- sum(.arrivals$status != "present")
if (.arr_missing == nrow(.arrivals)) {
  cat("None of the", nrow(.arrivals),
      "items has landed in the panel. All are present\n")
  cat("in all 13 waves of the release, so each is an additive loader change.\n")
  cat("Batch them into one rebuild.\n")
} else if (.arr_missing > 0) {
  cat(sprintf("%d of %d have landed; the rest are additive loader changes.\n",
              nrow(.arrivals) - .arr_missing, nrow(.arrivals)))
  cat("Designs keyed to a column marked 'not yet' report that and skip.\n")
} else {
  cat("All of them are now in the panel, so every design below runs on the\n")
  cat("column it was written for rather than on a fallback.\n")
}

need <- c("person_id", "wave", "female", "ever_parent", "employed",
          "jttpewt_any", "jttpeot_any")
miss <- setdiff(need, names(panel))
if (length(miss))
  stop("Required columns absent: ", paste(miss, collapse = ", "), call. = FALSE)

# ---------------------------------------------------------------------
# Event time: treatment is the wave in which the absorbing ever_parent
# indicator turns on, as in CS_event_study.R and 02fte_experience.R.
coh <- panel %>%
  filter(!is.na(ever_parent)) %>%
  arrange(person_id, wave) %>%
  group_by(person_id) %>%
  summarise(ep_at_entry = ever_parent[which.min(wave)],
            ever = max(ever_parent, na.rm = TRUE),
            birth_wave = if (any(ever_parent == 1))
              min(wave[ever_parent == 1]) else NA_integer_,
            .groups = "drop") %>%
  filter(ep_at_entry == 0) %>%
  mutate(cohort = ifelse(ever == 0, 10000L, as.integer(birth_wave)))

# The contract, asserted on `panel` before ev is built from it.
if (exists("assert_analysis_sample"))
  assert_analysis_sample(panel, "03_common (T1-T9 frame)")

ev <- panel %>%
  inner_join(coh %>% select(person_id, cohort), by = "person_id") %>%
  mutate(treated = as.integer(cohort != 10000L),
         k       = ifelse(treated == 1, wave - cohort, NA_integer_),
         post    = ifelse(treated == 1, as.integer(k >= 0), 0L),
         post_f  = post * female)

cat(sprintf("Event sample: %s person-waves, %s persons (%s treated)\n",
            format(nrow(ev), big.mark = ","),
            format(dplyr::n_distinct(ev$person_id), big.mark = ","),
            format(dplyr::n_distinct(ev$person_id[ev$treated == 1]),
                   big.mark = ",")))

# ---------------------------------------------------------------------
# BASE RATES (R3)
# A common percentage-point benchmark would ask the own-time design to detect a
# near total collapse while asking the employer-funded design for a quarter of
# its base, so each outcome gets a benchmark scaled to its own rate.
# ---------------------------------------------------------------------
BM_PROP <- 0.25
base_pewt <- mean(ev$jttpewt_any[ev$employed == 1] == 1, na.rm = TRUE)
base_peot <- mean(ev$jttpeot_any[ev$employed == 1] == 1, na.rm = TRUE)
# any_training gets a base rate because it now gets a DiD arm. It was
# already asserted through the training gate at T1 and used as a denominator
# in T5, so the column was trusted everywhere except where it was estimated.
base_any  <- if ("any_training" %in% names(ev))
  mean(ev$any_training[ev$employed == 1] == 1, na.rm = TRUE) else NA_real_
bm_pewt <- BM_PROP * base_pewt
bm_peot <- BM_PROP * base_peot
bm_any  <- BM_PROP * base_any
cat(sprintf("\nBase rates among the employed: employer-funded %.1f%%, own-time %.1f%%\n",
            100 * base_pewt, 100 * base_peot))
cat(sprintf("Benchmarks at %.0f%% proportional: %.3f and %.3f\n",
            100 * BM_PROP, bm_pewt, bm_peot))

pre_base <- ev %>%
  filter(treated == 1, employed == 1, k >= PRE_LO, k <= PRE_HI,
         !is.na(jttpewt_any)) %>%
  group_by(female) %>%
  summarise(n = n(), base_pewt = round(mean(jttpewt_any), 4),
            base_peot = round(mean(jttpeot_any, na.rm = TRUE), 4),
            .groups = "drop")
cat(sprintf("\nPre-birth training base, k = %d to %d, employed only:\n",
            PRE_LO, PRE_HI))
print(as.data.frame(pre_base), row.names = FALSE)
write.csv(pre_base, file.path(OUTDIR, "T0_pre_birth_base_rates.csv"),
          row.names = FALSE)

base_any_f <- if ("any_training" %in% names(ev)) {
  .b <- ev %>% dplyr::filter(treated == 1, employed == 1, female == 1,
                             k >= PRE_LO, k <= PRE_HI, !is.na(any_training))
  if (nrow(.b)) mean(.b$any_training) else NA_real_
} else NA_real_
bm_f_any <- BM_PROP * base_any_f
base_f <- pre_base$base_pewt[pre_base$female == 1]
base_m <- pre_base$base_pewt[pre_base$female == 0]
base_f_peot <- pre_base$base_peot[pre_base$female == 1]
# Benchmarks on women's own base, for the mother-specific contrasts.
bm_f_pewt <- if (length(base_f) == 1) BM_PROP * base_f else NA_real_
bm_f_peot <- if (length(base_f_peot) == 1) BM_PROP * base_f_peot else NA_real_
cat(sprintf("Benchmarks on women's own base: %.3f employer-funded, %.3f own-time\n",
            bm_f_pewt, bm_f_peot))

# THE PROPORTIONAL CLAIM IS NO LONGER A NOTE TO THE TEXT. The paper computes
# it from the registry, ledger.T1_attached.prop.pct against women's own base
# and prop_pooled.pct against the pooled employed rate, so it cannot drift
# from the headline. This prints the same two shares for the log.
if (length(base_f) == 1 && length(base_m) == 1) {
  cat(sprintf("\nWomen train at %.1f%% before the birth against men's %.1f%%, and the\n",
              100 * base_f, 100 * base_m))
  cat(sprintf("pooled employed rate is %.1f%%. Women's own base is the denominator for\n",
              100 * base_pewt))
  cat("a claim about mothers; the paper computes both shares from the registry.\n")
  if (is.finite(MS_HEADLINE)) {
    cat(sprintf("  the paper's headline %.3f against the pooled rate  : %.0f%% reduction\n",
                abs(MS_HEADLINE), 100 * abs(MS_HEADLINE) / base_pewt))
    cat(sprintf("  the paper's headline %.3f against women's own base: %.0f%% reduction\n",
                abs(MS_HEADLINE), 100 * abs(MS_HEADLINE) / base_f))
  } else cat("  (no headline registered yet, so the two shares are not printed)\n")
}

# ---------------------------------------------------------------------
# MODULE COVERAGE BY WAVE
# Everything below treats calendar time as something wave fixed effects absorb,
# and the wave-adjusted profile in T2 treats the never-treated rate in a wave
# as a valid control for that wave.
# ---------------------------------------------------------------------
cat("\n--- Training module coverage by wave ---\n")
# Coverage is measured on the gate item, because the coalesced indicators are
# observed everywhere by construction.
.have_gate <- "training_module_asked" %in% names(ev)
if (!.have_gate)
  cat("  NOTE: training_module_asked is absent, so coverage falls back to\n",
      "  the rate arms alone. Rebuild on the v21.6 loader or later.\n", sep = "")
cov_wave <- ev %>%
  group_by(wave) %>%
  summarise(n = n(),
            n_emp = sum(employed == 1, na.rm = TRUE),
            # % of person-waves the module was actually put to. Replaces
            # the two pct_obs_* columns, which were 100 by construction.
            asked_all = if (.have_gate)
              round(100 * mean(training_module_asked == 1), 1) else NA_real_,
            asked_emp = if (.have_gate)
              round(100 * mean(training_module_asked[which(employed == 1)] == 1),
                    1) else NA_real_,
            gap_emp = if (.have_gate)
              sum(training_module_asked[which(employed == 1)] == 0) else NA_integer_,
            rate_pewt = round(mean(jttpewt_any[which(employed == 1)],
                                   na.rm = TRUE), 3),
            rate_peot = round(mean(jttpeot_any[which(employed == 1)],
                                   na.rm = TRUE), 3),
            .groups = "drop")
print(as.data.frame(cov_wave), row.names = FALSE)
write.csv(cov_wave, file.path(OUTDIR, "T0_module_coverage_by_wave.csv"),
          row.names = FALSE)
cat("asked_emp rounds to 100.0 while gap_emp is still non-zero, so read\n")
cat("the count. gap_emp is the part of the module gap that lands inside\n")
cat("an employed-only estimation frame.\n")

bad_wave <- cov_wave$wave[(!is.na(cov_wave$asked_all) &
                             cov_wave$asked_all < 50) |
                            !is.finite(cov_wave$rate_pewt) |
                            cov_wave$rate_pewt == 0]
if (length(bad_wave)) {
  cat("\nWAVES WITHOUT THE MODULE:", paste(bad_wave, collapse = ", "), "\n")
  cat("Restrict the panel to the waves that carry the training items before\n")
  cat("reading anything below. As it stands those waves enter the wave fixed\n")
  cat("effects and the never-treated placebo as structural zeros, which will\n")
  cat("manufacture a calendar trend and contaminate the event-time profile.\n")
  note(paste("Module coverage: waves", paste(bad_wave, collapse = ", "),
             "lack the training items. Restrict the panel before reporting."))
} else {
  cat("\nEvery wave carries the training items, so the never-treated series\n")
  cat("is a genuine calendar-time control and its drift is not a coverage\n")
  cat("artefact. Composition is the other candidate: 04_variable_stability.R\n")
  cat("shows the panel losing respondents to wave 22 and gaining nearly a\n")
  cat("thousand at wave 24, and attrition selects on attachment, which is\n")
  cat("correlated with training. One check discriminates, and it is printed\n")
  cat("in the drift block below: attrition selects both sexes, so a purely\n")
  cat("compositional drift moves the male and female series together, and\n")
  cat("the ratio of the two movements is reported there. It discriminates\n")
  cat("only at the extremes; in between it says so rather than choosing.\n")
  cat("wave^female absorbs the differential either way.\n")
}


# ---- handoff ---------------------------------------------------------
# Put ev here rather than only in the finisher, so a module that fails
# partway still leaves a usable frame for the next one. Cheap and
# idempotent; the finisher puts it again.
if (exists("ev")) td_put("ev", ev)
.TD03_COMMON_DONE <- TRUE
