# =====================================================================
# 03_common.R: the set-up that 03a and 03b share. It loads the contract and the
# guards, builds the event roster (ev), and defines report(), which adds a row to
# the ledger.
# =====================================================================

# ---- contract -------------------------------------------------------
# 00_contract.R holds the namespace protection and the shared helpers (mde, gap,
# POWER, ALPHA).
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
       "module (03a or 03b) rather than this file directly.",
       call. = FALSE)


suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(fixest)
})

# ---------------------------------------------------------------------
# PATHS come from the contract.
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

# The one exception to BLIND, and its rule, both fixed before any number was
# seen. If the clock shifted to the interview gives an estimate larger than the
# natural clock's by more than this fraction, the twelve-month reference period
# matters enough to need the interview month.
RELEASE_CLOCK   <- TRUE
SHIFT_MATERIAL  <- 0.15

# The paper's counts, printed beside this run's.
MS_ROWS      <- 134131   # person-waves, the Data section
MS_PERSONS   <- 20205    # people
# The paper's static estimate, as the last run registered it.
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

# Absorb a sex-specific calendar path, not just a common one. The
# never-treated placebo in T2 drifts upward faster for women than for men, and
# person_id + wave cannot remove that: sex is time-invariant and so is already
# inside the person effect, and a wave effect only removes what is common to
# the wave.
FE_SEX_WAVE <- TRUE
# Fixed before the comparison was run: how much post_f has to move when the
# sex-by-wave term is added before the earlier specification is treated as
# having been confounded rather than merely imprecise.
FE_MOVE_MATERIAL <- 0.15
PRE_LO       <- -3L      # window used for the pre-birth base rates
PRE_HI       <- -1L

dir.create(OUTDIR, showWarnings = FALSE, recursive = TRUE)

# The guards: 00compat.R checks how the scripts use the panel.
if (!exists("compat_panel_check", mode = "function") ||
    !exists("assert_training_gate", mode = "function")) {
  if (!file.exists("00compat.R"))
    stop("00compat.R not found in ", getwd(), ". It checks how the scripts use ",
         "the panel.", call. = FALSE)
  source("00compat.R")
}

# The fixed effects of a person-level event-study specification, written once so
# that every design uses the same ones.
fe_block <- function(extra = NULL) {
  parts <- c("person_id", "wave")
  if (FE_SEX_WAVE) parts <- c("person_id", "wave^female")
  paste(c(parts, extra), collapse = " + ")
}

# The three accumulators live in 03_logging.R.
if (!exists(".ledger") || !exists(".blind") || !exists(".decide"))
  stop("03_common.R expects 03_logging.R to have initialised .ledger, ",
       ".blind and .decide. Source a module (03a or 03b) rather than ",
       "this file directly.", call. = FALSE)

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
  # string, so the ledger cannot disagree with what was estimated.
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

cat("=====================================================================\n")
cat("TRAINING DESIGNS | estimates sealed:", BLIND, "\n")
cat("=====================================================================\n")

# The panel comes from td_frame(), so a caller's frame is used rather than
# overwritten.
panel <- td_frame(
  need_cols = c("person_id", "wave", "female", "ever_parent", "employed"),
  context = "03_common")

# The guards check the panel here, once it is in memory.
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
# The panel in use: its file, size and counts, beside the paper's.
# ---------------------------------------------------------------------
fingerprint <- function(path, p) {
  cat("\n--- Panel fingerprint ---\n")
  cat("  path        :", path, "\n")
  cat("  modified    :", format(file.mtime(path)), "\n")
  cat(sprintf("  size        : %.1f MB\n", file.size(path) / 1024^2))
  md5 <- tryCatch(unname(tools::md5sum(path)), error = function(e) NA_character_)
  cat("  md5         :", ifelse(is.na(md5), "not available", md5), "\n")
  cat(sprintf("  rows        : %s   (the paper: %s)\n",
              format(nrow(p), big.mark = ","), format(MS_ROWS, big.mark = ",")))
  cat(sprintf("  persons     : %s   (the paper: %s)\n",
              format(dplyr::n_distinct(p$person_id), big.mark = ","),
              format(MS_PERSONS, big.mark = ",")))
  cat(sprintf("  columns     : %d\n", ncol(p)))
  cat(sprintf("  waves       : %d to %d\n", min(p$wave), max(p$wave)))
  if (nrow(p) == MS_ROWS && dplyr::n_distinct(p$person_id) == MS_PERSONS)
    cat("  MATCH: the paper's panel.\n") else
    cat("  NOTE: these counts are not the paper's. Do not quote a number from this\n",
        "        run beside a published one until the difference is explained.\n", sep = "")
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
# Conditional on the table, not printed regardless of it. Revision 2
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
# indicator turns on, as in CS_event_study.R.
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
# BASE RATES
# A common percentage-point benchmark would ask the own-time design to detect a
# near total collapse while asking the paid-time design for a quarter of
# its base, so each outcome gets a benchmark scaled to its own rate.
# ---------------------------------------------------------------------
BM_PROP <- 0.25
base_pewt <- mean(ev$jttpewt_any[ev$employed == 1] == 1, na.rm = TRUE)
base_peot <- mean(ev$jttpeot_any[ev$employed == 1] == 1, na.rm = TRUE)
base_any  <- if ("any_training" %in% names(ev))
  mean(ev$any_training[ev$employed == 1] == 1, na.rm = TRUE) else NA_real_
bm_pewt <- BM_PROP * base_pewt
bm_peot <- BM_PROP * base_peot
bm_any  <- BM_PROP * base_any
cat(sprintf("\nBase rates among the employed: paid-time %.1f%%, own-time %.1f%%\n",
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
cat(sprintf("Benchmarks on women's own base: %.3f paid-time, %.3f own-time\n",
            bm_f_pewt, bm_f_peot))

# The main estimate as a share of women's own pre-birth rate and of the pooled
# employed rate. The paper computes both from the registry; these are for the log.
if (length(base_f) == 1 && length(base_m) == 1) {
  cat(sprintf("\nWomen train at %.1f%% before the birth against men's %.1f%%, and the\n",
              100 * base_f, 100 * base_m))
  cat(sprintf("pooled employed rate is %.1f%%. Women's own base is the denominator for\n",
              100 * base_pewt))
  cat("a claim about mothers; the paper computes both shares from the registry.\n")
  if (is.finite(MS_HEADLINE)) {
    cat(sprintf("  the paper's main estimate %.3f against the pooled rate  : %.0f%% reduction\n",
                abs(MS_HEADLINE), 100 * abs(MS_HEADLINE) / base_pewt))
    cat(sprintf("  the paper's main estimate %.3f against women's own base: %.0f%% reduction\n",
                abs(MS_HEADLINE), 100 * abs(MS_HEADLINE) / base_f))
  } else cat("  (no main estimate registered yet, so the two shares are not printed)\n")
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
      "  the rates alone.\n", sep = "")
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
  cat("artefact. Attrition is the other candidate. It selects both sexes, so a\n")
  cat("drift from attrition moves the male and the female series together; 03a\n")
  cat("reports the ratio of the two movements in its drift block. wave^female\n")
  cat("absorbs a difference between them either way.\n")
}


# ---- handoff ---------------------------------------------------------
# Put ev here rather than only in the finisher, so a module that fails
# partway still leaves a usable frame for the next one. Cheap and
# idempotent; the finisher puts it again.
if (exists("ev")) td_put("ev", ev)
.TD03_COMMON_DONE <- TRUE
