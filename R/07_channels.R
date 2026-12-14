# =============================================================================
# 07_channels.R  -  the estimates the v7 draft adds
#
# v-v7, 7 December 2026: new script, for Motherhood_training_v7.tex.
# v-v7b, 7 December 2026: after the first run on HILDA, the draft types its
# readings, so the word keys give way to the TEXT CHECKS at the end; the key
# check reads every draft beside tables/, not only the newest. No number
# changes.
# v-v7c, 7 December 2026: after the figures from the first run, the draft
# reads the job outcomes against their leads (mothers' job changes dip
# around the birth) and says more about Figures 1 and 2. Blocks C and J
# keep the path summaries those readings rest on, and the TEXT CHECKS test
# them. No number changes and no new keys, so the registry of the first
# run still compiles the draft. A run of some blocks only (V7_BLOCKS) now
# carries the other blocks' keys instead of dropping them.
# v-v9, 14 December 2026: for Motherhood_training_v9.tex. Four new blocks
# (G, Q, L, T, below); Figures 1 and 2 draw the workplace item, as the
# tables do; block H skips its bootstrap when block Q runs; the TEXT
# CHECKS test the v9 readings.
# v-v9c, 14 December 2026: the TEXT CHECKS test the readings of the
# submitted v9 text, which changed after the HILDA run of 14 December
# (the selection bounds, Figures 1 and 2, the hours shares and the contrast
# at given hours), and name its sections. Blocks C, G and Q keep the values
# the new rows read. No number changes and no new keys.
#
# WHAT IT ADDS. One block per result the v7 text quotes that no earlier
# stage computes. Each block registers its numbers as v7.* keys for \pn{}
# and writes a csv to output/diagnostics/channels/:
#   S  second births: the dating rule, the share of parents with a second
#      child by event time, and the frame censored at a second birth
#   C  the headline censored at a second birth; the paths Figures 1 and 2
#      draw, censored and not, and the training path with age effects
#   I  the index scale: the stacked logit with person means (equation 8)
#   H  hours: post-birth person-waves reweighted to the pre-birth hours
#      distribution (DiNardo, Fortin and Lemieux 1996), person bootstrap
#   J  job stage: three job outcomes, established jobs, a tenure
#      adjustment, and the split by tenure before the birth
#   X  the sharpest test: same employer, same hours band, no leave
#   R  the recovery test censored at a second birth
#   P  anticipation: k = -3 as the reference period
#   W  wages censored at a second birth; the return to a year with
#      paid-time training; the wage gap the missed training implies
#   B  validated births, and the table of censored estimates
#   G  the log-odds contrast between the margins at given hours
#   Q  every hours share on one estimator and one sample, with a person
#      bootstrap
#   L  bounds for selection into employment on the training estimate
#   T  Table 1 on the event-study roster, before and after the birth
#
# EVERYTHING HERE IS POST-HOC. It was designed for the revision of
# December 2026, after the earlier estimates were seen.
#
# INPUTS
#   handoff/ev.rds                        03a_design_audit.R
#   output/results/cs_post_period_att.csv CS_event_study.R: the headline the
#                                         uncensored fit must reproduce
#   output/results/training_event_study_results.rds
#                                         the training path the text quotes,
#                                         against which Figure 1 is checked
#   output/diagnostics/mechanisms/R6_wage_paths.csv
#                                         05: the wage gap the bound is read
#                                         against
#   output/numbers/*.csv                  earlier stages' keys, for the
#                                         reproduction checks (R1R4, R1rec,
#                                         trpost, Grown)
#   output/designs/empcheck_B_validated_births.csv
#                                         employer_profile_checks.R, when it wrote one
# Every input but ev is optional: without it, the check it serves is skipped
# and says so. A check that fails prints *** and the run carries on.
#
# OUTPUTS
#   output/numbers/07_channels.csv     the v7.* keys; paper_tables.R
#                                         writes them into paper_numbers.tex
#   output/tables/v7_*.tex                three table fragments, which
#                                         paper_tables.R syncs to the paper
#   figures/v7_*.pdf                      four figures, in the paper's folder
#   output/diagnostics/channels/*.csv  every table behind the keys
# The summary at the end lists any block that failed and every \pn{v7.*}
# key that a Motherhood_training*.tex beside tables/ uses and this run did
# not register; the compile stops on such a key. Its TEXT CHECKS then test
# the readings the v7 draft types ("almost unchanged", "about half the
# fall", "not distinguishable from zero"), each against the result it
# reads, and print *** for any reading a new run no longer supports.
#
# SETTINGS (environment variables)
#   V7_BOOT_B   person-bootstrap replicates for block H. Default 199;
#               RR_BOOT_B is used when V7_BOOT_B is unset; 0 skips it, and
#               the bootstrap keys are then missing. The bootstrap takes
#               most of the run time.
#   V7_BLOCKS   which blocks to run: all (default), or a list such as S,C,H.
#               S and C always run, because the others read their frames.
#               The skipped blocks' keys are carried from the last registry.
#   V7_W_CAP    cap on the hours weights in block H (default 10)
#   V7_Q_BOOT_B person-bootstrap replicates for block Q (default V7_BOOT_B;
#               0 skips it). When block Q runs, block H skips its own.
#
# RUN after 06_inference.R and before RUN_FIGURES_PAPER.R and
# paper_tables.R:   source("07_channels.R")
# apply_v7_stage.R adds it to RUN_ALL.R and run_all.R as stage 07.
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(fixest)
  library(ggplot2)
})

# Namespace protection (avoid MASS/stats masking dplyr verbs)
select    <- dplyr::select;    filter    <- dplyr::filter
mutate    <- dplyr::mutate;    slice     <- dplyr::slice
recode    <- dplyr::recode;    rename    <- dplyr::rename
summarise <- dplyr::summarise; summarize <- dplyr::summarize
arrange   <- dplyr::arrange;   count     <- dplyr::count
lag       <- dplyr::lag

# ---- the contract ------------------------------------------------------------
if (!exists("td_get", mode = "function")) {
  v7_c <- c(file.path(Sys.getenv("HILDA_ROOT", ""), "R", "00_contract.R"),
            file.path(Sys.getenv("HILDA_ROOT", ""), "00_contract.R"),
            "00_contract.R", file.path("R", "00_contract.R"))
  v7_c <- v7_c[nzchar(Sys.getenv("HILDA_ROOT", "")) | !startsWith(v7_c, "/")]
  v7_c <- v7_c[file.exists(v7_c)]
  if (!length(v7_c))
    stop("07_channels.R needs 00_contract.R. Source it first, or set HILDA_ROOT.",
         call. = FALSE)
  source(v7_c[1])
  rm(v7_c)
}
if (exists("td_log_open", mode = "function"))
  try(td_log_open("07_channels.R"), silent = TRUE)
if (!exists("sa_common_gap", mode = "function")) source("sa_common_weights.R")
source("paper_numbers.R")

# ---- settings ----------------------------------------------------------------
v7_int_env <- function(v, default) {
  x <- suppressWarnings(as.integer(Sys.getenv(v, "")))
  if (is.na(x) || x < 0L) default else x
}
V7_BOOT_B <- v7_int_env("V7_BOOT_B", v7_int_env("RR_BOOT_B", 199L))
V7_W_CAP  <- suppressWarnings(as.numeric(Sys.getenv("V7_W_CAP", "10")))
if (!is.finite(V7_W_CAP) || V7_W_CAP < 1) V7_W_CAP <- 10
V7_SEED   <- 20261207L
V7_BLOCKS <- toupper(trimws(strsplit(Sys.getenv("V7_BLOCKS", "all"), ",")[[1]]))
v7_run    <- function(b) "ALL" %in% V7_BLOCKS || toupper(b) %in% V7_BLOCKS
V7_HBANDS <- c("1-15", "16-24", "25-34", "35-44", "45+")
V7_TBANDS <- c("<1", "1-2", "2-5", "5-10", "10+")
V7_EARLY  <- 2:4      # recovery test, as 05's R1
V7_LATE   <- 5:8
V7_LEADS  <- -8:-2

V7_DIR <- td_out("diagnostics", "channels")
dir.create(V7_DIR, showWarnings = FALSE, recursive = TRUE)
v7_csv <- function(x, f) {
  utils::write.csv(x, file.path(V7_DIR, f), row.names = FALSE)
  cat("  wrote ", f, "\n", sep = "")
}
v7 <- new.env()
v7$fail <- character(0); v7$tabs <- list(); v7$missing <- character(0); v7$tx <- list()
v7_block <- function(label, expr) {
  cat("\n", strrep("=", 76), "\n", label, "\n", strrep("=", 76), "\n", sep = "")
  t0 <- Sys.time()
  tryCatch(expr, error = function(e) {
    v7$fail <- c(v7$fail, paste0(label, ": ", conditionMessage(e)))
    cat("  *** BLOCK FAILED: ", conditionMessage(e), "\n", sep = "")
  })
  cat(sprintf("  (%.1f min)\n", as.numeric(difftime(Sys.time(), t0, units = "mins"))))
  invisible(NULL)
}

# =============================================================================
# 0. THE FRAME, built as 05_mechanisms.R builds it
# =============================================================================
td_require("ev", context = "07_channels.R")
v7_raw <- td_get("ev")
v7_tag <- attr(v7_raw, "build_tag")
if (is.null(v7_tag))
  v7_tag <- tryCatch(attr(td_frame(need_cols = c("person_id", "wave"), context = "07 tag"),
                          "build_tag"), error = function(e) NULL)
v7_tag <- if (is.null(v7_tag)) NA_character_ else as.character(v7_tag)
v7_ev <- as.data.frame(v7_raw); rm(v7_raw)
v7_need <- c("person_id", "wave", "k", "female", "treated", "post", "employed",
             "jttpewt_any", "jttpeot_any")
if (length(setdiff(v7_need, names(v7_ev))))
  stop("ev lacks ", paste(setdiff(v7_need, names(v7_ev)), collapse = ", "),
       ". Rebuild it with 03a_design_audit.R.", call. = FALSE)

v7_to01 <- function(x) {
  if (is.logical(x)) return(as.numeric(x))
  if (is.factor(x) || is.character(x)) {
    x <- tolower(trimws(as.character(x)))
    return(ifelse(is.na(x), NA_real_,
                  as.numeric(x %in% c("1", "true", "yes", "full-time", "full time", "ft"))))
  }
  as.numeric(x)
}
v7_num <- function(d, v) if (v %in% names(d)) suppressWarnings(as.numeric(d[[v]])) else
  rep(NA_real_, nrow(d))

v7_ev <- v7_ev %>%
  mutate(female = v7_to01(female), treated = v7_to01(treated), post = v7_to01(post),
         employed = v7_to01(employed), post_f = post * female,
         cohort = ifelse(treated == 1, wave - k, 10000)) %>%
  arrange(person_id, wave)
v7_bad <- v7_ev %>% filter(treated == 1) %>% group_by(person_id) %>%
  summarise(nc = dplyr::n_distinct(cohort), .groups = "drop") %>% filter(nc > 1)
if (nrow(v7_bad)) stop(nrow(v7_bad), " treated persons carry more than one first-birth wave.",
                       call. = FALSE)
rm(v7_bad)

# Columns the new blocks use. Each is read if present and NA otherwise, and a
# block whose column is absent says so and skips.
v7_ev$H      <- v7_num(v7_ev, "hours_worked_clean")
v7_ev$TEN    <- v7_num(v7_ev, "tenure_employer")
v7_ev$AGE    <- v7_num(v7_ev, "age")
v7_ev$LNW    <- v7_num(v7_ev, "ln_hourly_wage_real")
v7_ev$JCHG   <- if ("changed_job_this_wave" %in% names(v7_ev))
  v7_to01(v7_ev$changed_job_this_wave) else
  ifelse(is.na(v7_num(v7_ev, "event_job_change")), NA_real_,
         as.numeric(v7_num(v7_ev, "event_job_change") %in% 2))
v7_pl <- v7_num(v7_ev, "paid_nonannual_leave_days")
v7_ul <- v7_num(v7_ev, "unpaid_leave_days")
# As R15 reads them: a person-wave counts when the paid item was answered,
# and a missing unpaid item beside it is read as none.
v7_ev$LEAVE <- ifelse(is.na(v7_pl), NA_real_, v7_pl + ifelse(is.na(v7_ul), 0, v7_ul))
rm(v7_pl, v7_ul)
v7_ev$HB <- factor(as.character(cut(v7_ev$H, c(-Inf, 15, 24, 34, 44, Inf), labels = V7_HBANDS)),
                   levels = V7_HBANDS)
v7_ev$HB[!(is.finite(v7_ev$H) & v7_ev$H > 0)] <- NA
v7_ev$TB <- factor(as.character(cut(v7_ev$TEN, c(-Inf, 1, 2, 5, 10, Inf), right = FALSE,
                                    labels = V7_TBANDS)), levels = V7_TBANDS)
v7_ev$E1all <- dplyr::coalesce(as.numeric(v7_ev$jttpewt_any), 0)

# Block F's two stable-employer flags, by its rules (employer_profile_checks.R): job
# changes reported from the birth wave on (event_job_change = 2), and falls
# in employer tenure from the birth wave on, each counted over the person's
# waves in ev, employed or not.
v7_ev$JC2 <- if ("event_job_change" %in% names(v7_ev))
  as.numeric(v7_num(v7_ev, "event_job_change") %in% 2) else
  as.numeric(dplyr::coalesce(v7_ev$JCHG, 0) == 1)
v7_ev <- v7_ev %>% group_by(person_id) %>%
  mutate(moved = cumsum(as.integer(JC2 == 1 & treated == 1 & !is.na(k) & k >= 0)),
         tn_drop = cumsum(as.integer(!is.na(dplyr::lag(TEN)) & !is.na(TEN) &
                                       TEN < dplyr::lag(TEN) & treated == 1 &
                                       !is.na(k) & k >= 0))) %>%
  ungroup() %>% as.data.frame()

# The employed frame and the outcomes, as 05 builds them.
v7_emp <- v7_ev[v7_ev$employed == 1 & !is.na(v7_ev$jttpewt_any), , drop = FALSE]
v7_emp$E1 <- as.numeric(v7_emp$jttpewt_any)                 # paid time, workplace
v7_emp$O1 <- as.numeric(v7_emp$jttpeot_any)                 # own time, workplace
v7_emp$O1a <- v7_emp$O1 * (1 - v7_emp$E1)                   # own time alone, workplace
v7_emp$E2 <- if ("training_paid_time" %in% names(v7_emp))
  dplyr::coalesce(as.numeric(v7_emp$training_paid_time), 0) else NA_real_  # any place

# Before the birth: each treated person's last employed wave in k = -3..-1,
# for the hours band and the tenure the person took into the birth.
v7_pre <- v7_emp %>%
  filter(treated == 1, !is.na(k), k >= -3, k <= -1) %>%
  group_by(person_id) %>% arrange(k, .by_group = TRUE) %>%
  summarise(HB_pre = as.character(dplyr::last(HB[!is.na(HB)], default = NA)),
            TEN_pre = dplyr::last(TEN[!is.na(TEN)], default = NA_real_),
            .groups = "drop")
v7_emp <- v7_emp %>% left_join(v7_pre, by = "person_id") %>% as.data.frame()

# 05's full-time returners: treated persons full time at any wave k = +1..+5.
v7_ftcol <- intersect(c("fulltime_num", "fulltime"), names(v7_emp))[1]
v7_emp$ft <- if (!is.na(v7_ftcol)) v7_to01(v7_emp[[v7_ftcol]]) else NA_real_
v7_ftret_ids <- v7_emp %>% filter(treated == 1, !is.na(k), k >= 1, k <= 5, ft == 1) %>%
  distinct(person_id) %>% pull(person_id)

cat(sprintf("\n  ev: %s person-waves, %s persons | employed frame: %s person-waves\n",
            format(nrow(v7_ev), big.mark = ","),
            format(dplyr::n_distinct(v7_ev$person_id), big.mark = ","),
            format(nrow(v7_emp), big.mark = ",")))

# =============================================================================
# REGISTRY
# =============================================================================
pn_begin("07_channels.R", build_tag = v7_tag)
# One key. A value that could not be computed is not registered, and the
# key is listed at the end: the text's \pn{} then stops the compile, which
# is the registry's rule for a number nobody computed.
v7_reg <- function(key, value, digits = 3L, scale = 1, sign = FALSE, note = "") {
  if (length(value) != 1 || !is.finite(value)) {
    v7$missing <- c(v7$missing, key); return(invisible(NULL))
  }
  pn_register(key, unname(value), digits = digits, scale = scale, sign = sign, note = note)
}
# A value one of the draft's typed readings rests on, for the TEXT CHECKS.
v7_keep <- function(name, value)
  v7$tx[[name]] <- if (length(value) == 1 && is.finite(value)) unname(value) else NA_real_
v7_p <- function(est, se) if (is.finite(est) && is.finite(se) && se > 0)
  2 * stats::pnorm(-abs(est / se)) else NA_real_
v7_fmt <- function(x, d = 3) formatC(x, format = "f", digits = d)
# A value another script registered, for the reproduction checks below; NA
# when that script has not run.
v7_pn_value <- function(key) {
  fs <- list.files(PN_DIR, pattern = "\\.csv$", full.names = TRUE)
  fs <- fs[!grepl("^07_channels", basename(fs))]
  for (f in fs) {
    x <- tryCatch(utils::read.csv(f, stringsAsFactors = FALSE), error = function(e) NULL)
    if (!is.null(x) && all(c("key", "value") %in% names(x)) && key %in% x$key)
      return(x$value[match(key, x$key)])
  }
  NA_real_
}
v7_check <- function(label, here, there, tol = 5e-4) {
  if (!is.finite(there)) { cat("  ", label, ": no earlier value to compare\n", sep = ""); return() }
  cat(sprintf("  %s %s: %+.4f here, %+.4f before\n",
              if (abs(here - there) < tol) "REPRODUCED" else "*** DIFFERS", label, here, there))
}

# =============================================================================
# ESTIMATORS
# =============================================================================
V7_FE <- if (exists("fe_block", mode = "function")) fe_block() else "person_id + wave^female"

# Static difference-in-differences, mothers minus fathers (03a's T1).
v7_did <- function(d, y, rhs = "post + post_f", coefs = "post_f", fe = V7_FE) {
  d <- d[!is.na(d[[y]]), , drop = FALSE]
  m <- tryCatch(feols(stats::as.formula(paste0(y, " ~ ", rhs, " | ", fe)), data = d,
                      cluster = ~person_id, notes = FALSE, warn = FALSE),
                error = function(e) NULL)
  if (is.null(m)) return(NULL)
  list(m = m, est = stats::coef(m)[coefs], se = fixest::se(m)[coefs], n = stats::nobs(m),
       mothers = dplyr::n_distinct(d$person_id[d$treated == 1 & d$female == 1 & d$post == 1]))
}
v7_lincom <- function(m, w) {
  b <- stats::coef(m)[names(w)]; V <- stats::vcov(m)[names(w), names(w)]
  c(est = sum(w * b), se = sqrt(drop(t(w) %*% V %*% w)))
}

# Sun-Abraham, fitted as 05's rr_sa() fits it: person and wave effects,
# clustered on the person, and, when k_lo and k_hi are given, the periods
# outside [k_lo, k_hi] binned at each end. With k_lo = NA nothing is binned,
# which is what CS_event_study.R and training_event_study.R estimate: their
# bin.rel list names periods the data do not hold, fixest stops on it, and
# both scripts fall back to the unbinned fit. ref_p moves the omitted
# period; iid skips the clustered covariance, as the bootstrap fits do.
v7_sa <- function(d, y, k_lo = NA_integer_, k_hi = NA_integer_, fe = "person_id + wave",
                  w = NULL, ref_p = -1L, iid = FALSE) {
  rel <- d$wave[d$cohort < 10000] - d$cohort[d$cohort < 10000]
  rel <- sort(unique(rel[is.finite(rel)]))
  lo <- if (is.na(k_lo)) numeric(0) else rel[rel < k_lo]
  hi <- if (is.na(k_hi)) numeric(0) else rel[rel > k_hi]
  bins <- c(if (length(lo) > 1L) sprintf("`%d` = c(%s)", k_lo - 1L, paste(lo, collapse = ", ")),
            if (length(hi) > 1L) sprintf("`%d` = c(%s)", k_hi + 1L, paste(hi, collapse = ", ")))
  args <- c("cohort", "wave",
            if (length(bins)) sprintf("bin.rel = list(%s)", paste(bins, collapse = ", ")),
            if (!identical(as.integer(ref_p), -1L))
              sprintf("ref.p = c(%s)", paste(ref_p, collapse = ", ")))
  f <- stats::as.formula(paste0(y, " ~ sunab(", paste(args, collapse = ", "), ") | ", fe))
  tryCatch({
    if (is.null(w)) {
      if (iid) feols(f, data = d, vcov = "iid", notes = FALSE, warn = FALSE)
      else feols(f, data = d, cluster = ~person_id, notes = FALSE, warn = FALSE)
    } else {
      wf <- stats::as.formula(paste0("~", w))
      if (iid) feols(f, data = d, weights = wf, vcov = "iid", notes = FALSE, warn = FALSE)
      else feols(f, data = d, weights = wf, cluster = ~person_id, notes = FALSE, warn = FALSE)
    }
  }, error = function(e) { cat("    sunab failed for ", y, ": ", conditionMessage(e), "\n",
                               sep = ""); NULL })
}
# Two specifications.
#   "headline"  nothing binned; the post-birth average weights every common
#               cell with k >= 0. It is \SATrainingPostATT's estimator, the
#               side.* training paths the text quotes, and R6's wage path.
#   "path"      05's rr_path_by_sex(-8, 9): periods outside -8..+9 binned
#               into the ends and left out of the gap. 05's recovery test
#               (R1rec) uses it, so the censored recovery test does too.
V7_SPEC <- list(headline = list(lo = NA_integer_, hi = NA_integer_, range = NULL),
                path     = list(lo = -8L, hi = 9L, range = c(-8L, 9L)))
v7_gap <- function(d, y, spec = "headline", fe = "person_id + wave", w = NULL,
                   ref_p = -1L, iid = FALSE) {
  sp <- V7_SPEC[[spec]]
  d  <- d[!is.na(d[[y]]), , drop = FALSE]
  if (!is.null(w)) d <- d[is.finite(d[[w]]) & d[[w]] > 0, , drop = FALSE]
  fw <- v7_sa(d[d$female == 1, , drop = FALSE], y, sp$lo, sp$hi, fe, w, ref_p, iid)
  fm <- v7_sa(d[d$female == 0, , drop = FALSE], y, sp$lo, sp$hi, fe, w, ref_p, iid)
  if (is.null(fw) || is.null(fm)) return(NULL)
  need_V <- !iid
  cw <- tryCatch(sa_cells(fw, need_V = need_V, check = is.null(w)), error = function(e) NULL)
  cm <- tryCatch(sa_cells(fm, need_V = need_V, check = is.null(w)), error = function(e) NULL)
  if (is.null(cw) || is.null(cm)) {
    cat("    sa_cells failed for ", y, "\n", sep = ""); return(NULL)
  }
  g <- tryCatch(sa_common_gap(cw, cm, k_range = sp$range), error = function(e) {
    cat("    sa_common_gap failed for ", y, ": ", conditionMessage(e), "\n", sep = ""); NULL })
  if (is.null(g)) return(NULL)
  list(fw = fw, fm = fm, cw = cw, cm = cm, g = g, n = stats::nobs(fw) + stats::nobs(fm),
       post = c(est = unname(g$post[["est"]]), se = unname(g$post[["se"]])),
       path = g$path)
}
# One arm on its own weights, k by k, with its covariance: the series
# Figure 2 draws for mothers and for fathers.
v7_arm <- function(cells, range) {
  f <- cells$cells; f <- f[f$k >= range[1] & f$k <= range[2], , drop = FALSE]
  ks <- sort(unique(f$k))
  A <- matrix(0, length(ks), nrow(f), dimnames = list(ks, f$term))
  for (j in seq_along(ks)) { r <- f$k == ks[j]; A[j, f$term[r]] <- f$n[r] / sum(f$n[r]) }
  b <- drop(A %*% f$est)
  V <- A %*% cells$V[f$term, f$term, drop = FALSE] %*% t(A)
  data.frame(event_time = ks, est = unname(b), se = sqrt(pmax(diag(V), 0)))
}
v7_window <- function(g, late, early = NULL) {
  il <- g$k %in% late; ie <- if (is.null(early)) rep(FALSE, length(g$k)) else g$k %in% early
  if (!any(il) || (!is.null(early) && !any(ie))) return(c(est = NA_real_, se = NA_real_))
  cv <- il / sum(il) - (if (is.null(early)) 0 else ie / sum(ie))
  c(est = sum(cv * g$g), se = sqrt(drop(t(cv) %*% g$V %*% cv)))
}
v7_leads <- function(g, leads) {
  i <- which(g$k %in% leads)
  if (!length(i)) return(NA_real_)
  st <- tryCatch(drop(t(g$g[i]) %*% solve(g$V[i, i, drop = FALSE]) %*% g$g[i]),
                 error = function(e) NA_real_)
  stats::pchisq(st, length(i), lower.tail = FALSE)
}
v7_at <- function(g, k) { i <- match(k, g$k); c(est = g$g[i], se = sqrt(g$V[i, i])) }
# One summary (mean, min or max) of a drawn series over some horizons, NA
# when none of them is drawn. The TEXT CHECKS read the figures through it.
v7_pm <- function(path, ks, f = mean, col = "gap") {
  x <- path[[col]][path$event_time %in% ks]
  x <- x[is.finite(x)]
  if (length(x)) f(x) else NA_real_
}
# The precision rule of Online Appendix D.1: the first horizon after the
# birth whose standard error exceeds three times the birth-wave one.
v7_rule_k <- function(path) {
  s0 <- path$se[path$event_time == 0]
  bad <- path$event_time[path$event_time > 0 & path$se > 3 * s0]
  if (length(bad)) min(bad) else NA_real_
}
v7_base <- function(d, y)
  mean(d[[y]][d$treated == 1 & d$female == 1 & !is.na(d$k) & d$k >= -3 & d$k <= -1],
       na.rm = TRUE)

# =============================================================================
# S. SECOND BIRTHS
# =============================================================================
# A second birth is dated to the first wave after the first birth in which
#   (a) the count of the parent's own children reaches one more than the
#       count at the first birth (two, or three after twins), or
#   (b) from two waves after the first birth on, the life-event item reports
#       a new child.
# A report one wave after the first birth is not counted on its own: it may
# be the first birth reported late, or twice by interviews less than twelve
# months apart. The count is the larger of children ever had and own
# children, resident or not, whichever is answered.
v7_block("S: second births", local({
  tr <- v7_ev[v7_ev$treated == 1 & !is.na(v7_ev$k), , drop = FALSE]
  cc <- intersect(c("total_children_ever_had", "total_own_children"), names(tr))
  if (!length(cc)) stop("neither total_children_ever_had nor total_own_children is on ev")
  cnt <- do.call(pmax, c(lapply(cc, function(v) v7_num(tr, v)), list(na.rm = TRUE)))
  rep <- if ("had_child_this_wave" %in% names(tr))
           as.numeric(v7_to01(tr$had_child_this_wave) %in% 1)
         else if ("event_child" %in% names(tr)) as.numeric(v7_num(tr, "event_child") %in% 2)
         else rep(0, nrow(tr))
  tr$cnt <- cnt; tr$rep <- rep
  first_or <- function(x) if (length(x)) min(x) else NA_real_
  sb <- tr %>% group_by(person_id) %>%
    mutate(base = { x <- cnt[k <= 0]; x <- x[is.finite(x)]; if (length(x)) max(x) else NA_real_ },
           need = ifelse(is.na(base), 1, pmax(base, 1)) + 1,
           sigA = k >= 1 & is.finite(cnt) & cnt >= need,
           sigB = k >= 2 & rep == 1) %>%
    summarise(female = dplyr::first(female), cohort = dplyr::first(cohort),
              sA = first_or(wave[sigA]), sB = first_or(wave[sigB]),
              rep0 = as.integer(any(rep[k == 0] == 1)), .groups = "drop") %>%
    mutate(s_wave = pmin(sA, sB, na.rm = TRUE),
           source = dplyr::case_when(is.na(s_wave) ~ "none",
                                     !is.na(sA) & !is.na(sB) & sA == sB ~ "both",
                                     !is.na(sA) & sA == s_wave ~ "count",
                                     TRUE ~ "report"))
  v7$sb <- sb
  obs <- tr %>% select(person_id, wave, k) %>%
    left_join(sb %>% select(person_id, female, s_wave), by = "person_id") %>%
    mutate(had2 = !is.na(s_wave) & s_wave <= wave)
  byk <- obs %>% filter(k >= 0, k <= 10) %>% group_by(k, female) %>%
    summarise(n = dplyr::n(), share = mean(had2), .groups = "drop")
  byk_pool <- obs %>% filter(k >= 0, k <= 10) %>% group_by(k) %>%
    summarise(n = dplyr::n(), share = mean(had2), .groups = "drop")
  v7$sb_byk <- byk; v7$sb_pool <- byk_pool
  wide <- byk %>% mutate(sex = ifelse(female == 1, "mothers", "fathers")) %>%
    select(k, sex, n, share) %>%
    tidyr::pivot_wider(names_from = sex, values_from = c(n, share))
  print(as.data.frame(wide), digits = 3, row.names = FALSE)
  v7_csv(as.data.frame(wide), "S_second_births_by_k.csv")
  v7_csv(sb %>% count(female, source), "S_dating_sources.csv")
  cat(sprintf("  parents with a second birth in the panel: %d of %d (%.1f%%)\n",
              sum(!is.na(sb$s_wave)), nrow(sb), 100 * mean(!is.na(sb$s_wave))))
  cat("  dated by: ", paste(names(table(sb$source)), table(sb$source), collapse = ", "), "\n")

  s5 <- byk[byk$k == 5, ]
  v7_reg("v7.sb.share5.mothers.pct", s5$share[s5$female == 1], 0, 100,
         note = "share of mothers observed at k = 5 who have had a second child")
  v7_reg("v7.sb.share5.fathers.pct", s5$share[s5$female == 0], 0, 100,
         note = "share of fathers observed at k = 5 who have had a second child")
  v7_reg("v7.sb.n5.mothers", s5$n[s5$female == 1], 0)
  v7_reg("v7.sb.n5.fathers", s5$n[s5$female == 0], 0)
  v7_reg("v7.sb.ever.pct", mean(!is.na(sb$s_wave)), 0, 100,
         note = "treated parents with a second birth observed in the panel")
  dated <- sb[!is.na(sb$s_wave), ]
  v7_reg("v7.sb.count_dated.pct", mean(dated$source %in% c("count", "both")), 0, 100,
         note = "second births dated by the count of own children")

  # The censored frames: each parent's person-waves end at the wave before
  # a second birth. Never-treated persons are untouched.
  cut <- sb %>% select(person_id, s_wave)
  cens <- function(d) {
    d <- d %>% left_join(cut, by = "person_id")
    keep <- d$treated == 0 | is.na(d$s_wave) | d$wave < d$s_wave
    out <- d[keep, setdiff(names(d), "s_wave"), drop = FALSE]
    as.data.frame(out)
  }
  v7$ev_c  <- cens(v7_ev)
  v7$emp_c <- cens(v7_emp)
  cat(sprintf("  censored employed frame: %s of %s person-waves\n",
              format(nrow(v7$emp_c), big.mark = ","), format(nrow(v7_emp), big.mark = ",")))
}))
if (is.null(v7$emp_c)) stop("Block S failed; nothing else can run.", call. = FALSE)
v7_emp_c <- v7$emp_c; v7_ev_c <- v7$ev_c

# =============================================================================
# C. THE HEADLINE AND THE PATHS, CENSORED AND NOT
# =============================================================================
# The headline is workplace paid-time training on the employed (Table 2).
# v-v9, 14 December 2026: the figures draw it too; before v9 they drew
# paid-time training at any place;
# each path is unbinned and drawn from -8 to +9.
V7_FIG_K <- -8:9
v7_win <- function(g, ks) v7_window(g, ks)            # simple mean of the path over ks
v7_block("C: headline and paths, censored at a second birth", local({
  unc <- v7_gap(v7_emp, "E1", "headline")
  cen <- v7_gap(v7_emp_c, "E1", "headline")
  if (is.null(unc) || is.null(cen)) stop("the headline fits failed")
  v7$hl_unc <- unc; v7$hl_cen <- cen
  cat("  Sun-Abraham average, employed, workplace paid time:\n")
  cat(sprintf("    all person-waves          %+.4f (SE %.4f) on %s\n", unc$post[1], unc$post[2],
              format(unc$n, big.mark = ",")))
  cat(sprintf("    censored at second birth  %+.4f (SE %.4f) on %s\n", cen$post[1], cen$post[2],
              format(cen$n, big.mark = ",")))
  # REPRODUCTION. The uncensored average must equal \SATrainingPostATT,
  # which CS_event_study.R writes to cs_post_period_att.csv, or the censored
  # one is not the same estimator on fewer rows.
  f <- td_out("results", "cs_post_period_att.csv")
  v7$repro <- NA
  if (file.exists(f)) {
    cs <- utils::read.csv(f, stringsAsFactors = FALSE)
    r <- cs[cs$sex == "gap" & cs$outcome == "jttpewt_emp", ]
    if (nrow(r) == 1L) {
      v7$repro <- abs(r$att - unc$post[["est"]]) < 5e-4
      cat(sprintf("  %s: the headline is %+.4f in cs_post_period_att.csv, %+.4f here\n",
                  if (isTRUE(v7$repro)) "REPRODUCED" else "*** NOT REPRODUCED",
                  r$att, unc$post[["est"]]))
    }
  } else cat("  cs_post_period_att.csv not found; reproduction not checked\n")
  base <- v7_base(v7_emp, "E1")
  v7_reg("v7.cens.sa.est", cen$post[["est"]], 4)
  v7_reg("v7.cens.sa.se", cen$post[["se"]], 4)
  v7_reg("v7.cens.sa.n", cen$n, 0)
  v7_reg("v7.cens.sa.pp", abs(cen$post[["est"]]), 1, 100,
         note = "censored headline, percentage points, magnitude")
  v7_reg("v7.cens.sa.pct", abs(cen$post[["est"]]) / base, 0, 100,
         note = "censored headline as a percent of women's pre-birth base")
  v7_reg("v7.cens.sa.ppd", cen$post[["est"]], 1, 100, sign = TRUE,
         note = "censored headline, signed percentage points")
  v7_reg("v7.cens.sa.rel.pct", cen$post[["est"]] / unc$post[["est"]], 0, 100,
         note = "censored headline as a percent of the headline on all person-waves")
  v7_keep("headline", unc$post[["est"]])
  v7_keep("cens_rel", cen$post[["est"]] / unc$post[["est"]])
  v7_reg("v7.unc.sa.est", unc$post[["est"]], 4, note = "reproduces SATrainingPostATT")
  st_u <- v7_did(v7_emp, "E1"); st_c <- v7_did(v7_emp_c, "E1")
  v7$static <- list(unc = st_u, cen = st_c)
  if (!is.null(st_u))
    v7_check("static, employed (R1R4)", st_u$est,
             v7_pn_value("R1R4.all.kge0.E1.paid_time_workplace_the_paper_s_measure.est"))
  if (!is.null(st_c)) {
    v7_reg("v7.cens.static.est", st_c$est, 3); v7_reg("v7.cens.static.se", st_c$se, 3)
  }

  # The figure series: all person-waves, censored, and with age effects.
  y_fig <- "E1"   # v-v9, 14 December 2026: the workplace item, as in the tables
  v7$y_fig <- y_fig
  pu <- v7_gap(v7_emp, y_fig); pc <- v7_gap(v7_emp_c, y_fig)
  pa <- if (all(is.na(v7_emp$AGE))) NULL else
    v7_gap(v7_emp[!is.na(v7_emp$AGE), ], y_fig, fe = "person_id + wave + AGE")
  v7$p_unc <- pu; v7$p_cen <- pc; v7$p_age <- pa
  # v-v9, 14 December 2026: what Section 5.2 reads off Figure 1's solid line.
  if (!is.null(pu)) {
    pth <- pu$path
    a0 <- v7_at(pu$g, 0)
    v7_reg("v7.fig.unc.k0.est", a0[["est"]], 3); v7_reg("v7.fig.unc.k0.se", a0[["se"]], 3)
    v7_reg("v7.fig.unc.k08.max", v7_pm(pth, 0:8, max), 3,
           note = "largest point of the path over k = 0..8")
    v7_reg("v7.fig.unc.k08.min", v7_pm(pth, 0:8, min), 3,
           note = "smallest point of the path over k = 0..8")
    lp <- v7_leads(pu$g, V7_LEADS)
    v7_reg("v7.fig.unc.leads.p", lp, 2, note = "joint test of the leads, k = -8..-2")
    v7_keep("fig_leads_p", lp)
    s0 <- pth$se[pth$event_time == 0]; s10 <- pth$se[pth$event_time == 10]
    v7_reg("v7.fig.unc.se_ratio_10_0", if (length(s0) && length(s10)) s10 / s0 else NA_real_,
           1, note = "standard error at k = 10 over that at k = 0")
    v7_keep("fig_rule_k", v7_rule_k(pth))
  }
  # The series the text quotes from training_event_study.R, for comparison:
  # the solid line of Figure 1 should be the path the text describes.
  ft <- td_out("results", "training_event_study_results.rds")
  if (file.exists(ft) && !is.null(pu)) {
    te <- readRDS(ft)
    nm <- paste("employed_only gap", if (y_fig == "E2") "training_paid_time" else "jttpewt_any")
    if (is.data.frame(te[[nm]])) {
      m <- merge(te[[nm]], pu$path, by = "event_time", suffixes = c("_te", "_v7"))
      m <- m[m$event_time %in% V7_FIG_K, ]
      cat(sprintf(paste("  figure series against training_event_study.R, k = -8..9:",
                        "largest difference %.4f\n"), max(abs(m$gap_te - m$gap_v7))))
    }
  }
  if (!is.null(pu) && !is.null(pc)) {
    tb <- merge(pu$path, pc$path, by = "event_time", suffixes = c("_all", "_censored"))
    tb <- tb[tb$event_time %in% V7_FIG_K, ]
    print(transform(tb, gap_all = round(gap_all, 4), gap_censored = round(gap_censored, 4),
                    se_all = round(se_all, 4), se_censored = round(se_censored, 4)),
          row.names = FALSE)
    v7_csv(tb, "C_paths_all_and_censored.csv")
    a0 <- v7_at(pc$g, 0)
    v7_reg("v7.cens.k0.est", a0[["est"]], 3); v7_reg("v7.cens.k0.se", a0[["se"]], 3)
    for (nm in c("unc", "cens")) {
      g <- if (nm == "unc") pu$g else pc$g
      w <- v7_win(g, 0:9)
      v7_reg(sprintf("v7.fig.%s.win09.est", nm), w[["est"]], 3,
             note = "figure series, simple mean of the path over k = 0..9")
      v7_reg(sprintf("v7.fig.%s.win09.se", nm), w[["se"]], 3)
    }
    rk <- v7_rule_k(pc$path)
    v7_reg("v7.cens.rule_k", rk, 0,
           note = "first horizon whose SE exceeds three times the birth-wave SE, censored")
    if (is.finite(rk))
      v7_reg("v7.cens.rule_k.mothers",
             dplyr::n_distinct(v7_emp_c$person_id[v7_emp_c$treated == 1 & v7_emp_c$female == 1 &
                                                    v7_emp_c$k %in% rk]), 0,
             note = "employed mothers in the censored frame at that horizon")
    s <- pc$path$event_time[pc$path$event_time %in% 0:9 &
                              abs(pc$path$gap / pc$path$se) >= 1.96]
    v7_reg("v7.cens.lastsig_k", if (length(s)) max(s) else NA_real_, 0,
           note = "last horizon up to 9 at which the censored path clears the 5 percent level")
    v7_reg("v7.cens.nsig09", length(s), 0,
           note = "horizons 0..9 at which the censored path clears the 5 percent level")
    # v-v9c, 14 December 2026: Section 5.2 says the dashed line stays close to
    # the solid one through the second year, then is noisier and mostly above
    # it. Keep the largest distance through k = 2 in the dashed line's own
    # standard errors; from k = 3, the share of horizons at which it lies
    # above; and its standard error over the solid line's, early and late.
    kk <- is.finite(tb$se_censored) & tb$se_censored > 0 & is.finite(tb$se_all) &
      tb$se_all > 0
    k2 <- kk & tb$event_time <= 2
    v7_keep("cens_maxz_k2", if (any(k2))
      max(abs(tb$gap_censored - tb$gap_all)[k2] / tb$se_censored[k2]) else NA_real_)
    ke <- kk & tb$event_time %in% 0:2; kl <- kk & tb$event_time >= 3
    v7_keep("cens_above_late", if (any(kl))
      mean(tb$gap_censored[kl] > tb$gap_all[kl]) else NA_real_)
    v7_keep("cens_seratio_early", if (any(ke))
      mean(tb$se_censored[ke] / tb$se_all[ke]) else NA_real_)
    v7_keep("cens_seratio_late", if (any(kl))
      mean(tb$se_censored[kl] / tb$se_all[kl]) else NA_real_)
  }
  # Section 6.2 sets Figure 1's training path against the tenure path.
  if (!is.null(pu)) for (ks in list(0:3, 4:7, 6:9, 8:9))
    v7_keep(sprintf("tr_k%d%d", min(ks), max(ks)), v7_pm(pu$path, ks))
  if (!is.null(pa)) {
    w <- v7_win(pa$g, 0:9)
    v7_reg("v7.fig.age.win09.est", w[["est"]], 3,
           note = "figure series with age fixed effects, simple mean over k = 0..9")
    v7_reg("v7.fig.age.win09.se", w[["se"]], 3)
    if (!is.null(pu)) {
      m <- merge(pu$path, pa$path, by = "event_time", suffixes = c("_all", "_age"))
      m <- m[m$event_time %in% V7_FIG_K, ]
      v7_reg("v7.fig.age.maxdiff", max(abs(m$gap_all - m$gap_age)), 3,
             note = "largest distance between the age-effects line and the solid line, k = -8..9")
      # v-v9c, 14 December 2026: Section 5.2 says the dotted line stays close
      # to the solid one; keep the largest distance in its own standard errors.
      ok <- is.finite(m$se_age) & m$se_age > 0
      v7_keep("age_maxz", if (any(ok))
        max(abs(m$gap_age - m$gap_all)[ok] / m$se_age[ok]) else NA_real_)
    }
  }
  # Figure 2's arms, censored and not.
  arms <- list()
  for (nm in c("unc", "cen")) {
    p <- if (nm == "unc") pu else pc
    if (is.null(p)) next
    for (sx in c("w", "m")) {
      a <- v7_arm(if (sx == "w") p$cw else p$cm, range(V7_FIG_K))
      a$sex <- if (sx == "w") "Mothers vs never-mothers" else "Fathers vs childless men"
      a$sample <- if (nm == "unc") "All person-waves" else "Censored at a second birth"
      arms[[length(arms) + 1L]] <- a
    }
  }
  v7$arms <- do.call(rbind, arms)
  if (!is.null(v7$arms)) v7_csv(v7$arms, "C_which_side_arms.csv")
  # What Section 5.2 reads off Figure 2's solid lines: the mean lead from -8
  # to -2, and the means over 4 to 7 and over 8 to 9, for each side.
  wins <- list(lead = -8:-2, k47 = 4:7, k89 = 8:9)
  for (sx in c("w", "m")) {
    a <- v7$arms
    if (!is.null(a))
      a <- a[a$sample == "All person-waves" &
               a$sex == c(w = "Mothers vs never-mothers", m = "Fathers vs childless men")[[sx]], ]
    for (wn in names(wins))
      v7_keep(paste0("arm_", sx, "_", wn),
              if (is.null(a) || !nrow(a)) NA_real_ else v7_pm(a, wins[[wn]], col = "est"))
  }
  # Each arm's own post-birth average, its cells weighted by their counts, as
  # fixest aggregates them (the trpost.* keys the text quotes beside Figure 2).
  armpost <- function(cells) {
    f <- cells$cells; a <- ifelse(f$k >= 0, f$n, 0); a <- a / sum(a)
    V <- cells$V[f$term, f$term, drop = FALSE]
    c(est = sum(a * f$est), se = sqrt(drop(t(a) %*% V %*% a)))
  }
  for (nm in c("unc", "cens")) {
    p <- if (nm == "unc") pu else pc
    if (is.null(p)) next
    for (sx in c("mothers", "fathers")) {
      a <- armpost(if (sx == "mothers") p$cw else p$cm)
      v7_reg(sprintf("v7.%s.arm.%s.post", nm, sx), a[["est"]], 3)
      v7_reg(sprintf("v7.%s.arm.%s.post.se", nm, sx), a[["se"]], 3)
    }
  }
  if (!is.null(pu)) {   # v-v9, 14 December 2026: either item
    a <- armpost(pu$cw)
    v7_check("mothers' arm, post-birth average (trpost)", a[["est"]],
             v7_pn_value(paste0("trpost.employed_only.women.",
                                if (y_fig == "E2") "training_paid_time" else
                                  "jttpewt_any", ".att")))
  }
}))

# =============================================================================
# I. THE INDEX SCALE
# =============================================================================
# The model compares the shift in log-odds of paid-time training with that
# of own-time training when no paid-time training took place (Section 3).
# The stack therefore pairs workplace paid time with workplace own time
# ALONE; the pair Table 2 uses, which counts own time taken beside paid
# time, is fitted beside it. A logit with person-by-outcome effects would
# drop every person-outcome with no variation, most own-time ones, so the
# person effects enter as Mundlak means of the time-varying regressors.
if (v7_run("I")) v7_block("I: index scale, stacked logit with person means", local({
  one <- function(e, o, label) {
    d <- v7_emp[!is.na(v7_emp[[e]]) & !is.na(v7_emp[[o]]), , drop = FALSE]
    keep <- c("person_id", "wave", "female", "post", "post_f", "treated", "k")
    s <- rbind(data.frame(d[keep], y = d[[e]], src = 1L),
               data.frame(d[keep], y = d[[o]], src = 0L))
    s$post_src <- s$post * s$src; s$post_f_src <- s$post_f * s$src
    s <- s %>% group_by(person_id, src) %>%
      mutate(m_post = mean(post), m_post_f = mean(post_f), m_post_src = mean(post_src),
             m_post_f_src = mean(post_f_src), m_wave = mean(wave), n_w = dplyr::n()) %>%
      ungroup() %>% as.data.frame()
    m <- feglm(y ~ post + post_f + post_src + post_f_src + m_post + m_post_f + m_post_src +
                 m_post_f_src + m_wave + n_w | wave^female^src,
               data = s, family = binomial("logit"), cluster = ~person_id,
               notes = FALSE, warn = FALSE)
    b  <- v7_lincom(m, c(post_f_src = 1))
    pw <- v7_lincom(m, c(post_f = 1, post_f_src = 1))
    ow <- v7_lincom(m, c(post_f = 1))
    data.frame(pair = label, beta = b[["est"]], beta_se = b[["se"]],
               beta_p = v7_p(b[["est"]], b[["se"]]),
               paid = pw[["est"]], paid_se = pw[["se"]], own = ow[["est"]], own_se = ow[["se"]],
               n = stats::nobs(m), base_e = v7_base(d, e), base_o = v7_base(d, o),
               stringsAsFactors = FALSE)
  }
  tab <- rbind(one("E1", "O1a", "paid time against own time alone (the model's pair)"),
               one("E1", "O1",  "paid time against own time at the workplace (Table 2's pair)"))
  print(data.frame(lapply(tab, function(v) if (is.numeric(v)) round(v, 4) else v)),
        row.names = FALSE)
  v7_csv(tab, "I_index_scale.csv")
  a <- tab[1, ]; w <- tab[2, ]
  v7_reg("v7.idx.beta.est", a$beta, 3); v7_reg("v7.idx.beta.se", a$beta_se, 3)
  v7_reg("v7.idx.beta.p", a$beta_p, 2); v7_reg("v7.idx.n", a$n, 0)
  v7_reg("v7.idx.paid.est", a$paid, 3); v7_reg("v7.idx.paid.se", a$paid_se, 3)
  v7_reg("v7.idx.own.est", a$own, 3);   v7_reg("v7.idx.own.se", a$own_se, 3)
  v7_reg("v7.idx.wp.beta.est", w$beta, 3); v7_reg("v7.idx.wp.beta.se", w$beta_se, 3)
  v7_reg("v7.idx.wp.beta.p", w$beta_p, 2); v7_reg("v7.idx.wp.n", w$n, 0)
  v7_reg("v7.idx.base_oalone", a$base_o, 3,
         note = "own time alone at the workplace, future mothers, k = -3..-1")
  v7_reg("v7.idx.base_oalone.pct", a$base_o, 1, 100)
  cat(sprintf("  future mothers' paid-time base here: %.4f (the text types 0.298)\n", a$base_e))
  v7_check("own time alone, future mothers' base (Grown)", a$base_o,
           v7_pn_value("Grown.pure_own.base_rate"), tol = 2e-3)
  ratio <- (a$base_e * (1 - a$base_e)) / (a$base_o * (1 - a$base_o))
  v7_reg("v7.lemma.ratio_alone", ratio, 0,
         note = "Lemma 1: points moved by an equal index shift, paid over own time alone")
  # Lambda_W = O / (1 - P) on the same bases, and the most that substitution
  # can raise own-time training against the headline fall (Proposition 1).
  lamW <- a$base_o / (1 - a$base_e)
  v7_reg("v7.lambdaW.pct", lamW, 1, 100, note = "O / (1 - P), future mothers before the birth")
  if (!is.null(v7$hl_unc))
    v7_reg("v7.subst.max.pp", lamW * abs(v7$hl_unc$post[["est"]]), 1, 100,
           note = "Lambda_W times the headline fall, percentage points")
  v7_keep("idx_beta", a$beta); v7_keep("idx_p", a$beta_p)
  v7_keep("idx_wp_beta", w$beta); v7_keep("idx_wp_p", w$beta_p)
}))

# =============================================================================
# H. HOURS: REWEIGHTING TO PRE-BIRTH HOURS
# =============================================================================
# Each parent's post-birth person-waves are reweighted so that, at every
# event time, their usual weekly hours follow the distribution their sex
# had in the three waves before the birth (in the five bands of 05's R7).
# The weight on band b at event time k is p_pre(b) / p_k(b), by sex, with
# k >= 8 pooled as the headline bins it; weights are capped at V7_W_CAP.
# Never-treated person-waves and pre-birth ones keep a weight of one. The
# reweighted Sun-Abraham average is the fall had hours stayed where they
# were, IF hours move training for mothers after a birth as they do before
# it. The person bootstrap recomputes the weights in every replicate.
v7_dfl_w <- function(d, cap = V7_W_CAP) {
  d$w_dfl <- 1; d$capped <- FALSE
  for (sx in c(0, 1)) {
    pre <- d$treated == 1 & d$female == sx & !is.na(d$k) & d$k >= -3 & d$k <= -1
    p_pre <- prop.table(table(factor(d$HB[pre], levels = V7_HBANDS)))
    post <- which(d$treated == 1 & d$female == sx & !is.na(d$k) & d$k >= 0)
    kk <- pmin(d$k[post], 8)
    for (kv in unique(kk)) {
      i <- post[kk == kv]
      p_k <- prop.table(table(factor(d$HB[i], levels = V7_HBANDS)))
      w <- as.numeric(p_pre[as.character(d$HB[i])] / p_k[as.character(d$HB[i])])
      d$capped[i] <- is.finite(w) & w > cap
      d$w_dfl[i] <- pmin(ifelse(is.finite(w), w, NA_real_), cap)
    }
  }
  d
}
if (v7_run("H")) v7_block("H: hours, reweighted to pre-birth hours", local({
  run <- function(d0, boot) {
    d <- d0[!is.na(d0$HB), , drop = FALSE]
    d <- v7_dfl_w(d)
    unw <- v7_gap(d, "E1", "headline"); rw <- v7_gap(d, "E1", "headline", w = "w_dfl")
    if (is.null(unw) || is.null(rw)) stop("the hours fits failed")
    out <- list(unw = unw$post, rw = rw$post, n = rw$n,
                capped = mean(d$capped[d$treated == 1 & !is.na(d$k) & d$k >= 0]),
                share = 1 - rw$post[["est"]] / unw$post[["est"]], bt = NULL)
    if (boot > 0L) {
      set.seed(V7_SEED)
      by_p <- split(seq_len(nrow(d0)), as.character(d0$person_id)); ids <- names(by_p)
      bt <- matrix(NA_real_, boot, 3, dimnames = list(NULL, c("unw", "rw", "share")))
      t0 <- Sys.time()
      for (b in seq_len(boot)) {
        draw <- sample(ids, length(ids), replace = TRUE); rows <- by_p[draw]
        db <- d0[unlist(rows, use.names = FALSE), , drop = FALSE]
        db$person_id <- rep.int(seq_along(draw), lengths(rows))
        db <- v7_dfl_w(db[!is.na(db$HB), , drop = FALSE])
        u <- v7_gap(db, "E1", "headline", iid = TRUE)
        r <- v7_gap(db, "E1", "headline", w = "w_dfl", iid = TRUE)
        if (!is.null(u) && !is.null(r))
          bt[b, ] <- c(u$post[["est"]], r$post[["est"]], 1 - r$post[["est"]] / u$post[["est"]])
        if (b %% 25L == 0L || b == boot)
          cat(sprintf("    bootstrap %d of %d (%.1f min)\n", b, boot,
                      as.numeric(difftime(Sys.time(), t0, units = "mins"))))
      }
      out$bt <- bt
    }
    out
  }
  # v-v9, 14 December 2026: block Q bootstraps every share, this one too.
  res <- run(v7_emp, if (v7_run("Q")) 0L else V7_BOOT_B)
  rc  <- tryCatch(run(v7_emp_c, 0L), error = function(e) NULL)
  v7$dfl <- res; v7$dfl_c <- rc
  cat(sprintf("  hours observed: Sun-Abraham average %+.4f (SE %.4f)\n", res$unw[1], res$unw[2]))
  cat(sprintf("  reweighted to pre-birth hours:     %+.4f (SE %.4f, clustered)\n",
              res$rw[1], res$rw[2]))
  cat(sprintf("  share hours account for: %.1f%% | weights capped: %.2f%% of post-birth rows\n",
              100 * res$share, 100 * res$capped))
  v7_reg("v7.dfl.unw.est", res$unw[["est"]], 3)
  v7_reg("v7.dfl.rw.est", res$rw[["est"]], 3)
  v7_reg("v7.dfl.share.pct", res$share, 0, 100,
         note = "1 - reweighted / unweighted Sun-Abraham average, hours observed")
  v7_keep("dfl_share", res$share)
  v7_reg("v7.dfl.capped.pct", res$capped, 1, 100)
  v7_reg("v7.dfl.n", res$n, 0)
  sm <- data.frame(stat = c("unweighted", "reweighted", "share"),
                   est = c(res$unw[["est"]], res$rw[["est"]], res$share),
                   se_clustered = c(res$unw[["se"]], res$rw[["se"]], NA_real_),
                   boot_se = NA_real_, lo = NA_real_, hi = NA_real_)
  if (!is.null(res$bt)) {
    bt <- res$bt[stats::complete.cases(res$bt), , drop = FALSE]
    ok <- nrow(bt) >= max(2L, floor(0.9 * V7_BOOT_B))
    q <- function(v, p) if (ok) unname(stats::quantile(v, p)) else NA_real_
    sm$boot_se <- c(if (ok) stats::sd(bt[, "unw"]) else NA, if (ok) stats::sd(bt[, "rw"]) else NA,
                    if (ok) stats::sd(bt[, "share"]) else NA)
    sm$lo <- c(q(bt[, "unw"], .025), q(bt[, "rw"], .025), q(bt[, "share"], .025))
    sm$hi <- c(q(bt[, "unw"], .975), q(bt[, "rw"], .975), q(bt[, "share"], .975))
    cat(sprintf("  bootstrap: %d usable of %d; share 95%% interval %.1f%% to %.1f%%\n",
                nrow(bt), V7_BOOT_B, 100 * sm$lo[3], 100 * sm$hi[3]))
    v7_reg("v7.dfl.rw.se", sm$boot_se[2], 3, note = "person bootstrap")
    v7_reg("v7.dfl.share.lo.pct", sm$lo[3], 0, 100, note = "bootstrap percentile")
    v7_reg("v7.dfl.share.hi.pct", sm$hi[3], 0, 100, note = "bootstrap percentile")
    v7_reg("v7.dfl.B", nrow(bt), 0)
  }
  print(sm, digits = 4, row.names = FALSE)
  v7_csv(sm, "H_hours_reweighted.csv")
  if (!is.null(rc)) v7_reg("v7.dfl.cens.rw.est", rc$rw[["est"]], 3)
}))

# =============================================================================
# J. JOB STAGE
# =============================================================================
# Training is front-loaded in a job, and employer tenure changes within
# person, so person effects do not absorb the stage of the job. Four pieces:
#   (1) event studies, mothers minus fathers, of starting a new job (tenure
#       under a year), of employer tenure, and of changing employer;
#   (2) the headline on established jobs, tenure of two years or more;
#   (3) the headline net of tenure, with tenure gradients estimated within
#       person on the never-treated, by sex (05's R7 transport, for tenure);
#   (4) the fall for mothers who started their job within two years before
#       the birth against those with longer tenure, both against fathers.
if (v7_run("J")) v7_block("J: job stage", local({
  if (all(is.na(v7_emp$TEN))) stop("tenure_employer is not on ev")
  d <- v7_emp
  d$NJ <- ifelse(is.na(d$TEN), NA_real_, as.numeric(d$TEN < 1))
  d$TENc <- pmin(d$TEN, 30)
  ys <- c(NJ = "Started a new job in the last year", TENc = "Employer tenure (years)",
          JCHG = "Changed employer in the last year")
  paths <- list(); posts <- list()
  for (y in names(ys)) {
    if (all(is.na(d[[y]]))) next
    g <- v7_gap(d, y, "path")
    if (is.null(g)) next
    paths[[y]] <- cbind(outcome = ys[[y]], g$path)
    posts[[y]] <- data.frame(outcome = y, est = g$post[["est"]], se = g$post[["se"]],
                             early = v7_window(g$g, 1:3)[["est"]],
                             early_se = v7_window(g$g, 1:3)[["se"]])
    # What Section 6.2 reads off Figure 3: the smallest lead from -8 to -2,
    # the mean of those leads, the birth wave, and the largest point from
    # 6 to 9. Kept for the TEXT CHECKS; nothing is registered.
    nm <- c(NJ = "newjob", TENc = "tenure", JCHG = "change")[[y]]
    v7_keep(paste0("job_", nm, "_leadmin"), v7_pm(g$path, -8:-2, min))
    v7_keep(paste0("job_", nm, "_lead"), v7_pm(g$path, -8:-2))
    v7_keep(paste0("job_", nm, "_k0"), v7_pm(g$path, 0))
    v7_keep(paste0("job_", nm, "_k69max"), v7_pm(g$path, 6:9, max))
  }
  pt <- do.call(rbind, posts); v7$job_paths <- do.call(rbind, paths)
  print(pt, digits = 3, row.names = FALSE)
  v7_csv(pt, "J_job_outcomes_post.csv"); v7_csv(v7$job_paths, "J_job_outcome_paths.csv")
  for (i in seq_len(nrow(pt))) {
    key <- c(NJ = "newjob", TENc = "tenure", JCHG = "change")[[pt$outcome[i]]]
    dg <- if (key == "tenure") 2L else 3L
    v7_reg(paste0("v7.job.", key, ".post.est"), pt$est[i], dg)
    v7_reg(paste0("v7.job.", key, ".post.se"), pt$se[i], dg)
    v7_reg(paste0("v7.job.", key, ".early.est"), pt$early[i], dg,
           note = "average over k = 1..3")
    v7_reg(paste0("v7.job.", key, ".early.se"), pt$early_se[i], dg)
    if (key %in% c("newjob", "change")) {
      v7_reg(paste0("v7.job.", key, ".early.pp"), abs(pt$early[i]), 1, 100)
      v7_reg(paste0("v7.job.", key, ".early.sepp"), pt$early_se[i], 1, 100)
    }
    v7_keep(paste0("job_", key, "_early"), pt$early[i])
  }

  # (2) Established jobs.
  run2 <- function(dd) {
    dt <- dd[!is.na(dd$TEN), , drop = FALSE]
    list(all = v7_gap(dt, "E1", "headline"),
         est = v7_gap(dt[dt$TEN >= 2, , drop = FALSE], "E1", "headline"))
  }
  r2 <- run2(d); r2c <- run2(v7_emp_c)
  v7$js <- r2; v7$js_c <- r2c
  if (!is.null(r2$all) && !is.null(r2$est)) {
    cat(sprintf("  tenure observed: %+.4f (SE %.4f) | tenure >= 2: %+.4f (SE %.4f) on %s\n",
                r2$all$post[1], r2$all$post[2], r2$est$post[1], r2$est$post[2],
                format(r2$est$n, big.mark = ",")))
    v7_reg("v7.js.all.est", r2$all$post[["est"]], 3)
    v7_reg("v7.js.est.est", r2$est$post[["est"]], 3); v7_reg("v7.js.est.se", r2$est$post[["se"]], 3)
    v7_reg("v7.js.est.pp", abs(r2$est$post[["est"]]), 1, 100)
    v7_reg("v7.js.est.ppd", r2$est$post[["est"]], 1, 100, sign = TRUE)
    v7_reg("v7.js.est.n", r2$est$n, 0)
    rel <- r2$est$post[["est"]] / r2$all$post[["est"]]
    v7_reg("v7.js.est.rel.pct", rel, 0, 100,
           note = "established-jobs estimate as a percent of the estimate with tenure observed")
    v7_keep("js_rel", rel)
  }
  if (!is.null(r2c$est)) v7_reg("v7.js.cens.est.est", r2c$est$post[["est"]], 3)

  # (3) Net of tenure.
  dt <- d[!is.na(d$TB), , drop = FALSE]
  dt$TB <- stats::relevel(dt$TB, ref = "10+")
  gam <- function(sx) {
    s <- dt[dt$treated == 0 & dt$female == sx, , drop = FALSE]
    m <- tryCatch(feols(E1 ~ i(TB, ref = "10+") | person_id + wave, data = s,
                        notes = FALSE, warn = FALSE), error = function(e) NULL)
    g <- stats::setNames(rep(0, length(V7_TBANDS)), V7_TBANDS)
    if (!is.null(m)) { cf <- stats::coef(m); nm <- sub("^TB::", "", names(cf))
      g[nm[nm %in% V7_TBANDS]] <- cf[nm %in% V7_TBANDS] }
    g
  }
  gw <- gam(1); gm <- gam(0)
  print(rbind(women = round(gw, 4), men = round(gm, 4)))
  dt$E1_net <- dt$E1 - ifelse(dt$female == 1, gw[as.character(dt$TB)], gm[as.character(dt$TB)])
  r3a <- v7_gap(dt, "E1", "headline"); r3 <- v7_gap(dt, "E1_net", "headline")
  v7$js3 <- list(adj = r3, unadj = r3a)
  if (!is.null(r3) && !is.null(r3a)) {
    cat(sprintf("  net of tenure: %+.4f (SE %.4f) against %+.4f\n", r3$post[1], r3$post[2],
                r3a$post[1]))
    v7_reg("v7.js.adj.est", r3$post[["est"]], 3); v7_reg("v7.js.adj.se", r3$post[["se"]], 3)
    v7_reg("v7.js.adj.share.pct", 1 - r3$post[["est"]] / r3a$post[["est"]], 0, 100,
           note = "1 - net-of-tenure / unadjusted, tenure observed")
    v7_keep("js_adj_share", 1 - r3$post[["est"]] / r3a$post[["est"]])
  }

  # (4) Tenure before the birth.
  d4 <- d %>% mutate(short = as.numeric(treated == 1 & !is.na(TEN_pre) & TEN_pre < 2),
                     unk = as.numeric(treated == 1 & is.na(TEN_pre)),
                     post_short = post * short, post_f_short = post_f * short,
                     post_unk = post * unk, post_f_unk = post_f * unk)
  r4 <- v7_did(d4, "E1", "post + post_f + post_short + post_f_short + post_unk + post_f_unk",
               c("post_f", "post_f_short"))
  if (!is.null(r4)) {
    x <- v7_lincom(r4$m, c(post_f = 1, post_f_short = 1))
    nshort <- dplyr::n_distinct(d4$person_id[d4$short == 1 & d4$female == 1])
    nlong  <- dplyr::n_distinct(d4$person_id[d4$treated == 1 & d4$female == 1 &
                                               !is.na(d4$TEN_pre) & d4$TEN_pre >= 2])
    cat(sprintf("  short pre-birth tenure: %+.4f (SE %.4f), %d mothers\n",
                x[["est"]], x[["se"]], nshort))
    cat(sprintf("  longer pre-birth tenure: %+.4f (SE %.4f), %d mothers\n",
                r4$est[["post_f"]], r4$se[["post_f"]], nlong))
    cat(sprintf("  difference: %+.4f (SE %.4f)\n", r4$est[["post_f_short"]],
                r4$se[["post_f_short"]]))
    v7_reg("v7.js.short.est", x[["est"]], 3); v7_reg("v7.js.short.se", x[["se"]], 3)
    v7_reg("v7.js.long.est", r4$est[["post_f"]], 3); v7_reg("v7.js.long.se", r4$se[["post_f"]], 3)
    v7_reg("v7.js.diff.est", r4$est[["post_f_short"]], 3)
    v7_reg("v7.js.diff.se", r4$se[["post_f_short"]], 3)
    v7_reg("v7.js.short.mothers", nshort, 0); v7_reg("v7.js.long.mothers", nlong, 0)
    v7_keep("js_diff_p", v7_p(r4$est[["post_f_short"]], r4$se[["post_f_short"]]))
    v7$js4 <- data.frame(group = c("started within two years", "longer tenure", "difference"),
                         est = c(x[["est"]], r4$est[["post_f"]], r4$est[["post_f_short"]]),
                         se = c(x[["se"]], r4$se[["post_f"]], r4$se[["post_f_short"]]),
                         mothers = c(nshort, nlong, NA))
    v7_csv(v7$js4, "J_prebirth_tenure_split.csv")
  }
}))

# =============================================================================
# X. THE SHARPEST TEST: SAME EMPLOYER, SAME HOURS BAND, NO LEAVE
# =============================================================================
# Post-birth person-waves, of mothers and of fathers alike, are kept only if
# the parent has not changed employer since the birth (block F's two rules:
# no reported job change and no fall in tenure), works in the same band of
# usual weekly hours as in the last employed wave before the birth, and
# took no paid parental, family or unpaid leave in the last twelve months.
# Pre-birth and never-treated person-waves are all kept. Every condition is
# an outcome of the birth, so the comparison locates the fall; it does not
# estimate a causal share.
v7_sharp <- function(d) {
  q <- d$post == 0 | (d$moved == 0 & d$tn_drop == 0 & !is.na(d$HB) & !is.na(d$HB_pre) &
                        as.character(d$HB) == d$HB_pre & !is.na(d$LEAVE) & d$LEAVE == 0)
  d[q, , drop = FALSE]
}
if (v7_run("X")) v7_block("X: the sharpest test", local({
  if (all(is.na(v7_emp$LEAVE))) stop("paid_nonannual_leave_days is not on ev")
  sx <- v7_sharp(v7_emp)
  r <- v7_did(sx, "E1"); rc <- v7_did(v7_sharp(v7_emp_c), "E1")
  r2 <- v7_did(sx[!(sx$treated == 1 & sx$k %in% c(0, 1)), , drop = FALSE], "E1")
  if (is.null(r)) stop("the fit failed")
  v7$sharp <- r; v7$sharp_c <- rc
  cat(sprintf("  same employer, same hours band, no leave: %+.4f (SE %.4f), n = %s, %d mothers\n",
              r$est, r$se, format(r$n, big.mark = ","), r$mothers))
  if (!is.null(r2)) cat(sprintf("  from the second year: %+.4f (SE %.4f), %d mothers\n",
                                r2$est, r2$se, r2$mothers))
  v7_reg("v7.sharp.est", r$est, 3); v7_reg("v7.sharp.se", r$se, 3)
  v7_reg("v7.sharp.n", r$n, 0); v7_reg("v7.sharp.mothers", r$mothers, 0)
  v7_reg("v7.sharp.mde", mde(r$se), 3)
  v7_reg("v7.sharp.pp", abs(r$est), 1, 100)
  v7_reg("v7.sharp.ppd", r$est, 1, 100, sign = TRUE)
  v7_reg("v7.sharp.p", v7_p(r$est, r$se), 2)
  if (!is.null(r2)) { v7_reg("v7.sharp.k2.est", r2$est, 3); v7_reg("v7.sharp.k2.se", r2$se, 3) }
  if (!is.null(rc)) { v7_reg("v7.sharp.cens.est", rc$est, 3); v7_reg("v7.sharp.cens.se", rc$se, 3) }
  v7_keep("sharp_est", r$est); v7_keep("sharp_se", r$se)
}))

# =============================================================================
# R. RECOVERY, CENSORED AT A SECOND BIRTH
# =============================================================================
if (v7_run("R")) v7_block("R: recovery test, censored at a second birth", local({
  rows <- list()
  for (nm in c("all", "ftret")) for (cz in c("all person-waves", "censored")) {
    d <- if (cz == "censored") v7_emp_c else v7_emp
    if (nm == "ftret") d <- d[d$treated == 0 | d$person_id %in% v7_ftret_ids, , drop = FALSE]
    g <- v7_gap(d, "E1", "path")
    if (is.null(g)) next
    rc <- v7_window(g$g, V7_LATE, V7_EARLY)
    rows[[length(rows) + 1L]] <- data.frame(sample = nm, frame = cz, recovery = rc[["est"]],
                                            se = rc[["se"]], mde = mde(rc[["se"]]),
                                            leads_p = v7_leads(g$g, V7_LEADS))
  }
  tab <- do.call(rbind, rows); v7$rec <- tab
  print(tab, digits = 3, row.names = FALSE)
  for (sm in c("all", "ftret")) {
    x <- tab$recovery[tab$sample == sm & tab$frame == "all person-waves"]
    if (length(x)) v7_check(paste0("recovery, ", sm, " (R1rec)"), x,
                            v7_pn_value(paste0("R1rec.", sm, ".E1.2pp4.5pp8.recovery")))
  }
  v7_csv(tab, "R_recovery.csv")
  get <- function(s, f, c) { x <- tab[[c]][tab$sample == s & tab$frame == f]
                             if (length(x)) x[1] else NA_real_ }
  v7_reg("v7.rec.cens.all.est", get("all", "censored", "recovery"), 3, sign = TRUE)
  v7_reg("v7.rec.cens.all.se", get("all", "censored", "se"), 3)
  v7_reg("v7.rec.cens.all.mde", get("all", "censored", "mde"), 3)
  v7_reg("v7.rec.cens.ftret.est", get("ftret", "censored", "recovery"), 3, sign = TRUE)
  v7_reg("v7.rec.cens.ftret.se", get("ftret", "censored", "se"), 3)
  v7_reg("v7.rec.unc.all.est", get("all", "all person-waves", "recovery"), 3, sign = TRUE)
  v7_keep("rec_cens", get("all", "censored", "recovery"))
  v7_keep("rec_cens_se", get("all", "censored", "se"))
  v7_keep("rec_cens_mde", get("all", "censored", "mde"))
  v7_keep("rec_unc", get("all", "all person-waves", "recovery"))
}))

# =============================================================================
# P. ANTICIPATION: k = -3 AS THE REFERENCE PERIOD
# =============================================================================
if (v7_run("P")) v7_block("P: anticipation, k = -3 as the reference", local({
  g <- v7_gap(v7_emp, "E1", "path", ref_p = -3L)
  if (is.null(g)) stop("the fit failed")
  a1 <- v7_at(g$g, -1); a2 <- v7_at(g$g, -2)
  cat(sprintf("  relative to k = -3: k = -2 %+.4f (SE %.4f) | k = -1 %+.4f (SE %.4f)\n",
              a2[1], a2[2], a1[1], a1[2]))
  v7_csv(g$path, "P_path_ref_m3.csv")
  v7_reg("v7.ant.km1.est", a1[["est"]], 3); v7_reg("v7.ant.km1.se", a1[["se"]], 3)
  v7_reg("v7.ant.km1.mde", mde(a1[["se"]]), 3)
  v7_reg("v7.ant.km2.est", a2[["est"]], 3); v7_reg("v7.ant.km2.se", a2[["se"]], 3)
  v7_keep("ant_p", v7_p(a1[["est"]], a1[["se"]]))
}))

# =============================================================================
# W. WAGES, THE RETURN TO TRAINING, AND THE BOUND
# =============================================================================
# The bound has three steps (Section 7.2).
#   1. The return to a year with paid-time training, r: on never-treated
#      workers in the wage sample, log hourly wage on the number of earlier
#      waves with workplace paid-time training, with person and sex-by-wave
#      effects. Within person, it is the average rise in the wage after a
#      year with training.
#   2. Training years lost by horizon k: the sum over j = 0..k-1 of the
#      mother-father difference in workplace paid-time training on all
#      person-waves, the path the wage gap is set against.
#   3. Their product, the implied wage gap, with a standard error that
#      treats r and the path as independent (they share the never-treated,
#      so this is approximate).
# The estimated gap is 05's pre-specified wage path, so the share uses the
# number the text quotes; this script's own fit is printed beside it.
if (v7_run("W")) v7_block("W: wages, the return to training, and the bound", local({
  wd  <- v7_ev[!is.na(v7_ev$LNW), , drop = FALSE]
  wdc <- v7_ev_c[!is.na(v7_ev_c$LNW), , drop = FALSE]
  gw  <- v7_gap(wd, "LNW"); gwc <- v7_gap(wdc, "LNW")
  gwa <- if (all(is.na(wd$AGE))) NULL else
    v7_gap(wd[!is.na(wd$AGE), ], "LNW", fe = "person_id + wave + AGE")
  if (is.null(gw)) stop("the wage fit failed")
  v7$w_unc <- gw; v7$w_cen <- gwc; v7$w_age <- gwa
  # The estimated gap the text quotes.
  f6 <- file.path(td_out("diagnostics", "mechanisms"), "R6_wage_paths.csv")
  est_path <- gw$path[, c("event_time", "gap", "se")]
  if (file.exists(f6)) {
    r6 <- utils::read.csv(f6, stringsAsFactors = FALSE)
    r6 <- r6[r6$series == "pre-specified", c("event_time", "gap", "gap_se")]
    names(r6)[3] <- "se"
    cmp <- merge(r6, est_path, by = "event_time", suffixes = c("_05", "_here"))
    cmp <- cmp[cmp$event_time >= 0 & cmp$event_time <= 10, ]
    cat(sprintf("  wage path, k = 0..10: largest difference from 05's R6 path %.4f\n",
                max(abs(cmp$gap_05 - cmp$gap_here))))
    if (nrow(r6[r6$event_time %in% 0:10, ]) >= 11) est_path <- r6
  } else cat("  R6_wage_paths.csv not found; this script's own wage path is used\n")
  v7$wage_path <- est_path
  if (!is.null(gwc)) {
    for (kk in c(5, 8)) {
      a <- v7_at(gwc$g, kk)
      v7_reg(sprintf("v7.wage.cens.k%d.gap", kk), a[["est"]], 3)
      v7_reg(sprintf("v7.wage.cens.k%d.se", kk), a[["se"]], 3)
      b <- v7_at(gw$g, kk)
      v7_reg(sprintf("v7.wage.unc.k%d.gap", kk), b[["est"]], 3)
      v7_reg(sprintf("v7.wage.unc.k%d.se", kk), b[["se"]], 3)
    }
    v7_reg("v7.wage.cens.rule_k", v7_rule_k(gwc$path), 0)
  }

  # 1. The return.
  nt <- v7_ev %>% filter(treated == 0) %>% arrange(person_id, wave) %>%
    group_by(person_id) %>% mutate(cum_lag = cumsum(E1all) - E1all) %>% ungroup() %>%
    filter(!is.na(LNW)) %>% as.data.frame()
  mr <- feols(LNW ~ cum_lag | person_id + wave^female, data = nt, cluster = ~person_id,
              notes = FALSE, warn = FALSE)
  r <- unname(stats::coef(mr)["cum_lag"]); r_se <- unname(fixest::se(mr)["cum_lag"])
  cat(sprintf("  return to a year with paid-time training: %.4f (SE %.4f) on %s person-waves\n",
              r, r_se, format(stats::nobs(mr), big.mark = ",")))
  v7_reg("v7.ret.r.est", r, 4); v7_reg("v7.ret.r.se", r_se, 4)
  v7_reg("v7.ret.r.pct", r, 1, 100, note = "the return in percent")
  v7_reg("v7.ret.n", stats::nobs(mr), 0)
  v7_reg("v7.ret.persons", dplyr::n_distinct(nt$person_id), 0)

  # 2 and 3. The bound, on the workplace paid-time path, all person-waves:
  # the headline's own path, unbinned.
  pe <- v7$hl_unc
  if (is.null(pe)) pe <- v7_gap(v7_emp, "E1")
  gg <- pe$g
  bound <- do.call(rbind, lapply(0:10, function(k) {
    j <- which(gg$k >= 0 & gg$k <= k - 1)
    S <- if (length(j)) sum(gg$g[j]) else 0
    vS <- if (length(j)) sum(gg$V[j, j]) else 0
    est <- r * S
    se <- sqrt(S^2 * r_se^2 + r^2 * vS)
    w <- est_path$gap[match(k, est_path$event_time)]
    data.frame(k = k, years_lost = -S, years_lost_se = sqrt(vS), implied = est,
               implied_se = se, estimated = w,
               estimated_se = est_path$se[match(k, est_path$event_time)])
  }))
  v7$bound <- bound
  print(round(bound, 4), row.names = FALSE)
  v7_csv(bound, "W_bound.csv")
  for (k in c(3, 8, 10)) {
    b <- bound[bound$k == k, ]
    v7_reg(sprintf("v7.bound.k%d.years", k), b$years_lost, 2)
    v7_reg(sprintf("v7.bound.k%d.est", k), b$implied, 3)
    v7_reg(sprintf("v7.bound.k%d.se", k), b$implied_se, 3)
    v7_reg(sprintf("v7.bound.k%d.lo", k), b$implied - 1.96 * b$implied_se, 3)
    v7_reg(sprintf("v7.bound.k%d.hi", k), b$implied + 1.96 * b$implied_se, 3)
    v7_reg(sprintf("v7.bound.k%d.mag.pct", k), abs(b$implied), 1, 100)
    if (is.finite(b$estimated) && b$estimated < 0) {
      v7_reg(sprintf("v7.bound.k%d.share.pct", k), b$implied / b$estimated, 0, 100)
      v7_reg(sprintf("v7.bound.k%d.share.hi.pct", k),
             (abs(b$implied) + 1.96 * b$implied_se) / abs(b$estimated), 0, 100,
             note = "upper end of the implied gap's 95 percent interval over the estimated gap")
      v7_reg(sprintf("v7.bound.k%d.estimated", k), b$estimated, 3)
    }
  }
  b <- bound[bound$k == 10, ]
  v7_keep("bound_implied10", b$implied); v7_keep("bound_est10", b$estimated)
  v7_keep("bound_shi10", (abs(b$implied) + 1.96 * b$implied_se) / abs(b$estimated))
  v7_keep("bound_k3", abs(bound$implied[bound$k == 3]))
  v7_keep("ret_r", r)
}))

# =============================================================================
# B. VALIDATED BIRTHS, AND THE TABLE OF CENSORED ESTIMATES
# =============================================================================
if (v7_run("B")) v7_block("B: validated births, and the censored-estimates table", local({
  sb <- v7$sb
  if (!is.null(sb)) {
    val <- sb$person_id[sb$rep0 == 1]; unm <- sb$person_id[sb$rep0 == 0]
    rv <- v7_did(v7_emp[v7_emp$treated == 0 | v7_emp$person_id %in% val, ], "E1")
    ru <- v7_did(v7_emp[v7_emp$treated == 0 | v7_emp$person_id %in% unm, ], "E1")
    if (!is.null(rv)) {
      cat(sprintf("  validated transitions: %+.4f (SE %.4f) | unmatched: %+.4f (SE %.4f)\n",
                  rv$est, rv$se, ru$est, ru$se))
      v7_reg("v7.rob.valid.est", rv$est, 3); v7_reg("v7.rob.valid.se", rv$se, 3)
      v7_reg("v7.rob.unmatched.est", ru$est, 3); v7_reg("v7.rob.unmatched.se", ru$se, 3)
      v7_keep("unm_est", ru$est); v7_keep("unm_p", v7_p(ru$est, ru$se))
      if (!is.null(v7$static$unc))
        v7_reg("v7.rob.unmatched.rel.pct", ru$est / v7$static$unc$est, 0, 100,
               note = "unmatched transitions as a percent of all transitions")
      v7_reg("v7.rob.valid.share.pct", length(val) / (length(val) + length(unm)), 1, 100,
             note = "transitions with a birth reported in the transition wave")
      # employer_profile_checks.R block B fits the same arms on the event frame.
      fr <- td_out("designs", "empcheck_B_validated_births.csv")
      if (file.exists(fr)) {
        x <- utils::read.csv(fr, stringsAsFactors = FALSE)
        x <- x[!is.na(x$frame) & x$frame == "event sample", ]
        g <- function(l) { y <- x$est[grepl(l, x$sample)]; if (length(y)) y[1] else NA_real_ }
        v7_check("validated (employer_profile_checks B)", rv$est, g("^validated"))
        v7_check("unmatched (employer_profile_checks B)", ru$est, g("^unmatched"))
      } else cat("  empcheck_B_validated_births.csv not found; not compared\n")
    }
  }
  # The censored-estimates table: every estimate the text reports censored,
  # beside the same estimate on all person-waves.
  pr <- function(x, d = 3) if (is.null(x) || !all(is.finite(x)))
    c(NA_real_, NA_real_) else round(unname(x[1:2]), d)
  row <- function(label, a, c) data.frame(estimate = label, all = a[1], all_se = a[2],
                                          cens = c[1], cens_se = c[2])
  rec <- v7$rec
  rget <- function(f) { if (is.null(rec)) return(c(NA, NA))
    x <- rec[rec$sample == "all" & rec$frame == f, ]
    if (nrow(x)) c(x$recovery, x$se) else c(NA, NA) }
  tab <- rbind(
    row("Sun--Abraham average, employed", pr(v7$hl_unc$post, 4), pr(v7$hl_cen$post, 4)),
    row("Static difference-in-differences, employed",
        pr(c(v7$static$unc$est, v7$static$unc$se)), pr(c(v7$static$cen$est, v7$static$cen$se))),
    row("Reweighted to pre-birth hours", pr(v7$dfl$rw), pr(v7$dfl_c$rw)),
    row("Established jobs, tenure of two years or more", pr(v7$js$est$post), pr(v7$js_c$est$post)),
    row("Same employer, same hours band, no leave",
        pr(c(v7$sharp$est, v7$sharp$se)), pr(c(v7$sharp_c$est, v7$sharp_c$se))),
    row("Recovery, years 5--8 less years 2--4", pr(rget("all person-waves")), pr(rget("censored"))),
    row("Log hourly wage gap, five years after the birth",
        pr(if (!is.null(v7$w_unc)) v7_at(v7$w_unc$g, 5)),
        pr(if (!is.null(v7$w_cen)) v7_at(v7$w_cen$g, 5))),
    row("Log hourly wage gap, eight years after the birth",
        pr(if (!is.null(v7$w_unc)) v7_at(v7$w_unc$g, 8)),
        pr(if (!is.null(v7$w_cen)) v7_at(v7$w_cen$g, 8))))
  v7$cens_tab <- tab
  print(tab, row.names = FALSE)
  v7_csv(tab, "B_censored_estimates.csv")
}))

# =============================================================================
# FIGURES
# =============================================================================
v7_fig <- function(p, f, w, h) {
  out <- td_out("figures", f)
  dir.create(dirname(out), showWarnings = FALSE, recursive = TRUE)
  ggsave(out, p, width = w, height = h)
  cat("  wrote ", out, "\n", sep = "")
}
v7_theme <- theme_minimal(base_size = 10) +
  theme(panel.grid.minor = element_blank(), legend.position = "bottom",
        legend.title = element_blank(), plot.title = element_text(size = 10))
V7_LT <- c("All person-waves" = "solid", "Censored at a second birth" = "dashed",
           "With age fixed effects" = "dotted")
V7_COL <- c("All person-waves" = "black", "Censored at a second birth" = "grey25",
            "With age fixed effects" = "grey55")
V7_XLIM <- c(-8.5, 9.5)
v7_series <- function(g, lab) if (is.null(g)) NULL else
  data.frame(event_time = g$path$event_time, gap = g$path$gap, se = g$path$se, series = lab)
v7_panel <- function(df, ylab, xlim) {
  df <- df[df$event_time >= xlim[1] & df$event_time <= xlim[2], ]
  band <- df[df$series == "All person-waves", ]
  ggplot(df, aes(event_time, gap, linetype = series, colour = series)) +
    geom_hline(yintercept = 0, colour = "grey60", linewidth = 0.3) +
    geom_vline(xintercept = -0.5, colour = "grey60", linetype = "dotted", linewidth = 0.3) +
    geom_ribbon(data = band, aes(ymin = gap - 1.96 * se, ymax = gap + 1.96 * se),
                fill = "grey85", colour = NA, alpha = 0.8, show.legend = FALSE) +
    geom_line(linewidth = 0.6) + geom_point(data = band, size = 1.1, show.legend = FALSE) +
    scale_linetype_manual(values = V7_LT) + scale_colour_manual(values = V7_COL) +
    scale_x_continuous(breaks = seq(-8, 8, 2), limits = V7_XLIM) +
    labs(x = NULL, y = ylab) + v7_theme
}
v7_block("Figures", local({
  if (!requireNamespace("patchwork", quietly = TRUE)) stop("patchwork is not installed")
  # Figure 1: training (workplace) and wages, all person-waves, censored,
  # and with age effects, over a strip with the share who had a second child.
  tr <- rbind(v7_series(v7$p_unc, "All person-waves"),
              v7_series(v7$p_cen, "Censored at a second birth"),
              v7_series(v7$p_age, "With age fixed effects"))
  wg <- rbind(v7_series(v7$w_unc, "All person-waves"),
              v7_series(v7$w_cen, "Censored at a second birth"),
              v7_series(v7$w_age, "With age fixed effects"))
  p1 <- v7_panel(tr, "Paid-time training", c(-8, 9)) +
    ggtitle("Paid-time training at the workplace, employed, women minus men") +
    theme(legend.position = "none")
  p2 <- if (is.null(wg)) NULL else v7_panel(wg, "Log hourly wage", c(-8, 9)) +
    ggtitle("Log hourly wage, wage sample, women minus men")
  sp <- v7$sb_pool
  p3 <- if (is.null(sp)) NULL else
    ggplot(sp[sp$k <= 9, ], aes(k, 100 * share)) +
      geom_col(fill = "grey70", width = 0.7) +
      scale_x_continuous(breaks = seq(-8, 8, 2), limits = V7_XLIM) +
      scale_y_continuous(limits = c(0, 100), breaks = c(0, 50, 100)) +
      labs(x = "Years from first birth", y = "Second child (%)") + v7_theme
  parts <- Filter(Negate(is.null), list(p1, p2, p3))
  hts <- c(3, 3, 1.2)[seq_along(parts)]
  v7_fig(patchwork::wrap_plots(parts, ncol = 1, heights = hts), "ch_paths.pdf", 7, 8)

  # Figure 2: which side moves, all person-waves and censored.
  a <- v7$arms
  if (!is.null(a)) {
    p <- ggplot(a, aes(event_time, est, colour = sex, linetype = sample)) +
      geom_hline(yintercept = 0, colour = "grey60", linewidth = 0.3) +
      geom_vline(xintercept = -0.5, colour = "grey60", linetype = "dotted", linewidth = 0.3) +
      geom_ribbon(data = a[a$sample == "All person-waves", ],
                  aes(ymin = est - 1.96 * se, ymax = est + 1.96 * se, fill = sex),
                  colour = NA, alpha = 0.15, show.legend = FALSE) +
      geom_line(linewidth = 0.6) +
      scale_colour_manual(values = c("Mothers vs never-mothers" = "#1f4e79",
                                     "Fathers vs childless men" = "#a04000")) +
      scale_fill_manual(values = c("Mothers vs never-mothers" = "#1f4e79",
                                   "Fathers vs childless men" = "#a04000")) +
      scale_linetype_manual(values = c("All person-waves" = "solid",
                                       "Censored at a second birth" = "dashed")) +
      scale_x_continuous(breaks = seq(-8, 10, 2)) +
      labs(x = "Years from first birth", y = "Change in paid-time training") +
      v7_theme + guides(colour = guide_legend(nrow = 2), linetype = guide_legend(nrow = 2))
    v7_fig(p, "ch_which_side.pdf", 7, 4.5)
  }

  # The job outcomes.
  jp <- v7$job_paths
  if (!is.null(jp)) {
    jp$outcome <- factor(jp$outcome, levels = unique(jp$outcome))
    jp <- jp[jp$event_time >= -8 & jp$event_time <= 9, ]
    p <- ggplot(jp, aes(event_time, gap)) +
      geom_hline(yintercept = 0, colour = "grey60", linewidth = 0.3) +
      geom_vline(xintercept = -0.5, colour = "grey60", linetype = "dotted", linewidth = 0.3) +
      geom_ribbon(aes(ymin = gap - 1.96 * se, ymax = gap + 1.96 * se), fill = "grey85") +
      geom_line(linewidth = 0.6) + geom_point(size = 1) +
      facet_wrap(~outcome, ncol = 1, scales = "free_y") +
      scale_x_continuous(breaks = seq(-8, 10, 2)) +
      labs(x = "Years from first birth", y = "Women minus men") + v7_theme
    v7_fig(p, "ch_job_outcomes.pdf", 7, 7)
  }

  # The bound.
  b <- v7$bound
  if (!is.null(b)) {
    df <- rbind(data.frame(k = b$k, y = b$implied, se = b$implied_se,
                           series = "Implied by missed paid-time training"),
                data.frame(k = b$k, y = b$estimated, se = b$estimated_se,
                           series = "Estimated wage gap"))
    p <- ggplot(df, aes(k, y, colour = series, fill = series)) +
      geom_hline(yintercept = 0, colour = "grey60", linewidth = 0.3) +
      geom_ribbon(aes(ymin = y - 1.96 * se, ymax = y + 1.96 * se), colour = NA, alpha = 0.15) +
      geom_line(linewidth = 0.6) + geom_point(size = 1.2) +
      scale_colour_manual(values = c("Implied by missed paid-time training" = "#1f4e79",
                                     "Estimated wage gap" = "black")) +
      scale_fill_manual(values = c("Implied by missed paid-time training" = "#1f4e79",
                                   "Estimated wage gap" = "grey40")) +
      scale_x_continuous(breaks = 0:10) +
      labs(x = "Years from first birth", y = "Women minus men, log hourly wage") + v7_theme
    v7_fig(p, "ch_wage_bound.pdf", 7, 4)
  }
}))

# =============================================================================
# TABLE FRAGMENTS, for paper_tables.R to sync to the paper
# =============================================================================
v7_frag <- function(lines, f, what) {
  out <- td_out("tables", f)
  dir.create(dirname(out), showWarnings = FALSE, recursive = TRUE)
  writeLines(c(paste0("% Generated by 07_channels.R: ", what, ". Do not edit by hand."),
               paste0("% build_tag: ", v7_tag, "  written: ", format(Sys.time(), "%Y-%m-%d %H:%M")),
               lines), out)
  cat("  wrote ", out, "\n", sep = "")
}
v7_tx1 <- function(x, d = 3, sign = TRUE) {
  if (length(x) != 1 || !is.finite(x)) return("")
  s <- gsub(",", "{,}", formatC(abs(x), format = "f", digits = d, big.mark = ","), fixed = TRUE)
  lead <- if (x < 0 && round(abs(x), d) > 0) "-" else if (sign && x > 0) "+" else ""
  paste0("$", lead, s, "$")
}
v7_se1 <- function(x, d = 3) if (length(x) != 1 || !is.finite(x)) "" else
  formatC(x, format = "f", digits = d)
v7_n1 <- function(x) if (length(x) != 1 || !is.finite(x)) "" else
  gsub(",", "{,}", format(round(x), big.mark = ","), fixed = TRUE)
v7_cell <- function(e, s, d) if (length(e) != 1 || !is.finite(e)) "" else
  paste0(v7_tx1(e, d), " (", v7_se1(s, d), ")")
v7_block("Table fragments", local({
  w <- v7$sb_byk
  if (!is.null(w)) {
    m <- w[w$female == 1, ]; f <- w[w$female == 0, ]
    body <- vapply(sort(unique(w$k)), function(k) {
      sprintf("%d & %s & %s & %s & %s \\\\", k, v7_n1(m$n[m$k == k]),
              v7_se1(100 * m$share[m$k == k], 1), v7_n1(f$n[f$k == k]),
              v7_se1(100 * f$share[f$k == k], 1))
    }, character(1))
    v7_frag(c("\\begin{tabular*}{\\textwidth}{@{\\extracolsep{\\fill}}rrrrr@{}}",
              "\\toprule",
              " & \\multicolumn{2}{c}{Mothers} & \\multicolumn{2}{c}{Fathers} \\\\",
              "\\cmidrule(lr){2-3}\\cmidrule(lr){4-5}",
              paste("Years from first birth & Observed & Second child (\\%)",
                    "& Observed & Second child (\\%) \\\\"),
              "\\midrule", body, "\\bottomrule", "\\end{tabular*}"),
            "ch_second_births.tex", "share of parents with a second child, by event time")
  }
  t <- v7$cens_tab
  if (!is.null(t)) {
    dg <- ifelse(grepl("Sun--Abraham", t$estimate), 4L, 3L)
    body <- vapply(seq_len(nrow(t)), function(i)
      sprintf("%s & %s & %s \\\\", t$estimate[i], v7_cell(t$all[i], t$all_se[i], dg[i]),
              v7_cell(t$cens[i], t$cens_se[i], dg[i])), character(1))
    v7_frag(c("\\begin{tabular*}{\\textwidth}{@{\\extracolsep{\\fill}}lcc@{}}", "\\toprule",
              "Estimate & All person-waves & Censored at a second birth \\\\", "\\midrule",
              body, "\\bottomrule", "\\end{tabular*}"),
            "ch_censored.tex", "estimates on all person-waves and censored at a second birth")
  }
  js <- v7$js4; jsa <- v7$js; js3 <- v7$js3
  if (!is.null(js) && !is.null(jsa$est) && !is.null(jsa$all)) {
    row <- function(label, e, s, n) sprintf("%s & %s & %s & %s \\\\", label, v7_tx1(e, 3),
                                            if (nzchar(v7_se1(s))) paste0("(", v7_se1(s), ")")
                                            else "", n)
    rows <- c(
      row("Employed, tenure observed", jsa$all$post[["est"]], jsa$all$post[["se"]],
          v7_n1(jsa$all$n)),
      row("Established jobs, tenure of two years or more", jsa$est$post[["est"]],
          jsa$est$post[["se"]], v7_n1(jsa$est$n)),
      if (!is.null(js3$adj))
        row("Net of tenure, gradients from the never-treated", js3$adj$post[["est"]],
            js3$adj$post[["se"]], v7_n1(js3$adj$n)),
      "\\addlinespace",
      row("Mothers who started their job within two years before the birth", js$est[1],
          js$se[1], paste(v7_n1(js$mothers[1]), "mothers")),
      row("Mothers with longer tenure before the birth", js$est[2], js$se[2],
          paste(v7_n1(js$mothers[2]), "mothers")),
      row("Difference", js$est[3], js$se[3], ""))
    v7_frag(c("\\begin{tabular*}{\\textwidth}{@{\\extracolsep{\\fill}}lrrr@{}}", "\\toprule",
              "Sample & Estimate & SE & $n$ \\\\", "\\midrule", rows, "\\bottomrule",
              "\\end{tabular*}"),
            "ch_job_stage.tex", "paid-time training by job stage")
  }
}))

# =============================================================================
# G. THE INDEX SCALE AT GIVEN HOURS
# =============================================================================
# Block I's stacked logit (equation 8), fitted three more ways on the
# employed person-waves whose hours are known: as they are, reweighted to
# the pre-birth hours distribution with block H's weights, and on full-time
# person-waves only. The coefficient on post_f_src is the gap between the
# shift in log-odds of paid-time training and that of own-time training,
# mothers against fathers. A gap that survives at given hours is a fall in
# paid-time training that the hours change does not carry.
v7_idx <- function(d, e, o, w = NULL) {
  d <- d[!is.na(d[[e]]) & !is.na(d[[o]]), , drop = FALSE]
  if (!is.null(w)) d <- d[is.finite(d[[w]]) & d[[w]] > 0, , drop = FALSE]
  keep <- c("person_id", "wave", "female", "post", "post_f", "treated", "k", w)
  s <- rbind(data.frame(d[keep], y = d[[e]], src = 1L),
             data.frame(d[keep], y = d[[o]], src = 0L))
  s$post_src <- s$post * s$src; s$post_f_src <- s$post_f * s$src
  s <- s %>% group_by(person_id, src) %>%
    mutate(m_post = mean(post), m_post_f = mean(post_f), m_post_src = mean(post_src),
           m_post_f_src = mean(post_f_src), m_wave = mean(wave), n_w = dplyr::n()) %>%
    ungroup() %>% as.data.frame()
  f <- y ~ post + post_f + post_src + post_f_src + m_post + m_post_f + m_post_src +
    m_post_f_src + m_wave + n_w | wave^female^src
  m <- if (is.null(w)) {
    feglm(f, data = s, family = binomial("logit"), cluster = ~person_id,
          notes = FALSE, warn = FALSE)
  } else {
    feglm(f, data = s, family = binomial("logit"), weights = stats::as.formula(paste0("~", w)),
          cluster = ~person_id, notes = FALSE, warn = FALSE)
  }
  b  <- v7_lincom(m, c(post_f_src = 1))
  pw <- v7_lincom(m, c(post_f = 1, post_f_src = 1))
  ow <- v7_lincom(m, c(post_f = 1))
  data.frame(beta = b[["est"]], beta_se = b[["se"]], beta_p = v7_p(b[["est"]], b[["se"]]),
             paid = pw[["est"]], paid_se = pw[["se"]], own = ow[["est"]], own_se = ow[["se"]],
             n = stats::nobs(m), stringsAsFactors = FALSE)
}
if (v7_run("G")) v7_block("G: index scale at given hours", local({
  dh <- v7_dfl_w(v7_emp[!is.na(v7_emp$HB), , drop = FALSE])
  dft <- v7_emp[!is.na(v7_emp$ft) & v7_emp$ft == 1, , drop = FALSE]
  vers <- list(hrs = list(d = dh, w = NULL, lab = "hours known, unweighted"),
               rw  = list(d = dh, w = "w_dfl", lab = "reweighted to pre-birth hours"),
               ft  = list(d = dft, w = NULL, lab = "full-time person-waves"))
  pairs <- c(wp = "O1", alone = "O1a")
  tab <- NULL
  for (pn in names(pairs)) for (vn in names(vers)) {
    v <- vers[[vn]]
    r <- tryCatch(v7_idx(v$d, "E1", pairs[[pn]], v$w), error = function(e) {
      cat("    ", pn, "/", vn, " failed: ", conditionMessage(e), "\n", sep = ""); NULL })
    if (is.null(r)) next
    tab <- rbind(tab, data.frame(pair = pn, version = vn, label = v$lab, r,
                                 stringsAsFactors = FALSE))
  }
  if (is.null(tab)) stop("no fit of the index scale at given hours succeeded")
  print(data.frame(lapply(tab[, setdiff(names(tab), "label")],
                          function(v) if (is.numeric(v)) round(v, 4) else v)),
        row.names = FALSE)
  v7_csv(tab, "G_index_given_hours.csv")
  for (i in seq_len(nrow(tab))) {
    s <- sprintf("v7.gidx.%s.%s", tab$pair[i], tab$version[i])
    v7_reg(paste0(s, ".beta.est"), tab$beta[i], 3)
    v7_reg(paste0(s, ".beta.se"), tab$beta_se[i], 3)
    v7_reg(paste0(s, ".beta.p"), tab$beta_p[i], 2)
    v7_reg(paste0(s, ".paid.est"), tab$paid[i], 3)
    v7_reg(paste0(s, ".paid.se"), tab$paid_se[i], 3)
    v7_reg(paste0(s, ".own.est"), tab$own[i], 3)
    v7_reg(paste0(s, ".own.se"), tab$own_se[i], 3)
    v7_reg(paste0(s, ".n"), tab$n[i], 0)
    v7_keep(sprintf("gidx_%s_%s", tab$pair[i], tab$version[i]), tab$beta[i])
    v7_keep(sprintf("gidx_%s_%s_se", tab$pair[i], tab$version[i]), tab$beta_se[i])
    v7_keep(sprintf("gidx_%s_%s_own", tab$pair[i], tab$version[i]), tab$own[i])
    # v-v9c, 14 December 2026: own time's SE, for the reading in 6.1 and 6.5.
    v7_keep(sprintf("gidx_%s_%s_own_se", tab$pair[i], tab$version[i]), tab$own_se[i])
  }
}))

# =============================================================================
# Q. HOURS: EVERY SHARE ON ONE ESTIMATOR AND ONE SAMPLE
# =============================================================================
# 05's R7 removes what hours predict from the static estimate; block H
# reweights the Sun-Abraham one. Here all four methods start from the same
# Sun-Abraham average on the same employed person-waves with hours known:
#   dfl5      block H: reweighted to pre-birth hours, five bands
#   dfl11     the same with eleven bands, so that cuts within a band of five
#             count as hours, not as "given hours"
#   transport 05's R7: training less what hours predict for the never-treated
#   gest      05's R7: the same with the hours response fitted on everyone,
#             the birth indicator held in the first stage
# The share is 1 - (estimate net of hours) / (estimate on the same sample),
# over all post-birth years (k0) and from the second year (k2). The person
# bootstrap re-estimates the weights and the first stages in each replicate.
V7_Q_BOOT_B <- v7_int_env("V7_Q_BOOT_B", V7_BOOT_B)
V7_HB11_CUT <- c(-Inf, 8, 15, 20, 24, 29, 34, 37, 40, 44, 49, Inf)
v7_dfl_band <- function(d, band, cap = V7_W_CAP) {
  d$w_dfl <- 1; d$capped <- FALSE
  lv <- levels(d[[band]])
  for (sx in c(0, 1)) {
    pre <- d$treated == 1 & d$female == sx & !is.na(d$k) & d$k >= -3 & d$k <= -1
    p_pre <- prop.table(table(factor(d[[band]][pre], levels = lv)))
    post <- which(d$treated == 1 & d$female == sx & !is.na(d$k) & d$k >= 0)
    kk <- pmin(d$k[post], 8)
    for (kv in unique(kk)) {
      i <- post[kk == kv]
      p_k <- prop.table(table(factor(d[[band]][i], levels = lv)))
      w <- as.numeric(p_pre[as.character(d[[band]][i])] / p_k[as.character(d[[band]][i])])
      d$capped[i] <- is.finite(w) & w > cap
      d$w_dfl[i] <- pmin(ifelse(is.finite(w), w, NA_real_), cap)
    }
  }
  d
}
# The hours response by sex, within person and wave, as 05's R7 fits it.
v7_gamma <- function(d, sex, version) {
  s <- d[d$female == sex, , drop = FALSE]
  if (version == "transport") s <- s[s$treated == 0, , drop = FALSE]
  f <- stats::as.formula(paste0("E1 ~ ", if (version == "transport") "" else "post + ",
                                "i(HB, ref = '35-44') | person_id + wave"))
  m <- tryCatch(feols(f, data = s, notes = FALSE, warn = FALSE), error = function(e) NULL)
  g <- stats::setNames(rep(0, length(V7_HBANDS)), V7_HBANDS)
  if (!is.null(m)) {
    cf <- stats::coef(m); nm <- sub("^HB::", "", names(cf)); ok <- nm %in% V7_HBANDS
    g[nm[ok]] <- cf[ok]
  }
  g
}
# One pass on one sample: the four net estimates and the shares, both windows.
v7_shares <- function(d, iid = FALSE) {
  post2 <- function(r) tryCatch(sa_common_gap(r$cw, r$cm, post_from = 2)$post[["est"]],
                                error = function(e) NA_real_)
  fit <- function(dd, y, w = NULL) {
    r <- v7_gap(dd, y, "headline", w = w, iid = iid)
    if (is.null(r)) c(k0 = NA_real_, k2 = NA_real_) else
      c(k0 = unname(r$post[["est"]]), k2 = post2(r))
  }
  d5 <- v7_dfl_band(d, "HB")
  d11 <- d; d11$HB11 <- factor(as.character(cut(d11$H, V7_HB11_CUT)))
  d11 <- v7_dfl_band(d11, "HB11")
  hb <- as.character(d$HB)
  for (v in c("transport", "gest")) {
    gw <- v7_gamma(d, 1, v); gm <- v7_gamma(d, 0, v)
    d[[paste0("E1_", v)]] <- d$E1 - ifelse(d$female == 1, gw[hb], gm[hb])
  }
  est <- rbind(unw = fit(d, "E1"), dfl5 = fit(d5, "E1", "w_dfl"),
               dfl11 = fit(d11, "E1", "w_dfl"), transport = fit(d, "E1_transport"),
               gest = fit(d, "E1_gest"))
  sh <- 1 - sweep(est[-1, , drop = FALSE], 2, est["unw", ], "/")
  list(est = est, share = sh,
       capped = c(dfl5 = mean(d5$capped[d5$treated == 1 & !is.na(d5$k) & d5$k >= 0]),
                  dfl11 = mean(d11$capped[d11$treated == 1 & !is.na(d11$k) & d11$k >= 0])))
}
if (v7_run("Q")) v7_block("Q: hours, every share on one estimator and sample", local({
  d0 <- v7_emp[!is.na(v7_emp$HB), , drop = FALSE]
  res <- v7_shares(d0)
  meth <- rownames(res$share)
  cat(sprintf("  Sun-Abraham average on the hours sample: %+.4f (k >= 0), %+.4f (k >= 2)\n",
              res$est["unw", "k0"], res$est["unw", "k2"]))
  bt <- NULL
  if (V7_Q_BOOT_B > 0L) {
    set.seed(V7_SEED + 1L)
    by_p <- split(seq_len(nrow(d0)), as.character(d0$person_id)); ids <- names(by_p)
    bt <- array(NA_real_, c(V7_Q_BOOT_B, length(meth), 2),
                dimnames = list(NULL, meth, c("k0", "k2")))
    t0 <- Sys.time()
    for (b in seq_len(V7_Q_BOOT_B)) {
      draw <- sample(ids, length(ids), replace = TRUE); rows <- by_p[draw]
      db <- d0[unlist(rows, use.names = FALSE), , drop = FALSE]
      db$person_id <- rep.int(seq_along(draw), lengths(rows))
      r <- tryCatch(v7_shares(db, iid = TRUE), error = function(e) NULL)
      if (!is.null(r)) bt[b, , ] <- r$share[meth, c("k0", "k2")]
      if (b %% 25L == 0L || b == V7_Q_BOOT_B)
        cat(sprintf("    bootstrap %d of %d (%.1f min)\n", b, V7_Q_BOOT_B,
                    as.numeric(difftime(Sys.time(), t0, units = "mins"))))
    }
  }
  tab <- do.call(rbind, lapply(meth, function(m) do.call(rbind, lapply(c("k0", "k2"), function(w) {
    v <- if (is.null(bt)) numeric(0) else bt[, m, w]
    v <- v[is.finite(v)]
    ok <- length(v) >= max(2L, floor(0.9 * V7_Q_BOOT_B))
    data.frame(method = m, window = w, unw = res$est["unw", w], net = res$est[m, w],
               share = res$share[m, w], boot_se = if (ok) stats::sd(v) else NA_real_,
               lo = if (ok) unname(stats::quantile(v, 0.025)) else NA_real_,
               hi = if (ok) unname(stats::quantile(v, 0.975)) else NA_real_,
               B = length(v), stringsAsFactors = FALSE)
  }))))
  print(data.frame(lapply(tab, function(v) if (is.numeric(v)) round(v, 4) else v)),
        row.names = FALSE)
  v7_csv(tab, "Q_hours_shares.csv")
  # The methods against block H's, each difference with its bootstrap SE.
  dif <- NULL
  if (!is.null(bt)) for (m in setdiff(meth, "dfl5")) for (w in c("k0", "k2")) {
    v <- bt[, m, w] - bt[, "dfl5", w]; v <- v[is.finite(v)]
    dif <- rbind(dif, data.frame(method = m, window = w,
                                 diff = res$share[m, w] - res$share["dfl5", w],
                                 boot_se = if (length(v) > 1) stats::sd(v) else NA_real_,
                                 stringsAsFactors = FALSE))
  }
  if (!is.null(dif)) {
    print(data.frame(lapply(dif, function(v) if (is.numeric(v)) round(v, 4) else v)),
          row.names = FALSE)
    v7_csv(dif, "Q_hours_share_differences.csv")
  }
  for (w in c("k0", "k2")) {
    v7_reg(sprintf("v7.hshare.unw.%s.est", w), res$est["unw", w], 3)
    for (m in meth) {
      r <- tab[tab$method == m & tab$window == w, ]
      s <- sprintf("v7.hshare.%s.%s", m, w)
      v7_reg(paste0(s, ".net.est"), r$net, 3)
      v7_reg(paste0(s, ".pct"), r$share, 0, 100)
      v7_reg(paste0(s, ".lo.pct"), r$lo, 0, 100, note = "bootstrap percentile")
      v7_reg(paste0(s, ".hi.pct"), r$hi, 0, 100, note = "bootstrap percentile")
      v7_keep(sprintf("hshare_%s_%s", m, w), r$share)
      # v-v9c, 14 December 2026: the interval ends, for the reading in 6.1.
      v7_keep(sprintf("hshare_%s_%s_lo", m, w), r$lo)
      v7_keep(sprintf("hshare_%s_%s_hi", m, w), r$hi)
    }
  }
  if (!is.null(dif)) for (i in seq_len(nrow(dif))) {
    s <- sprintf("v7.hshare.diff.%s.%s", dif$method[i], dif$window[i])
    v7_reg(paste0(s, ".pp"), dif$diff[i], 0, 100, sign = TRUE,
           note = "share less the five-band reweighting share, percentage points")
    v7_reg(paste0(s, ".se.pp"), dif$boot_se[i], 0, 100)
    v7_keep(sprintf("hshare_diff_%s_%s", dif$method[i], dif$window[i]),
            v7_p(dif$diff[i], dif$boot_se[i]))
  }
  v7_reg("v7.hshare.min.pct", min(res$share), 0, 100,
         note = "smallest share over the four methods and two windows")
  v7_reg("v7.hshare.max.pct", max(res$share), 0, 100,
         note = "largest share over the four methods and two windows")
  v7_reg("v7.hshare.dfl11.capped.pct", res$capped[["dfl11"]], 1, 100)
  v7_reg("v7.hshare.B", if (is.null(bt)) NA_real_ else sum(stats::complete.cases(bt[, , "k0"])),
         0)
  v7$hshare <- tab
}))

# =============================================================================
# L. SELECTION INTO EMPLOYMENT: BOUNDS ON THE TRAINING ESTIMATE
# =============================================================================
# The headline conditions on employment, which the birth moves. The bounds
# follow CS_event_study.R's for wages (Online Appendix F), so the paper can
# describe both once. At each horizon, p is the fall in mothers' employment
# relative to fathers' (the Sun-Abraham employment gap, floored at zero), q is
# p over the employed share of mothers at that horizon, and the observed
# training gap is shifted by what trimming a share q of employed mothers'
# training does to their mean: trimming trainers first gives the lower bound,
# trimming non-trainers first the upper. Training is 0 or 1, so the trimmed
# means have a closed form. The pooled bound uses the post-birth average.
# The second half asks which way selection runs: did the mothers who stayed
# in work through the first years train more before the birth than those
# who left?
v7_trim01 <- function(m, q) c(top = max(0, m - q) / (1 - q), bot = min(1, m / (1 - q)))
if (v7_run("L")) v7_block("L: selection into employment, bounds on the training estimate",
                          local({
  de <- v7_ev[!is.na(v7_ev$employed), , drop = FALSE]
  de$EMP <- de$employed
  eg <- v7_gap(de, "EMP")
  tr <- if (!is.null(v7$hl_unc)) v7$hl_unc else v7_gap(v7_emp, "E1")
  if (is.null(eg) || is.null(tr)) stop("the employment or training fit failed")
  tw <- de$treated == 1 & de$female == 1 & !is.na(de$k)
  one <- function(ks, obs, p_raw) {
    es <- mean(de$EMP[tw & de$k %in% ks] == 1)
    m <- mean(v7_emp$E1[v7_emp$treated == 1 & v7_emp$female == 1 & v7_emp$k %in% ks],
              na.rm = TRUE)
    p <- max(p_raw, 0)
    q <- if (is.finite(es) && es > 0) min(p / es, 0.999) else NA_real_
    if (!is.finite(q) || !is.finite(m)) return(c(obs = obs, lo = NA, hi = NA, q = q,
                                                  p_raw = p_raw, es = es, m = m))
    t <- v7_trim01(m, q)
    c(obs = obs, lo = obs + t[["top"]] - m, hi = obs + t[["bot"]] - m, q = q,
      p_raw = p_raw, es = es, m = m)
  }
  ks <- intersect(0:9, intersect(tr$path$event_time, eg$path$event_time))
  byk <- do.call(rbind, lapply(ks, function(k)
    c(k = k, one(k, tr$path$gap[tr$path$event_time == k],
                 -eg$path$gap[eg$path$event_time == k]))))
  byk <- as.data.frame(byk)
  # Pooled: the employment gap averaged over post-birth horizons with mothers'
  # person-waves as weights, as CS_event_study.R pools it.
  pk <- eg$path[eg$path$event_time >= 0, ]
  nk <- table(de$k[tw & de$k >= 0])
  wk <- as.numeric(nk[as.character(pk$event_time)]); wk[is.na(wk)] <- 0
  p_pool <- if (sum(wk) > 0) sum(wk * (-pk$gap)) / sum(wk) else NA_real_
  pool <- one(sort(unique(de$k[tw & de$k >= 0])), tr$post[["est"]], p_pool)
  print(round(byk, 4), row.names = FALSE)
  cat(sprintf("  pooled: observed %+.4f | bounds [%+.4f, %+.4f] | q = %.3f\n",
              pool[["obs"]], pool[["lo"]], pool[["hi"]], pool[["q"]]))
  v7_csv(rbind(byk, data.frame(k = NA, t(pool))), "L_lee_training.csv")
  v7_reg("v7.lee.pool.lo", pool[["lo"]], 3); v7_reg("v7.lee.pool.hi", pool[["hi"]], 3)
  v7_reg("v7.lee.pool.q.pct", pool[["q"]], 0, 100, note = "trimming share, pooled")
  v7_reg("v7.lee.empgap.pp", -p_pool, 1, 100, sign = TRUE,
         note = "mothers' employment less fathers', post-birth average, points")
  for (k in intersect(c(0, 2, 5, 8), byk$k)) {
    r <- byk[byk$k == k, ]
    v7_reg(sprintf("v7.lee.k%d.lo", k), r$lo, 3); v7_reg(sprintf("v7.lee.k%d.hi", k), r$hi, 3)
    v7_reg(sprintf("v7.lee.k%d.q.pct", k), r$q, 0, 100)
  }
  v7_keep("lee_lo", pool[["lo"]]); v7_keep("lee_hi", pool[["hi"]])

  # Who stays. Mothers with an employed wave in k = -3..-1 and a wave observed
  # in k = 0..3: those employed in every such wave ("stayed") against the
  # others ("left"). Person fixed effects absorb differences in levels, so
  # what matters for the estimate is selection on the change: among mothers
  # employed again at k = 4..7, did those who left lose more training,
  # against their own pre-birth rate, than those who stayed?
  pre <- v7_emp %>% filter(treated == 1, female == 1, !is.na(k), k >= -3, k <= -1) %>%
    group_by(person_id) %>%
    summarise(e1_pre = mean(E1), ft_pre = mean(ft, na.rm = TRUE), .groups = "drop")
  post <- de %>% filter(treated == 1, female == 1, !is.na(k), k >= 0, k <= 3) %>%
    group_by(person_id) %>% summarise(stay = as.numeric(all(EMP == 1)), .groups = "drop")
  late <- v7_emp %>% filter(treated == 1, female == 1, !is.na(k), k >= 4, k <= 7) %>%
    group_by(person_id) %>% summarise(e1_late = mean(E1), .groups = "drop")
  sl <- inner_join(pre, post, by = "person_id")
  if (nrow(sl) < 20 || length(unique(sl$stay)) < 2) stop("too few mothers to split")
  welch <- function(a, b) c(diff = mean(a) - mean(b),
                            se = sqrt(stats::var(a) / length(a) + stats::var(b) / length(b)))
  lv <- welch(sl$e1_pre[sl$stay == 1], sl$e1_pre[sl$stay == 0])
  fa <- mean(sl$ft_pre[sl$stay == 1], na.rm = TRUE)
  fb <- mean(sl$ft_pre[sl$stay == 0], na.rm = TRUE)
  ch <- inner_join(sl, late, by = "person_id") %>% mutate(chg = e1_late - e1_pre)
  cv <- if (sum(ch$stay == 1) >= 10 && sum(ch$stay == 0) >= 10)
    welch(ch$chg[ch$stay == 0], ch$chg[ch$stay == 1]) else c(diff = NA_real_, se = NA_real_)
  cat(sprintf(paste0("  mothers who stayed in work through k = 0..3: %.1f%% of %d; paid-time ",
                     "rate before the birth %.3f against %.3f for those who left (difference ",
                     "%+.3f, SE %.3f); full time before %.3f against %.3f\n"),
              100 * mean(sl$stay), nrow(sl), mean(sl$e1_pre[sl$stay == 1]),
              mean(sl$e1_pre[sl$stay == 0]), lv[["diff"]], lv[["se"]], fa, fb))
  cat(sprintf(paste0("  employed again at k = 4..7: %d stayed, %d left and came back; change ",
                     "from the pre-birth rate %+.3f against %+.3f (left less stayed %+.3f, ",
                     "SE %.3f)\n"),
              sum(ch$stay == 1), sum(ch$stay == 0), mean(ch$chg[ch$stay == 1]),
              mean(ch$chg[ch$stay == 0]), cv[["diff"]], cv[["se"]]))
  v7_csv(data.frame(group = c("stayed", "left"),
                    mothers = c(sum(sl$stay == 1), sum(sl$stay == 0)),
                    e1_pre = c(mean(sl$e1_pre[sl$stay == 1]), mean(sl$e1_pre[sl$stay == 0])),
                    ft_pre = c(fa, fb),
                    back_k47 = c(sum(ch$stay == 1), sum(ch$stay == 0)),
                    change_k47 = c(mean(ch$chg[ch$stay == 1]), mean(ch$chg[ch$stay == 0]))),
         "L_who_stays.csv")
  v7_reg("v7.lee.stay.share.pct", mean(sl$stay), 0, 100)
  v7_reg("v7.lee.stay.n", nrow(sl), 0)
  v7_reg("v7.lee.stay.e1pre.pct", mean(sl$e1_pre[sl$stay == 1]), 1, 100)
  v7_reg("v7.lee.left.e1pre.pct", mean(sl$e1_pre[sl$stay == 0]), 1, 100)
  v7_reg("v7.lee.stayleft.diff.pp", lv[["diff"]], 1, 100, sign = TRUE)
  v7_reg("v7.lee.stayleft.diff.se.pp", lv[["se"]], 1, 100)
  v7_reg("v7.lee.stay.ftpre.pct", fa, 0, 100)
  v7_reg("v7.lee.left.ftpre.pct", fb, 0, 100)
  v7_reg("v7.lee.back.stay.n", sum(ch$stay == 1), 0)
  v7_reg("v7.lee.back.left.n", sum(ch$stay == 0), 0)
  v7_reg("v7.lee.back.stay.chg.pp", mean(ch$chg[ch$stay == 1]), 1, 100, sign = TRUE)
  v7_reg("v7.lee.back.left.chg.pp", mean(ch$chg[ch$stay == 0]), 1, 100, sign = TRUE)
  v7_reg("v7.lee.back.diff.pp", cv[["diff"]], 1, 100, sign = TRUE,
         note = "change from the pre-birth rate at k = 4..7, left and came back less stayed")
  v7_reg("v7.lee.back.diff.se.pp", cv[["se"]], 1, 100)
  v7_keep("lee_stayleft_diff", lv[["diff"]])
  v7_keep("lee_back_diff", cv[["diff"]]); v7_keep("lee_back_p", v7_p(cv[["diff"]], cv[["se"]]))
  v7_keep("lee_back_left", mean(ch$chg[ch$stay == 0]))
  v7_keep("lee_back_stay", mean(ch$chg[ch$stay == 1]))
}))

# =============================================================================
# T. TABLE 1: THE EVENT-STUDY ROSTER
# =============================================================================
# The people and person-waves the event study uses, before the birth (k from
# -3 to -1, the window of the pre-birth bases) and after it (k >= 0), beside
# the never-treated. Every row but the employment rate is over employed
# person-waves, the headline's sample.
if (v7_run("T")) v7_block("T: Table 1 on the event-study roster", local({
  pick <- function(d, g) switch(g,
    men   = d$treated == 0 & d$female == 0,
    fbef  = d$treated == 1 & d$female == 0 & !is.na(d$k) & d$k >= -3 & d$k <= -1,
    faft  = d$treated == 1 & d$female == 0 & !is.na(d$k) & d$k >= 0,
    women = d$treated == 0 & d$female == 1,
    mbef  = d$treated == 1 & d$female == 1 & !is.na(d$k) & d$k >= -3 & d$k <= -1,
    maft  = d$treated == 1 & d$female == 1 & !is.na(d$k) & d$k >= 0)
  grp <- c("men", "fbef", "faft", "women", "mbef", "maft")
  de <- v7_emp
  de$EDU <- v7_num(de, "educ_years")
  de$EXP <- v7_num(de, if ("actual_experience" %in% names(de)) "actual_experience" else
    "experience_years")
  pcol <- intersect(c("married_num", "married"), names(de))[1]
  de$PART <- if (!is.na(pcol)) v7_to01(de[[pcol]]) else NA_real_
  rows <- list(age = "AGE", edu = "EDU", exp = "EXP", ten = "TEN", hours = "H", ft = "ft",
               e1 = "E1", o1 = "O1", part = "PART")
  tab <- sapply(grp, function(g) {
    i <- pick(de, g)
    c(vapply(rows, function(v) mean(de[[v]][i & is.finite(de[[v]]) &
                                              (v != "H" | de$H > 0)]), numeric(1)),
      emp = mean(v7_ev$employed[pick(v7_ev, g)] == 1, na.rm = TRUE),
      n = sum(i), persons = dplyr::n_distinct(de$person_id[i]))
  })
  print(round(tab, 3))
  v7_csv(data.frame(row = rownames(tab), tab, check.names = FALSE), "T_roster.csv")
  for (r in rownames(tab)) for (g in grp) {
    isp <- r %in% c("ft", "e1", "o1", "part", "emp")
    v7_reg(sprintf("v7.roster.%s.%s", r, g), tab[r, g],
           if (r %in% c("n", "persons")) 0 else 1, if (isp) 100 else 1)
  }
  lab <- c(age = "Age", edu = "Years of education", exp = "Years of work experience",
           ten = "Years with the employer",
           hours = "Usual weekly hours",
           ft = "Full time (\\%)", e1 = "Paid-time training (\\%)",
           o1 = "Own-time training (\\%)", part = "Partnered (\\%)",
           emp = "Employed, all person-waves (\\%)", n = "Employed person-waves",
           persons = "Persons")
  cell <- function(r, g) {
    x <- tab[r, g]
    if (!is.finite(x)) return("")
    if (r %in% c("n", "persons")) return(v7_n1(x))
    v7_se1(if (r %in% c("ft", "e1", "o1", "part", "emp")) 100 * x else x, 1)
  }
  body <- vapply(names(lab), function(r)
    paste0(lab[[r]], " & ", paste(vapply(grp, function(g) cell(r, g), ""), collapse = " & "),
           " \\\\", if (r == "emp") " \\addlinespace" else ""), "")
  v7_frag(c("\\begin{tabular*}{\\textwidth}{@{\\extracolsep{\\fill}}lrrrrrr@{}}",
            "\\toprule",
            paste(" & Childless & \\multicolumn{2}{c}{Fathers} & Never- &",
                  "\\multicolumn{2}{c}{Mothers} \\\\"),
            "\\cmidrule(lr){3-4}\\cmidrule(lr){6-7}",
            " & men & Before & After & mothers & Before & After \\\\",
            "\\midrule", body, "\\bottomrule", "\\end{tabular*}"),
          "ch_roster.tex", "the event-study roster before and after the birth")
  # The roster's people, for the text: parents whose first birth the panel
  # observes, by sex, and the never-treated.
  pp <- v7_ev %>% group_by(person_id) %>%
    summarise(tr = max(treated), fe = max(female), .groups = "drop")
  v7_reg("v7.roster.persons.treated", sum(pp$tr == 1), 0)
  v7_reg("v7.roster.persons.never", sum(pp$tr == 0), 0)
  v7_reg("v7.roster.persons.mothers", sum(pp$tr == 1 & pp$fe == 1), 0)
  v7_reg("v7.roster.persons.fathers", sum(pp$tr == 1 & pp$fe == 0), 0)
}))

# =============================================================================
# SUMMARY
# =============================================================================
# A run of some blocks only (V7_BLOCKS) carries the keys of the blocks it
# skipped from the previous registry. pn_flush() replaces the registry, so
# without this a quick run of S,C,J would drop the H keys and the draft
# would stop compiling. The carried rows keep their build tag, so
# pn_write_tex() still stops if they predate the current build.
if (!"ALL" %in% V7_BLOCKS) {
  v7_old <- file.path(PN_DIR, "07_channels.csv")
  if (file.exists(v7_old)) {
    v7_prev <- .pn_read_csv(v7_old, stringsAsFactors = FALSE,
                            colClasses = c(key = "character", text = "character",
                                           text_abs = "character", script = "character",
                                           build_tag = "character", written = "character",
                                           note = "character"))
    v7_prev <- v7_prev[!v7_prev$key %in% names(.PN$rows), , drop = FALSE]
    for (v7_i in seq_len(nrow(v7_prev)))
      .PN$rows[[v7_prev$key[v7_i]]] <- v7_prev[v7_i, , drop = FALSE]
    cat(sprintf("  V7_BLOCKS = %s: %d key(s) of the skipped blocks carried from %s\n",
                paste(V7_BLOCKS, collapse = ","), nrow(v7_prev), v7_old))
    suppressWarnings(rm(v7_prev, v7_i))
  } else cat("  V7_BLOCKS = ", paste(V7_BLOCKS, collapse = ","),
             ": no earlier registry to carry the skipped blocks' keys from\n", sep = "")
  rm(v7_old)
}
pn_flush()
td_put("channels", list(second_births = v7$sb_byk, censored = v7$cens_tab, recovery = v7$rec,
                           bound = v7$bound, dfl = v7$dfl[c("unw", "rw", "share")]))
cat("\n", strrep("=", 76), "\nSUMMARY\n", strrep("=", 76), "\n", sep = "")
cat(if (isTRUE(v7$repro)) "  REPRODUCED: the headline Sun-Abraham average\n"
    else "  *** the headline was not reproduced; read block C before using the censored rows\n")
if (length(v7$fail)) {
  cat("  BLOCKS THAT FAILED:\n"); for (v7_x in v7$fail) cat("    ", v7_x, "\n", sep = "")
}
if (length(v7$missing)) {
  cat("  keys not registered (a \\pn{} that uses one stops the compile):\n")
  for (v7_x in unique(v7$missing)) cat("    ", v7_x, "\n", sep = "")
}
# Each draft's v7 keys against this run's: every Motherhood_training*.tex
# beside the paper's tables/ folder that uses a \pn{v7.*} key is read, and
# every such key must have been registered here, or the compile stops on it.
v7_tex <- list.files(dirname(PAPER_TABLES), pattern = "^Motherhood_training.*[.]tex$",
                     full.names = TRUE)
v7_seen <- 0L; v7$gaps <- 0L
for (v7_f in v7_tex) {
  v7_txt <- sub("(^|[^\\\\])%.*$", "\\1", readLines(v7_f, warn = FALSE))  # comments out
  v7_used <- unique(unlist(regmatches(v7_txt, gregexpr("\\\\pn\\{v7\\.[^}]+\\}", v7_txt))))
  v7_used <- sub("[.]abs$", "", gsub("^\\\\pn\\{|\\}$", "", v7_used))
  if (!length(v7_used)) next
  v7_seen <- v7_seen + 1L
  v7_gk <- setdiff(v7_used, names(.PN$rows))
  cat(sprintf("  %s uses %d v7 keys; %d of them were not registered in this run%s\n",
              basename(v7_f), length(v7_used), length(v7_gk),
              if (length(v7_gk)) ":" else "."))
  for (v7_x in v7_gk) cat("    ", v7_x, "\n", sep = "")
  v7$gaps <- v7$gaps + length(v7_gk)
}
if (!v7_seen)
  cat("  no Motherhood_training*.tex in ", dirname(PAPER_TABLES), " uses a v7 key yet:\n",
      "  put Motherhood_training_v7.tex there to have its keys checked.\n", sep = "")
suppressWarnings(rm(v7_f, v7_txt, v7_used, v7_gk))

# ---- TEXT CHECKS ----------------------------------------------------------------
# The v7 draft types the reading of each new result. Each row below is one
# reading, the sections that type it, and the condition it rests on. A row
# marked *** means this run no longer supports it: reread those sections.
v7_tx <- function(nm) { x <- v7$tx[[nm]]; if (is.null(x)) NA_real_ else x }
v7$tc <- NULL
v7_t <- function(where, says, cond) {
  v7$tc <- rbind(v7$tc, data.frame(
    holds = if (length(cond) == 1 && !is.na(cond)) (if (cond) "yes" else "***") else "?",
    where = where, says = says, stringsAsFactors = FALSE))
}
v7_hl  <- v7_tx("headline")
v7_tr  <- v7_pn_value("R7single.transport.kge0.E1.share_explained")
v7_r14 <- v7_pn_value("R14.a_all_parents_kge2.E1.post_f.est") /
  v7_pn_value("R1R4.all.kge2.E1.paid_time_workplace_the_paper_s_measure.est")
v7_lv  <- c(v7_pn_value("R15.a_no_leave_in_the_year.E1.post_f.all.kge0.TRUE.est"),
            v7_pn_value("R15.a_no_leave_in_the_year.E1.post_f.all.kge0.TRUE.se"))
# v-v9c, 14 December 2026: the rows test the readings of the submitted v9
# text, and the where column names its sections. After the run of 14
# December the text changed its readings of the selection bounds, Figures 1
# and 2, the hours shares and the contrast at given hours.
v7_t("1, 6.1, 8", "paid-time training still falls in full-time waves from year 2 (R14)",
     v7_r14 > 0)
v7_t("5.1", "censoring at a second birth leaves the headline almost unchanged",
     abs(v7_tx("cens_rel") - 1) < 0.1)
v7_t("abstract, 1, 6.2, 6.5, 8",
     "job stage accounts for little: 80 percent or more of the fall survives each test",
     v7_tx("js_rel") >= 0.8 && v7_tx("js_adj_share") <= 0.2 && v7_tx("js_diff_p") >= 0.05)
v7_t("6.2", "job changes dip: every lead from -8 to -2 positive, the birth wave negative",
     v7_tx("job_newjob_leadmin") > 0 && v7_tx("job_change_leadmin") > 0 &&
       v7_tx("job_newjob_k0") < 0 && v7_tx("job_change_k0") < 0)
v7_t("6.2", "years 1 to 3 positive but below the mean of the leads: a partial return",
     v7_tx("job_newjob_early") > 0 && v7_tx("job_change_early") > 0 &&
       v7_tx("job_newjob_early") < v7_tx("job_newjob_lead") &&
       v7_tx("job_change_early") < v7_tx("job_change_lead"))
v7_t("6.2", "tenure longer in years 1 to 3 and gone by 6 to 9 (no point above a quarter)",
     v7_tx("job_tenure_early") > 0 &&
       v7_tx("job_tenure_k69max") < 0.25 * v7_tx("job_tenure_early"))
v7_t("6.2", "training gap not gone at 6 to 9: negative and half or more of its 0 to 3 size",
     v7_tx("tr_k69") < 0 && v7_tx("tr_k69") / v7_tx("tr_k03") >= 0.5)
v7_dw <- v7_tx("arm_w_k89") - v7_tx("arm_w_k47")             # mothers, 8-9 less 4-7
v7_dm <- v7_tx("arm_m_k89") - v7_tx("arm_m_k47")             # fathers, 8-9 less 4-7
v7_t("5.2", "Figure 2: both sides' leads positive and of similar size (ratio 0.5 to 2)",
     v7_tx("arm_w_lead") > 0 && v7_tx("arm_m_lead") > 0 &&
       v7_tx("arm_w_lead") / v7_tx("arm_m_lead") >= 0.5 &&
       v7_tx("arm_w_lead") / v7_tx("arm_m_lead") <= 2)
v7_t("5.2", "Figure 2: in years 8 and 9 both sides drift down, fathers 1 to 3 times as far",
     v7_dw < 0 && v7_dm < 0 && v7_dm / v7_dw > 1 && v7_dm / v7_dw <= 3)
v7_t("5.2", "Figure 1: the dotted line (age effects) within its own SE of the solid",
     v7_tx("age_maxz") < 1)
v7_t("5.2", "Figure 1: the dashed line within its own SE of the solid through year 2",
     v7_tx("cens_maxz_k2") < 1)
v7_t("5.2", "Figure 1: from year 3 the dashed line noisier and mostly above the solid",
     v7_tx("cens_seratio_late") > v7_tx("cens_seratio_early") &&
       v7_tx("cens_above_late") > 0.5)
v7_t("5.3", "index contrast negative on both pairs; significant on the workplace pair only",
     v7_tx("idx_beta") < 0 && v7_tx("idx_wp_beta") < 0 && v7_tx("idx_p") >= 0.05 &&
       v7_tx("idx_wp_p") < 0.05)
v7_t("6.3",
     "sharpest test about half the fall, its interval holding both zero and the full fall",
     v7_tx("sharp_est") / v7_hl >= 0.3 && v7_tx("sharp_est") / v7_hl <= 0.7 &&
       v7_tx("sharp_est") - 1.96 * v7_tx("sharp_se") <= v7_hl &&
       v7_tx("sharp_est") + 1.96 * v7_tx("sharp_se") >= 0)
v7_rc <- c(v7_pn_value("R1rec.all.E1.2pp4.5pp8.recovery"),
           v7_pn_value("R1rec.all.E1.2pp4.5pp8.recovery_se"),
           v7_pn_value("R1rec.all.E1.2pp4.5pp8.recovery_mde"))
v7_t("abstract, 1, 6.3, 6.5, 8",
     "no significant recovery, and its MDE about two-thirds of the fall",
     v7_p(v7_rc[1], v7_rc[2]) >= 0.05 && v7_rc[3] / abs(v7_hl) >= 0.55 &&
       v7_rc[3] / abs(v7_hl) <= 0.8)
v7_t("6.4", "no fall detectable at k = -1 against k = -3", v7_tx("ant_p") >= 0.05)
v7_t("abstract, 7.2",
     "missed training a small part of the ten-year wage gap: under a quarter of it",
     v7_tx("bound_implied10") < 0 && v7_tx("bound_est10") < 0 &&
       v7_tx("bound_implied10") / v7_tx("bound_est10") < 0.25)
v7_t("7.2", "our return well below Ma et al.'s 5 percent, and our three-year gap below theirs",
     v7_tx("ret_r") < 0.025 && v7_tx("bound_k3") < 0.012)
v7_t("1, 6.3, 6.5", "a fall remains in years without leave (R15)",
     v7_lv[1] < 0 && v7_p(v7_lv[1], v7_lv[2]) < 0.05)
v7_t("Online Appendix A", "the unmatched transitions show a fall distinguishable from zero",
     v7_tx("unm_est") < 0 && v7_tx("unm_p") < 0.05)
# The hours rows, every share on one estimator (block Q).
v7_ms <- c("dfl5", "dfl11", "transport", "gest")
v7_sh <- function(w, s = "") vapply(v7_ms, function(m)
  v7_tx(sprintf("hshare_%s_%s%s", m, w, s)), 0)
v7_k0 <- v7_sh("k0"); v7_k2 <- v7_sh("k2"); v7_hi <- v7_sh("k0", "_hi")
v7_t("6.1", "under every method, the point estimate leaves most of the all-years fall",
     all(v7_k0 < 0.5))
v7_t("6.1", "over all years the shares run from reweighting (smallest) to transport (largest)",
     min(v7_k0) <= min(v7_k2) && min(v7_k0[c("dfl5", "dfl11")]) == min(v7_k0) &&
       v7_k0[["transport"]] == max(v7_k0))
v7_t("6.1", "the largest share of all is a from-year-2 share", max(v7_k2) >= max(v7_k0))
v7_t("6.1", "on one estimator, transport and both reweightings differ by 15 points or more",
     v7_k0[["transport"]] - max(v7_k0[c("dfl5", "dfl11")]) >= 0.15)
v7_t("6.1", "eleven bands barely change the share: within a quarter of five, not significant",
     abs(v7_k0[["dfl11"]] - v7_k0[["dfl5"]]) <= 0.25 * v7_k0[["dfl5"]] &&
       v7_tx("hshare_diff_dfl11_k0") >= 0.05)
v7_t("6.1", "the intervals pass one half for transport and g-estimation, not for reweighting",
     v7_hi[["transport"]] > 0.5 && v7_hi[["gest"]] > 0.5 &&
       v7_hi[["dfl5"]] <= 0.5 && v7_hi[["dfl11"]] <= 0.5)
# The contrast at given hours (block G).
v7_gp <- function(v) v7_p(v7_tx(paste0("gidx_wp_", v)), v7_tx(paste0("gidx_wp_", v, "_se")))
v7_gd <- function(v) abs(v7_tx(paste0("gidx_wp_", v)) - v7_tx("gidx_wp_hrs"))
v7_t("1, 6.1, 6.5, 8", "at given hours the log-odds contrast cannot be told from zero",
     v7_gp("rw") >= 0.05 && v7_gp("ft") >= 0.05)
v7_t("6.1", "reweighting moves the log-odds contrast under a quarter, full-time waves more",
     v7_gd("rw") <= 0.25 * abs(v7_tx("gidx_wp_hrs")) && v7_gd("ft") > v7_gd("rw"))
v7_t("6.1, 6.5", "own-time training at pre-birth hours cannot be told from zero",
     v7_p(v7_tx("gidx_wp_rw_own"), v7_tx("gidx_wp_rw_own_se")) >= 0.05)
# Selection into employment (block L).
v7_t("5.1, 8", "the selection bounds exclude zero and are wider than the headline",
     v7_tx("lee_hi") < 0 && v7_tx("lee_hi") - v7_tx("lee_lo") > abs(v7_hl))
v7_t("5.1", "returners and stayers lost about the same: within a quarter, not significant",
     v7_tx("lee_back_left") < 0 && v7_tx("lee_back_stay") < 0 &&
       abs(v7_tx("lee_back_left") - v7_tx("lee_back_stay")) <=
         0.25 * abs(v7_tx("lee_back_stay")) && v7_tx("lee_back_p") >= 0.05)
v7_t("5.2", "Figure 1's leads are jointly indistinguishable from zero",
     v7_tx("fig_leads_p") >= 0.05)
v7_t("Online Appendix D.1", "the precision rule first fails at k = 10",
     v7_tx("fig_rule_k") == 10)
v7_own <- abs(v7_pn_value(paste0("R1R4.all.kge0.O1.",
                                 "own_time_workplace_the_paper_s_worker_margin.prop")))
v7_paid <- abs(v7_pn_value("R1R4.all.kge0.E1.paid_time_workplace_the_paper_s_measure.prop"))
v7_t("abstract, 1, 5.3, 8", "own-time training falls by a smaller share of its base",
     v7_own < v7_paid)
suppressWarnings(rm(v7_ms, v7_sh, v7_k0, v7_k2, v7_hi, v7_gp, v7_gd, v7_own, v7_paid, v7_rc))
cat("\n  TEXT CHECKS: the readings the draft types (? = an input is missing)\n")
for (v7_i in seq_len(nrow(v7$tc)))
  cat(sprintf("    %-4s %-26s %s\n", v7$tc$holds[v7_i], v7$tc$where[v7_i], v7$tc$says[v7_i]))
v7_bad <- sum(v7$tc$holds != "yes")
cat(if (!v7_bad) sprintf("  TEXT CHECKS: all %d readings hold.\n", nrow(v7$tc))
    else sprintf("  *** TEXT CHECKS: %d of %d readings need rereading (rows not marked yes).\n",
                 v7_bad, nrow(v7$tc)))
suppressWarnings(rm(v7_i, v7_hl, v7_tr, v7_r14, v7_lv, v7_bad, v7_dw, v7_dm))
if (!length(v7$fail) && !length(v7$missing) && !v7$gaps)
  cat("  every block ran, and every v7 key the draft uses was registered.\n")
cat("  Next: RUN_FIGURES_PAPER.R and paper_tables.R, which writes the v7 keys into\n",
    "  tables/paper_numbers.tex and syncs the v7_*.tex fragments.\n", sep = "")
if (exists("td_log_close", mode = "function")) try(td_log_close(), silent = TRUE)
