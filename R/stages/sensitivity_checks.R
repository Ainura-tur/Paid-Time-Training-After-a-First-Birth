# =============================================================================
# sensitivity_checks.R registers the numbers that the presubmission review of
# December 2026 asked for, as sens.* keys. It has three parts:
#   T  timing: the Sun-Abraham post-birth average with the birth wave left out
#      (k >= 1), for paid-time training and for the shares reporting paid time
#      only and neither, and the static difference-in-differences without
#      birth-wave person-waves (Section 5.2, Tables 3, 12 and 14);
#   O  overlap of the hours weights behind the reweighted rows of Table 5:
#      smallest and largest weight, effective sample size, zero and capped
#      weights, and mean usual hours before and after the birth (Section 6.1,
#      Online Appendix Table 26);
#   W  the illustrative wage calculation at other returns and with annual
#      depreciation (Section 6.3, Online Appendix Table 28).
# Everything here is post hoc. The frame, the Sun-Abraham estimator, the static
# estimator, the hours weights and the return regression are copied from
# 07_channels.R (its section 0, v7_sa, v7_gap, v7_did, v7_dfl_band and block W),
# so that this stage runs on its own in a minute or two. It checks itself
# against cs_post_period_att.csv and against the keys of 07 and four_states.
# Inputs: handoff/ev.rds (required); the other inputs are optional.
# Outputs: output/numbers/sensitivity_checks.csv (the sens.* keys) and three
# csvs in output/diagnostics/sensitivity/. No microdata are written.
# The work runs inside local(), so the script adds nothing to the global
# environment and cannot shadow a helper that 00_contract.R seals.
# =============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(fixest)
})

# Namespace protection (avoid MASS/stats masking dplyr verbs)
select    <- dplyr::select;    filter    <- dplyr::filter
mutate    <- dplyr::mutate;    slice     <- dplyr::slice
recode    <- dplyr::recode;    rename    <- dplyr::rename
summarise <- dplyr::summarise; summarize <- dplyr::summarize
arrange   <- dplyr::arrange;   count     <- dplyr::count
lag       <- dplyr::lag

if (!exists("td_get", mode = "function")) source("00_contract.R")
if (exists("td_log_open", mode = "function"))
  try(td_log_open("sensitivity_checks.R"), silent = TRUE)
if (!exists("sa_cells", mode = "function") || !exists("sa_common_gap", mode = "function"))
  source("sa_common_weights.R")
if (!exists("pn_register", mode = "function")) source("paper_numbers.R")

# A sealed helper changed before this script ran: restart R and run it again.
td_check_seals("an earlier step in this R session (restart R, then run this script again)")

local({
  # ---------------------------------------------------------------- settings
  w_cap <- suppressWarnings(as.numeric(Sys.getenv("V7_W_CAP", "10")))   # 07's cap
  if (!is.finite(w_cap) || w_cap < 1) w_cap <- 10
  hbands  <- c("1-15", "16-24", "25-34", "35-44", "45+")                # 07's V7_HBANDS
  hb11cut <- c(-Inf, 8, 15, 20, 24, 29, 34, 37, 40, 44, 49, Inf)        # 07's V7_HB11_CUT
  r_lit   <- 0.05             # the return per program in Ma et al. (2026); the text types it
  dep     <- c(0, 0.10, 0.20) # annual depreciation rates; the text types them
  horizon <- c(3, 10)         # years after the birth, as in block W
  out_dir <- td_out("diagnostics", "sensitivity")
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  csv <- function(x, f) {
    utils::write.csv(x, file.path(out_dir, f), row.names = FALSE)
    cat("  wrote ", f, "\n", sep = "")
  }
  rule <- function(label) cat("\n", strrep("=", 76), "\n", label, "\n", strrep("=", 76), "\n", sep = "")

  # ------------------------------------------- the frame, as 07 builds it
  td_require("ev", context = "sensitivity_checks.R")
  raw <- td_get("ev")
  tag <- attr(raw, "build_tag")
  if (is.null(tag))
    tag <- tryCatch(attr(td_frame(need_cols = c("person_id", "wave"), context = "sensitivity tag"),
                         "build_tag"), error = function(e) NULL)
  tag <- if (is.null(tag)) NA_character_ else as.character(tag)
  ev <- as.data.frame(raw); rm(raw)
  need <- c("person_id", "wave", "k", "female", "treated", "post", "employed",
            "jttpewt_any", "jttpeot_any")
  if (length(setdiff(need, names(ev))))
    stop("ev lacks ", paste(setdiff(need, names(ev)), collapse = ", "),
         ". Rebuild it with 03a_design_audit.R.", call. = FALSE)
  to01 <- function(x) {
    if (is.logical(x)) return(as.numeric(x))
    if (is.factor(x) || is.character(x)) {
      x <- tolower(trimws(as.character(x)))
      return(ifelse(is.na(x), NA_real_,
                    as.numeric(x %in% c("1", "true", "yes", "full-time", "full time", "ft"))))
    }
    as.numeric(x)
  }
  num <- function(d, v) if (v %in% names(d)) suppressWarnings(as.numeric(d[[v]])) else
    rep(NA_real_, nrow(d))
  ev <- ev %>%
    mutate(female = to01(female), treated = to01(treated), post = to01(post),
           employed = to01(employed), post_f = post * female,
           cohort = ifelse(treated == 1, wave - k, 10000)) %>%
    arrange(person_id, wave)
  ev$H     <- num(ev, "hours_worked_clean")
  ev$LNW   <- num(ev, "ln_hourly_wage_real")
  ev$E1all <- dplyr::coalesce(as.numeric(ev$jttpewt_any), 0)
  ev$HB <- factor(as.character(cut(ev$H, c(-Inf, 15, 24, 34, 44, Inf), labels = hbands)),
                  levels = hbands)
  ev$HB[!(is.finite(ev$H) & ev$H > 0)] <- NA

  emp <- ev[ev$employed == 1 & !is.na(ev$jttpewt_any), , drop = FALSE]
  emp$E1 <- as.numeric(emp$jttpewt_any)                       # paid time, workplace
  emp$O1 <- as.numeric(emp$jttpeot_any)                       # own time, workplace
  emp$paid_only <- emp$E1 * (1 - emp$O1)                      # the four groups' first row
  emp$neither   <- (1 - emp$E1) * (1 - emp$O1)                # and their fourth
  cat(sprintf("\n  ev: %s person-waves | employed frame: %s person-waves\n",
              format(nrow(ev), big.mark = ","), format(nrow(emp), big.mark = ",")))

  # --------------------------------------------------------------- registry
  pn_begin("sensitivity_checks.R", build_tag = tag)
  unreg <- character(0)
  reg <- function(key, value, digits = 3L, scale = 1, sign = FALSE, note = "") {
    if (length(value) != 1 || !is.finite(value)) {
      unreg <<- c(unreg, key); return(invisible(NULL))
    }
    pn_register(key, unname(value), digits = digits, scale = scale, sign = sign, note = note)
  }
  # A value another script registered, NA when that script has not run.
  pn_value <- function(key) {
    fs <- list.files(PN_DIR, pattern = "\\.csv$", full.names = TRUE)
    fs <- fs[!grepl("^sensitivity_checks", basename(fs))]
    for (f in fs) {
      x <- tryCatch(utils::read.csv(f, stringsAsFactors = FALSE), error = function(e) NULL)
      if (!is.null(x) && all(c("key", "value") %in% names(x)) && key %in% x$key)
        return(x$value[match(key, x$key)])
    }
    NA_real_
  }
  check <- function(label, here, there, tol) {
    if (!is.finite(there)) { cat("  ", label, ": no earlier value to compare\n", sep = ""); return(invisible()) }
    cat(sprintf("  %s %s: %+.4f here, %+.4f before\n",
                if (abs(here - there) < tol) "REPRODUCED" else "*** DIFFERS", label, here, there))
  }

  # ------------------------------------------------------------- estimators
  # Sun-Abraham as 07's v7_sa() fits it with nothing binned (its "headline"
  # specification): person and wave effects, clustered on the person.
  sa <- function(d, y, w = NULL) {
    f <- stats::as.formula(paste0(y, " ~ sunab(cohort, wave) | person_id + wave"))
    tryCatch({
      if (is.null(w)) feols(f, data = d, cluster = ~person_id, notes = FALSE, warn = FALSE)
      else feols(f, data = d, weights = stats::as.formula(paste0("~", w)),
                 cluster = ~person_id, notes = FALSE, warn = FALSE)
    }, error = function(e) { cat("    sunab failed for ", y, ": ", conditionMessage(e), "\n",
                                 sep = ""); NULL })
  }
  # Women minus men on common cohort weights (07's v7_gap), with the
  # post-birth average from k = 0 and from k = 1.
  fit_gap <- function(d, y) {
    d  <- d[!is.na(d[[y]]), , drop = FALSE]
    fw <- sa(d[d$female == 1, , drop = FALSE], y)
    fm <- sa(d[d$female == 0, , drop = FALSE], y)
    if (is.null(fw) || is.null(fm)) return(NULL)
    cw <- sa_cells(fw, need_V = TRUE); cm <- sa_cells(fm, need_V = TRUE)
    g0 <- sa_common_gap(cw, cm, "pooled", post_from = 0)
    g1 <- sa_common_gap(cw, cm, "pooled", post_from = 1)
    list(k0 = g0$post, k1 = g1$post, path = g0, n = stats::nobs(fw) + stats::nobs(fm))
  }
  # Static difference-in-differences, mothers minus fathers (07's v7_did).
  fe <- if (exists("fe_block", mode = "function")) fe_block() else "person_id + wave^female"
  did <- function(d, y) {
    d <- d[!is.na(d[[y]]), , drop = FALSE]
    m <- tryCatch(feols(stats::as.formula(paste0(y, " ~ post + post_f | ", fe)), data = d,
                        cluster = ~person_id, notes = FALSE, warn = FALSE),
                  error = function(e) NULL)
    if (is.null(m)) return(NULL)
    c(est = unname(stats::coef(m)["post_f"]), se = unname(fixest::se(m)["post_f"]),
      n = stats::nobs(m))
  }
  # The hours weights of 07's block Q (v7_dfl_band): at each event time k >= 0,
  # with k >= 8 pooled, a parent's post-birth person-wave gets the ratio of its
  # sex's pre-birth share of its band to the share at k, capped at w_cap.
  dfl <- function(d, band) {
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
        d$capped[i] <- is.finite(w) & w > w_cap
        d$w_dfl[i] <- pmin(ifelse(is.finite(w), w, NA_real_), w_cap)
      }
    }
    d
  }

  # ======================================================== T. TIMING
  rule("T: the birth wave left out of the post-birth average")
  hl <- fit_gap(emp, "E1")
  if (is.null(hl)) stop("the headline fits failed", call. = FALSE)
  base_f <- mean(emp$E1[emp$treated == 1 & emp$female == 1 & !is.na(emp$k) &
                          emp$k >= -3 & emp$k <= -1], na.rm = TRUE)
  cat(sprintf("  paid-time training, k >= 0: %+.4f (SE %.4f) on %s person-waves\n",
              hl$k0[["est"]], hl$k0[["se"]], format(hl$n, big.mark = ",")))
  cat(sprintf("  paid-time training, k >= 1: %+.4f (SE %.4f)\n", hl$k1[["est"]], hl$k1[["se"]]))
  # REPRODUCTION. The average from k = 0 must equal \SATrainingPostATT, which
  # CS_event_study.R writes to cs_post_period_att.csv; without that file, 07's
  # copy of it (v7.unc.sa.est) stands in. RUN_ALL.R reads this line.
  f <- td_out("results", "cs_post_period_att.csv")
  there <- NA_real_; src <- NA_character_
  if (file.exists(f)) {
    cs <- utils::read.csv(f, stringsAsFactors = FALSE)
    r <- cs[cs$sex == "gap" & cs$outcome == "jttpewt_emp", ]
    if (nrow(r) == 1L) { there <- r$att; src <- "cs_post_period_att.csv" }
  }
  if (!is.finite(there)) { there <- pn_value("v7.unc.sa.est"); src <- "07's v7.unc.sa.est" }
  if (is.finite(there)) {
    cat(sprintf("  %s: the headline Sun-Abraham average is %+.4f in %s, %+.4f here\n",
                if (abs(there - hl$k0[["est"]]) < 5e-4) "REPRODUCED" else "*** NOT REPRODUCED",
                there, src, hl$k0[["est"]]))
  } else cat("  neither cs_post_period_att.csv nor 07's keys found; reproduction not checked\n")
  check("headline, k >= 0 (07 block C)", hl$k0[["est"]], pn_value("v7.unc.sa.est"), tol = 5e-4)
  reg("sens.kge0.sa.est", hl$k0[["est"]], 4, note = "reproduces SATrainingPostATT")
  reg("sens.kge1.sa.est", hl$k1[["est"]], 4, note = "Sun-Abraham average over k >= 1, paid-time training")
  reg("sens.kge1.sa.se", hl$k1[["se"]], 4)
  reg("sens.kge1.sa.pp", hl$k1[["est"]], 1, 100, sign = TRUE, note = "the same in percentage points")
  reg("sens.kge1.sa.se.pp", hl$k1[["se"]], 1, 100)
  reg("sens.kge1.sa.pct", abs(hl$k1[["est"]]) / base_f, 0, 100,
      note = "its magnitude as a percent of women's pre-birth rate")

  groups <- list()
  for (y in c("paid_only", "neither")) {
    g <- fit_gap(emp, y)
    if (is.null(g)) { cat("  the ", y, " fits failed\n", sep = ""); next }
    groups[[y]] <- g
    cat(sprintf("  %-9s k >= 0: %+.2f (SE %.2f) points; k >= 1: %+.2f (SE %.2f)\n", y,
                100 * g$k0[["est"]], 100 * g$k0[["se"]], 100 * g$k1[["est"]], 100 * g$k1[["se"]]))
    check(paste0(y, ", k >= 0, against four_states"), 100 * g$k0[["est"]],
          pn_value(paste0("v10.state.sa.", y, ".pp")), tol = 0.05)
    reg(paste0("sens.kge1.", y, ".pp"), g$k1[["est"]], 2, 100, sign = TRUE,
        note = paste0("share reporting ", y, ", Sun-Abraham average over k >= 1, points"))
    reg(paste0("sens.kge1.", y, ".se.pp"), g$k1[["se"]], 2, 100)
  }

  st0 <- did(emp, "E1")
  st1 <- did(emp[!(emp$treated == 1 & !is.na(emp$k) & emp$k == 0), , drop = FALSE], "E1")
  if (!is.null(st0)) {
    cat(sprintf("  static, all person-waves:         %+.3f (SE %.3f) on %s\n", st0[["est"]],
                st0[["se"]], format(st0[["n"]], big.mark = ",")))
    check("static, employed (ledger T1)", st0[["est"]],
          pn_value("ledger.T1_jttpewt_any_employed.est"), tol = 5e-4)
  }
  if (!is.null(st1)) {
    cat(sprintf("  static, birth-wave person-waves out: %+.3f (SE %.3f) on %s\n", st1[["est"]],
                st1[["se"]], format(st1[["n"]], big.mark = ",")))
    reg("sens.kge1.static.est", st1[["est"]], 3, note = "static, birth-wave person-waves dropped")
    reg("sens.kge1.static.se", st1[["se"]], 3)
    reg("sens.kge1.static.n", st1[["n"]], 0)
  }
  tt <- data.frame(
    outcome = c("paid-time training", "paid time only", "neither", "static, paid-time training"),
    est_k0 = c(hl$k0[["est"]], sapply(c("paid_only", "neither"), function(y)
      if (is.null(groups[[y]])) NA_real_ else groups[[y]]$k0[["est"]]),
      if (is.null(st0)) NA_real_ else st0[["est"]]),
    se_k0 = c(hl$k0[["se"]], sapply(c("paid_only", "neither"), function(y)
      if (is.null(groups[[y]])) NA_real_ else groups[[y]]$k0[["se"]]),
      if (is.null(st0)) NA_real_ else st0[["se"]]),
    est_k1 = c(hl$k1[["est"]], sapply(c("paid_only", "neither"), function(y)
      if (is.null(groups[[y]])) NA_real_ else groups[[y]]$k1[["est"]]),
      if (is.null(st1)) NA_real_ else st1[["est"]]),
    se_k1 = c(hl$k1[["se"]], sapply(c("paid_only", "neither"), function(y)
      if (is.null(groups[[y]])) NA_real_ else groups[[y]]$k1[["se"]]),
      if (is.null(st1)) NA_real_ else st1[["se"]]),
    stringsAsFactors = FALSE)
  csv(tt, "T_birth_wave.csv")

  # ======================================================== O. OVERLAP
  rule("O: overlap of the hours weights (Table 5's reweighted rows)")
  d0  <- emp[!is.na(emp$HB), , drop = FALSE]                  # block Q's sample
  d5  <- dfl(d0, "HB")
  d11 <- d0; d11$HB11 <- factor(as.character(cut(d11$H, hb11cut)))
  d11 <- dfl(d11, "HB11")
  ov <- NULL
  for (sx in c(1, 0)) {
    s   <- if (sx == 1) "mo" else "fa"
    pre <- d0$treated == 1 & d0$female == sx & !is.na(d0$k) & d0$k >= -3 & d0$k <= -1
    pst <- d0$treated == 1 & d0$female == sx & !is.na(d0$k) & d0$k >= 0
    hpre <- mean(d0$H[pre]); hpost <- mean(d0$H[pst])
    reg(paste0("sens.ovl.", s, ".npost"), sum(pst), 0, note = "post-birth person-waves, hours observed")
    reg(paste0("sens.ovl.", s, ".hpre"), hpre, 1, note = "mean usual weekly hours, k = -3..-1")
    reg(paste0("sens.ovl.", s, ".hpost"), hpost, 1, note = "mean usual weekly hours, k >= 0, unweighted")
    for (b in c("b5", "b11")) {
      d <- if (b == "b5") d5 else d11
      w <- d$w_dfl[pst]; cp <- d$capped[pst]
      ok <- is.finite(w)
      row <- data.frame(sex = s, bands = b, n_post = sum(pst),
                        w_min = if (any(ok & w > 0)) min(w[ok & w > 0]) else NA_real_,
                        w_max = if (any(ok)) max(w[ok]) else NA_real_,
                        ess_share = sum(w[ok])^2 / sum(w[ok]^2) / sum(pst),
                        zero_share = mean(ok & w == 0), cap_share = mean(cp),
                        h_pre = hpre, h_post = hpost,
                        h_reweighted = sum(w[ok] * d$H[pst][ok]) / sum(w[ok]),
                        stringsAsFactors = FALSE)
      ov <- rbind(ov, row)
      p <- paste0("sens.ovl.", b, ".", s, ".")
      reg(paste0(p, "wmin"), row$w_min, 2, note = "smallest positive weight, post-birth")
      reg(paste0(p, "wmax"), row$w_max, 2, note = "largest weight, post-birth")
      reg(paste0(p, "ess.pct"), row$ess_share, 0, 100,
          note = "(sum w)^2 / sum w^2 over post-birth person-waves, percent of their number")
      reg(paste0(p, "zero.pct"), row$zero_share, 1, 100, note = "post-birth person-waves with weight zero")
      reg(paste0(p, "cap.pct"), row$cap_share, 1, 100, note = "post-birth person-waves at the cap")
      reg(paste0(p, "hrw"), row$h_reweighted, 1, note = "mean usual weekly hours, k >= 0, reweighted")
    }
  }
  print(data.frame(lapply(ov, function(v) if (is.numeric(v)) round(v, 3) else v)), row.names = FALSE)
  csv(ov, "O_hours_overlap.csv")
  o5 <- ov[ov$bands == "b5", ]
  check("capped share, five bands (07 block H)", 100 * sum(o5$cap_share * o5$n_post) / sum(o5$n_post),
        pn_value("v7.dfl.capped.pct"), tol = 0.05)

  # ======================================================== W. WAGES
  rule("W: the illustrative wage calculation at other returns and with depreciation")
  nt <- ev %>% filter(treated == 0) %>% arrange(person_id, wave) %>%
    group_by(person_id) %>% mutate(cum_lag = cumsum(E1all) - E1all) %>% ungroup() %>%
    filter(!is.na(LNW)) %>% as.data.frame()
  mr <- feols(LNW ~ cum_lag | person_id + wave^female, data = nt, cluster = ~person_id,
              notes = FALSE, warn = FALSE)
  r <- unname(stats::coef(mr)["cum_lag"]); r_se <- unname(fixest::se(mr)["cum_lag"])
  cat(sprintf("  return to a year with paid-time training: %.4f (SE %.4f)\n", r, r_se))
  check("return (07 block W)", r, pn_value("v7.ret.r.est"), tol = 5e-5)
  returns <- c(rhat = r, rhi = r + stats::qnorm(0.975) * r_se, rlit = r_lit)
  reg("sens.wage.r.hat", returns[["rhat"]], 4, note = "reproduces v7.ret.r.est")
  reg("sens.wage.r.hi.pct", returns[["rhi"]], 1, 100,
      note = "upper end of the return's 95 percent interval, percent")
  # The headline path, unbinned, as block W takes it from block C.
  pk <- hl$path$k; pg <- hl$path$g
  implied <- function(rate, K, d) {
    j <- which(pk >= 0 & pk <= K - 1)
    if (!length(j)) return(0)
    rate * sum((1 - d)^(K - 1 - pk[j]) * pg[j])
  }
  wg <- expand.grid(ret = names(returns), K = horizon, d = dep, stringsAsFactors = FALSE)
  wg$rate <- returns[wg$ret]
  wg$implied <- mapply(implied, wg$rate, wg$K, wg$d)
  wg$years_lost <- mapply(function(K, d) -implied(1, K, d), wg$K, wg$d)
  print(transform(wg, implied = round(implied, 4), years_lost = round(years_lost, 3)), row.names = FALSE)
  csv(wg, "W_wage_sensitivity.csv")
  for (i in seq_len(nrow(wg)))
    reg(sprintf("sens.wage.%s.k%d.d%d.pct", wg$ret[i], wg$K[i], round(100 * wg$d[i])),
        abs(wg$implied[i]), 1, 100,
        note = sprintf("implied wage difference, magnitude in percent: return %.4f, k = %d, depreciation %.2f",
                       wg$rate[i], wg$K[i], wg$d[i]))
  base10 <- wg$implied[wg$ret == "rhat" & wg$K == 10 & wg$d == 0]
  check("implied difference at k = 10, percent (07 block W)", 100 * abs(base10),
        pn_value("v7.bound.k10.mag.pct"), tol = 0.05)

  # ---------------------------------------------------------------- finish
  pn_flush()
  if (length(unreg))
    cat("  *** not registered, so the text prints a red rule:", paste(unreg, collapse = ", "), "\n")
  invisible(NULL)
})

td_check_seals("sensitivity_checks.R")
