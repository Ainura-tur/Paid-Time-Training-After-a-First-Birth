# =============================================================================
# multiple_testing_v10.R: adjusted p-values for the main family of training
# outcomes (Online Appendix table tab:multiple_testing).
#
# The family is the Sun--Abraham post-birth average, mothers minus fathers, on
# employed person-waves, for six outcomes:
#   paid_only (the main test), paid, own, own_only, both, contrast (paid - own).
# "neither" is left out because the four groups sum to one.
#
# Two adjustments:
#   Holm (1979), on the analytic p-values from person-clustered SEs.
#   Romano and Wolf (2005) step-down, on studentized statistics from a person
#   bootstrap that resamples whole histories within sex-by-parent cells and
#   refits every outcome in each draw.
#
# Usage, after loading the event-study sample `ev` (td_get("ev")) and sourcing
# R/shared/sa_common_weights.R:
#   source("R/stages/multiple_testing_v10.R")
#   mt <- multiple_testing_v10(ev, out = "output/multiple_testing", B = 499)
# It writes multiple_testing.csv, a LaTeX fragment multiple_testing_table.tex
# and share_moved_numbers.tex (copy both to the paper's tables folder), and
# run.txt. No microdata are exported.
#
# Share moved to own time = change in own time only / (- change in paid time
# only), with a percentile interval from the same bootstrap draws, so the
# covariance between the two changes is kept.
# Expect roughly 12 sunab fits per draw; set B lower for a trial run.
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

MT_FAMILY <- c(paid_only = "Paid time only",
               paid      = "Paid-time training",
               own       = "Own-time training",
               own_only  = "Own time only",
               both      = "Both paid and own time",
               contrast  = "Paid less own time")

# ---- adjustment functions (pure; tested on invented numbers below) ----------

mt_holm <- function(p) {
  m <- length(p); o <- order(p)
  adj <- pmin(1, cummax((m - seq_len(m) + 1) * p[o]))
  out <- numeric(m); out[o] <- adj; out
}

# est, se: point estimates and their SEs (length m).
# boot: B x m matrix of bootstrap estimates (same column order).
# Statistic |t|; bootstrap statistics are centred on the point estimates.
mt_romano_wolf <- function(est, se, boot) {
  stopifnot(ncol(boot) == length(est), length(se) == length(est))
  t_obs  <- abs(est / se)
  t_boot <- abs(sweep(boot, 2, est) / rep(se, each = nrow(boot)))
  o <- order(t_obs, decreasing = TRUE)
  m <- length(est); p <- numeric(m)
  for (j in seq_len(m)) {
    rest <- o[j:m]
    maxt <- apply(t_boot[, rest, drop = FALSE], 1, max)
    p[o[j]] <- (1 + sum(maxt >= t_obs[o[j]])) / (1 + nrow(boot))
  }
  p[o] <- cummax(p[o])          # enforce monotone step-down
  pmin(p, 1)
}

# Share moved: own_only / (-paid_only), point estimate and 95 percent
# percentile interval across bootstrap draws (columns named as in MT_FAMILY).
mt_share <- function(est, boot) {
  r  <- function(o, p) -o / p
  sb <- r(boot[, "own_only"], boot[, "paid_only"])
  sb <- sb[is.finite(sb)]
  q  <- stats::quantile(sb, c(0.025, 0.975), names = FALSE)
  c(est = unname(r(est["own_only"], est["paid_only"])), lo = q[1], hi = q[2],
    se_boot = stats::sd(sb), draws = length(sb))
}

# ---- data preparation, as in HILDA_four_states.R ---------------------------

mt_prepare <- function(ev) {
  needed <- c("person_id", "wave", "female", "treated", "k", "employed",
              "jttpewt_any", "jttpeot_any")
  miss <- setdiff(needed, names(ev))
  if (length(miss)) stop("Missing columns: ", paste(miss, collapse = ", "))
  d <- as.data.frame(ev)[, needed]
  for (j in c("female", "treated", "employed", "jttpewt_any", "jttpeot_any"))
    d[[j]] <- as.numeric(d[[j]])
  d$cohort <- ifelse(d$treated == 1, d$wave - d$k, 10000L)
  a <- d[d$employed %in% 1 & stats::complete.cases(d[c("jttpewt_any", "jttpeot_any")]), ]
  a$paid     <- a$jttpewt_any
  a$own      <- a$jttpeot_any
  a$both     <- a$paid * a$own
  a$paid_only <- a$paid - a$both
  a$own_only <- a$own - a$both
  a$contrast <- a$paid - a$own
  a
}

# Post-birth average of the mother-father gap for each outcome.
mt_fit <- function(a, outcomes, need_V = TRUE) {
  one <- function(y) {
    arm <- function(sex) {
      sub <- a[a$female == sex, , drop = FALSE]
      f <- stats::as.formula(paste(y, "~ sunab(cohort, wave) | person_id + wave"))
      m <- fixest::feols(f, data = sub, data.save = TRUE, notes = FALSE,
                         vcov = if (need_V) ~person_id else "iid")
      sa_cells(m, need_V = need_V)
    }
    g <- sa_common_gap(arm(1), arm(0), scheme = "pooled")
    c(est = unname(g$post["est"]), se = unname(g$post["se"]))
  }
  t(vapply(outcomes, one, numeric(2)))
}

# ---- main ------------------------------------------------------------------

multiple_testing_v10 <- function(ev, out, B = 499, seed = 20261216) {
  if (!exists("sa_cells", mode = "function") || !exists("sa_common_gap", mode = "function"))
    stop("Source R/shared/sa_common_weights.R first.")
  if (dir.exists(out) && length(list.files(out))) stop("Choose a new output folder.")
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  a <- mt_prepare(ev)
  ys <- names(MT_FAMILY)
  base <- mt_fit(a, ys, need_V = TRUE)

  # Person bootstrap within sex-by-parent cells; duplicated people get new ids.
  set.seed(seed)
  ids <- unique(a[c("person_id", "female", "treated")])
  cells <- split(ids$person_id, paste(ids$female, ids$treated))
  rows_by_id <- split(seq_len(nrow(a)), a$person_id)
  boot <- matrix(NA_real_, B, length(ys), dimnames = list(NULL, ys))
  for (b in seq_len(B)) {
    draw <- unlist(lapply(cells, function(v) v[sample.int(length(v), length(v), replace = TRUE)]),
                   use.names = FALSE)
    idx <- rows_by_id[as.character(draw)]
    ab <- a[unlist(idx, use.names = FALSE), , drop = FALSE]
    ab$person_id <- rep(seq_along(draw), lengths(idx))
    est_b <- tryCatch(mt_fit(ab, ys, need_V = FALSE)[, "est"], error = function(e) NULL)
    if (!is.null(est_b)) boot[b, ] <- est_b
    if (b %% 50 == 0) cat(sprintf("  bootstrap draw %d of %d\n", b, B))
  }
  ok <- stats::complete.cases(boot)
  if (sum(ok) < 0.95 * B) warning(sum(!ok), " bootstrap draws failed.")
  boot <- boot[ok, , drop = FALSE]

  se_boot <- apply(boot, 2, stats::sd)
  p_raw   <- 2 * stats::pnorm(-abs(base[, "est"] / base[, "se"]))
  res <- data.frame(outcome = ys, label = unname(MT_FAMILY),
                    estimate = base[, "est"], se = base[, "se"], se_boot = se_boot,
                    p_raw = p_raw, p_holm = mt_holm(p_raw),
                    p_romano_wolf = mt_romano_wolf(base[, "est"], se_boot, boot),
                    draws = nrow(boot), row.names = NULL)
  utils::write.csv(res, file.path(out, "multiple_testing.csv"), row.names = FALSE)

  # Share of the paid-time-only fall that reappears as own time only.
  share   <- mt_share(base[, "est"], boot)
  utils::write.csv(as.data.frame(as.list(share)), file.path(out, "share_moved.csv"), row.names = FALSE)
  pct <- function(x) gsub("-", "$-$", formatC(100 * x, format = "f", digits = 0), fixed = TRUE)
  writeLines(c("% Generated by multiple_testing_v10.R. Do not edit by hand.",
               sprintf("\\newcommand{\\ShareMovedPct}{%s}", pct(share["est"])),
               sprintf("\\newcommand{\\ShareMovedLo}{%s}",  pct(share["lo"])),
               sprintf("\\newcommand{\\ShareMovedHi}{%s}",  pct(share["hi"]))),
             file.path(out, "share_moved_numbers.tex"))

  fmt  <- function(x, d = 3) gsub("-", "$-$", formatC(x, format = "f", digits = d), fixed = TRUE)
  fp   <- function(p) ifelse(p < 0.001, "$<$0.001", formatC(p, format = "f", digits = 3))
  body <- sprintf("%s & %s & (%s) & %s & %s & %s \\\\", res$label,
                  fmt(100 * res$estimate, 2), fmt(100 * res$se, 2),
                  fp(res$p_raw), fp(res$p_holm), fp(res$p_romano_wolf))
  tex <- c("% Generated by multiple_testing_v10.R. Do not edit by hand.",
    "\\begin{table}[!htbp]", "\\centering", "\\small",
    "\\caption{Adjusted $p$-Values for the Training Outcomes}",
    "\\label{tab:multiple_testing}",
    "\\begin{tabular*}{\\textwidth}{@{\\extracolsep{\\fill}}lrrrrr@{}}", "\\toprule",
    " & Estimate & (SE) & \\multicolumn{3}{c}{$p$-value} \\\\",
    "\\cmidrule(l){4-6}",
    " & (points) & & Unadjusted & Holm & Romano--Wolf \\\\", "\\midrule",
    body, "\\bottomrule", "\\end{tabular*}",
    "\\begin{minipage}{0.95\\textwidth}\\footnotesize\\vspace{4pt}",
    paste0("\\textit{Notes}: Sun--Abraham post-birth averages, mothers minus fathers, ",
           "employed person-waves, HILDA Waves 12--24. Standard errors clustered by person. ",
           "Holm adjusts the unadjusted $p$-values. Romano--Wolf is a step-down adjustment ",
           "on studentized statistics from ", nrow(boot), " bootstrap samples that resample ",
           "whole histories of persons within sex and parent status and re-estimate every outcome."),
    "\\end{minipage}", "\\end{table}")
  writeLines(tex, file.path(out, "multiple_testing_table.tex"))
  writeLines(c(paste("Draws used:", nrow(boot), "of", B), paste("Seed:", seed),
               paste("fixest", utils::packageVersion("fixest")), R.version.string,
               "Estimates in probability units. No microdata exported."),
             file.path(out, "run.txt"))
  invisible(res)
}

# ---- check of the adjustment functions on invented numbers -----------------
# Rscript -e 'source("R/stages/multiple_testing_v10.R"); mt_selftest()'
mt_selftest <- function() {
  p <- c(0.001, 0.04, 0.03, 0.5)
  stopifnot(isTRUE(all.equal(mt_holm(p), stats::p.adjust(p, "holm"))))
  set.seed(1)
  est <- c(-0.09, 0.003, -0.007); se <- c(0.02, 0.0065, 0.009)
  boot <- sapply(seq_along(est), function(j) stats::rnorm(999, est[j], se[j]))
  rw <- mt_romano_wolf(est, se, boot)
  stopifnot(all(rw >= 0 & rw <= 1), rw[1] < 0.01, rw[2] > 0.3)
  e2 <- c(paid_only = -0.09, own_only = 0.003)
  b2 <- cbind(paid_only = stats::rnorm(999, -0.09, 0.02), own_only = stats::rnorm(999, 0.003, 0.0065))
  sh <- mt_share(e2, b2)
  stopifnot(abs(sh["est"] - 1/30) < 1e-12, sh["lo"] < sh["est"], sh["hi"] > sh["est"])
  message("Adjustment functions passed on invented numbers. No HILDA data used.")
  invisible(rw)
}
