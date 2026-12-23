# =============================================================================
# CS_event_study.R: the event studies of Sun and Abraham (2021), by sex, of
# workplace training in paid time and of the log hourly wage, with the
# mother-father differences on common cohort weights.
#
# It writes, to output/results:
#   cs_event_study_sample_manifest.rds  the counts of the estimation sample
#   cs_post_period_att.csv              the post-birth averages
#   cs_event_study_results.rds          the paths by sex and their differences
#   wage_path_tests.csv                 the tests of the wage path: all leads
#     zero, the drift in the leads, the early and late windows, and the bounds of
#     Rambachan and Roth (2023)
#
# MASTER_training_y.R sources this file. It reads the analysis frame `panel`.
# =============================================================================

suppressPackageStartupMessages({ library(dplyr); library(fixest) })

# Namespace protection (avoid MASS/stats masking dplyr verbs)
select    <- dplyr::select;    filter    <- dplyr::filter
mutate    <- dplyr::mutate;    slice     <- dplyr::slice
recode    <- dplyr::recode;    rename    <- dplyr::rename
summarise <- dplyr::summarise; summarize <- dplyr::summarize
arrange   <- dplyr::arrange;   count     <- dplyr::count
lag       <- dplyr::lag

if (!exists("td_frame", mode = "function")) source("00_contract.R")
if (!exists("sa_common_gap", mode = "function")) source("sa_common_weights.R")
if (!exists("panel") || !is.data.frame(panel))
  panel <- td_frame(need_cols = c("person_id", "wave", "female", "age", "ever_parent", "employed",
                                  "jttpewt_any", "ln_hourly_wage_real"),
                    context = "CS_event_study")

# A frame far smaller than the HILDA extract cannot give the paper's estimates.
# The synthetic panel is smaller by design and says so.
.n_persons   <- dplyr::n_distinct(panel$person_id)
.synthetic   <- isTRUE(attr(panel, "synthetic")) || isTRUE(get0("SYNTHETIC_DATA", ifnotfound = FALSE))
MIN_PERSONS  <- if (.synthetic) 1000L else 15000L
if (.synthetic)
  cat("  SYNTHETIC panel (", .n_persons, " persons): these estimates are not the paper's.\n", sep = "")
if (.n_persons < MIN_PERSONS)
  stop("the panel has only ", .n_persons, " persons, fewer than ", MIN_PERSONS, ".", call. = FALSE)
rm(.n_persons, .synthetic, MIN_PERSONS)

# ---- the sample ----------------------------------------------------------------
# The birth wave is the first wave in which ever_parent turns on. Never-treated
# people are never parents; people who are parents when first observed have no
# event time and are left out.
g_tbl <- panel %>% group_by(person_id) %>% arrange(wave) %>%
  summarise(ep_first = first(ever_parent), ep_last = last(ever_parent),
            trans = { d_ep <- diff(ever_parent)
            idx  <- which(!is.na(d_ep) & d_ep > 0)
            if (length(idx)) wave[idx[1] + 1] else NA_integer_ },
            .groups = "drop") %>%
  mutate(cohort = case_when(
    !is.na(trans)                ~ as.double(trans),
    ep_first == 0 & ep_last == 0 ~ 10000,
    TRUE                         ~ NA_real_))

clean_num <- function(x) { x <- unclass(x); attributes(x) <- NULL
if (is.numeric(x)) x else suppressWarnings(as.numeric(as.character(x))) }
cs <- panel %>%
  select(person_id, wave, female, age, employed, jttpewt_any, ln_hourly_wage_real) %>%
  inner_join(select(g_tbl, person_id, cohort), by = "person_id") %>%
  filter(!is.na(cohort))
for (v in setdiff(names(cs), c("person_id", "cohort"))) cs[[v]] <- clean_num(cs[[v]])
cs <- cs %>% mutate(id = as.integer(factor(person_id)),
                    wave = as.double(wave), cohort = as.double(cohort),
                    # training among the employed, the paper's main outcome
                    jttpewt_emp = ifelse(employed == 1, jttpewt_any, NA_real_)) %>%
  as.data.frame()
cat(sprintf("Sample: %d persons (%d never-treated, %d treated); waves %d-%d\n",
            n_distinct(cs$id), n_distinct(cs$id[cs$cohort == 10000]),
            n_distinct(cs$id[cs$cohort < 10000]),
            as.integer(min(cs$wave)), as.integer(max(cs$wave))))

# 06_inference.R compares its own sample with these counts.
saveRDS(list(n_persons_full  = n_distinct(cs$person_id),
             n_treated       = n_distinct(cs$person_id[cs$cohort < 10000]),
             n_never_treated = n_distinct(cs$person_id[cs$cohort == 10000]),
             n_obs_full      = nrow(cs)),
        td_out("results", "cs_event_study_sample_manifest.rds"))

# ---- the estimator -------------------------------------------------------------
# Every event time has its own coefficient; the wave before the birth is the
# reference.
fit <- function(d, y, fe = "id + wave")
  feols(as.formula(paste0(y, " ~ sunab(cohort, wave) | ", fe)), data = d, cluster = ~ id)
# Six decimals, because the paper quotes three and a value on the boundary of
# the third must not depend on an earlier rounding.
es_tab <- function(m) {
  ct <- coef(m); s <- se(m); nm <- names(ct)
  rt <- suppressWarnings(as.numeric(sub(".*::(-?\\d+).*", "\\1", nm)))
  k <- !is.na(rt) & grepl("::", nm)
  data.frame(event_time = rt[k], att = round(unname(ct[k]), 6),
             se = round(unname(s[k]), 6))[order(rt[k]), ]
}
att_overall <- function(m) {
  a <- summary(m, agg = "att")$coeftable
  a[grep("ATT|att", rownames(a))[1], 1:2]
}

# ---- the fits ------------------------------------------------------------------
# One fit per sex and outcome. The age-absorbed wage path adds age effects.
.specs <- list(
  ln_hourly_wage_real       = list(y = "ln_hourly_wage_real", fe = "id + wave"),
  jttpewt_any               = list(y = "jttpewt_any",         fe = "id + wave"),
  jttpewt_emp               = list(y = "jttpewt_emp",         fe = "id + wave"),
  ln_hourly_wage_real_agefe = list(y = "ln_hourly_wage_real", fe = "id + wave + age"))
res <- list(); .atts <- list(); .cells <- list()
for (.o in names(.specs)) for (.sx in c("women", "men")) {
  d <- cs[cs$female == as.numeric(.sx == "women"), , drop = FALSE]
  if (grepl("age", .specs[[.o]]$fe)) d <- d[!is.na(d$age), , drop = FALSE]
  m <- fit(d, .specs[[.o]]$y, .specs[[.o]]$fe)
  .tag <- paste(.sx, .o); a <- att_overall(m)
  .cells[[.tag]] <- sa_cells(m)
  res[[.tag]]    <- es_tab(m)
  .atts[[.tag]]  <- data.frame(sex = .sx, outcome = .o, att = unname(a[1]), se = unname(a[2]),
                               stringsAsFactors = FALSE)
  cat("\n== ", .tag, " ==\n", sprintf("post-birth average = %.4f (SE %.4f)\n", a[1], a[2]), sep = "")
  print(res[[.tag]], row.names = FALSE)
}
rm(d, m, a)

# ---- the mother-father differences ---------------------------------------------
# Each difference is formed inside the cohort-by-event-time cells and averaged on
# one set of weights, the pooled cell counts (sa_common_weights.R). gap_separate
# is the difference of the two sexes' own averages, which the paper reports beside
# it in Online Appendix E.3. The two must agree with fixest's own aggregate.
.att_tab <- do.call(rbind, .atts)
.gaps <- do.call(rbind, lapply(names(.specs), function(o) {
  s <- sa_schemes(.cells[[paste("women", o)]], .cells[[paste("men", o)]])
  own <- .atts[[paste("women", o)]]$att - .atts[[paste("men", o)]]$att
  if (abs(s$att[s$sex == "gap_separate"] - own) > 1e-5)
    stop("the difference rebuilt from the cells is not fixest's for ", o, call. = FALSE)
  s$outcome <- o
  s[, c("sex", "outcome", "att", "se")]
}))
.att_tab <- rbind(.att_tab, .gaps)
.att_tab$att <- round(.att_tab$att, 6)
.att_tab$se  <- round(.att_tab$se,  6)
rownames(.att_tab) <- NULL
cat("\n== post-birth averages, Sun and Abraham ==\n")
print(.att_tab, row.names = FALSE)
utils::write.csv(.att_tab, td_out("results", "cs_post_period_att.csv"), row.names = FALSE)
cat("  wrote cs_post_period_att.csv\n")
.main <- .att_tab[.att_tab$sex == "gap" & .att_tab$outcome == "jttpewt_emp", ]
cat(sprintf("  paid-time training, employed, mothers less fathers: %+.4f (SE %.4f)\n", .main$att, .main$se))

.gap_path <- list()
for (.o in names(.specs)) {
  .gap_path[[.o]] <- sa_common_gap(.cells[[paste("women", .o)]], .cells[[paste("men", .o)]])
  res[[paste("gap", .o)]] <- data.frame(event_time = .gap_path[[.o]]$k,
                                        gap = round(.gap_path[[.o]]$g, 6),
                                        se = round(.gap_path[[.o]]$path$se, 6))
}
attr(res, "gap_definition") <- paste(
  "women minus men within each cohort-by-event-time cell, averaged on pooled cell counts",
  "(sa_common_weights.R); standard errors sum the two sexes' covariances; k = -1 is omitted.")
attr(res, "built_at")  <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
attr(res, "build_tag") <- attr(panel, "build_tag")
saveRDS(res, td_out("results", "cs_event_study_results.rds"))
cat("  wrote cs_event_study_results.rds: ", length(res), " paths\n", sep = "")

# ---- the tests of the wage path -------------------------------------------------
WT_LEADS <- -8:-2
WT_EARLY <- 0:4
WT_LATE  <- 5:10
WT_POST  <- 0:10
HD_M     <- c(0, 0.005, 0.01, 0.02)   # the smoothness bounds
HD_MBAR  <- c(0.5, 1, 1.5, 2)         # the relative-magnitude bounds
# HonestDiD finds the relative-magnitude interval by testing each
# point of a grid, which by default runs from -20 to +20 times the target's SE,
# and reports the lowest and highest points it accepts.
# When an interval ends at the edge of the grid, the second, wider grid is used.
HD_GRID_MULT <- c(20, 100)
HD_GRID_PTS  <- c(1000, 2000)
.hd_rm <- function(bh, sg, nPre, nPost, lv) {
  f    <- HonestDiD::createSensitivityResults_relativeMagnitudes
  post <- (nPre + 1L):(nPre + nPost)
  sdT  <- sqrt(max(drop(t(lv) %*% sg[post, post, drop = FALSE] %*% lv), 0))
  can  <- all(c("grid.lb", "grid.ub", "gridPoints") %in% names(formals(f)))
  mult <- if (can) HD_GRID_MULT else 20
  pts  <- if (can) HD_GRID_PTS else 1000
  n    <- min(length(mult), length(pts))
  if (!can)
    cat("  this HonestDiD takes no grid, so the relative-magnitude bounds use its\n",
        "  default of +/-20 SE and cannot be widened.\n", sep = "")
  one <- function(mbar, j) {
    hw   <- mult[j] * sdT
    args <- list(betahat = bh, sigma = sg, numPrePeriods = nPre,
                 numPostPeriods = nPost, Mbarvec = mbar, l_vec = lv)
    if (can) args <- c(args, list(grid.lb = -hw, grid.ub = hw, gridPoints = pts[j]))
    r <- tryCatch(do.call(f, args), error = function(e) {
      cat("  HonestDiD relative-magnitude bounds failed: ", conditionMessage(e), "\n", sep = "")
      NULL })
    if (is.null(r) || !nrow(r)) return(NULL)
    tol <- hw / (pts[j] - 1)       # half a grid step
    data.frame(Mbar = r$Mbar, lb = r$lb, ub = r$ub, mult = mult[j], hw = hw,
               edge = is.finite(r$lb) & is.finite(r$ub) &
                 (r$lb <= -hw + tol | r$ub >= hw - tol))
  }
  out <- one(HD_MBAR, 1L)
  if (is.null(out)) return(NULL)
  for (j in seq_len(n)[-1L]) {
    w <- which(out$edge)
    if (!length(w)) break
    for (i in w) {
      r <- one(out$Mbar[i], j)
      if (!is.null(r)) out[i, ] <- r
    }
  }
  out$status <- ifelse(!is.finite(out$lb) | !is.finite(out$ub),
                       "empty: no grid point accepted",
                ifelse(out$edge,
                       sprintf("at the grid edge, +/-%g SE: no informative bound", out$mult),
                ifelse(out$mult == mult[1L], "inside the grid",
                       sprintf("inside the grid after widening to +/-%g SE", out$mult))))
  out
}

.wage_path_tests <- function(gp, label) {
  k <- gp$k; g <- gp$g; V <- gp$V
  at <- function(h) which(k %in% h)
  iL <- at(WT_LEADS); iE <- at(WT_EARLY); iT <- at(WT_LATE); iP <- at(WT_POST)
  span <- function(ix) if (length(ix)) paste(min(k[ix]), "to", max(k[ix])) else ""
  sdv  <- function(a, ix) sqrt(max(drop(t(a) %*% V[ix, ix, drop = FALSE] %*% a), 0))
  z2p  <- function(z) 2 * stats::pnorm(-abs(z))
  acc  <- new.env(); acc$rows <- list()
  # grid_halfwidth and bound_status are set only on the
  # relative-magnitude rows; see .hd_rm().
  add  <- function(quantity, horizons, estimate = NA_real_, se = NA_real_,
                   stat = NA_real_, df = NA_real_, p = NA_real_,
                   lower = NA_real_, upper = NA_real_,
                   grid_halfwidth = NA_real_, bound_status = "") {
    acc$rows[[length(acc$rows) + 1L]] <- data.frame(
      path = label, quantity = quantity, horizons = horizons,
      estimate = estimate, se = se, stat = stat, df = df, p = p,
      lower = lower, upper = upper, grid_halfwidth = grid_halfwidth,
      bound_status = bound_status, stringsAsFactors = FALSE)
  }

  # 1. Every lead zero, jointly.
  if (length(iL)) {
    gL <- g[iL]
    W  <- tryCatch(drop(t(gL) %*% solve(V[iL, iL, drop = FALSE], gL)),
                   error = function(e) NA_real_)
    add("joint test, all leads zero", span(iL), stat = W, df = length(iL),
        p = stats::pchisq(W, df = length(iL), lower.tail = FALSE))
  }

  # 2. The drift the leads imply, as a line through the reference year, and
  #    the gap left once that line is carried past the birth.
  VLi <- if (length(iL) >= 2)
    tryCatch(solve(V[iL, iL, drop = FALSE]), error = function(e) NULL) else NULL
  if (!is.null(VLi)) {
    x   <- k[iL] + 1
    vb  <- 1 / drop(t(x) %*% VLi %*% x)
    bt  <- vb * drop(t(x) %*% VLi %*% g[iL])
    add("lead drift per year, line through k = -1", span(iL),
        bt, sqrt(vb), bt / sqrt(vb), p = z2p(bt / sqrt(vb)))
    A   <- vb * drop(VLi %*% x)                 # bt = sum(A * g[iL])
    cgb <- drop(V[, iL, drop = FALSE] %*% A)    # covariance of each g with bt
    for (j in iP) {
      h  <- k[j] + 1
      dt <- g[j] - bt * h
      sd <- sqrt(max(V[j, j] + h^2 * vb - 2 * h * cgb[j], 0))
      add("gap net of the lead drift", as.character(k[j]), dt, sd, dt / sd,
          p = z2p(dt / sd))
    }
  }

  # 3. The early and late windows, and late minus early.
  win <- function(ix, name) {
    a <- rep(1 / length(ix), length(ix)); est <- sum(a * g[ix]); s <- sdv(a, ix)
    add(name, span(ix), est, s, est / s, p = z2p(est / s))
  }
  if (length(iE)) win(iE, "mean gap, early window")
  if (length(iT)) win(iT, "mean gap, late window")
  if (length(iE) && length(iT)) {
    ix  <- c(iE, iT)
    a   <- c(rep(-1 / length(iE), length(iE)), rep(1 / length(iT), length(iT)))
    est <- sum(a * g[ix]); s <- sdv(a, ix)
    add("late window minus early window", paste(span(iT), "less", span(iE)),
        est, s, est / s, p = z2p(est / s))
  }

  # 4. Rambachan-Roth bounds. HonestDiD wants consecutive leads ending at
  #    k = -2 and consecutive lags starting at k = 0, the reference omitted.
  if (!requireNamespace("HonestDiD", quietly = TRUE)) {
    cat("  HonestDiD is not installed, so the Rambachan-Roth bounds for the ",
        label, " path are skipped.\n", sep = "")
  } else if (length(iL) >= 2 && length(iP) >= 1 &&
             all(diff(k[iL]) == 1) && max(k[iL]) == -2 &&
             all(diff(k[iP]) == 1) && min(k[iP]) == 0) {
    ix <- c(iL, iP); bh <- g[ix]; sg <- V[ix, ix, drop = FALSE]
    nPre <- length(iL); nPost <- length(iP)
    tg <- list()
    wl <- as.numeric(k[iP] %in% WT_LATE)
    if (sum(wl)) tg[["late-window mean"]] <- wl / sum(wl)
    if (10 %in% k[iP]) tg[["k = +10"]] <- as.numeric(k[iP] == 10)
    for (tn in names(tg)) {
      lv <- matrix(tg[[tn]], ncol = 1)
      oc <- tryCatch(HonestDiD::constructOriginalCS(
              betahat = bh, sigma = sg, numPrePeriods = nPre,
              numPostPeriods = nPost, l_vec = lv),
              error = function(e) NULL)
      if (!is.null(oc))
        add(paste0("95% interval under parallel trends, ", tn), "",
            lower = oc$lb[1], upper = oc$ub[1])
      sm <- tryCatch(HonestDiD::createSensitivityResults(
              betahat = bh, sigma = sg, numPrePeriods = nPre,
              numPostPeriods = nPost, Mvec = HD_M, l_vec = lv),
              error = function(e) {
                cat("  HonestDiD smoothness bounds failed: ", conditionMessage(e), "\n", sep = "")
                NULL })
      if (!is.null(sm)) for (r in seq_len(nrow(sm)))
        add(sprintf("Rambachan-Roth, smoothness M = %.3f, %s", sm$M[r], tn), "",
            lower = sm$lb[r], upper = sm$ub[r])
      # On an explicit grid, widened where a bound touches its edge.
      rr <- .hd_rm(bh, sg, nPre, nPost, lv)
      if (!is.null(rr)) for (r in seq_len(nrow(rr)))
        add(sprintf("Rambachan-Roth, relative magnitudes Mbar = %.1f, %s", rr$Mbar[r], tn), "",
            lower = rr$lb[r], upper = rr$ub[r],
            grid_halfwidth = rr$hw[r], bound_status = rr$status[r])
      if (!is.null(rr) && any(rr$edge))
        cat("  ", label, ", ", tn, ": the relative-magnitude bound for Mbar = ",
            paste(rr$Mbar[rr$edge], collapse = ", "),
            " is still at the grid edge,\n  so it is uninformative; do not quote it as an interval.\n",
            sep = "")
    }
  } else {
    cat("  the ", label, " path's leads or lags are not consecutive around the\n",
        "  reference year, so the Rambachan-Roth bounds are skipped.\n", sep = "")
  }
  do.call(rbind, acc$rows)
}

.wt <- rbind(.wage_path_tests(.gap_path$ln_hourly_wage_real, "plain"),
             .wage_path_tests(.gap_path$ln_hourly_wage_real_agefe, "age absorbed"))
rownames(.wt) <- NULL
.wt_print <- .wt
.num <- c("estimate", "se", "stat", "p", "lower", "upper")
.wt_print[.num] <- lapply(.wt_print[.num], function(x) round(x, 4))
cat("\n#### Tests of the wage path, women minus men, log hourly wage ####\n")
print(.wt_print, row.names = FALSE)
utils::write.csv(.wt, td_out("results", "wage_path_tests.csv"), row.names = FALSE)
cat("  wrote wage_path_tests.csv\n")
