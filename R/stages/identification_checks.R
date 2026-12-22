# =============================================================================
# identification_checks.R registers the numbers behind the checks on the
# event-study design, as idn.* keys, and draws three event-study figures:
#   T  trends: the joint test of the leads, the linear differential trend that
#      the test detects with 80 percent power, what a trend of that size does
#      to the post-birth average, and the average net of a line fitted through
#      the leads (Section 5.2 and Online Appendix E.4);
#   C  cohorts: the average over years 0 to 3 for the birth cohorts observed in
#      every one of those years, with the cohort weights held fixed, beside the
#      average for all cohorts over the same years (Table 3 and Online
#      Appendix Table 12);
#   F  the event-study coefficients (Online Appendix Table 11), and the
#      figures: the main paths (Figure 1, panel a), the paid-time path by
#      treatment of later births (Figure 3) and the wage path (Figure 7).
# Each part covers paid-time training and any workplace training, in paid or
# own time. Everything here is post hoc. The frame, the Sun-Abraham estimator
# and the dating of second births are copied from 07_channels.R, so that this
# stage runs on its own in a minute or two. It checks itself against
# cs_post_period_att.csv and against what 07 and four_states wrote.
# Inputs: handoff/ev.rds (required); the other inputs are optional.
# Outputs: output/numbers/identification_checks.csv (the idn.* keys);
# output/tables/ch_event_study.tex, which paper_tables.R copies to the paper;
# ch_training_path.pdf, ch_training_later_births.pdf and ch_wage_path.pdf in
# the paper's figures folder; and csvs in output/diagnostics/identification/.
# No microdata are written. The work runs inside local(), so the script adds
# nothing to the global environment and cannot shadow a helper that
# 00_contract.R seals.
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

if (!exists("td_get", mode = "function")) source("00_contract.R")
if (exists("td_log_open", mode = "function"))
  try(td_log_open("identification_checks.R"), silent = TRUE)
if (!exists("sa_cells", mode = "function") || !exists("sa_common_gap", mode = "function"))
  source("sa_common_weights.R")
if (!exists("pn_register", mode = "function")) source("paper_numbers.R")

# A sealed helper changed before this script ran: restart R and run it again.
td_check_seals("an earlier step in this R session (restart R, then run this script again)")

local({
  # ---------------------------------------------------------------- settings
  leads   <- -8:-2          # the leads that Figure 1's joint test covers (07's V7_LEADS)
  win     <- 0:3            # the early window; the text types it
  fig_k   <- -8:9           # the horizons the figures draw (07's V7_FIG_K)
  tab_k   <- -8:10          # the horizons the coefficient table prints
  out_dir <- td_out("diagnostics", "identification")
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  csv <- function(x, f) {
    utils::write.csv(x, file.path(out_dir, f), row.names = FALSE)
    cat("  wrote ", f, "\n", sep = "")
  }
  rule <- function(label) cat("\n", strrep("=", 76), "\n", label, "\n", strrep("=", 76), "\n", sep = "")

  # ------------------------------------------- the frame, as 07 builds it
  td_require("ev", context = "identification_checks.R")
  raw <- td_get("ev")
  tag <- attr(raw, "build_tag")
  if (is.null(tag))
    tag <- tryCatch(attr(td_frame(need_cols = c("person_id", "wave"), context = "identification tag"),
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
           employed = to01(employed),
           cohort = ifelse(treated == 1, wave - k, 10000)) %>%
    arrange(person_id, wave)
  ev$AGE <- num(ev, "age")
  ev$LNW <- num(ev, "ln_hourly_wage_real")
  as_emp <- function(d) {
    e <- d[d$employed == 1 & !is.na(d$jttpewt_any), , drop = FALSE]
    e$paid     <- as.numeric(e$jttpewt_any)                    # paid time, workplace
    own        <- as.numeric(e$jttpeot_any)                    # own time, workplace
    e$own_only <- own * (1 - e$paid)                           # the four groups' second row
    e$any      <- 1 - (1 - e$paid) * (1 - own)                 # paid or own time: 1 - neither
    e
  }
  emp <- as_emp(ev)
  cat(sprintf("\n  ev: %s person-waves | employed frame: %s person-waves\n",
              format(nrow(ev), big.mark = ","), format(nrow(emp), big.mark = ",")))

  # --------------------------------------------------------------- registry
  pn_begin("identification_checks.R", build_tag = tag)
  unreg <- character(0)
  reg <- function(key, value, digits = 2L, scale = 1, sign = FALSE, note = "") {
    if (length(value) != 1 || !is.finite(value)) {
      unreg <<- c(unreg, key); return(invisible(NULL))
    }
    pn_register(key, unname(value), digits = digits, scale = scale, sign = sign, note = note)
  }
  # A value another script registered, NA when that script has not run.
  pn_value <- function(key) {
    fs <- list.files(PN_DIR, pattern = "\\.csv$", full.names = TRUE)
    fs <- fs[!grepl("^identification_checks", basename(fs))]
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
  # specification), clustered on the person; women minus men on common cohort
  # weights, as 07's v7_gap().
  sa <- function(d, y, fe) {
    f <- stats::as.formula(paste0(y, " ~ sunab(cohort, wave) | ", fe))
    tryCatch(feols(f, data = d, cluster = ~person_id, notes = FALSE, warn = FALSE),
             error = function(e) { cat("    sunab failed for ", y, ": ", conditionMessage(e), "\n",
                                       sep = ""); NULL })
  }
  fit_gap <- function(d, y, fe = "person_id + wave") {
    d  <- d[!is.na(d[[y]]), , drop = FALSE]
    fw <- sa(d[d$female == 1, , drop = FALSE], y, fe)
    fm <- sa(d[d$female == 0, , drop = FALSE], y, fe)
    if (is.null(fw) || is.null(fm)) return(NULL)
    cw <- sa_cells(fw, need_V = TRUE); cm <- sa_cells(fm, need_V = TRUE)
    list(cw = cw, cm = cm, g = sa_common_gap(cw, cm, "pooled", post_from = 0),
         n = stats::nobs(fw) + stats::nobs(fm))
  }

  outcomes <- c(paid = "paid-time training", any = "any workplace training",
                own_only = "own time only")
  fits <- lapply(names(outcomes), function(y) fit_gap(emp, y))
  names(fits) <- names(outcomes)
  if (any(vapply(fits, is.null, TRUE))) stop("a main fit failed", call. = FALSE)
  hl <- fits$paid$g$post
  cat(sprintf("  paid-time training, k >= 0: %+.4f (SE %.4f) on %s person-waves\n",
              hl[["est"]], hl[["se"]], format(fits$paid$n, big.mark = ",")))
  # REPRODUCTION. The average must equal \SATrainingPostATT, which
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
                if (abs(there - hl[["est"]]) < 5e-4) "REPRODUCED" else "*** NOT REPRODUCED",
                there, src, hl[["est"]]))
  } else cat("  neither cs_post_period_att.csv nor 07's keys found; reproduction not checked\n")
  check("any workplace training, points (four_states, minus neither)",
        100 * fits$any$g$post[["est"]], -pn_value("v10.state.sa.neither.pp"), tol = 0.05)
  check("own time only, points (four_states)",
        100 * fits$own_only$g$post[["est"]], pn_value("v10.state.sa.own_only.pp"), tol = 0.05)
  # The accounting identity of Section 5.1, at every horizon.
  id <- max(abs(fits$any$g$g - fits$paid$g$g - fits$own_only$g$g))
  if (id > 1e-8) stop("any workplace training is not paid time plus own time only", call. = FALSE)

  # ======================================================== T. TRENDS
  rule("T: how large a differential trend the leads can detect")
  # The post-birth average is a weighted sum of the path, so every quantity
  # here is a linear combination of the path with a known covariance.
  # A differential trend that is linear in time moves horizon k by
  # slope * (k + 1), because k = -1 is the reference.
  df  <- length(leads)
  ncp <- stats::uniroot(function(x)
    stats::pchisq(stats::qchisq(1 - ALPHA, df), df, ncp = x, lower.tail = FALSE) - POWER,
    c(0.01, 500))$root
  trend <- function(g) {
    mass <- tapply(g$weights$n_w + g$weights$n_m, g$weights$k, sum)
    p <- ifelse(g$k >= 0, mass[as.character(g$k)], 0); p <- unname(p / sum(p))
    if (abs(sum(p * g$g) - g$post[["est"]]) > 1e-8)
      stop("the path does not rebuild the post-birth average", call. = FALSE)
    i <- which(g$k %in% leads)
    if (length(i) != df) stop("a lead from -8 to -2 is missing", call. = FALSE)
    b <- g$g[i]; l <- g$k[i] + 1
    Vi <- solve(g$V[i, i])
    info <- drop(t(l) %*% Vi %*% l)
    a <- drop(Vi %*% l) / info                   # the GLS line through zero at k = -1
    m <- sum(p * (g$k + 1))                      # mean years from the reference wave
    cv <- p; cv[i] <- cv[i] - m * a              # the average less the extended line
    det <- sqrt(ncp / info)
    c(leads_p = stats::pchisq(drop(t(b) %*% Vi %*% b), df, lower.tail = FALSE),
      line = sum(a * b), line_se = sqrt(1 / info),
      detect = det, detect_post = det * m, breakdown = abs(g$post[["est"]]) / m, years = m,
      est = g$post[["est"]], se = g$post[["se"]],
      net = sum(cv * g$g), net_se = sqrt(drop(t(cv) %*% g$V %*% cv)))
  }
  tr <- lapply(fits[c("paid", "any")], function(x) trend(x$g))
  for (y in names(tr)) {
    z <- tr[[y]]
    cat(sprintf("  %s\n", outcomes[[y]]))
    cat(sprintf("    joint test of the leads, k = -8..-2: p = %.3f\n", z[["leads_p"]]))
    cat(sprintf("    line through the leads: %+.2f points a year (SE %.2f)\n",
                100 * z[["line"]], 100 * z[["line_se"]]))
    cat(sprintf("    trend detected with %.0f percent power: %.2f points a year, which moves the average by %.1f points\n",
                100 * POWER, 100 * z[["detect"]], 100 * z[["detect_post"]]))
    cat(sprintf("    trend that would account for the whole average: %.2f points a year over %.1f years\n",
                100 * z[["breakdown"]], z[["years"]]))
    cat(sprintf("    average %+.2f (SE %.2f); net of the line %+.2f (SE %.2f)\n",
                100 * z[["est"]], 100 * z[["se"]], 100 * z[["net"]], 100 * z[["net_se"]]))
    p <- paste0("idn.", y, ".")
    reg(paste0(p, "leads.p"), z[["leads_p"]], 2, note = "joint test of the leads, k = -8..-2")
    reg(paste0(p, "line.pp"), z[["line"]], 2, 100, TRUE, "slope of the line through the leads, points a year")
    reg(paste0(p, "line.se.pp"), z[["line_se"]], 2, 100)
    reg(paste0(p, "detect.pp"), z[["detect"]], 1, 100,
        note = "linear differential trend the joint test detects with 80 percent power, points a year")
    reg(paste0(p, "detect.post.pp"), z[["detect_post"]], 1, 100,
        note = "what that trend does to the post-birth average, points")
    reg(paste0(p, "breakdown.pp"), z[["breakdown"]], 1, 100,
        note = "linear differential trend that would account for the whole average, points a year")
    reg(paste0(p, "net.pp"), z[["net"]], 2, 100, TRUE, "post-birth average net of the line through the leads")
    reg(paste0(p, "net.se.pp"), z[["net_se"]], 2, 100)
  }
  reg("idn.years", tr$paid[["years"]], 1,
      note = "mean years from the reference wave to a post-birth person-wave, on the main weights")
  check("p-value of the leads (07 block C)", tr$paid[["leads_p"]], pn_value("v7.fig.unc.leads.p"), tol = 5e-3)
  csv(data.frame(outcome = unname(outcomes[names(tr)]), do.call(rbind, tr), row.names = NULL), "T_trends.csv")

  # ======================================================== C. COHORTS
  rule("C: the same birth cohorts at every horizon, years 0 to 3")
  # The all-cohorts average weights every common cell in the window by its
  # combined count, as the main average does. The fixed-cohort average keeps
  # the cohorts with all of the window's horizons for both sexes, gives each
  # cohort its combined count over the window, and weights the horizons
  # equally, so the cohort mix is the same at every horizon.
  window_avg <- function(x, fixed) {
    fw <- x$cw$cells; fm <- x$cm$cells
    both <- inner_join(fw[fw$k %in% win, ], fm[fm$k %in% win, ], by = c("g", "k"),
                       suffix = c("_w", "_m"))
    both$n <- both$n_w + both$n_m
    if (fixed) {
      full <- both %>% group_by(g) %>% summarise(h = dplyr::n(), N = sum(n), .groups = "drop") %>%
        filter(h == length(win))
      both <- both[both$g %in% full$g, , drop = FALSE]
      both$w <- full$N[match(both$g, full$g)] / sum(full$N) / length(win)
    } else both$w <- both$n / sum(both$n)
    aw <- stats::setNames(numeric(nrow(fw)), fw$term); aw[both$term_w] <- both$w
    am <- stats::setNames(numeric(nrow(fm)), fm$term); am[both$term_m] <- both$w
    list(est = sum(both$w * (both$est_w - both$est_m)),
         se = sqrt(drop(t(aw) %*% x$cw$V[fw$term, fw$term] %*% aw) +
                     drop(t(am) %*% x$cm$V[fm$term, fm$term] %*% am)),
         cohorts = sort(unique(both$g)), n = sum(both$n), cells = both)
  }
  rows <- NULL
  for (y in names(outcomes)) {
    a <- window_avg(fits[[y]], FALSE); b <- window_avg(fits[[y]], TRUE)
    cat(sprintf("  %-22s all cohorts %+.2f (SE %.2f) | same cohorts %+.2f (SE %.2f), births in Waves %g-%g\n",
                outcomes[[y]], 100 * a$est, 100 * a$se, 100 * b$est, 100 * b$se,
                min(b$cohorts), max(b$cohorts)))
    reg(paste0("idn.", y, ".win.pp"), a$est, 2, 100, TRUE, "all cohorts, years 0 to 3")
    reg(paste0("idn.", y, ".win.se.pp"), a$se, 2, 100)
    reg(paste0("idn.", y, ".fix.pp"), b$est, 2, 100, TRUE, "the same cohorts at every horizon, years 0 to 3")
    reg(paste0("idn.", y, ".fix.se.pp"), b$se, 2, 100)
    rows <- rbind(rows, data.frame(outcome = outcomes[[y]], cohorts = c("all", "same at every horizon"),
                                   est = c(a$est, b$est), se = c(a$se, b$se),
                                   first = c(min(a$cohorts), min(b$cohorts)),
                                   last = c(max(a$cohorts), max(b$cohorts)),
                                   parent_person_waves = c(a$n, b$n)))
    if (y == "paid") {
      reg("idn.paid.fix.est", b$est, 4, note = "the same in probability units, for Table 4")
      reg("idn.paid.fix.se", b$se, 4)
      reg("idn.fix.first", min(b$cohorts), 0, note = "first birth wave in the fixed-cohort comparison")
      reg("idn.fix.last", max(b$cohorts), 0, note = "last birth wave in the fixed-cohort comparison")
      reg("idn.fix.cohorts", length(b$cohorts), 0, note = "birth cohorts in the fixed-cohort comparison")
      byk <- b$cells %>% group_by(k) %>%
        summarise(gap = sum(w * (est_w - est_m)) / sum(w), .groups = "drop")
      csv(as.data.frame(byk), "C_fixed_cohorts_path_paid.csv")
    }
  }
  csv(rows, "C_fixed_cohorts.csv")

  # ======================================================== F. TABLE AND FIGURES
  rule("F: the coefficient table and the figures")
  pts <- function(x, sign = TRUE) {
    s <- formatC(abs(100 * x), format = "f", digits = 2)
    lead <- if (x < 0 && round(abs(100 * x), 2) > 0) "-" else if (sign && x > 0) "+" else ""
    paste0("$", lead, s, "$")
  }
  cell <- function(y, k) {
    p <- fits[[y]]$g$path; i <- match(k, p$event_time)
    if (is.na(i)) return(" & ")
    paste0(pts(p$gap[i]), " & (", pts(p$se[i], FALSE), ")")
  }
  body <- vapply(tab_k, function(k) {
    lab <- if (k < 0) paste0("$", k, "$") else as.character(k)
    if (k == -1) return(paste0(lab, " & \\multicolumn{2}{c}{reference} & \\multicolumn{2}{c}{reference} & \\multicolumn{2}{c}{reference} \\\\"))
    paste0(lab, " & ", paste(vapply(names(outcomes), cell, "", k = k), collapse = " & "), " \\\\")
  }, "")
  lp <- vapply(names(outcomes), function(y) trend(fits[[y]]$g)[["leads_p"]], 0)
  frag <- c(
    "% Generated by identification_checks.R: event-study coefficients by horizon. Do not edit by hand.",
    paste0("% build_tag: ", tag, "  written: ", format(Sys.time(), "%Y-%m-%d %H:%M")),
    "\\begin{tabular*}{\\textwidth}{@{\\extracolsep{\\fill}}lrrrrrr@{}}",
    "\\toprule",
    "Years from & \\multicolumn{2}{c}{Paid-time} & \\multicolumn{2}{c}{Any workplace} & \\multicolumn{2}{c}{Own time} \\\\",
    "first birth & \\multicolumn{2}{c}{training} & \\multicolumn{2}{c}{training} & \\multicolumn{2}{c}{only} \\\\",
    "\\midrule", body, "\\midrule",
    paste0("Joint test of $-8$ to $-2$, $p$ & ",
           paste(sprintf("\\multicolumn{2}{c}{%.2f}", lp), collapse = " & "), " \\\\"),
    "\\bottomrule", "\\end{tabular*}")
  ft <- td_out("tables", "ch_event_study.tex")
  dir.create(dirname(ft), showWarnings = FALSE, recursive = TRUE)
  writeLines(frag, ft)
  cat("  wrote ", ft, "\n", sep = "")
  csv(do.call(rbind, lapply(names(outcomes), function(y)
    data.frame(outcome = outcomes[[y]], fits[[y]]$g$path))), "F_paths.csv")

  # Second births, dated as 07's block S dates them: the first wave after the
  # first birth in which the count of own children reaches one more than at the
  # first birth, or, from two waves after it, a birth in the life-event item.
  par <- ev[ev$treated == 1 & !is.na(ev$k), , drop = FALSE]
  cc  <- intersect(c("total_children_ever_had", "total_own_children"), names(par))
  if (!length(cc)) stop("neither total_children_ever_had nor total_own_children is on ev", call. = FALSE)
  par$cnt <- do.call(pmax, c(lapply(cc, function(v) num(par, v)), list(na.rm = TRUE)))
  par$rep <- if ("had_child_this_wave" %in% names(par))
      as.numeric(to01(par$had_child_this_wave) %in% 1)
    else if ("event_child" %in% names(par)) as.numeric(num(par, "event_child") %in% 2)
    else rep(0, nrow(par))
  first_or <- function(x) if (length(x)) min(x) else NA_real_
  sb <- par %>% group_by(person_id) %>%
    mutate(base = { x <- cnt[k <= 0]; x <- x[is.finite(x)]; if (length(x)) max(x) else NA_real_ },
           need = ifelse(is.na(base), 1, pmax(base, 1)) + 1,
           sigA = k >= 1 & is.finite(cnt) & cnt >= need, sigB = k >= 2 & rep == 1) %>%
    summarise(sA = first_or(wave[sigA]), sB = first_or(wave[sigB]), .groups = "drop") %>%
    mutate(s_wave = pmin(sA, sB, na.rm = TRUE)) %>% select(person_id, s_wave)
  ev2  <- ev %>% left_join(sb, by = "person_id")
  ev_c <- as.data.frame(ev2[ev2$treated == 0 | is.na(ev2$s_wave) | ev2$wave < ev2$s_wave, ])
  had2 <- ev2 %>% filter(treated == 1, k >= 0, k <= 9) %>% group_by(k) %>%
    summarise(share = mean(!is.na(s_wave) & s_wave <= wave), .groups = "drop")

  # Three versions of a path: all person-waves, censored at a second birth, and
  # with age effects.
  three <- function(all, cens, y) {
    a <- if (y == "paid") fits$paid else fit_gap(all, y)
    b <- fit_gap(cens, y)
    w <- if (all(is.na(all$AGE))) NULL else fit_gap(all[!is.na(all$AGE), ], y, "person_id + wave + AGE")
    s <- function(x, lab) if (is.null(x)) NULL else
      data.frame(x$g$path, series = lab, stringsAsFactors = FALSE)
    rbind(s(a, "All person-waves"), s(b, "Censored at a second birth"), s(w, "With age fixed effects"))
  }
  tr3 <- three(emp, as_emp(ev_c), "paid")
  wg3 <- three(ev[!is.na(ev$LNW), ], ev_c[!is.na(ev_c$LNW), ], "LNW")
  csv(rbind(data.frame(outcome = "paid-time training", tr3),
            data.frame(outcome = "log hourly wage", wg3)), "F_paths_three_versions.csv")
  # Against the series 07 drew in ch_paths.pdf.
  fc <- td_out("diagnostics", "channels", "C_paths_all_and_censored.csv")
  if (file.exists(fc)) {
    old <- utils::read.csv(fc)
    at <- function(s) tr3$gap[tr3$series == s][match(old$event_time, tr3$event_time[tr3$series == s])]
    cat(sprintf("  largest difference from 07's training paths: all person-waves %.5f, censored %.5f\n",
                max(abs(at("All person-waves") - old$gap_all)),
                max(abs(at("Censored at a second birth") - old$gap_censored))))
  }

  th <- theme_minimal(base_size = 9) +
    theme(panel.grid.minor = element_blank(), legend.title = element_blank(),
          legend.key.width = unit(1.8, "lines"), legend.key.height = unit(0.9, "lines"),
          legend.margin = margin(0, 0, 0, 0), plot.title = element_text(size = 9))
  base <- function(p) p + geom_hline(yintercept = 0, colour = "grey60", linewidth = 0.3) +
    geom_vline(xintercept = -0.5, colour = "grey60", linetype = "dotted", linewidth = 0.3)
  minus <- function(x) {                       # a true minus sign on the axes
    out <- format(x, trim = TRUE, justify = "left"); out[is.na(x)] <- NA
    gsub("-", "\u2212", out, fixed = TRUE)
  }
  xs <- function(lim = c(-8.5, 9.5)) scale_x_continuous(breaks = seq(-8, 8, 2), labels = minus, limits = lim)
  band <- function(d) geom_ribbon(data = d, aes(ymin = 100 * (gap - 1.96 * se), ymax = 100 * (gap + 1.96 * se)),
                                  fill = "grey85", colour = NA, alpha = 0.8, show.legend = FALSE)
  save_fig <- function(p, f, w, h) {
    o <- td_out("figures", f)
    dir.create(dirname(o), showWarnings = FALSE, recursive = TRUE)
    ggsave(o, p, width = w, height = h, device = grDevices::cairo_pdf)   # embeds its fonts
    cat("  wrote ", o, "\n", sep = "")
  }

  # Every line is the change from k = -1, where it is zero by construction. The
  # fits leave that year out, so ref() puts it back. Without it a line runs
  # straight from k = -2 to k = 0, and the change seems to start before the
  # birth.
  ref <- function(d, lab) {
    d <- rbind(d[d$event_time %in% fig_k, c("event_time", "gap", "se")],
               data.frame(event_time = -1, gap = 0, se = 0))
    data.frame(d[order(d$event_time), ], series = lab)
  }
  # Figure 1, panel (a): paid-time and any workplace training over own time
  # only, the difference between them. Drawn at the width and height of panel
  # (b), selection_paths.pdf.
  labs2 <- c("Paid-time training", "Any workplace training")
  up <- rbind(ref(fits$paid$g$path, labs2[1]), ref(fits$any$g$path, labs2[2]))
  up$series <- factor(up$series, levels = labs2)
  p1 <- base(ggplot(up, aes(event_time, 100 * gap, linetype = series, colour = series, shape = series))) +
    band(up[up$series == labs2[1], ]) + geom_line(linewidth = 0.6) + geom_point(size = 1.3) +
    scale_linetype_manual(values = stats::setNames(c("solid", "dashed"), labs2)) +
    scale_colour_manual(values = stats::setNames(c("black", "#257de0"), labs2)) +
    scale_shape_manual(values = stats::setNames(c(16, 1), labs2)) +
    xs() + scale_y_continuous(breaks = seq(-20, 20, 10), labels = minus) + coord_cartesian(ylim = c(-20, 20)) +
    labs(x = NULL, y = "Mothers minus fathers\n(percentage points)") + th +
    theme(legend.position = "top", legend.direction = "vertical", legend.justification = "left")
  lo <- ref(fits$own_only$g$path, "Own time only")
  p2 <- base(ggplot(lo, aes(event_time, 100 * gap))) + band(lo) +
    geom_line(linewidth = 0.6) + geom_point(size = 1.3) +
    xs() + scale_y_continuous(breaks = seq(-10, 10, 5), labels = minus) + expand_limits(y = c(-5, 5)) +
    labs(x = "Years from first birth", y = "Own time\nonly") + th
  if (!requireNamespace("patchwork", quietly = TRUE)) stop("patchwork is not installed")
  save_fig(patchwork::wrap_plots(p1, p2, ncol = 1, heights = c(2.6, 1.1)), "ch_training_path.pdf", 3.1, 4.5)

  # The three versions of the paid-time path over the share with a second
  # child, and the three versions of the wage path.
  lt <- c("All person-waves" = "solid", "Censored at a second birth" = "dashed",
          "With age fixed effects" = "dotted")
  cl <- c("All person-waves" = "black", "Censored at a second birth" = "grey25",
          "With age fixed effects" = "grey55")
  versions <- function(d, scale, ylab) {
    d <- do.call(rbind, lapply(unique(d$series), function(s) ref(d[d$series == s, ], s)))
    b <- d[d$series == "All person-waves", ]
    base(ggplot(d, aes(event_time, scale * gap, linetype = series, colour = series))) +
      geom_ribbon(data = b, aes(ymin = scale * (gap - 1.96 * se), ymax = scale * (gap + 1.96 * se)),
                  fill = "grey85", colour = NA, alpha = 0.8, show.legend = FALSE) +
      geom_line(linewidth = 0.6) + geom_point(data = b, size = 1.3, show.legend = FALSE) +
      scale_linetype_manual(values = lt) + scale_colour_manual(values = cl) + xs() +
      scale_y_continuous(labels = minus) +
      labs(x = "Years from first birth", y = ylab) + th + theme(legend.position = "bottom")
  }
  v1 <- versions(tr3, 100, "Mothers minus fathers\n(percentage points)") + labs(x = NULL) +
    theme(legend.position = "top")
  v2 <- ggplot(had2, aes(k, 100 * share)) + geom_col(fill = "grey70", width = 0.7) + xs() +
    scale_y_continuous(limits = c(0, 100), breaks = c(0, 50, 100)) +
    labs(x = "Years from first birth", y = "Second\nchild (%)") + th
  save_fig(patchwork::wrap_plots(v1, v2, ncol = 1, heights = c(3, 1)), "ch_training_later_births.pdf", 7, 4.5)
  save_fig(versions(wg3, 1, "Mothers minus fathers, log hourly wage"), "ch_wage_path.pdf", 7, 3.8)

  # ---------------------------------------------------------------- finish
  pn_flush()
  if (length(unreg))
    cat("  *** not registered, so the text prints a red rule:", paste(unreg, collapse = ", "), "\n")
  cat("  Next: source(\"paper_tables.R\"), which carries the idn.* keys and ch_event_study.tex to the paper.\n")
  invisible(NULL)
})

td_check_seals("identification_checks.R")
if (exists("td_log_close", mode = "function")) try(td_log_close(), silent = TRUE)
