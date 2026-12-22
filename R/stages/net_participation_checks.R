# =============================================================================
# net_participation_checks.R registers the numbers that the second presubmission
# review of December 2026 asked for, as npc.* keys. It has four parts:
#   A  the net result: how much of the paid-time fall own time only offsets,
#      with an interval that carries the uncertainty in both estimates and
#      their covariance; the average over years 0 and 1, before most later
#      births; and the share of all parents who are employed and trained at the
#      workplace (the Introduction, Sections 5.1 to 5.3 and tab:estimands);
#   H  hours: the four groups and any workplace training after parents'
#      post-birth person-waves are reweighted to their sex's pre-birth hours,
#      and every hours adjustment of 07's block Q for any workplace training
#      beside paid-time training (Section 6.1, tab:hours_shares, and
#      tab:hours_year2 in the online appendix);
#   C  cost: event studies of the share who train and contribute to the cost
#      and of the share who train without contributing, among the employed,
#      among everyone asked the module and among all interviewed (Section 2.1
#      and tab:fee_event);
#   W  the number of person-waves whose hours weight is cut to the cap
#      (tab:overlap).
# Everything here is post hoc. The frame, the Sun-Abraham estimator, the hours
# weights and the adjustments are copied from 07_channels.R. The bootstrap uses
# block Q's seed and order of persons, so its intervals for paid-time training
# must equal those that 07 registered, and the script checks that they do.
# Inputs: handoff/ev.rds (required). The two-date estimate for any workplace
# training comes from paired_multiplicity.tex, which the two-date bundle
# (HILDA_paired_v10_14/) writes, so run that bundle first; without the file the
# two npc.pair.any keys are not registered. The other inputs only serve the
# checks against earlier numbers.
# Outputs: output/numbers/net_participation_checks.csv (the npc.* keys) and
# csvs in output/diagnostics/net_participation/. No microdata are written.
# Settings: NPC_B sets the number of bootstrap draws (default: the number that
# 07's block Q used, or 199). With 199 draws the run takes about as long as
# block Q does, or less.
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
  try(td_log_open("net_participation_checks.R"), silent = TRUE)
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
  seed    <- 20261207L + 1L                                             # 07's block Q
  leads   <- -8:-2                                                      # 07's V7_LEADS
  early   <- 0:1                                                        # the text types it
  z95     <- stats::qnorm(0.975)
  out_dir <- td_out("diagnostics", "net_participation")
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  csv <- function(x, f) {
    utils::write.csv(x, file.path(out_dir, f), row.names = FALSE)
    cat("  wrote ", f, "\n", sep = "")
  }
  rule <- function(label) cat("\n", strrep("=", 76), "\n", label, "\n", strrep("=", 76), "\n", sep = "")
  big  <- function(n) format(n, big.mark = ",")

  # ------------------------------------------- the frame, as 07 builds it
  td_require("ev", context = "net_participation_checks.R")
  raw <- td_get("ev")
  tag <- attr(raw, "build_tag")
  if (is.null(tag))
    tag <- tryCatch(attr(td_frame(need_cols = c("person_id", "wave"), context = "net participation tag"),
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
  ev$H  <- num(ev, "hours_worked_clean")
  ev$HB <- factor(as.character(cut(ev$H, c(-Inf, 15, 24, 34, 44, Inf), labels = hbands)),
                  levels = hbands)
  ev$HB[!(is.finite(ev$H) & ev$H > 0)] <- NA
  groups <- function(d) {
    d$paid      <- as.numeric(d$jttpewt_any)                  # paid time, workplace
    d$own       <- as.numeric(d$jttpeot_any)                  # own time, workplace
    d$paid_only <- d$paid * (1 - d$own)
    d$own_only  <- d$own * (1 - d$paid)
    d$both      <- d$paid * d$own
    d$neither   <- (1 - d$paid) * (1 - d$own)
    d$any       <- 1 - d$neither                              # any workplace training
    d
  }
  emp <- groups(ev[ev$employed == 1 & !is.na(ev$jttpewt_any), , drop = FALSE])
  cat(sprintf("\n  ev: %s person-waves | employed frame: %s person-waves\n", big(nrow(ev)), big(nrow(emp))))

  # --------------------------------------------------------------- registry
  pn_begin("net_participation_checks.R", build_tag = tag)
  unreg <- character(0)
  reg <- function(key, value, digits = 2L, scale = 1, sign = FALSE, note = "") {
    if (length(value) != 1 || !is.finite(value)) {
      unreg <<- c(unreg, key); return(invisible(NULL))
    }
    pn_register(key, unname(value), digits = digits, scale = scale, sign = sign, note = note)
  }
  pp <- function(key, value, note = "") reg(key, value, 2, 100, TRUE, note)   # points, with a sign
  ps <- function(key, value, note = "") reg(key, value, 2, 100, FALSE, note)  # a standard error
  # A value another script registered, NA when that script has not run.
  pn_value <- function(key) {
    fs <- list.files(PN_DIR, pattern = "\\.csv$", full.names = TRUE)
    fs <- fs[!grepl("^net_participation_checks", basename(fs))]
    for (f in fs) {
      x <- tryCatch(utils::read.csv(f, stringsAsFactors = FALSE), error = function(e) NULL)
      if (!is.null(x) && all(c("key", "value") %in% names(x)) && key %in% x$key)
        return(x$value[match(key, x$key)])
    }
    NA_real_
  }
  # The newest copy of a fragment that the two-date bundle wrote.
  fragment <- function(f) {
    p <- file.path(unique(c(td_out("tables"), Sys.glob(file.path(PROJ_ROOT, "*", "tables")))), f)
    p <- p[file.exists(p)]
    if (length(p)) readLines(p[which.max(file.info(p)$mtime)], warn = FALSE) else character(0)
  }
  check <- function(label, here, there, tol) {
    if (!is.finite(there)) { cat("  ", label, ": no earlier value to compare\n", sep = ""); return(invisible()) }
    cat(sprintf("  %s %s: %+.4f here, %+.4f before\n",
                if (is.finite(here) && abs(here - there) < tol) "REPRODUCED" else "*** DIFFERS",
                label, here, there))
  }

  # ------------------------------------------------------------- estimators
  # Sun-Abraham as 07's v7_sa() fits it with nothing binned, clustered on the
  # person; women minus men on common cohort weights, as 07's v7_gap(). The
  # result carries each sex's own change on the common weights as well as the
  # difference.
  fit_gap <- function(d, y) {
    d <- d[!is.na(d[[y]]), , drop = FALSE]
    f <- stats::as.formula(paste0(y, " ~ sunab(cohort, wave) | person_id + wave"))
    one_sex <- function(sx) feols(f, data = d[d$female == sx, , drop = FALSE], cluster = ~person_id,
                                  notes = FALSE, warn = FALSE)
    fw <- one_sex(1); fm <- one_sex(0)
    cw <- sa_cells(fw, need_V = TRUE); cm <- sa_cells(fm, need_V = TRUE)
    g  <- sa_common_gap(cw, cm, "pooled", post_from = 0)
    w  <- g$weights
    # One sex's cells averaged with weights m, one weight for each row of w.
    one <- function(x, m) {
      a <- numeric(nrow(x$cells))
      a[match(paste(w$g, w$k), paste(x$cells$g, x$cells$k))] <- m
      c(est = sum(a * x$cells$est), se = sqrt(drop(t(a) %*% x$V %*% a)))
    }
    i <- which(g$k %in% leads)
    p <- tryCatch(stats::pchisq(drop(t(g$g[i]) %*% solve(g$V[i, i]) %*% g$g[i]), length(i),
                                lower.tail = FALSE), error = function(e) NA_real_)
    win <- function(from, to) {                        # the difference over some horizons
      m <- (w$n_w + w$n_m) * (w$k >= from & w$k <= to); m <- m / sum(m)
      a <- one(cw, m); b <- one(cm, m)
      c(est = a[["est"]] - b[["est"]], se = sqrt(a[["se"]]^2 + b[["se"]]^2))
    }
    list(post = c(est = g$post[["est"]], se = g$post[["se"]]), women = one(cw, w$w_post),
         men = one(cm, w$w_post), leads_p = p, n = stats::nobs(fw) + stats::nobs(fm), win = win)
  }
  base_of <- function(d, y, sx = 1)
    mean(d[[y]][d$treated == 1 & d$female == sx & !is.na(d$k) & d$k >= -3 & d$k <= -1], na.rm = TRUE)

  # ======================================================== A. THE NET RESULT
  rule("A: the net result")
  main <- lapply(stats::setNames(nm = c("paid", "any", "own_only")), function(y) fit_gap(emp, y))
  hl <- main$paid$post
  cat(sprintf("  paid-time training, k >= 0: %+.4f (SE %.4f) on %s person-waves\n",
              hl[["est"]], hl[["se"]], big(main$paid$n)))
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
  check("any workplace training, points (four_states, minus neither)", 100 * main$any$post[["est"]],
        -pn_value("v10.state.sa.neither.pp"), tol = 0.05)

  # The share of the paid-time fall that own time only offsets, r = B / P, with
  # B the change in own time only and P the paid-time fall. Any workplace
  # training is paid time plus own time only on the same rows and weights, so
  # the three variances give the covariance. The interval is Fieller's: it
  # holds every r for which B - r P is within 1.96 standard errors of zero.
  B  <- main$own_only$post[["est"]]; P <- -main$paid$post[["est"]]
  vB <- main$own_only$post[["se"]]^2; vP <- main$paid$post[["se"]]^2
  cBP <- -(main$any$post[["se"]]^2 - vB - vP) / 2           # P is minus the change
  qa <- P^2 - z95^2 * vP; qb <- -2 * (B * P - z95^2 * cBP); qc <- B^2 - z95^2 * vB
  disc <- qb^2 - 4 * qa * qc
  off <- c(est = B / P, lo = NA_real_, hi = NA_real_)
  if (P > 0 && qa > 0 && disc >= 0) off[c("lo", "hi")] <- (-qb + c(-1, 1) * sqrt(disc)) / (2 * qa)
  cat(sprintf("  own time only offsets %.1f percent of the paid-time fall (95 percent interval %.1f to %.1f)\n",
              100 * off[["est"]], 100 * off[["lo"]], 100 * off[["hi"]]))
  reg("npc.offset.pct", off[["est"]], 0, 100, note = "own-time-only change over the paid-time fall, percent")
  reg("npc.offset.lo.pct", off[["lo"]], 0, 100, note = "Fieller interval")
  reg("npc.offset.hi.pct", off[["hi"]], 0, 100, note = "Fieller interval")

  # Years 0 and 1, and the share of parents with a second child by year 1. Second
  # births are dated as 07's block S dates them.
  for (y in c("paid", "any")) {
    e <- main[[y]]$win(min(early), max(early))
    cat(sprintf("  %-5s years 0 and 1: %+.2f (SE %.2f)\n", y, 100 * e[["est"]], 100 * e[["se"]]))
    pp(paste0("npc.early.", y, ".pp"), e[["est"]], "average over years 0 and 1")
    ps(paste0("npc.early.", y, ".se.pp"), e[["se"]])
  }
  par <- ev[ev$treated == 1 & !is.na(ev$k), , drop = FALSE]
  cc  <- intersect(c("total_children_ever_had", "total_own_children"), names(par))
  if (length(cc)) {
    par$cnt <- do.call(pmax, c(lapply(cc, function(v) num(par, v)), list(na.rm = TRUE)))
    par$rep <- if ("had_child_this_wave" %in% names(par)) as.numeric(to01(par$had_child_this_wave) %in% 1)
      else if ("event_child" %in% names(par)) as.numeric(num(par, "event_child") %in% 2)
      else rep(0, nrow(par))
    first_or <- function(x) if (length(x)) min(x) else NA_real_
    sb <- par %>% group_by(person_id) %>%
      mutate(base = { x <- cnt[k <= 0]; x <- x[is.finite(x)]; if (length(x)) max(x) else NA_real_ },
             need = ifelse(is.na(base), 1, pmax(base, 1)) + 1,
             sigA = k >= 1 & is.finite(cnt) & cnt >= need, sigB = k >= 2 & rep == 1) %>%
      summarise(sA = first_or(wave[sigA]), sB = first_or(wave[sigB]), .groups = "drop") %>%
      mutate(s_wave = pmin(sA, sB, na.rm = TRUE)) %>% select(person_id, s_wave)
    k1 <- par %>% filter(k == max(early)) %>% left_join(sb, by = "person_id") %>%
      group_by(female) %>% summarise(share = mean(!is.na(s_wave) & s_wave <= wave), .groups = "drop")
    cat(sprintf("  second child by year 1: %.1f percent of mothers, %.1f of fathers\n",
                100 * k1$share[k1$female == 1], 100 * k1$share[k1$female == 0]))
    reg("npc.sb1.mothers.pct", k1$share[k1$female == 1], 0, 100, note = "mothers with a second child by k = 1")
  } else cat("  no child count on ev; the second-birth shares are not registered\n")

  # Employed at interview and trained, over everyone interviewed.
  fr <- ev[!is.na(ev$employed), , drop = FALSE]
  fr$j_paid <- ifelse(fr$employed == 1, as.numeric(fr$jttpewt_any), 0)
  fr$j_any  <- ifelse(fr$employed == 1, pmax(as.numeric(fr$jttpewt_any), as.numeric(fr$jttpeot_any)), 0)
  jp <- fit_gap(fr, "j_paid"); ja <- fit_gap(fr, "j_any")
  cat(sprintf("  employed and trained, all interviewed: paid time %+.2f (SE %.2f), any workplace %+.2f (SE %.2f)\n",
              100 * jp$post[["est"]], 100 * jp$post[["se"]], 100 * ja$post[["est"]], 100 * ja$post[["se"]]))
  check("employed and trained in paid time, points (selection)", 100 * jp$post[["est"]],
        pn_value("sel.fr.post.pp"), tol = 0.05)
  x <- paste(fragment("paired_four.tex"), collapse = " ")
  x <- regmatches(x, regexec("in \\$J_\\{it\\}\\$ gives a change of \\$([-+0-9.]+)\\$", x))[[1]]
  check("employed and any workplace training, points (two-date bundle)", 100 * ja$post[["est"]],
        if (length(x) == 2L) as.numeric(x[2]) else NA_real_, tol = 0.01)
  pp("npc.fr.any.pp", ja$post[["est"]], "employed and any workplace training, all interviewed")
  ps("npc.fr.any.se.pp", ja$post[["se"]])
  reg("npc.fr.any.base.pct", base_of(fr, "j_any"), 1, 100, note = "pre-birth rate, future mothers")

  # Any workplace training among parents employed at both dates. The two-date
  # bundle writes this estimate to a table and registers no key, so it is read
  # from the row for Neither in Panel B, whose complement it is.
  x <- fragment("paired_multiplicity.tex")
  x <- x[seq_along(x) > c(grep("B. Workers employed at both dates", x, fixed = TRUE), Inf)[1]]
  x <- strsplit(c(grep("^\\\\quad Neither &", x, value = TRUE), "&&")[1], "&", fixed = TRUE)[[1]]
  v <- suppressWarnings(as.numeric(gsub("[^0-9.-]", "", gsub("$-$", "-", x[2:3], fixed = TRUE))))
  if (all(is.finite(v))) {
    cat(sprintf("  employed at both dates, any workplace training (two-date bundle): %+.2f (SE %.2f)\n", -v[1], v[2]))
  } else cat("  *** paired_multiplicity.tex not found, or its layout has changed\n")
  reg("npc.pair.any.pp", -v[1], 2, 1, TRUE, "minus Neither, paired_multiplicity.tex, Panel B")
  reg("npc.pair.any.se.pp", v[2], 2, 1, note = "paired_multiplicity.tex, Panel B")

  # ======================================================== H. HOURS
  rule("H: the four groups and any workplace training at pre-birth hours")
  d0 <- emp[!is.na(emp$HB), , drop = FALSE]                    # block Q's sample
  d0$HB11 <- factor(as.character(cut(d0$H, hb11cut)))
  ids <- names(split(seq_len(nrow(d0)), as.character(d0$person_id)))   # block Q's order
  d0$pi <- match(as.character(d0$person_id), ids)
  ys <- c("paid_only", "own_only", "both")                     # the rest are sums of these
  pre_i  <- lapply(c(1, 0), function(sx) which(d0$treated == 1 & d0$female == sx & !is.na(d0$k) &
                                                 d0$k >= -3 & d0$k <= -1))
  post_i <- lapply(c(1, 0), function(sx) which(d0$treated == 1 & d0$female == sx & !is.na(d0$k) & d0$k >= 0))

  # 07's v7_dfl_band() for persons who count m times: at each event time k >= 0,
  # with k >= 8 pooled, a parent's post-birth person-wave gets the ratio of its
  # sex's pre-birth share of its band to the share at k, capped at w_cap.
  dfl <- function(m, band) {
    lv <- levels(d0[[band]]); b <- as.integer(d0[[band]])
    share <- function(i) { s <- band_total(b[i], m[i], length(lv)); s / sum(s) }
    w <- rep(1, nrow(d0)); capped <- rep(FALSE, nrow(d0))
    for (s in 1:2) {
      p_pre <- share(pre_i[[s]])
      kk <- pmin(d0$k[post_i[[s]]], 8)
      for (kv in unique(kk)) {
        i <- post_i[[s]][kk == kv]
        r <- p_pre[b[i]] / share(i)[b[i]]
        capped[i] <- is.finite(r) & r > w_cap
        w[i] <- pmin(ifelse(is.finite(r), r, NA_real_), w_cap)
      }
    }
    list(w = w, capped = capped)
  }
  band_total <- function(b, m, n) { s <- numeric(n); t <- rowsum(m, b); s[as.integer(rownames(t))] <- t; s }
  # The change in training that hours predict, by sex, within person and wave:
  # 07's v7_gamma(), for paid-time and for any workplace training.
  hours_link <- function(m, version) {
    out <- list()
    for (sx in c(1, 0)) {
      i <- which(d0$female == sx & m > 0 & (version == "gest" | d0$treated == 0))
      s <- d0[i, c("paid", "any", "HB", "post", "person_id", "wave")]; s$m <- m[i]
      f <- stats::as.formula(paste0("c(paid, any) ~ ", if (version == "transport") "" else "post + ",
                                    "i(HB, ref = '35-44') | person_id + wave"))
      fit <- feols(f, data = s, weights = ~m, vcov = "iid", notes = FALSE, warn = FALSE)
      out[[as.character(sx)]] <- sapply(1:2, function(j) {
        cf <- stats::coef(fit[[j]]); nm <- sub("^HB::", "", names(cf)); ok <- nm %in% hbands
        g <- stats::setNames(numeric(length(hbands)), hbands); g[nm[ok]] <- cf[ok]; g
      })
    }
    out
  }
  # Cohort-by-horizon coefficients for several outcomes at once, and the weighted
  # count of fitted rows in each cell, which is what sa_cells() counts.
  cells <- function(sx, Y, w) {
    i <- which(d0$female == sx & is.finite(w) & w > 0)
    s <- data.frame(d0[i, c("person_id", "wave", "cohort", "k", "treated")], Y[i, , drop = FALSE], w = w[i])
    f <- stats::as.formula(paste0("c(", paste(colnames(Y), collapse = ", "),
                                  ") ~ sunab(cohort, wave) | person_id + wave"))
    fit <- feols(f, data = s, weights = ~w, vcov = "iid", notes = FALSE, warn = FALSE)
    m1  <- fit[[1]]; cf <- m1$coefficients
    pat <- m1$model_matrix_info$sunab$agg_period
    if (is.null(pat)) pat <- "(wave)::(-?[[:digit:]]+):cohort"
    sel <- which(grepl(pat, names(cf), perl = TRUE) & is.finite(cf))
    k <- as.numeric(gsub(paste0(".*", pat, ".*"), "\\2", names(cf)[sel], perl = TRUE))
    g <- as.numeric(sub("^.*:cohort::", "", names(cf)[sel]))
    used <- fixest::obs(m1); used <- used[s$treated[used] == 1]
    n <- tapply(s$w[used], paste(s$cohort[used], s$k[used]), sum)
    E <- sapply(seq_len(ncol(Y)), function(j) fit[[j]]$coefficients[names(cf)[sel]])
    colnames(E) <- colnames(Y)
    list(key = paste(g, k), k = k, n = as.vector(n[paste(g, k)]), E = E)
  }
  # The post-birth averages of the mother-father difference, from years 0 and 2.
  averages <- function(Y, w) {
    a <- cells(1, Y, w); b <- cells(0, Y, w)
    j <- match(a$key, b$key); o <- !is.na(j)
    mass <- a$n[o] + b$n[j[o]]; D <- a$E[o, , drop = FALSE] - b$E[j[o], , drop = FALSE]; k <- a$k[o]
    sapply(c(k0 = 0, k2 = 2), function(from) colSums(D * mass * (k >= from)) / sum(mass * (k >= from)))
  }
  full <- function(x) rbind(x, neither = -colSums(x[ys, ]), any = colSums(x[ys, ]),
                            paid = colSums(x[c("paid_only", "both"), ]))
  # One pass for persons who count mult times: a table of estimate by window.
  pass <- function(mult) {
    m <- mult[d0$pi]
    Y <- as.matrix(d0[, ys])
    hb <- as.character(d0$HB)
    adj <- do.call(cbind, lapply(c("transport", "gest"), function(v) {
      g <- hours_link(m, v); f <- d0$female == 1
      z <- sapply(1:2, function(j) ifelse(f, g[["1"]][hb, j], g[["0"]][hb, j]))
      z <- cbind(d0$paid, d0$any) - z
      colnames(z) <- paste0(c("paid_", "any_"), v); z
    }))
    u  <- averages(cbind(Y, adj), m)
    w5 <- dfl(m, "HB"); w11 <- dfl(m, "HB11")
    list(unw = full(u[ys, ]), dfl5 = full(averages(Y, m * w5$w)), dfl11 = full(averages(Y, m * w11$w)),
         transport = rbind(paid = u["paid_transport", ], any = u["any_transport", ]),
         gest = rbind(paid = u["paid_gest", ], any = u["any_gest", ]), w5 = w5, w11 = w11)
  }
  pt <- pass(rep(1, length(ids)))

  # The four adjusted changes must sum to zero. full() builds the group Neither
  # from the other three, so this check fits that group in its own right.
  for (v in c("unw", "dfl5")) {
    w <- if (v == "unw") rep(1, nrow(d0)) else pt$w5$w
    direct <- averages(as.matrix(d0[, c(ys, "neither")]), w)
    s <- max(abs(colSums(direct)))
    cat(sprintf("  %s: the four changes sum to %.1e\n",
                if (v == "unw") "observed hours" else "pre-birth hours", s))
    if (s > 1e-6) stop("the four changes do not sum to zero", call. = FALSE)
  }
  # Clustered standard errors at observed hours, from the full estimator, which
  # the fast one must reproduce.
  se_unw <- sapply(c(ys, "neither", "any", "paid"), function(y) {
    g <- fit_gap(d0, y); e <- list(k0 = g$win(0, Inf), k2 = g$win(2, Inf))
    if (max(abs(c(e$k0[["est"]], e$k2[["est"]]) - pt$unw[y, c("k0", "k2")])) > 1e-6)
      stop("the fast estimator does not reproduce the full one for ", y, call. = FALSE)
    c(k0 = e$k0[["se"]], k2 = e$k2[["se"]])
  })

  B_reg <- pn_value("v7.hshare.B")
  B_n <- suppressWarnings(as.integer(Sys.getenv("NPC_B", if (is.finite(B_reg)) as.character(B_reg) else "199")))
  if (is.na(B_n) || B_n < 0) B_n <- 199L
  flat <- function(p) {
    r <- list(unw = p$unw, dfl5 = p$dfl5, dif5 = p$dfl5 - p$unw)
    for (v in c("dfl5", "dfl11", "transport", "gest"))
      r[[paste0("share_", v)]] <- 1 - p[[v]][c("paid", "any"), ] / p$unw[c("paid", "any"), ]
    unlist(lapply(names(r), function(a) {
      z <- r[[a]]
      stats::setNames(as.vector(z), paste(a, rep(rownames(z), 2), rep(colnames(z), each = nrow(z)), sep = "|"))
    }))
  }
  p0 <- flat(pt)
  bt <- matrix(NA_real_, B_n, length(p0), dimnames = list(NULL, names(p0)))
  if (B_n > 0L) {
    set.seed(seed)
    t0 <- Sys.time()
    for (b in seq_len(B_n)) {
      draw <- sample(ids, length(ids), replace = TRUE)          # block Q's draw
      r <- tryCatch(flat(pass(tabulate(match(draw, ids), length(ids)))), error = function(e) NULL)
      if (!is.null(r)) bt[b, ] <- r[names(p0)]
      if (b %in% c(5L, B_n) || b %% 25L == 0L)
        cat(sprintf("    bootstrap %d of %d (%.1f min)\n", b, B_n,
                    as.numeric(difftime(Sys.time(), t0, units = "mins"))))
    }
  }
  bs <- function(name) {
    v <- bt[, name]; v <- v[is.finite(v)]
    if (B_n < 2L || length(v) < max(2L, floor(0.9 * B_n)))
      return(c(est = p0[[name]], se = NA_real_, lo = NA_real_, hi = NA_real_))
    c(est = p0[[name]], se = stats::sd(v), lo = unname(stats::quantile(v, 0.025)),
      hi = unname(stats::quantile(v, 0.975)))
  }
  # Against 07: the same sample, the same weights and the same draws.
  check("paid-time gap, hours observed (07 block Q)", pt$unw["paid", "k0"], pn_value("v7.hshare.unw.k0.est"), 1e-5)
  for (v in c("dfl5", "dfl11", "transport", "gest")) {
    s <- bs(paste0("share_", v, "|paid|k0"))
    check(paste0("reduction in the paid-time gap, ", v, ", percent"), 100 * s[["est"]],
          pn_value(paste0("v7.hshare.", v, ".k0.pct")), 0.01)
    if (is.finite(B_reg) && B_n == B_reg) {
      check(paste0("  its interval, lower end, ", v), 100 * s[["lo"]], pn_value(paste0("v7.hshare.", v, ".k0.lo.pct")), 0.01)
      check(paste0("  its interval, upper end, ", v), 100 * s[["hi"]], pn_value(paste0("v7.hshare.", v, ".k0.hi.pct")), 0.01)
    }
  }

  # The four groups, any workplace training and paid-time training, five bands.
  hs <- NULL
  for (y in c(ys, "neither", "any", "paid")) for (k in c("k0", "k2")) {
    n <- function(a) paste(a, y, k, sep = "|")
    u <- bs(n("unw")); r <- bs(n("dfl5")); x <- bs(n("dif5"))
    s <- paste0("npc.h.", y, ".", k, ".")
    pp(paste0(s, "unw.pp"), u[["est"]], "observed hours")
    if (y != "paid") {                    # the tables give paid time with the methods
      ps(paste0(s, "unw.se.pp"), se_unw[k, y], "clustered on the person")
      pp(paste0(s, "rw.pp"), r[["est"]], "reweighted to pre-birth hours, five bands")
      pp(paste0(s, "rw.lo.pp"), r[["lo"]], "bootstrap percentile")
      pp(paste0(s, "rw.hi.pp"), r[["hi"]], "bootstrap percentile")
      pp(paste0(s, "dif.pp"), x[["est"]], "pre-birth hours less observed hours")
      pp(paste0(s, "dif.lo.pp"), x[["lo"]], "bootstrap percentile")
      pp(paste0(s, "dif.hi.pp"), x[["hi"]], "bootstrap percentile")
    }
    hs <- rbind(hs, data.frame(outcome = y, window = k, observed = u[["est"]],
                               observed_se = se_unw[k, y],
                               reweighted = r[["est"]], rw_se = r[["se"]], rw_lo = r[["lo"]], rw_hi = r[["hi"]],
                               difference = x[["est"]], dif_lo = x[["lo"]], dif_hi = x[["hi"]]))
  }
  print(data.frame(lapply(hs, function(v) if (is.numeric(v)) round(100 * v, 2) else v)), row.names = FALSE)
  csv(hs, "H_four_groups_at_pre_birth_hours.csv")
  # Every adjustment, for paid-time and for any workplace training.
  hm <- NULL
  for (v in c("dfl5", "dfl11", "transport", "gest")) for (y in c("paid", "any")) for (k in c("k0", "k2")) {
    s <- bs(paste(paste0("share_", v), y, k, sep = "|"))
    key <- paste0("npc.hs.", y, ".", v, ".", k, ".")
    pp(paste0(key, "net.pp"), pt[[v]][y, k], "adjusted gap")
    reg(paste0(key, "pct"), s[["est"]], 0, 100, note = "reduction in the gap, percent")
    reg(paste0(key, "lo.pct"), s[["lo"]], 0, 100, note = "bootstrap percentile")
    reg(paste0(key, "hi.pct"), s[["hi"]], 0, 100, note = "bootstrap percentile")
    hm <- rbind(hm, data.frame(method = v, outcome = y, window = k, gap = pt$unw[y, k],
                               adjusted = pt[[v]][y, k], reduction = s[["est"]], lo = s[["lo"]], hi = s[["hi"]]))
  }
  print(data.frame(lapply(hm, function(v) if (is.numeric(v)) round(100 * v, 2) else v)), row.names = FALSE)
  csv(hm, "H_every_adjustment.csv")
  for (k in c("k0", "k2")) {
    z <- hm$reduction[hm$outcome == "any" & hm$window == k]
    reg(paste0("npc.hs.any.", k, ".min.pct"), min(z), 0, 100, note = "smallest reduction over the four adjustments")
    reg(paste0("npc.hs.any.", k, ".max.pct"), max(z), 0, 100, note = "largest reduction over the four adjustments")
  }
  reg("npc.h.B", sum(stats::complete.cases(bt)), 0, note = "usable bootstrap draws")

  # ======================================================== W. THE CAP
  rule("W: person-waves whose hours weight reaches the cap")
  for (b in c("b5", "b11")) for (s in 1:2) {
    cp <- (if (b == "b5") pt$w5 else pt$w11)$capped[post_i[[s]]]
    sx <- c("mo", "fa")[s]
    cat(sprintf("  %-3s bands, %s: %d of %s\n", sub("b", "", b), c("mothers", "fathers")[s], sum(cp), big(length(cp))))
    reg(paste0("npc.cap.", b, ".", sx, ".n"), sum(cp), 0, note = "post-birth person-waves with a weight above the cap")
  }

  # ======================================================== C. COST
  rule("C: training by whether the worker contributed to the cost")
  if (all(c("training_self_funded_z", "any_training", "training_module_asked") %in% names(ev))) {
    # con: trained and contributed; non: trained without contributing. Their sum
    # is any training at any location. A trainee whose cost item is missing has
    # neither, and leaves all three fits.
    fee <- ev
    fee$asked <- to01(fee$training_module_asked) %in% 1
    fee$con <- as.numeric(fee$training_self_funded_z)
    fee$tr  <- ifelse(is.na(fee$con), NA_real_, as.numeric(fee$any_training))
    fee$non <- fee$tr - fee$con
    if (any(fee$non < 0, na.rm = TRUE)) stop("a contribution is recorded without training", call. = FALSE)
    zero <- function(x, on) ifelse(on, x, 0)
    frames <- list(
      emp   = fee[fee$employed %in% 1 & fee$asked, , drop = FALSE],
      asked = fee[fee$asked, , drop = FALSE],
      all   = { a <- fee[!is.na(fee$employed), , drop = FALSE]
                on <- a$employed == 1 & a$asked
                a$con <- zero(a$con, on); a$non <- zero(a$non, on); a$tr <- zero(a$tr, on); a })
    cat(sprintf("  trainees whose cost item is missing: %s of %s employed trainees\n",
                big(sum(is.na(frames$emp$con) & frames$emp$any_training %in% 1)),
                big(sum(frames$emp$any_training %in% 1))))
    fe <- NULL
    for (fn in names(frames)) {
      d <- frames[[fn]]
      fits <- lapply(stats::setNames(nm = c("con", "non", "tr")), function(y) fit_gap(d, y))
      gap <- abs(fits$tr$post[["est"]] - fits$con$post[["est"]] - fits$non$post[["est"]])
      if (gap > 1e-6) stop("the two parts do not sum to any training", call. = FALSE)
      for (y in names(fits)) {
        r <- fits[[y]]; key <- paste0("npc.fee.", fn, ".", y, ".")
        reg(paste0(key, "pre.pct"), base_of(d, y), 1, 100, note = "pre-birth rate, future mothers, k = -3..-1")
        pp(paste0(key, "mo.pp"), r$women[["est"]], "mothers against never-mothers")
        ps(paste0(key, "mo.se.pp"), r$women[["se"]])
        pp(paste0(key, "fa.pp"), r$men[["est"]], "fathers against childless men")
        ps(paste0(key, "fa.se.pp"), r$men[["se"]])
        pp(paste0(key, "pp"), r$post[["est"]], "mothers minus fathers")
        ps(paste0(key, "se.pp"), r$post[["se"]])
        pp(paste0(key, "lo.pp"), r$post[["est"]] - z95 * r$post[["se"]])
        pp(paste0(key, "hi.pp"), r$post[["est"]] + z95 * r$post[["se"]])
        reg(paste0(key, "leads.p"), r$leads_p, 2, note = "joint test of the leads, k = -8..-2")
        fe <- rbind(fe, data.frame(frame = fn, outcome = y, pre = base_of(d, y), mothers = r$women[["est"]],
                                   mothers_se = r$women[["se"]], fathers = r$men[["est"]], fathers_se = r$men[["se"]],
                                   difference = r$post[["est"]], se = r$post[["se"]], leads_p = r$leads_p, n = r$n))
      }
      reg(paste0("npc.fee.", fn, ".n"), fits$con$n, 0, note = "person-waves in the fits")
    }
    m2 <- fe[fe$frame == "emp" & fe$outcome == "con", ]
    reg("npc.fee.emp.con.mde.pp", mde(m2$se), 1, 100, note = "minimum detectable effect, 80 percent power")
    print(data.frame(lapply(fe, function(v) if (is.numeric(v)) round(v, 4) else v)), row.names = FALSE)
    csv(fe, "C_cost.csv")
    # The static estimate that 03b sealed as a power diagnostic, on the same frame.
    fx <- if (exists("fe_block", mode = "function")) fe_block() else "person_id + wave^female"
    st <- feols(stats::as.formula(paste0("con ~ post + post_f | ", fx)), data = frames$emp[!is.na(frames$emp$con), ],
                cluster = ~person_id, notes = FALSE, warn = FALSE)
    cat(sprintf("  static, trained and contributed: %+.4f (SE %.4f)\n", stats::coef(st)[["post_f"]], fixest::se(st)[["post_f"]]))
    check("static, trained and contributed (03b's T3c)", stats::coef(st)[["post_f"]],
          pn_value("ledger.T3c_dynamic_mde.est"), 5e-4)
    # The raw rates in the appendix: parents employed and asked, k = -4..-1 and 0..6.
    q <- frames$emp[frames$emp$treated == 1 & !is.na(frames$emp$k) & !is.na(frames$emp$con), ]
    raw_rate <- function(y, sx, ks) mean(q[[y]][q$female == sx & q$k %in% ks])
    for (y in c("con", "tr")) {
      v <- sapply(c(f = 1, m = 0), function(sx) c(pre = raw_rate(y, sx, -4:-1), post = raw_rate(y, sx, 0:6)))
      for (s in c("f", "m")) {
        key <- paste0("npc.fee.raw.", y, ".", s, ".")
        if (y == "con") {
          reg(paste0(key, "pre.pct"), v["pre", s], 1, 100, note = "raw rate, k = -4..-1")
          reg(paste0(key, "post.pct"), v["post", s], 1, 100, note = "raw rate, k = 0..6")
        }
        reg(paste0(key, "fall.pp"), v["pre", s] - v["post", s], 1, 100, note = "fall in the raw rate, points")
      }
      cat(sprintf("  raw rates, %s: women %.1f to %.1f, men %.1f to %.1f percent\n",
                  if (y == "con") "trained and contributed" else "any training",
                  100 * v["pre", "f"], 100 * v["post", "f"], 100 * v["pre", "m"], 100 * v["post", "m"]))
      if (!isTRUE(get0("SYNTHETIC_DATA", ifnotfound = FALSE))) {       # typed in v10.16
        typed <- if (y == "con") c(2.7, 2.5) else c(11.6, 3.2)
        for (s in 1:2)
          check(paste("  the fall, typed in v10.16,", c("women", "men")[s]),
                100 * (v["pre", s] - v["post", s]), typed[s], 0.1)
      }
    }
  } else cat("  ev lacks the cost item or the module flag; Part C is skipped\n")

  # ---------------------------------------------------------------- finish
  pn_flush()
  if (length(unreg))
    cat("  *** not registered, so the text prints a red rule:", paste(unreg, collapse = ", "), "\n")
  cat("  Next: source(\"paper_tables.R\"), then compile. The compile reads the numbers only after that step.\n")
  invisible(NULL)
})

td_check_seals("net_participation_checks.R")
if (exists("td_log_close", mode = "function")) try(td_log_close(), silent = TRUE)
