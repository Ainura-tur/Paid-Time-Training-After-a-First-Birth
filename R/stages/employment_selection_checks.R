# employment_selection_checks.R
# Who enters the employed-only training estimates, and whether the paid-time
# decline holds among parents observed in employment both in the reference wave
# (k = -1) and at the horizon. Run it on the event roster in the authorised HILDA
# environment, from the project folder:
#
#   source("employment_selection_checks.R")
#   source("paper_tables.R")
#
# The bootstrap takes most of the time; the script prints an estimate of the time
# left after five replicates.
#
# Settings, read when the script starts (defaults in brackets):
#   SEL_OUT   output folder, new for each run    [output/diagnostics/selection/<date-time>]
#   SEL_B     bootstrap replicates                [499]
#   SEL_SEED  random seed                         [20261215]
#   SEL_MODE  "real" or "synthetic"               ["synthetic" when DATA_MODE is, else "real"]
# For example, Sys.setenv(SEL_B = "199") before source() gives a quicker run.
# The run's console also goes to run_logs/, through the contract's td_log_open().
#
# What it does
#  1. Refits the Sun-Abraham event studies as estimate_v10() fits them: paid
#     time, own time, paid less own time, and paid time only less both
#     schedules. It records each fit's observation count, and it fits the
#     static version of the last contrast.
#  2. Audits the fitted sample. At each horizon k it counts the mothers and
#     fathers in the fit: those observed employed at k = -1, those observed
#     employed only in an earlier pre-birth wave, and those never observed
#     employed before the birth. It also counts the same-sex never-treated
#     workers in the matching calendar waves, as people and as person-waves,
#     and separates roster membership from membership of the fit.
#  3. The paired check. For each cohort g and horizon k it keeps parents
#     employed in both wave g-1 and wave g+k. Their change in paid-time training
#     is compared with the change among same-sex never-treated workers employed
#     in the same two waves. Mothers less fathers are averaged with pooled
#     paired-parent weights over the cells that all four groups support. Beside
#     it, the headline cohort-by-horizon coefficients are reaggregated on the
#     same cells and weights, which separates the employment restriction from
#     the change in cells and weights.
#  4. A bootstrap that resamples people with their full histories, within sex
#     and parent status, and rebuilds every estimator, support and weight in
#     each replicate. The same replicates give the Sun-Abraham proportional
#     contrast together with both pre-birth rates.
#  5. The full-roster outcome: employed and reporting paid-time training.
#  6. Writes CSVs, a table fragment and a figure, and registers paper numbers.
#
# The work runs inside local(), so the script adds nothing to the global
# environment and cannot shadow a helper that 00_contract.R seals.
# CSVs hold effects in probability units; the registry holds percentage points.
# No microdata are written. counts_by_cohort.csv can hold small cells: review it
# under the HILDA release rules before sharing it.

library(dplyr)
# Namespace protection (avoid MASS/stats masking dplyr verbs)
select    <- dplyr::select;    filter    <- dplyr::filter
mutate    <- dplyr::mutate;    slice     <- dplyr::slice
recode    <- dplyr::recode;    rename    <- dplyr::rename
summarise <- dplyr::summarise; summarize <- dplyr::summarize
arrange   <- dplyr::arrange;   count     <- dplyr::count
lag       <- dplyr::lag

if (!exists("td_get", mode = "function")) source("00_contract.R")
if (!exists("sa_cells", mode = "function") || !exists("sa_common_gap", mode = "function"))
  source("sa_common_weights.R")
if (!exists("pn_register", mode = "function")) source("paper_numbers.R")
if (!requireNamespace("fixest", quietly = TRUE)) stop("Install fixest before running.", call. = FALSE)

# A sealed helper changed before this script ran: restart R and run it again.
td_check_seals("an earlier step in this R session (restart R, then run this script again)")

local({
  # ---------------------------------------------------------------- settings
  out  <- Sys.getenv("SEL_OUT", td_out("diagnostics", "selection", format(Sys.time(), "%Y%m%d_%H%M%S")))
  B    <- suppressWarnings(as.integer(Sys.getenv("SEL_B", "499")))
  seed <- suppressWarnings(as.integer(Sys.getenv("SEL_SEED", "20261215")))
  mode <- Sys.getenv("SEL_MODE", if (identical(tolower(Sys.getenv("DATA_MODE")), "synthetic")) "synthetic" else "real")
  if (!mode %in% c("real", "synthetic")) stop("SEL_MODE must be real or synthetic.", call. = FALSE)
  if (is.na(B) || B < 0) stop("SEL_B must be a whole number of replicates.", call. = FALSE)
  if (is.na(seed)) stop("SEL_SEED must be a whole number.", call. = FALSE)
  if (dir.exists(out) && length(list.files(out, all.files = TRUE, no.. = TRUE)))
    stop("The output folder ", out, " is not empty. Set SEL_OUT to a new folder.", call. = FALSE)
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  logged <- exists("td_log_open", mode = "function") &&
    !inherits(try(td_log_open("employment_selection_checks.R"), silent = TRUE), "try-error")
  done <- FALSE
  on.exit(if (logged) try(td_log_close(if (done) "completed" else "stopped"), silent = TRUE), add = TRUE)
  t0 <- Sys.time()
  say <- function(...) { cat(..., "\n", sep = ""); utils::flush.console() }
  K <- c(-12:-2, 0:11)                       # every event time a cohort in Waves 12-24 can reach

  # ------------------------------------------ the event roster, as estimate_v10() reads it
  td_require("ev", context = "employment_selection_checks.R")
  ev <- td_get("ev")
  tag <- attr(ev, "build_tag")
  needed <- c("person_id", "wave", "female", "treated", "k", "post", "employed",
              "jttpewt_any", "jttpeot_any", "training_module_asked")
  miss <- setdiff(needed, names(ev))
  if (length(miss)) stop("The event roster lacks ", paste(miss, collapse = ", "), call. = FALSE)
  d <- as.data.frame(ev)[, needed]
  rm(ev)
  if (anyNA(d$person_id) || anyDuplicated(d[c("person_id", "wave")]))
    stop("Missing identifier or repeated person-wave.", call. = FALSE)
  for (j in c("female", "treated", "post", "employed", "jttpewt_any", "jttpeot_any",
              "training_module_asked")) {
    if (is.logical(d[[j]])) d[[j]] <- as.integer(d[[j]])
    if (is.factor(d[[j]])) d[[j]] <- as.character(d[[j]])
    if (!all(is.na(d[[j]]) | d[[j]] %in% 0:1)) stop(j, " must be a cleaned indicator.", call. = FALSE)
    d[[j]] <- as.numeric(d[[j]])
  }
  stopifnot(!anyNA(d[c("wave", "female", "treated", "post", "training_module_asked")]),
            all(d$wave %in% 12:24), !anyNA(d$k[d$treated == 1]),
            all(d$post == as.integer(d$treated == 1 & d$k >= 0)))
  d$cohort <- ifelse(d$treated == 1, d$wave - d$k, 10000)
  pinfo <- unique(d[c("person_id", "female", "treated", "cohort")])
  if (anyDuplicated(pinfo$person_id)) stop("Sex or cohort varies within person.", call. = FALSE)
  pinfo <- pinfo[order(pinfo$person_id), ]
  rownames(pinfo) <- NULL
  P <- nrow(pinfo)
  d$pi <- match(d$person_id, pinfo$person_id)
  d$paid  <- d$jttpewt_any
  d$own   <- d$jttpeot_any
  d$asked <- d$training_module_asked
  d$post_f <- d$post * d$female
  a <- d[d$employed %in% 1 & stats::complete.cases(d[c("paid", "own")]), ]
  rownames(a) <- NULL
  if (any(a$asked == 0 & (a$paid != 0 | a$own != 0)))
    stop("Positive training in a skipped module. Audit coding before estimating.", call. = FALSE)
  a$both         <- a$paid * a$own
  a$paid_only    <- a$paid - a$both
  a$contrast     <- a$paid - a$own
  a$po_less_both <- a$paid_only - a$both
  say(sprintf("Roster: %s person-waves, %s people; employed with training recorded: %s person-waves.",
              format(nrow(d), big.mark = ","), format(P, big.mark = ","), format(nrow(a), big.mark = ",")))

  # ------------------------------------------ 1. the event studies, as estimate_v10() fits them
  fit_sa <- function(dat, y) {
    arm <- function(sex) {
      pick <- which(dat$female == sex & !is.na(dat[[y]]))
      sub <- dat[pick, , drop = FALSE]
      form <- stats::as.formula(paste(y, "~ sunab(cohort, wave) | person_id + wave"))
      m <- fixest::feols(form, data = sub, cluster = ~person_id, data.save = TRUE, notes = FALSE)
      list(cells = sa_cells(m), n = stats::nobs(m), kept = pick[fixest::obs(m)])
    }
    w <- arm(1); m <- arm(0)
    g <- sa_common_gap(w$cells, m$cells, scheme = "pooled")
    if (is.null(g) || !is.finite(g$post[["est"]]) || !is.finite(g$post[["se"]]))
      stop("No post-birth support for ", y, call. = FALSE)
    list(g = g, n = w$n + m$n, rows = sort(c(w$kept, m$kept)), w = w$cells, m = m$cells)
  }
  say("1. Event studies: paid, own, paid less own, paid only, both, paid only less both ...")
  fits <- list()
  for (y in c("paid", "own", "contrast", "paid_only", "both", "po_less_both")) fits[[y]] <- fit_sa(a, y)
  for (y in names(fits)) if (!identical(fits[[y]]$rows, fits$paid$rows))
    stop("The ", y, " fit uses different rows from the paid-time fit.", call. = FALSE)
  if (abs(fits$po_less_both$g$post[["est"]] -
          (fits$paid_only$g$post[["est"]] - fits$both$g$post[["est"]])) > 1e-9)
    stop("Paid time only less both does not equal the difference of its parts.", call. = FALSE)
  st <- fixest::feols(po_less_both ~ post + post_f | person_id + wave^female, data = a,
                      cluster = ~person_id, fixef.rm = "none", notes = FALSE)
  static_plb <- c(est = unname(stats::coef(st)["post_f"]), se = unname(fixest::se(st)["post_f"]),
                  n = stats::nobs(st))
  post_of <- function(y) c(est = fits[[y]]$g$post[["est"]], se = fits[[y]]$g$post[["se"]], n = fits[[y]]$n)
  sa_tab <- do.call(rbind, lapply(names(fits), function(y) data.frame(outcome = y, t(post_of(y)))))
  if (mode == "real") {
    got <- c(fits$paid$g$post[["est"]], fits$contrast$g$post[["est"]], fits$own$g$post[["est"]])
    if (any(abs(got - c(-0.0976, -0.0931, -0.00447)) > c(5.1e-5, 5.1e-5, 5.1e-6)) || fits$paid$n != 55121)
      warning("The refitted event studies differ from v10 (paid -0.0976, paid less own -0.0931, ",
              "own -0.00447, n 55,121). Reconcile the roster before using these results.", call. = FALSE)
  }

  # ------------------------------------------ person-by-wave matrices for the paired check
  W <- 13L                                      # Waves 12-24 are columns 1-13
  a$pi <- match(a$person_id, pinfo$person_id)
  E <- matrix(0, P, W); E[cbind(a$pi, a$wave - 11L)] <- 1          # employed, training recorded
  Y <- matrix(0, P, W); Y[cbind(a$pi, a$wave - 11L)] <- a$paid
  Q <- matrix(0, P, W); Q[cbind(a$pi, a$wave - 11L)] <- a$asked
  cohorts <- sort(unique(pinfo$cohort[pinfo$treated == 1]))
  cohorts <- cohorts[cohorts - 1 >= 12]

  # Cells of the paired estimator under person weights wp (1 = point estimate).
  # For each sex, cohort g and target wave t: parents employed in g-1 and t, their
  # mean change; never-treated of the same sex employed in g-1 and t, theirs.
  paired_cells <- function(wp, asked_only = FALSE) {
    M  <- if (asked_only) E * Q else E
    Yv <- Y * M
    out <- vector("list", 0)
    for (s in 0:1) {
      nt <- which(pinfo$treated == 0 & pinfo$female == s & wp > 0)
      Mn <- M[nt, , drop = FALSE]; wn <- wp[nt]
      cC <- crossprod(Mn * wn, Mn)                                     # [b, t]: sum of w over pairs
      sC <- crossprod(Mn * wn, Yv[nt, , drop = FALSE]) - crossprod(Yv[nt, , drop = FALSE] * wn, Mn)
      for (g in cohorts) {
        b <- g - 1 - 11
        tr <- which(pinfo$treated == 1 & pinfo$female == s & pinfo$cohort == g & wp > 0)
        if (!length(tr)) next
        Mg <- M[tr, , drop = FALSE]; wb <- wp[tr] * Mg[, b]
        nP <- colSums(Mg * wb)
        sP <- colSums((Yv[tr, , drop = FALSE] - Y[tr, b] * Mg) * wb)
        k  <- (1:W + 11) - g
        keep <- k != -1
        out[[length(out) + 1]] <- data.frame(female = s, g = g, k = k[keep], nP = nP[keep],
          mP = ifelse(nP[keep] > 0, sP[keep] / nP[keep], NA_real_), nC = cC[b, keep],
          mC = ifelse(cC[b, keep] > 0, sC[b, keep] / cC[b, keep], NA_real_))
      }
    }
    x <- do.call(rbind, out)
    f <- x[x$female == 1, ]; m <- x[x$female == 0, ]
    cc <- merge(f, m, by = c("g", "k"), suffixes = c("_f", "_m"))
    cc$support <- cc$nP_f > 0 & cc$nP_m > 0 & cc$nC_f > 0 & cc$nC_m > 0
    cc$d_f <- cc$mP_f - cc$mC_f
    cc$d_m <- cc$mP_m - cc$mC_m
    cc$mass <- cc$nP_f + cc$nP_m
    cc[order(cc$k, cc$g), ]
  }
  # Average cell values v over the support with mass weights: a path and a post mean.
  agg <- function(cc, v) {
    s <- cc$support & is.finite(v)
    if (!any(s)) return(list(path = setNames(rep(NA_real_, length(K)), K), post = NA_real_))
    num <- tapply(cc$mass[s] * v[s], cc$k[s], sum); den <- tapply(cc$mass[s], cc$k[s], sum)
    path <- setNames(rep(NA_real_, length(K)), K)
    path[names(num)] <- num / den
    p <- s & cc$k >= 0
    list(path = path, post = if (any(p)) sum(cc$mass[p] * v[p]) / sum(cc$mass[p]) else NA_real_)
  }
  # Cohort-by-horizon cells of a fit without its covariance: coefficients, and the
  # weighted count of fitted rows in each cell, which is what sa_cells() counts.
  fast_cells <- function(m, sub) {
    cf <- m$coefficients
    pat <- m$model_matrix_info$sunab$agg_period
    if (is.null(pat)) pat <- "(wave)::(-?[[:digit:]]+):cohort"
    sel <- which(grepl(pat, names(cf), perl = TRUE) & is.finite(cf))
    k <- as.numeric(gsub(paste0(".*", pat, ".*"), "\\2", names(cf)[sel], perl = TRUE))
    g <- suppressWarnings(as.numeric(sub("^.*:cohort::", "", names(cf)[sel])))
    used <- fixest::obs(m)
    used <- used[sub$treated[used] == 1]
    n <- tapply(sub$bw[used], paste(sub$cohort[used], sub$k[used]), sum)
    data.frame(term = names(cf)[sel], g = g, k = k, est = unname(cf[sel]),
               n = unname(n[paste(g, k)]), stringsAsFactors = FALSE)
  }
  # Every estimate the bootstrap needs, under person weights wp.
  estimate_all <- function(wp) {
    rw <- wp[a$pi]
    cells <- list()
    for (s in c(1, 0)) {
      r <- which(a$female == s & rw > 0)
      sub <- a[r, c("person_id", "wave", "cohort", "treated", "k", "paid", "own")]
      sub$bw <- rw[r]
      m <- fixest::feols(c(paid, own) ~ sunab(cohort, wave) | person_id + wave, data = sub,
                         weights = ~bw, vcov = "iid", notes = FALSE, warn = FALSE)
      cells[[as.character(s)]] <- list(paid = fast_cells(m[[1]], sub), own = fast_cells(m[[2]], sub))
    }
    hp <- sa_common_gap(list(cells = cells[["1"]]$paid, V = NULL),
                        list(cells = cells[["0"]]$paid, V = NULL), scheme = "pooled")
    ho <- sa_common_gap(list(cells = cells[["1"]]$own, V = NULL),
                        list(cells = cells[["0"]]$own, V = NULL), scheme = "pooled")
    head_path <- setNames(rep(NA_real_, length(K)), K)
    hk <- intersect(as.character(hp$k), names(head_path))
    head_path[hk] <- hp$g[match(hk, as.character(hp$k))]
    cc <- paired_cells(wp)
    pa <- agg(cc, cc$d_f - cc$d_m)
    pf <- agg(cc, cc$d_f); pm <- agg(cc, cc$d_m)
    ca <- paired_cells(wp, asked_only = TRUE)
    pq <- agg(ca, ca$d_f - ca$d_m)
    # The headline coefficients on the paired cells and weights.
    hc <- merge(cells[["1"]]$paid[c("g", "k", "est")], cells[["0"]]$paid[c("g", "k", "est")],
                by = c("g", "k"), suffixes = c("_f", "_m"))
    rc <- merge(cc[c("g", "k", "mass", "support")], hc, by = c("g", "k"))
    ra <- agg(rc, rc$est_f - rc$est_m)
    pre <- which(a$female == 1 & a$treated == 1 & a$k %in% -3:-1 & rw > 0)
    base_p <- sum(rw[pre] * a$paid[pre]) / sum(rw[pre])
    base_o <- sum(rw[pre] * a$own[pre]) / sum(rw[pre])
    hpost <- hp$post[["est"]]; opost <- ho$post[["est"]]
    list(head_path = head_path, head_post = hpost, own_post = opost,
         reagg_path = ra$path, reagg_post = ra$post,
         pair_path = pa$path, pair_post = pa$post, pair_post_f = pf$post, pair_post_m = pm$post,
         pair_asked_post = pq$post, base_p = base_p, base_o = base_o,
         prop = hpost / base_p - opost / base_o, cells = cc, hp = hp)
  }
  flat <- function(e) c(head_post = e$head_post, reagg_post = e$reagg_post, pair_post = e$pair_post,
                        pair_post_f = e$pair_post_f, pair_post_m = e$pair_post_m,
                        pair_asked_post = e$pair_asked_post, own_post = e$own_post,
                        base_p = e$base_p, base_o = e$base_o, prop = e$prop,
                        setNames(e$head_path, paste0("head_k", K)),
                        setNames(e$reagg_path, paste0("reagg_k", K)),
                        setNames(e$pair_path, paste0("pair_k", K)))

  say("3. Paired check: point estimates ...")
  pt <- estimate_all(rep(1, P))
  # The unit-weight replicate must reproduce the headline fit exactly.
  hk <- as.character(fits$paid$g$k)
  if (abs(pt$head_post - fits$paid$g$post[["est"]]) > 1e-9 ||
      max(abs(pt$head_path[hk] - fits$paid$g$g)) > 1e-9 ||
      abs(pt$own_post - fits$own$g$post[["est"]]) > 1e-9)
    stop("The bootstrap estimator does not reproduce the headline fit.", call. = FALSE)
  pcells <- pt$cells
  sup <- pcells[pcells$support, ]
  # The proportional contrast's SE with the pre-birth rates treated as known. The
  # three fits share rows, weights and clusters, so the contrast's variance gives
  # the covariance of the paid and own averages.
  se_p <- fits$paid$g$post[["se"]]; se_o <- fits$own$g$post[["se"]]; se_c <- fits$contrast$g$post[["se"]]
  cov_po <- (se_p^2 + se_o^2 - se_c^2) / 2
  prop_known_se <- sqrt(se_p^2 / pt$base_p^2 + se_o^2 / pt$base_o^2 - 2 * cov_po / (pt$base_p * pt$base_o))
  # Share of the headline's post-birth weight that lies inside the paired support.
  hw <- pt$hp$weights
  in_sup <- paste(hw$g, hw$k) %in% paste(sup$g, sup$k)
  head_share_in_support <- sum(hw$w_post[in_sup])

  # ------------------------------------------ 2. who enters the headline fit
  say("2. Audit of the fitted sample ...")
  key_d <- paste(d$person_id, d$wave)
  jr <- match(paste(pinfo$person_id, pinfo$cohort - 1), key_d)
  ref_row <- !is.na(jr)
  ref_emp <- ref_row & d$employed[jr] %in% 1
  ref_na  <- ref_row & is.na(d$employed[jr])
  ew <- d[d$employed %in% 1, c("pi", "wave")]
  first_emp <- rep(Inf, P)
  fe <- tapply(ew$wave, ew$pi, min)
  first_emp[as.integer(names(fe))] <- fe
  earlier <- first_emp <= pinfo$cohort - 2
  group <- ifelse(ref_emp, "ref", ifelse(earlier, "earlier", "none"))
  refst <- ifelse(ref_emp, "employed", ifelse(!ref_row, "no_interview",
                  ifelse(ref_na, "employment_missing", "not_employed")))
  f <- a[fits$paid$rows, ]
  ft <- f[f$treated == 1, ]
  ft$group <- group[ft$pi]
  ft$refst <- refst[ft$pi]
  bcol <- ft$cohort - 1 - 11
  ft$paired <- bcol >= 1 & E[cbind(ft$pi, pmax(bcol, 1))] == 1
  ft$paired_asked <- ft$paired & Q[cbind(ft$pi, pmax(bcol, 1))] == 1 & ft$asked == 1
  fn <- f[f$treated == 0, ]
  rt <- d[d$treated == 1, ]
  aud <- list(); byc <- list()
  for (s in 0:1) for (kk in sort(unique(ft$k[ft$female == s]))) {
    z <- ft[ft$female == s & ft$k == kk, ]
    gs <- sort(unique(z$cohort))
    tw <- gs + kk
    cn <- fn[fn$female == s & fn$wave %in% tw, ]
    sc <- sup[sup$k == kk, ]
    ntp <- which(pinfo$treated == 0 & pinfo$female == s)
    pc_ids <- unique(unlist(lapply(sc$g, function(g)
      ntp[E[ntp, g - 1 - 11] == 1 & E[ntp, g + kk - 11] == 1])))
    nP_s <- if (s == 1) sc$nP_f else sc$nP_m
    nC_s <- if (s == 1) sc$nC_f else sc$nC_m
    r <- rt[rt$female == s & rt$k == kk, ]
    aud[[length(aud) + 1]] <- data.frame(female = s, k = kk,
      roster = nrow(r), roster_employed = sum(r$employed %in% 1), roster_employment_missing = sum(is.na(r$employed)),
      roster_asked = sum(r$asked == 1), fitted = nrow(z),
      employed_at_ref = sum(z$group == "ref"), employed_earlier_only = sum(z$group == "earlier"),
      no_employed_pre = sum(z$group == "none"),
      ref_not_employed = sum(z$refst == "not_employed"), ref_no_interview = sum(z$refst == "no_interview"),
      ref_employment_missing = sum(z$refst == "employment_missing"),
      asked_at_k = sum(z$asked == 1), paired = sum(z$paired), paired_asked_both = sum(z$paired_asked),
      paired_in_support = sum(nP_s), support_cohorts = nrow(sc),
      controls_person_waves = nrow(cn), controls_people = length(unique(cn$person_id)),
      paired_control_uses = sum(nC_s), paired_control_people = length(pc_ids))
    for (g in gs) {
      zg <- z[z$cohort == g, ]
      byc[[length(byc) + 1]] <- data.frame(female = s, k = kk, cohort = g, fitted = nrow(zg),
        employed_at_ref = sum(zg$group == "ref"), employed_earlier_only = sum(zg$group == "earlier"),
        no_employed_pre = sum(zg$group == "none"), paired = sum(zg$paired),
        controls_person_waves = sum(fn$female == s & fn$wave == g + kk))
    }
  }
  aud <- do.call(rbind, aud); byc <- do.call(rbind, byc)
  postsum <- function(s, col) sum(aud[aud$female == s & aud$k >= 0, col])
  # People, not person-waves, in the paired estimator after the birth.
  paired_people <- function(s) {
    ids <- integer(0)
    for (i in which(sup$k >= 0)) {
      g <- sup$g[i]; t <- g + sup$k[i] - 11
      tr <- which(pinfo$treated == 1 & pinfo$female == s & pinfo$cohort == g)
      ids <- c(ids, tr[E[tr, g - 1 - 11] == 1 & E[tr, t] == 1])
    }
    length(unique(ids))
  }

  # ------------------------------------------ 5. the full-roster outcome
  say("5. Full-roster outcome: employed and reporting paid-time training ...")
  fr <- d[!is.na(d$employed), ]
  fr$et <- ifelse(fr$employed == 1, fr$paid, 0)
  fr$et_routing <- ifelse(fr$employed == 1 & fr$asked == 0, NA, fr$et)
  fr_fits <- list(et = fit_sa(fr, "et"), et_routing = fit_sa(fr, "et_routing"),
                  employed = fit_sa(fr, "employed"))
  fpre <- fr$female == 1 & fr$treated == 1 & fr$k %in% -3:-1
  fr_tab <- do.call(rbind, lapply(names(fr_fits), function(y) {
    g <- fr_fits[[y]]$g
    data.frame(outcome = y, n = fr_fits[[y]]$n, pre = mean(fr[[y]][fpre], na.rm = TRUE),
               estimate = g$post[["est"]], se = g$post[["se"]])
  }))
  fr_counts <- c(roster = nrow(d), employment_missing = sum(is.na(d$employed)),
                 employed_module_unanswered = sum(d$employed %in% 1 & d$asked == 0),
                 employed_paid_missing = sum(d$employed %in% 1 & is.na(d$paid)),
                 not_employed_reporting_paid = sum(d$employed %in% 0 & d$paid %in% 1),
                 not_employed_asked = sum(d$employed %in% 0 & d$asked == 1))

  # ------------------------------------------ 4. the bootstrap
  stats_names <- names(flat(pt))
  R <- matrix(NA_real_, nrow = B, ncol = length(stats_names), dimnames = list(NULL, stats_names))
  if (B > 0) {
    say(sprintf("4. Bootstrap: %d replicates, resampling people within sex and parent status ...", B))
    set.seed(seed)
    strata <- split(seq_len(P), interaction(pinfo$female, pinfo$treated, drop = TRUE))
    draw <- function() {
      wp <- numeric(P)
      for (s in strata) wp <- wp + tabulate(s[sample.int(length(s), length(s), replace = TRUE)], nbins = P)
      wp
    }
    tb <- Sys.time(); failed <- 0L
    for (b in seq_len(B)) {
      e <- tryCatch(estimate_all(draw()), error = function(err) NULL)
      if (is.null(e)) failed <- failed + 1L else R[b, ] <- flat(e)
      if (b == 5L || b %% 50L == 0L || b == B) {
        per <- as.numeric(difftime(Sys.time(), tb, units = "secs")) / b
        say(sprintf("   replicate %d of %d; about %.1f minutes left", b, B, per * (B - b) / 60))
      }
    }
    if (failed) warning(failed, " bootstrap replicates failed and are left out.", call. = FALSE)
  }
  ok <- function(x) x[is.finite(x)]
  bsum <- function(point, reps) {
    r <- ok(reps)
    if (length(r) < 2) return(c(point = point, boot_se = NA, lo = NA, hi = NA, n_ok = length(r)))
    c(point = point, boot_se = stats::sd(r), lo = unname(stats::quantile(r, 0.025)),
      hi = unname(stats::quantile(r, 0.975)), n_ok = length(r))
  }
  P0 <- flat(pt)
  post_rows <- list(
    headline = bsum(P0[["head_post"]], R[, "head_post"]),
    reaggregated = bsum(P0[["reagg_post"]], R[, "reagg_post"]),
    paired = bsum(P0[["pair_post"]], R[, "pair_post"]),
    paired_mothers = bsum(P0[["pair_post_f"]], R[, "pair_post_f"]),
    paired_fathers = bsum(P0[["pair_post_m"]], R[, "pair_post_m"]),
    paired_asked_both = bsum(P0[["pair_asked_post"]], R[, "pair_asked_post"]),
    headline_less_paired = bsum(P0[["head_post"]] - P0[["pair_post"]], R[, "head_post"] - R[, "pair_post"]),
    reaggregated_less_paired = bsum(P0[["reagg_post"]] - P0[["pair_post"]], R[, "reagg_post"] - R[, "pair_post"]),
    headline_less_reaggregated = bsum(P0[["head_post"]] - P0[["reagg_post"]], R[, "head_post"] - R[, "reagg_post"]),
    own_time = bsum(P0[["own_post"]], R[, "own_post"]),
    base_paid = bsum(P0[["base_p"]], R[, "base_p"]),
    base_own = bsum(P0[["base_o"]], R[, "base_o"]),
    proportional_contrast = bsum(P0[["prop"]], R[, "prop"]))
  post_tab <- data.frame(statistic = names(post_rows), do.call(rbind, post_rows), row.names = NULL)
  path_tab <- do.call(rbind, lapply(c("head", "reagg", "pair"), function(sr) do.call(rbind, lapply(K, function(kk) {
    nm <- paste0(sr, "_k", kk)
    data.frame(series = c(head = "headline", reagg = "reaggregated", pair = "paired")[[sr]], k = kk,
               t(bsum(P0[[nm]], R[, nm])))
  }))))
  # Joint test of the paired leads, k = -8 to -2, with the bootstrap covariance.
  lead_p <- NA_real_
  ln <- paste0("pair_k", -8:-2)
  if (B >= 50 && all(is.finite(P0[ln]))) {
    Rl <- R[stats::complete.cases(R[, ln]), ln, drop = FALSE]
    if (nrow(Rl) > 2 * length(ln)) {
      V <- stats::cov(Rl)
      if (min(eigen(V, symmetric = TRUE, only.values = TRUE)$values) > 1e-12)
        lead_p <- stats::pchisq(drop(crossprod(P0[ln], solve(V, P0[ln]))), length(ln), lower.tail = FALSE)
    }
  }
  counts_k <- data.frame(k = K,
    mothers = sapply(K, function(kk) sum(sup$nP_f[sup$k == kk])),
    fathers = sapply(K, function(kk) sum(sup$nP_m[sup$k == kk])),
    cohorts = sapply(K, function(kk) sum(sup$k == kk)))

  # ------------------------------------------ 6. files: CSVs, table fragment, figure
  wcsv <- function(x, name) utils::write.csv(data.frame(mode = mode, x), file.path(out, name), row.names = FALSE)
  wcsv(sa_tab, "event_studies.csv")
  wcsv(data.frame(outcome = "po_less_both", t(static_plb)), "static_paid_only_less_both.csv")
  wcsv(aud, "counts_by_horizon.csv")
  wcsv(byc, "counts_by_cohort.csv")
  wcsv(pcells, "paired_cells.csv")
  wcsv(post_tab, "post_averages.csv")
  wcsv(path_tab, "paths.csv")
  wcsv(counts_k, "paired_counts_by_horizon.csv")
  wcsv(fr_tab, "full_roster.csv")
  wcsv(data.frame(item = names(fr_counts), n = unname(fr_counts)), "full_roster_coding.csv")
  if (B > 0) wcsv(as.data.frame(R), "bootstrap_replicates.csv")

  n1 <- function(x) gsub(",", "{,}", format(round(x), big.mark = ","), fixed = TRUE)
  panel <- function(s, title) {
    z <- aud[aud$female == s & aud$k %in% c(-8:-2, 0:8), ]
    c(paste0("\\multicolumn{8}{@{}l}{\\textit{", title, "}} \\\\"),
      vapply(seq_len(nrow(z)), function(i) with(z[i, ], paste0(
        "\\quad ", ifelse(k < 0, paste0("$", k, "$"), k), " & ", n1(fitted), " & ", n1(employed_at_ref),
        " & ", n1(employed_earlier_only), " & ", n1(no_employed_pre), " & ", n1(paired_in_support),
        " & ", n1(controls_people), " & ", n1(controls_person_waves), " \\\\")), ""))
  }
  frag <- c(
    paste0("% Generated by employment_selection_checks.R: who enters the employed-only fit, by horizon.",
           " Do not edit by hand."),
    paste0("% build_tag: ", if (is.null(tag)) "NA" else tag, "  written: ", format(Sys.time(), "%Y-%m-%d %H:%M"),
           if (mode == "synthetic") "  SYNTHETIC TEST DATA" else ""),
    "\\begin{tabular*}{\\textwidth}{@{\\extracolsep{\\fill}}lrrrrrrr@{}}",
    "\\toprule",
    " & & \\multicolumn{3}{c}{Observed employed before the birth} & & \\multicolumn{2}{c}{Never-treated, same sex} \\\\",
    "\\cmidrule(lr){3-5}\\cmidrule(l){7-8}",
    "$k$ & In the fit & At $k=-1$ & Earlier only & Never & Two dates & People & Person-waves \\\\",
    "\\midrule", panel(1, "Mothers"), "\\addlinespace", panel(0, "Fathers"),
    "\\bottomrule", "\\end{tabular*}")
  writeLines(frag, file.path(out, "PH_selection_counts.tex"))

  plot_paths <- function(file) {
    ink <- "#333333"; ink2 <- "#666666"; rule <- "#E6E6E6"
    cols <- c(headline = "#257de0", reaggregated = "#f47230", paired = "#00b894")
    pchs <- c(headline = 16, reaggregated = 17, paired = 15)
    ltys <- c(headline = 1, reaggregated = 2, paired = 3)
    offs <- c(headline = -0.22, reaggregated = 0, paired = 0.22)
    z <- path_tab[path_tab$k %in% -8:8, ]
    minus <- function(x) gsub("-", "\u2212", format(x, trim = TRUE), fixed = TRUE)
    # Drawn at the size it prints: half the text width and the height of panel (a)
    # (ch_training_path.pdf, 3.1 by 4.5 inches), with labels at 9 points and tick
    # labels and legends at 7.2, as in panel (a). cairo_pdf() embeds the fonts.
    grDevices::cairo_pdf(file, width = 3.1, height = 4.5, pointsize = 9)
    on.exit(grDevices::dev.off(), add = TRUE)
    graphics::layout(matrix(1:3), heights = c(0.5, 2.55, 1.45))
    graphics::par(cex = 1, mar = c(0, 3.9, 0.2, 0.3))        # layout() shrinks text in three rows
    graphics::plot.new()
    graphics::legend("left", bty = "n", cex = 0.8, text.col = ink, inset = 0,
      legend = c("Main Sun-Abraham path",
                 "Main path on the two-date cells and weights",
                 "Two dates: parents employed at k = \u22121 and at k"),
      col = cols, lty = ltys, pch = pchs, lwd = 1.2, pt.cex = 0.7, seg.len = 2.4)
    graphics::par(mar = c(0.6, 3.9, 0.5, 0.3), mgp = c(2.1, 0.45, 0), las = 1, col.axis = ink2,
                  col.lab = ink, tcl = -0.2, cex.axis = 0.8)
    yl <- range(100 * c(0, z$point, z$lo, z$hi), finite = TRUE)
    yl <- yl + c(-1, 1) * 0.06 * diff(yl)
    graphics::plot(NA, xlim = c(-8.6, 8.6), ylim = yl, xaxt = "n", yaxt = "n", bty = "n", xlab = "",
                   ylab = "Mothers minus fathers\n(percentage points)")
    graphics::axis(2, at = graphics::axTicks(2), labels = minus(graphics::axTicks(2)))
    graphics::abline(h = pretty(yl), col = rule, lwd = 0.8)
    graphics::abline(h = 0, col = "#9A9A9A", lwd = 1)
    graphics::abline(v = -0.5, lty = 3, col = "#9A9A9A")
    graphics::axis(1, at = seq(-8, 8, 2), labels = FALSE)
    for (sr in names(cols)) {
      q <- z[z$series == sr, ]
      q <- rbind(q, data.frame(series = sr, k = -1, point = 0, boot_se = NA, lo = NA, hi = NA, n_ok = NA))
      q <- q[order(q$k), ]
      x <- q$k + offs[[sr]]
      graphics::segments(x, 100 * q$lo, x, 100 * q$hi, col = cols[[sr]], lwd = 1)
      graphics::lines(x[is.finite(q$point)], 100 * q$point[is.finite(q$point)], col = cols[[sr]],
                      lty = ltys[[sr]], lwd = 1.2)
      w <- q$k != -1 & is.finite(q$point)
      graphics::points(x[w], 100 * q$point[w], col = cols[[sr]], pch = pchs[[sr]], cex = 0.6)
    }
    graphics::points(-1, 0, pch = 21, bg = "white", col = ink, cex = 0.7)
    graphics::par(mar = c(3, 3.9, 0.3, 0.3))
    ck <- counts_k[counts_k$k %in% -8:8, ]
    ymax <- max(c(ck$mothers, ck$fathers, 1))
    yt <- pretty(c(0, ymax), n = 3)
    graphics::plot(NA, xlim = c(-8.6, 8.6), ylim = c(0, max(yt, ymax * 1.08)), bty = "n", xaxt = "n",
                   yaxt = "n", xlab = "", ylab = "Parents employed\nat both dates")
    graphics::axis(2, at = yt)
    graphics::title(xlab = "Years from first birth", line = 1.7, col.lab = ink)
    graphics::abline(h = yt, col = rule, lwd = 0.8)
    graphics::rect(ck$k - 0.36, 0, ck$k - 0.02, ck$mothers, col = "#4D4D4D", border = NA)
    graphics::rect(ck$k + 0.02, 0, ck$k + 0.36, ck$fathers, col = "#ADADAD", border = NA)
    graphics::axis(1, at = seq(-8, 8, 2), labels = minus(seq(-8, 8, 2)))
    graphics::legend("topright", inset = c(0.01, 0), bty = "n", cex = 0.8, text.col = ink,
                     legend = c("Mothers", "Fathers"), fill = c("#4D4D4D", "#ADADAD"), border = NA)
  }
  plot_paths(file.path(out, "selection_paths.pdf"))
  writeLines(c(paste("Mode:", mode), paste("Bootstrap replicates:", B, "| seed:", seed),
               paste("Completed replicates:", sum(stats::complete.cases(R[, "head_post", drop = FALSE]))),
               paste("fixest", utils::packageVersion("fixest")), R.version.string,
               paste("Started", format(t0), "| finished", format(Sys.time())),
               "Effects in probability units. No microdata exported.",
               "counts_by_cohort.csv can hold small cells: review it before sharing.",
               "Review all output under the HILDA release rules before sharing it."),
             file.path(out, "run.txt"))

  # ------------------------------------------ copies for the paper, and the registry
  frag_to <- td_out("tables", "PH_selection_counts.tex")
  dir.create(dirname(frag_to), showWarnings = FALSE, recursive = TRUE)
  file.copy(file.path(out, "PH_selection_counts.tex"), frag_to, overwrite = TRUE)
  for (fig in unique(c(td_out("figures", "selection_paths.pdf"),
                       file.path(PAPER_FIGURES, "selection_paths.pdf")))) {
    dir.create(dirname(fig), showWarnings = FALSE, recursive = TRUE)
    file.copy(file.path(out, "selection_paths.pdf"), fig, overwrite = TRUE)
  }

  pn_begin("employment_selection_checks.R", build_tag = if (is.null(tag)) NA_character_ else as.character(tag))
  reg <- function(key, v, digits, scale = 1, sign = FALSE, note = "")
    if (length(v) == 1 && is.finite(v)) pn_register(key, v, digits = digits, scale = scale, sign = sign, note = note)
  pp <- function(key, v, note = "") reg(key, v, 2, 100, TRUE, note)          # signed percentage points
  ps <- function(key, v, note = "") reg(key, v, 2, 100, FALSE, note)         # unsigned, for SEs
  reg("v10.sa.own.n", fits$own$n, 0, note = "observations in the own-time Sun-Abraham fits, both sexes")
  reg("v10.sa.contrast.n", fits$contrast$n, 0, note = "observations in the paid-less-own Sun-Abraham fits")
  pp("v10.state.sa.po_less_both.pp", fits$po_less_both$g$post[["est"]], "paid time only less both, Sun-Abraham")
  ps("v10.state.sa.po_less_both.se.pp", fits$po_less_both$g$post[["se"]])
  pp("v10.state.static.po_less_both.pp", static_plb[["est"]], "paid time only less both, static")
  ps("v10.state.static.po_less_both.se.pp", static_plb[["se"]])
  pr <- post_rows$proportional_contrast
  reg("v10.prop.sa.boot_se", pr[["boot_se"]], 3, note = "bootstrap SE, pre-birth rates re-estimated")
  reg("v10.prop.sa.boot_lo", pr[["lo"]], 3, note = "2.5th bootstrap percentile")
  reg("v10.prop.sa.boot_hi", pr[["hi"]], 3, note = "97.5th bootstrap percentile")
  reg("sel.boot.B", pr[["n_ok"]], 0, note = "completed bootstrap replicates")
  for (nm in c("headline", "reaggregated", "paired", "paired_mothers", "paired_fathers", "paired_asked_both",
               "headline_less_paired", "reaggregated_less_paired", "headline_less_reaggregated")) {
    r <- post_rows[[nm]]
    pp(paste0("sel.post.", nm, ".pp"), r[["point"]], paste("post-birth average:", nm))
    ps(paste0("sel.post.", nm, ".se.pp"), r[["boot_se"]], "bootstrap SE")
    pp(paste0("sel.post.", nm, ".lo.pp"), r[["lo"]], "2.5th bootstrap percentile")
    pp(paste0("sel.post.", nm, ".hi.pp"), r[["hi"]], "97.5th bootstrap percentile")
  }
  reg("sel.paired.lead_p", lead_p, 2, note = "joint test of the paired leads, k = -8 to -2, bootstrap covariance")
  reg("sel.support.cells.post", sum(sup$k >= 0), 0, note = "post-birth cells in the paired support")
  reg("sel.support.cohorts", length(unique(sup$g)), 0, note = "cohorts in the paired support")
  reg("sel.support.headline_share.pct", head_share_in_support, 0, 100,
      note = "share of the headline post-birth weight inside the paired support")
  reg("sel.paired.mothers.people", paired_people(1), 0, note = "mothers in a post-birth paired cell")
  reg("sel.paired.fathers.people", paired_people(0), 0, note = "fathers in a post-birth paired cell")
  reg("sel.paired.mothers.pw", sum(sup$nP_f[sup$k >= 0]), 0, note = "mother-horizon pairs after the birth")
  reg("sel.paired.fathers.pw", sum(sup$nP_m[sup$k >= 0]), 0, note = "father-horizon pairs after the birth")
  for (s in 0:1) {
    who <- if (s == 1) "mothers" else "fathers"
    tot <- postsum(s, "fitted")
    reg(paste0("sel.audit.", who, ".fit.post"), tot, 0, note = "fitted person-waves at k >= 0")
    reg(paste0("sel.audit.", who, ".ref.pct"), postsum(s, "employed_at_ref") / tot, 0, 100,
        note = "of them, observed employed at k = -1")
    reg(paste0("sel.audit.", who, ".earlier.pct"), postsum(s, "employed_earlier_only") / tot, 0, 100,
        note = "observed employed only in an earlier pre-birth wave")
    reg(paste0("sel.audit.", who, ".none.pct"), postsum(s, "no_employed_pre") / tot, 0, 100,
        note = "never observed employed before the birth")
    reg(paste0("sel.audit.", who, ".notref.pct"), 1 - postsum(s, "employed_at_ref") / tot, 0, 100,
        note = "not observed employed at k = -1")
  }
  fx <- function(y) fr_tab[fr_tab$outcome == y, ]
  reg("sel.fr.n", fx("et")$n, 0, note = "person-waves in the full-roster fits")
  reg("sel.fr.missing_employment", fr_counts[["employment_missing"]], 0, note = "roster person-waves, employment missing")
  reg("sel.fr.employed_unanswered", fr_counts[["employed_module_unanswered"]], 0, note = "employed, module unanswered")
  reg("sel.fr.nonemployed_paid", fr_counts[["not_employed_reporting_paid"]], 0,
      note = "not employed but reporting paid-time training; coded zero")
  reg("sel.fr.base.pct", fx("et")$pre, 1, 100, note = "pre-birth rate, employed and paid-time training, future mothers")
  pp("sel.fr.post.pp", fx("et")$estimate, "full-roster outcome, Sun-Abraham average")
  ps("sel.fr.post.se.pp", fx("et")$se)
  reg("sel.fr.post.pctbase", fx("et")$estimate / fx("et")$pre, 0, 100, note = "change as a percent of the pre-birth rate")
  pp("sel.fr.routing.post.pp", fx("et_routing")$estimate, "unanswered modules of the employed left out")
  ps("sel.fr.routing.post.se.pp", fx("et_routing")$se)
  reg("sel.emp.base.pct", fx("employed")$pre, 1, 100, note = "pre-birth employment rate, future mothers")
  pp("sel.emp.post.pp", fx("employed")$estimate, "employment, Sun-Abraham average")
  ps("sel.emp.post.se.pp", fx("employed")$se)
  pn_flush()

  # ------------------------------------------ summary for the console (aggregates only)
  f2 <- function(x) sprintf("%+.2f", 100 * x); s2 <- function(x) sprintf("%.2f", 100 * x)
  say("\n================ RESULTS (percentage points unless stated) ================")
  say(sprintf("Table 2 counts: own-time fits %s, paid-less-own fits %s (paid-time fits %s)",
              format(fits$own$n, big.mark = ","), format(fits$contrast$n, big.mark = ","),
              format(fits$paid$n, big.mark = ",")))
  say(sprintf("Table 3: paid time only less both, Sun-Abraham %s (SE %s); static %s (SE %s)",
              f2(fits$po_less_both$g$post[["est"]]), s2(fits$po_less_both$g$post[["se"]]),
              f2(static_plb[["est"]]), s2(static_plb[["se"]])))
  say(sprintf("Proportional contrast %.3f: SE %.3f with the rates as known, bootstrap SE %.3f [%.3f, %.3f]",
              pt$prop, prop_known_se, pr[["boot_se"]], pr[["lo"]], pr[["hi"]]))
  for (s in 1:0) say(sprintf("Fitted %s after the birth: %s person-waves; at k = -1 employed %.0f%%, earlier only %.0f%%, never %.0f%%",
              if (s == 1) "mothers" else "fathers", format(postsum(s, "fitted"), big.mark = ","),
              100 * postsum(s, "employed_at_ref") / postsum(s, "fitted"),
              100 * postsum(s, "employed_earlier_only") / postsum(s, "fitted"),
              100 * postsum(s, "no_employed_pre") / postsum(s, "fitted")))
  for (nm in c("headline", "reaggregated", "paired", "paired_asked_both",
               "headline_less_paired", "reaggregated_less_paired", "headline_less_reaggregated")) {
    r <- post_rows[[nm]]
    say(sprintf("Post-birth average, %-27s %s (bootstrap SE %s) [%s, %s]", paste0(nm, ":"),
                f2(r[["point"]]), s2(r[["boot_se"]]), f2(r[["lo"]]), f2(r[["hi"]])))
  }
  say(sprintf("Paired support: %d post-birth cells in %d cohorts, holding %.0f%% of the headline's post-birth weight; %s mothers and %s fathers",
              sum(sup$k >= 0), length(unique(sup$g)), 100 * head_share_in_support,
              format(paired_people(1), big.mark = ","), format(paired_people(0), big.mark = ",")))
  say(sprintf("Paired leads, joint p = %s", if (is.finite(lead_p)) sprintf("%.2f", lead_p) else "not computed"))
  say(sprintf("Full roster: employed and paid-time training, pre-birth %.1f%%; change %s (SE %s); routing alternative %s (SE %s)",
              100 * fx("et")$pre, f2(fx("et")$estimate), s2(fx("et")$se),
              f2(fx("et_routing")$estimate), s2(fx("et_routing")$se)))
  say(sprintf("Employment: pre-birth %.1f%%; change %s (SE %s). Employment missing: %s person-waves",
              100 * fx("employed")$pre, f2(fx("employed")$estimate), s2(fx("employed")$se),
              format(fr_counts[["employment_missing"]], big.mark = ",")))
  say(sprintf("Written to %s in %.1f minutes. No microdata exported.", out,
              as.numeric(difftime(Sys.time(), t0, units = "mins"))))
  done <- TRUE
})

td_check_seals("employment_selection_checks.R")
cat("  Next: source(\"paper_tables.R\"), then compile the paper.\n")
