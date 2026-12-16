# =============================================================================
# couple_clustering.R: couple-robust standard errors. The two sex arms are
# fitted separately and their variances added, which treats them as
# independent. Partners share a couple, so this file estimates the overlap and
# runs a block bootstrap over couples, with R8_B replicates.
# =============================================================================

# LIBRARIES FIRST, THEN THE PROTECTION BLOCK.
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

# THE CONTRACT IS LOADED HERE WHEN THE SESSION LACKS IT, as robust_30_49.R
# does. This line used to stop instead, which kept the file out of RUN_ALL.R:
# every stage there runs in a fresh process, with no contract in it. On
# 5 October that left couple_clustering_summary.csv from 25 September, older than
# the panel, feeding three macros.
if (!(exists("PROJ_ROOT") && exists("td_frame", mode = "function"))) {
  .c <- c("00_contract.R", file.path("..", "00_contract.R"))
  .c <- .c[file.exists(.c)]
  if (!length(.c))
    stop("00_contract.R not found from ", getwd(), ". setwd() to the ",
         "project root and source this file again.", call. = FALSE)
  cat("Contract: not loaded in this session; sourcing ",
      normalizePath(.c[1], winslash = "/"), "\n", sep = "")
  source(.c[1])
  rm(.c)
}
stopifnot(exists("PROJ_ROOT"), exists("td_frame"))

# --- logging ---------------------------------------------------------------
.r8_log <- exists("td_log_open", mode = "function")
if (.r8_log) {
  .r8_sink0 <- sink.number()
  .r8_try <- try(td_log_open("couple_clustering.R"), silent = TRUE)
  if (inherits(.r8_try, "try-error"))
    cat("  td_log_open() failed: ", conditionMessage(attr(.r8_try, "condition")),
        "\n  Output goes to the console only.\n", sep = "")
  else {
    # BY FILE, NOT BY SINK COUNT.
    .r8_f <- if (exists(".TD_LOG") && exists("file", envir = .TD_LOG))
      get("file", envir = .TD_LOG) else NA_character_
    if (is.na(.r8_f))
      cat("  no registry log is open; output is console only.\n")
    else if (grepl("couple_clustering", basename(.r8_f)))
      cat("  log: ", .r8_f,
          if (.r8_sink0 > 0)
            paste0("\n  (", .r8_sink0, " sink(s) were already open when this",
                   " started; the td_log_open line above says what it did",
                   " with them)") else "",
          "\n", sep = "")
    else
      cat("  writing into the caller's log: ", .r8_f, "\n", sep = "")
    rm(.r8_f)
  }
  rm(.r8_sink0, .r8_try)
} else {
  cat("  no contract loaded, so there is no log. Output is console only.\n")
}

# --- THE BODY RUNS INSIDE tryCatch(finally = close) ----------------------
.r8_ok <- FALSE
tryCatch({

R8_B      <- if (exists("R8_B")) R8_B else 200L   # bootstrap replicates
R8_SEED   <- 20260919L
# READ FROM results, WRITE TO diagnostics.
R8_IN     <- if (exists("DIR_RESULTS")) DIR_RESULTS else getwd()
R8_OUT    <- if (exists("DIR_DIAG"))    DIR_DIAG    else R8_IN

# THE ROSTER MUST NOT OUTLIVE THIS FILE UNDER THE NAME `panel`.
.r8_env <- environment()
.r8_had_panel <- exists("panel", envir = .r8_env, inherits = FALSE)
if (.r8_had_panel) .r8_panel_before <- get("panel", envir = .r8_env)

panel <- td_frame(context = "couple_clustering")

# --- the couple key ---------------------------------------------------------
# THE UNORDERED PAIR, not partner_id itself. partner_id varies by wave when a
# partnership changes, and a cluster has to be time-invariant for the person or
# the block is not a block.
if (!"partner_id" %in% names(panel))
  stop("panel has no partner_id, so no couple key can be built.", call. = FALSE)

.first_p <- panel %>%
  filter(!is.na(partner_id), partner_id != "") %>%
  arrange(person_id, wave) %>%
  group_by(person_id) %>%
  summarise(p1 = dplyr::first(partner_id), .groups = "drop")

.key <- .first_p %>%
  mutate(couple = paste0(pmin(person_id, p1), "_", pmax(person_id, p1))) %>%
  select(person_id, couple)

panel <- panel %>%
  dplyr::left_join(.key, by = "person_id") %>%
  mutate(couple = ifelse(is.na(couple), person_id, couple))

# --- event time, built here ------------------------------------------------
# k IS NOT ON THE PANEL.
coh <- panel %>%
  arrange(person_id, wave) %>%
  group_by(person_id) %>%
  summarise(first_ep = dplyr::first(ever_parent),
            ever_ep  = if (any(ever_parent == 1, na.rm = TRUE)) 1L else 0L,
            birth_w  = if (any(ever_parent == 1, na.rm = TRUE))
              as.integer(min(wave[ever_parent == 1], na.rm = TRUE)) else
                NA_integer_,
            .groups  = "drop") %>%
  filter(!is.na(first_ep), first_ep == 0) %>%
  mutate(cohort = ifelse(ever_ep == 1L & !is.na(birth_w), birth_w, 10000L)) %>%
  select(person_id, cohort)

panel <- panel %>%
  dplyr::inner_join(coh, by = "person_id") %>%
  mutate(k = ifelse(cohort < 10000L, wave - cohort, NA_integer_))

cat(sprintf("\n  roster: %s persons, %s treated, %s person-waves\n",
            format(dplyr::n_distinct(panel$person_id), big.mark = ","),
            format(sum(coh$cohort < 10000L), big.mark = ","),
            format(nrow(panel), big.mark = ",")))

# The cohort rule is rebuilt here, so the roster is checked against 03a's
# (R8_ROSTER).
.r8_default <- if (isTRUE(get0("TD_SCREEN_ON", ifnotfound = FALSE)))
  c(persons = 10838L, treated = 2703L, rows = 67783L) else
  c(persons = 10902L, treated = 2708L, rows = 68361L)
R8_ROSTER <- if (exists("R8_ROSTER")) R8_ROSTER else .r8_default
.r8_override <- !identical(as.integer(R8_ROSTER), as.integer(.r8_default))
if (.r8_override)
  cat("  R8_ROSTER was set in this session to a value other than the\n",
      "  default; checking against the session's value.\n", sep = "")
.got <- c(persons = dplyr::n_distinct(panel$person_id),
          treated = sum(coh$cohort < 10000L),
          rows    = nrow(panel))
if (!all(is.na(R8_ROSTER)) && !identical(as.integer(.got), as.integer(R8_ROSTER))) {
  cat("\n  *** ROSTER DISAGREES WITH 03a.\n")
  print(rbind(expected = R8_ROSTER, got = .got))
  if (.r8_override)
    cat("  The expected row came from the session, not from this file. If it\n",
        "  was set for a test, run rm(R8_ROSTER) and source the file again.\n",
        sep = "")
  stop("couple_clustering: the cohort rule here no longer matches the one the ",
       "estimates use. Reconcile against 03_common.R before reading ",
       "anything below.", call. = FALSE)
}
cat("  matches 03a's roster.\n")
rm(.got, .r8_override, .r8_default)

# --- STAGE 1. How much overlap, and which way does it point? ----------------
.ev <- panel %>% filter(!is.na(k), employed == 1)
.both <- .ev %>%
  group_by(couple) %>%
  summarise(sexes = dplyr::n_distinct(female), .groups = "drop") %>%
  filter(sexes == 2)

cat("\n=== referee point 8: overlap between the two arms ===\n")
cat(sprintf("  estimation person-waves        %s\n",
            format(nrow(.ev), big.mark = ",")))
cat(sprintf("  distinct clusters              %s\n",
            format(dplyr::n_distinct(.ev$couple), big.mark = ",")))
cat(sprintf("  clusters with BOTH sexes       %s (%.1f%% of clusters)\n",
            format(nrow(.both), big.mark = ","),
            100 * nrow(.both) / dplyr::n_distinct(.ev$couple)))
# CAPTURED HERE, BECAUSE STAGE 2 REDEFINES .ev. The bootstrap frame adds the
# never-treated with k set to the reference horizon, which enlarges the
# denominator: computed there against the treated-only .both, the same
# expression returned 30.2 per cent where this one returns 72.7. Two numbers
# for one quantity, and the smaller one would have gone into the paper.
.ov8 <- 100 * mean(.ev$couple %in% .both$couple)
cat(sprintf("  person-waves in those clusters %s (%.1f%% of the sample)\n",
            format(sum(.ev$couple %in% .both$couple), big.mark = ","), .ov8))
cat("\n  A small share here means the two arms are nearly independent and the\n",
    "  summed variance is nearly right, whatever the correlation.\n", sep = "")

# THE SIGN. Residuals from the same specification the arms use, correlated
# between the two partners of a couple within a wave. This is not Cov(w, m)
# itself, which is a covariance between two ESTIMATORS, but it carries the
# sign and the rough magnitude, and it costs one regression.
if (nrow(.both)) {
  .r <- .ev %>% filter(couple %in% .both$couple)
  .fit <- tryCatch(
    feols(ln_hourly_wage_real ~ 1 | person_id + wave, data = .r,
          notes = FALSE, warn = FALSE), error = function(e) NULL)
  if (!is.null(.fit)) {
    # RESIDUALS COME BACK SHORTER THAN THE FRAME. feols drops any row with a
    # missing outcome, and it also drops singleton fixed-effect groups, so the
    # vector cannot be assigned wholesale: on this sample 15,991 residuals came
    # back for 17,295 rows. fixest::obs() gives the indices of the rows
    # actually used, which is robust to every reason a row might have gone
    # rather than just the one we know about.
    .r$resid <- NA_real_
    .used <- tryCatch(fixest::obs(.fit), error = function(e) NULL)
    if (is.null(.used) || length(.used) != length(residuals(.fit)))
      .used <- which(!is.na(.r$ln_hourly_wage_real))
    if (length(.used) == length(residuals(.fit)))
      .r$resid[.used] <- as.numeric(residuals(.fit)) else
        cat("  could not align residuals to rows; the correlation is skipped.\n")
    .w <- .r %>% filter(female == 1, !is.na(resid)) %>%
      group_by(couple, wave) %>%
      summarise(rw = mean(resid), .groups = "drop")
    .m <- .r %>% filter(female == 0, !is.na(resid)) %>%
      group_by(couple, wave) %>%
      summarise(rm = mean(resid), .groups = "drop")
    .p <- dplyr::inner_join(.w, .m, by = c("couple", "wave"))
    if (nrow(.p) > 30) {
      .rho <- suppressWarnings(stats::cor(.p$rw, .p$rm, use = "complete.obs"))
      cat(sprintf("\n  within-couple residual correlation %+.3f on %s",
                  .rho, format(nrow(.p), big.mark = ",")),
          " couple-waves\n", sep = "")
      cat(if (is.finite(.rho) && .rho > 0)
        paste0("  POSITIVE, so Cov(w, m) > 0 and sqrt(se_w^2 + se_m^2)",
               " OVERSTATES\n  the gap's standard error. The reported",
               " intervals are conservative.\n")
        else if (is.finite(.rho))
          paste0("  NEGATIVE, so the summed variance UNDERSTATES the gap's",
                 " standard\n  error. Every significance claim on the gap",
                 " needs re-reading.\n")
        else "  not estimable on these rows.\n")
    } else cat("\n  too few matched couple-waves to correlate.\n")
    rm(.w, .m, .p)
    if (exists(".used")) rm(.used)
    # .rho is NOT removed: the summary below reports it.
  }
  rm(.r)
  if (exists(".fit")) rm(.fit)
}

# --- STAGE 2. Block bootstrap over couples ----------------------------------
# NEW IDS FOR DUPLICATED DRAWS. A cluster drawn twice must enter as two
# distinct people, or the person fixed effect pools the copies and the resample
# is not a resample.
if (isTRUE(R8_B > 0)) {
  cat(sprintf("\n=== block bootstrap over couples, B = %d ===\n", R8_B))
  set.seed(R8_SEED)
  # NEVER-TREATED GO IN THE REFERENCE BIN, NOT OUT OF THE SAMPLE. i(k) drops
  # rows whose k is NA, which would take every control with it and change
  # the estimator rather than the variance. Coding them to the reference
  # horizon keeps them contributing through the wave effects, which is what
  # they do in the sunab fit this is estimating the variance of.
  .ev <- panel %>% filter(employed == 1) %>%
    mutate(k = ifelse(is.na(k), -1L, k)) %>%
    filter(k >= -8, k <= 10)
  .cl  <- unique(.ev$couple)
  .ks  <- sort(unique(.ev$k[.ev$k >= -8 & .ev$k <= 10]))
  .out <- matrix(NA_real_, nrow = R8_B, ncol = length(.ks),
                 dimnames = list(NULL, as.character(.ks)))

  .arm <- function(d, fem) {
    dd <- d[d$female == fem, , drop = FALSE]
    if (!nrow(dd)) return(setNames(rep(NA_real_, length(.ks)), .ks))
    m <- tryCatch(feols(ln_hourly_wage_real ~ i(k, ref = -1) | bid + wave,
                        data = dd, notes = FALSE, warn = FALSE),
                  error = function(e) NULL)
    if (is.null(m)) return(setNames(rep(NA_real_, length(.ks)), .ks))
    ct <- coef(m); nm <- sub("^k::", "", names(ct))
    setNames(ct[match(as.character(.ks), nm)], .ks)
  }

  for (b in seq_len(R8_B)) {
    draw <- sample(.cl, length(.cl), replace = TRUE)
    idx  <- data.frame(couple = draw, rep = seq_along(draw),
                       stringsAsFactors = FALSE)
    d <- dplyr::inner_join(.ev, idx, by = "couple", relationship = "many-to-many")
    d$bid <- paste0(d$person_id, "#", d$rep)     # the new-id step
    .out[b, ] <- .arm(d, 1) - .arm(d, 0)
    if (b %% 25 == 0) cat("  ", b, " of ", R8_B, "\n", sep = "")
  }

  .bse <- apply(.out, 2, stats::sd, na.rm = TRUE)
  .res <- data.frame(event_time = as.integer(.ks),
                     boot_se = round(unname(.bse), 4),
                     n_ok = colSums(!is.na(.out)))
  cat("\n  bootstrap standard errors on the gap, by horizon:\n")
  print(.res, row.names = FALSE)
  cat("\n  Compare each with sqrt(se_w^2 + se_m^2) from the main run. A\n",
      "  bootstrap SE BELOW the summed one confirms a positive covariance\n",
      "  and a conservative reported interval; above it is the case that\n",
      "  would change the paper.\n", sep = "")
  utils::write.csv(.res, file.path(R8_OUT, "couple_clustering_gap_bootstrap_se.csv"),
                   row.names = FALSE)
  cat("  wrote couple_clustering_gap_bootstrap_se.csv\n")

  # --- THE HEADLINE NUMBERS, WRITTEN WHERE A MACRO CAN REACH THEM -------
  .an <- tryCatch({
    .r0 <- readRDS(file.path(R8_IN, "cs_event_study_results.rds"))
    .g0 <- .r0[["gap ln_hourly_wage_real"]]
    merge(.g0[, c("event_time", "se")], .res, by = "event_time")
  }, error = function(e) NULL)
  .sum8 <- data.frame(
    quantity = c("overlap_share", "resid_corr", "boot_se_ratio_post"),
    value = c(round(.ov8, 1),
              round(if (exists(".rho") && is.finite(.rho)) .rho else NA_real_, 3),
              if (is.null(.an)) NA_real_ else
                round(stats::median((.an$boot_se / .an$se)[.an$event_time >= 0],
                                    na.rm = TRUE), 3)),
    basis = c("per cent of estimation person-waves in clusters holding both sexes",
              "within-couple correlation of partners' wage residuals",
              "median bootstrap SE over analytic SE, post-birth horizons"),
    stringsAsFactors = FALSE)
  print(.sum8, row.names = FALSE)
  utils::write.csv(.sum8, file.path(R8_OUT, "couple_clustering_summary.csv"),
                   row.names = FALSE)
  cat("  wrote couple_clustering_summary.csv\n")
  rm(.an, .sum8)
  if (exists(".r0")) rm(.r0)
  if (exists(".g0")) rm(.g0)
  rm(.cl, .ks, .out, .arm, .bse, .res)
}

rm(.ev, .both, .first_p, .key)
if (exists(".ov8")) rm(.ov8)

.r8_ok <- TRUE          # the last line of the body: reaching it IS success
}, finally = {
  # CLOSE ONLY WHAT THIS FILE OPENED, ON EVERY PATH. td_log_close() is a no-op
  # on an inherited log and unwinds only its own depth, so a caller that had a
  # sink open gets it back exactly as it was.
  if (isTRUE(.r8_log) && exists("td_log_close", mode = "function"))
    try(td_log_close(if (isTRUE(.r8_ok)) "completed" else "stopped"),
        silent = TRUE)
  rm(.r8_log, .r8_ok)
  # PUT BACK THE CALLER'S `panel`, OR REMOVE THIS FILE'S ROSTER.
  if (exists(".r8_had_panel")) {
    if (isTRUE(.r8_had_panel)) {
      assign("panel", .r8_panel_before, envir = .r8_env)
    } else if (exists("panel", envir = .r8_env, inherits = FALSE)) {
      rm("panel", envir = .r8_env)
    }
    rm(.r8_had_panel)
    if (exists(".r8_panel_before")) rm(.r8_panel_before)
  }
  if (exists(".r8_env")) rm(.r8_env)
})
