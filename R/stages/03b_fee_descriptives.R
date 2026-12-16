# =====================================================================
# 03b_fee_descriptives.R is part two of the blind design audit: the fee designs
# T3 to T3c and the triple difference. It treats the fee margin and the aim
# battery as measurement rather than as designs.
# =====================================================================

TD03_MODULE <- "03b_fee_descriptives.R"
# 03_logging.R is sourced UNCONDITIONALLY and BEFORE the guard, so the
# transcript is named for the module producing the output rather than
# for whichever module happened to trigger the prelude. In a warm
# session the guard below skips 03_common.R, and when the logging lived
# inside it that skip took the log name with it.
source("03_logging.R")
if (!isTRUE(get0(".TD03_COMMON_DONE", ifnotfound = FALSE))) {
  source("03_common.R")
  .TD03_COMMON_DONE <- TRUE
} else {
  cat("  03_common.R already loaded this session; reusing ev and the",
      "helpers.\n")
}

# =====================================================================
# T3. FUNDING-SOURCE TRIPLE DIFFERENCE
# Stack the two outcomes so that each person contributes two rows per wave.
# person_id^source fixed effects remove each person's propensity to train
# through each channel, so the identifying variation is the change in the
# WITHIN-PERSON GAP between employer-funded and own-time training, differenced
# against fathers.
# =====================================================================
cat("\n--- T3. Funding-source triple difference ---\n")

# age IS CARRIED THROUGH. transmute() keeps only what it names, so the
# age-absorbed arm below would have found no `age` column and skipped itself
# with a message that reads like a missing panel column rather than a dropped
# one.
long <- bind_rows(
  ev %>% transmute(person_id, wave, k, treated, female, employed, post,
                   age = if ("age" %in% names(ev)) age else NA_real_,
                   source = "employer", y = jttpewt_any),
  ev %>% transmute(person_id, wave, k, treated, female, employed, post,
                   age = if ("age" %in% names(ev)) age else NA_real_,
                   source = "own", y = jttpeot_any)) %>%
  filter(employed == 1, !is.na(y)) %>%
  mutate(employer = as.integer(source == "employer"),
         post_f   = post * female,
         post_e   = post * employer,
         post_f_e = post * female * employer)

cat(sprintf("Stacked cell: %s person-wave-sources, %s persons\n",
            format(nrow(long), big.mark = ","),
            format(dplyr::n_distinct(long$person_id), big.mark = ",")))

# The sex-by-wave path has to be absorbed here as well, and by source,
# because the two outcomes drift differently in calendar time (R10). With
# wave^source^female in the block, post_f_e is identified off event timing
# within a sex-by-wave-by-source cell.
fe_ddd <- if (FE_SEX_WAVE) "person_id^source + wave^source^female" else
  "person_id^source + wave^source"
m_ddd <- fixest::feols(stats::as.formula(paste0(
  "y ~ post + post_f + post_e + post_f_e | ", fe_ddd)),
  data = long, cluster = ~person_id,
  notes = FALSE, warn = FALSE)
s_plain <- report("T3_ddd", "mother x post x employer, sex-specific source x wave", m_ddd, "post_f_e",
                  "pp", bm_pewt, bm_f_pewt, status = "secondary")
report("T3_ddd_post_f", "mother x post, common across sources", m_ddd,
       "post_f", "pp", bm_peot, bm_f_peot, status = "secondary")

# A version that also drops any wave-specific shock common to a person. post_e
# IS RETAINED (F4). person_id^wave absorbs post and post_f, both of which are
# constant within a person-wave, and it also absorbs wave^female because female
# is time-invariant, so the sex-by-wave path is removed here without naming it.
# post_e = post x employer is NOT absorbed: it varies across the two source
# rows of a person-wave. Revision 2 dropped it, which constrained fathers'
# post-birth change in the employer-minus-own gap to zero and left post_f_e as
# a mothers-only difference in differences rather than the triple difference
# the plain version estimates.
m_ddd2 <- fixest::feols(y ~ post_e + post_f_e | person_id^wave + source^wave +
                          person_id^source, data = long, cluster = ~person_id,
                        notes = FALSE, warn = FALSE)
s_sat <- report("T3_ddd_saturated", "person x wave absorbed, common source x wave", m_ddd2,
                "post_f_e", "pp", bm_pewt, bm_f_pewt, status = "PREFERRED")

# --- THE SEX-SPECIFIC SOURCE-BY-WAVE PATH ---
m_ddd3 <- fixest::feols(y ~ post_e + post_f_e | person_id^wave +
                          wave^source^female + person_id^source,
                        data = long, cluster = ~person_id,
                        notes = FALSE, warn = FALSE)
s_sat3 <- report("T3_ddd_sat_sexwave",
                 "saturated, sex-specific source x wave restored", m_ddd3,
                 "post_f_e", "pp", bm_pewt, bm_f_pewt, status = "post-hoc")

# --- AND THE SAME ARM WITH AGE ABSORBED -------------------------------
.bp_e <- if (exists("base_f"))      base_f[1]      else NA_real_
.bp_o <- if (exists("base_f_peot")) base_f_peot[1] else NA_real_
if (is.finite(.bp_e) && is.finite(.bp_o) && .bp_o > 0) {
  # BOTH LEVELS COME OUT OF m_ddd, which is why the plain model is used here
  # and not m_ddd3. Own time is the omitted source, so post_f is its
  # mother-by-post effect and post_f + post_f_e is the employer margin's.
  # m_ddd3 absorbs person^wave, which takes post_f with it, so it can give
  # the contrast but not the two levels the proportions need.
  .ct <- tryCatch(fixest::coeftable(m_ddd), error = function(e) NULL)
  .lv_o <- if (!is.null(.ct) && "post_f" %in% rownames(.ct))
    unname(.ct["post_f", "Estimate"]) else NA_real_
  .lv_e <- if (!is.null(.ct) && all(c("post_f", "post_f_e") %in% rownames(.ct)))
    unname(.ct["post_f", "Estimate"] + .ct["post_f_e", "Estimate"]) else NA_real_
  if (is.na(.lv_e) || is.na(.lv_o)) {
    cat("  m_ddd does not carry post_f and post_f_e, so the proportional\n",
        "  comparison is skipped.\n", sep = "")
  } else {
    cat(sprintf(paste0("\n  proportional declines: employer %+.1f%% of its own",
                       " base (%.4f),\n    own-time %+.1f%% of its own base",
                       " (%.4f); difference %+.1f points.\n"),
                100 * .lv_e / .bp_e, .bp_e,
                100 * .lv_o / .bp_o, .bp_o,
                100 * (.lv_e / .bp_e - .lv_o / .bp_o)))
    cat(sprintf(paste0("    A decline on own-time equal in PROPORTION to the",
                       " employer margin's\n    would be %+.4f in levels. The",
                       " level triple difference is negative\n    whenever the",
                       " own-time fall is smaller than that.\n"),
                .bp_o * .lv_e / .bp_e))
  }
  rm(.lv_e, .lv_o)
  if (exists(".ct")) rm(.ct)
}
rm(.bp_e, .bp_o)
.pois_ok <- requireNamespace("fixest", quietly = TRUE) &&
  all(c("post_e", "post_f_e") %in% names(long))
if (.pois_ok) {
  m_ddd_p <- tryCatch(
    fixest::fepois(y ~ post_e + post_f_e | person_id^wave +
                     wave^source^female + person_id^source,
                   data = long, cluster = ~person_id,
                   notes = FALSE, warn = FALSE),
    error = function(e) { cat("  fepois failed: ", conditionMessage(e),
                              "\n", sep = ""); NULL })
  if (!is.null(m_ddd_p)) {
    report("T3_ddd_poisson", "proportional triple difference, Poisson",
           m_ddd_p, "post_f_e", "log pt", NA_real_, NA_real_,
           status = "post-hoc")
    # stats::nobs, NOT fixest::nobs, WHICH IS NOT A FUNCTION. The call
    # errored, tryCatch returned NA, the retained-fraction line printed "NA
    # of 112,618" and the separation guard below compared NA and never
    # fired. It needed to: the fit retained 11,012 rows, under a tenth of
    # the stack, which is exactly the case the guard exists to announce.
    .np <- tryCatch(as.integer(stats::nobs(m_ddd_p)),
                    error = function(e)
                      tryCatch(as.integer(m_ddd_p$nobs),
                               error = function(e2) NA_integer_))
    cat(sprintf(paste0("  Poisson triple difference on %s of %s stacked rows",
                       " (%.0f%% retained).\n"),
                format(.np, big.mark = ","), format(nrow(long), big.mark = ","),
                100 * .np / nrow(long)))
    cat("    The coefficient is a proportional contrast: the log difference\n")
    cat("    between the two margins' post-birth declines. Read it against\n")
    cat("    the arithmetic comparison above, NOT against the level estimate.\n")
    if (is.na(.np))
      cat("    *** the retained count could not be read, so the separation\n",
          "        guard did not run. Read n on the report line above.\n",
          sep = "")
    if (!is.na(.np) && .np < 0.5 * nrow(long))
      cat("    *** Separation dropped more than half the stack. The retained\n",
          "        cells are those with a positive outcome on at least one\n",
          "        margin, which is a selected population. Quote the\n",
          "        arithmetic comparison instead.\n", sep = "")
    rm(.np)
  }
}
rm(.pois_ok)

if ("age" %in% names(long) && !all(is.na(long$age))) {
  m_ddd4 <- fixest::feols(y ~ post_e + post_f_e | person_id^wave +
                            wave^source^female + person_id^source + age,
                          data = long, cluster = ~person_id,
                          notes = FALSE, warn = FALSE)
  report("T3_ddd_agefe", "sex-specific source x wave, age absorbed", m_ddd4,
         "post_f_e", "pp", bm_pewt, bm_f_pewt, status = "post-hoc")
  .e4 <- tryCatch(unname(fixest::coeftable(m_ddd4)["post_f_e", "Estimate"]),
                  error = function(e) NA_real_)
  .e3b <- tryCatch(unname(fixest::coeftable(m_ddd3)["post_f_e", "Estimate"]),
                   error = function(e) NA_real_)
  if (!is.na(.e4) && !is.na(.e3b))
    cat(sprintf("  post_f_e with age absorbed: %+.4f against %+.4f (%+.4f).\n",
                .e4, .e3b, .e4 - .e3b))
  rm(.e4, .e3b)
} else {
  cat("  no `age` column on the stack, so the age-absorbed arm is skipped.\n")
}
if (!is.null(s_sat) && !is.null(s_sat3) && !is.na(s_sat) && !is.na(s_sat3)) {
  .e2 <- tryCatch(unname(fixest::coeftable(m_ddd2)["post_f_e", "Estimate"]),
                  error = function(e) NA_real_)
  .e3 <- tryCatch(unname(fixest::coeftable(m_ddd3)["post_f_e", "Estimate"]),
                  error = function(e) NA_real_)
  cat(sprintf(paste0("  post_f_e: %+.4f with source^wave, %+.4f with",
                     " wave^source^female (%+.4f).\n"),
              .e2, .e3, .e3 - .e2))
  cat("  Read the move against the plain model's -0.0978. A shift toward it\n")
  cat("  says the preferred estimate rested on the common-wave restriction,\n")
  cat("  which is the assumption T2c rejects elsewhere on identification\n")
  cat("  grounds. Precision is not the ground to choose on.\n")
  rm(.e2, .e3)
}
if (!is.null(s_plain) && !is.null(s_sat) && !is.na(s_plain) && !is.na(s_sat)) {
  cat(sprintf("  precision of saturated against plain: SE %.4f against %.4f (%.2fx)\n",
              s_sat, s_plain, s_sat / s_plain))
  if (s_sat <= s_plain)
    note("T3: report the saturated triple difference; it is the tighter design and the more precise one.")
  else
    note(sprintf(paste("T3: the saturated triple difference costs %.2fx in",
                       "precision. It is the better-identified design; report",
                       "both and state the cost."), s_sat / s_plain))
}

# Event-time version of the triple difference, so persistence is visible
# rather than collapsed into a single post indicator.
lk <- long %>% filter(treated == 1, k >= K_LO, k <= K_HI) %>%
  mutate(kf = factor(k, levels = K_LO:K_HI))
cells <- lk %>% count(k, female, employer) %>%
  pivot_wider(names_from = c(female, employer), values_from = n,
              names_prefix = "cell_", values_fill = 0L)
cat("\nCells per event time (female_employer):\n")
print(as.data.frame(cells), row.names = FALSE)
thin <- cells$k[apply(cells[, -1, drop = FALSE], 1, min) < MIN_N]
if (length(thin))
  cat("Horizons below", MIN_N, "in some cell, do not report as points:",
      paste(thin, collapse = ", "), "\n") else
        cat("Every horizon clears", MIN_N, "in every cell.\n")

# =====================================================================
# T3b. THE AIM CONTRAST, WHICH IS THE DIRECT TEST T3 PROXIES FOR
# T3 above is a funding-source triple difference: employer-funded against
# own-time, used as a PROXY for general against specific human capital on the
# reasoning that an employer pays for what it can appropriate.
if (exists("ev") && all(c("promotion_training_z", "maintenance_training_z")
                        %in% names(ev))) {
  cat("\n--- T3b. Aim contrast: promotion against maintenance ---\n")
  
  .aim_pairs <- list(
    unconditional = c(promo = "promotion_training_z",
                      maint = "maintenance_training_z"),
    among_trainees = c(promo = "promotion_training",
                       maint = "maintenance_training"))
  
  for (.nm in names(.aim_pairs)) {
    .pr <- .aim_pairs[[.nm]][["promo"]]; .mn <- .aim_pairs[[.nm]][["maint"]]
    if (!all(c(.pr, .mn) %in% names(ev))) {
      cat(sprintf("  [skip] %s: %s not on the frame.\n", .nm,
                  paste(setdiff(c(.pr, .mn), names(ev)), collapse = ", ")))
      next
    }
    .long <- dplyr::bind_rows(
      ev %>% dplyr::transmute(person_id, wave, k, treated, female, employed,
                              post, aim = "promotion", y = .data[[.pr]]),
      ev %>% dplyr::transmute(person_id, wave, k, treated, female, employed,
                              post, aim = "maintenance", y = .data[[.mn]])) %>%
      dplyr::filter(employed == 1, !is.na(y)) %>%
      dplyr::mutate(promo    = as.integer(aim == "promotion"),
                    post_f   = post * female,
                    post_p   = post * promo,
                    post_f_p = post * female * promo)
    cat(sprintf("  %s cell: %s person-wave-aims, %s persons, mean y %.4f\n",
                .nm, format(nrow(.long), big.mark = ","),
                format(dplyr::n_distinct(.long$person_id), big.mark = ","),
                mean(.long$y, na.rm = TRUE)))
    # REPORT THE GATE THAT MAKES THE _z COLUMNS INTERPRETABLE.
    if (.nm == "unconditional" && "aim_battery_asked" %in% names(ev)) {
      .a <- ev$aim_battery_asked[ev$employed == 1]
      .t <- if ("any_training" %in% names(ev))
        ev$any_training[ev$employed == 1] else rep(NA_integer_, length(.a))
      cat(sprintf(paste("    of the employed: %.1f%% answered the battery,",
                        "%.1f%% trained none\n    (a TRUE zero here), and",
                        "%.1f%% trained but left it unanswered (NA).\n"),
                  100 * mean(.a == 1L, na.rm = TRUE),
                  100 * mean(!is.na(.t) & .t == 0, na.rm = TRUE),
                  100 * mean(!is.na(.t) & .t == 1 & .a == 0L, na.rm = TRUE)))
      rm(.a, .t)
    }
    if (nrow(.long) < 500 || dplyr::n_distinct(.long$y) < 2) {
      cat("  [skip] too few rows or no variation.\n"); next
    }
    .fe <- if (FE_SEX_WAVE) "person_id^aim + wave^aim^female" else
      "person_id^aim + wave^aim"
    .m <- try(fixest::feols(stats::as.formula(paste0(
      "y ~ post + post_f + post_p + post_f_p | ", .fe)),
      data = .long, cluster = ~person_id, notes = FALSE, warn = FALSE),
      silent = TRUE)
    if (inherits(.m, "try-error")) { cat("  [skip] fit failed.\n"); next }
    report(paste0("T3b_", .nm), "mother x post x promotion-aimed",
           .m, "post_f_p", "pp", NA_real_, NA_real_, status = "secondary")
    report(paste0("T3b_", .nm, "_post_f"), "mother x post, common across aims",
           .m, "post_f", "pp", NA_real_, NA_real_, status = "secondary")
  }
  
  cat("\n  READ THE TWO TOGETHER. If the unconditional and among-trainees\n")
  cat("  triples agree, the aim result is not an artefact of who trains.\n")
  cat("  If they disagree, the unconditional one is the answer to a level\n")
  cat("  question and the conditional one to a composition question, and\n")
  cat("  they are answers to different questions rather than a conflict.\n")
  cat("  T3's funding contrast is now a ROBUSTNESS CHECK on this, not a\n")
  cat("  stand-in for it.\n")
  rm(.aim_pairs)
} else if (exists("ev")) {
  cat("\n  [skip] T3b: the aim columns are not on this frame.\n")
  cat("  They reach the TRAINING panel at loader v21.30. A panel built\n")
  cat("  earlier has them on the slim panel and not here, which is the\n")
  cat("  gap v21.30 closed: v21.29 derived and selected them and put them\n")
  cat("  in no register, so the script that would test the hypothesis\n")
  cat("  could not see them.\n")
  cat(sprintf("  This panel's build_tag: %s. Rebuild on v21.30 or later.\n",
              tryCatch(attr(panel, "build_tag"), error = function(e) "unknown")))
}

# =====================================================================
# T3c. THE FEE MARGIN, AS A LEVEL
.fee_need <- c("training_self_funded", "training_self_funded_z",
               "any_training", "female", "employed", "treated")
if (exists("ev") && all(.fee_need %in% names(ev))) {
  cat("\n--- T3c. The fee margin: who contributed to the cost ---\n")
  .fee_min_cell <- 100L   # below this a cell is suppressed, not shown

  # TD_NO_WRITE DOES NOT REACH THE CSVs THIS BLOCK WRITES, and on the fast path
  # that is a mismatch worth naming rather than discovering later. v24.1
  # suppresses the ledger, the decisions file and the sealed estimates so a
  # partial run cannot overwrite a complete one.
  if (exists("TD_NO_WRITE") && isTRUE(TD_NO_WRITE))
    cat("  NOTE: TD_NO_WRITE is TRUE. This block still writes its own CSVs,\n",
        "        so they will be newer than the preserved ledger. The ledger's\n",
        "        T3c rows are from the last full pass; these tables are not.\n",
        sep = "")

  # mother_ever is female AND treated. treated is person-level here, set
  # from the cohort variable, so this reproduces the loader's group_ever
  # exactly without needing that column on the frame.
  .fe_d <- ev %>%
    dplyr::filter(employed == 1) %>%
    dplyr::mutate(mother_ever = as.integer(female == 1 & treated == 1),
                  grp4 = dplyr::case_when(
                    female == 0 & treated == 0 ~ "childless_men",
                    female == 0 & treated == 1 ~ "fathers",
                    female == 1 & treated == 0 ~ "never_mothers",
                    TRUE                       ~ "mothers"))

  # ---- the four groups, which is what C5 plots -----------------------
  .tr <- .fe_d %>% dplyr::filter(!is.na(any_training), any_training == 1,
                                 !is.na(training_self_funded))
  if (nrow(.tr)) {
    .lv <- .tr %>%
      dplyr::group_by(grp4) %>%
      dplyr::summarise(n = dplyr::n(),
                       persons = dplyr::n_distinct(person_id),
                       pct_contributed = round(100 * mean(training_self_funded), 2),
                       .groups = "drop") %>%
      as.data.frame()
    cat(sprintf("  Among employed trainees: %s person-waves, %.2f%% contributed.\n",
                format(nrow(.tr), big.mark = ","),
                100 * mean(.tr$training_self_funded)))
    print(.lv, row.names = FALSE)
    write.csv(.lv, file.path(OUTDIR, "T3c_fee_level_by_group.csv"),
              row.names = FALSE)

    # THE ARITHMETIC CHECK. p_t is training incidence over the employed, p_s is
    # the gated fee column over the employed, and their ratio is the
    # conditional share the table above reports. Recomputing the mothers' share
    # at the never-mothers' NUMERATOR and the mothers' own DENOMINATOR says how
    # much of the gap needs no behavioural difference at all.
    .inc <- .fe_d %>%
      dplyr::filter(!is.na(any_training), !is.na(training_self_funded_z)) %>%
      dplyr::group_by(grp4) %>%
      dplyr::summarise(p_t = mean(any_training),
                       p_s = mean(training_self_funded_z),
                       .groups = "drop") %>%
      as.data.frame()
    .inc$share_implied <- round(100 * .inc$p_s / .inc$p_t, 2)
    print(within(.inc, {p_t <- round(p_t, 4); p_s <- round(p_s, 4)}),
          row.names = FALSE)
    .pm <- .inc$p_s[.inc$grp4 == "never_mothers"]
    .pt <- .inc$p_t[.inc$grp4 == "mothers"]
    .obs <- .inc$share_implied[.inc$grp4 == "mothers"]
    .nm <- .inc$share_implied[.inc$grp4 == "never_mothers"]
    if (length(.pm) && length(.pt) && length(.obs) && length(.nm) &&
        is.finite(.pt) && .pt > 0) {
      .cf <- 100 * .pm / .pt
      cat(sprintf(paste0("\n  DECOMPOSITION. Mothers' observed share %.2f%%, ",
                         "never-mothers' %.2f%%.\n  Holding the numerator at the ",
                         "never-mother rate and using mothers'\n  own training ",
                         "incidence gives %.2f%%, which is %.0f%% of the gap.\n"),
                  .obs, .nm, .cf,
                  100 * (.cf - .nm) / max(.obs - .nm, 1e-9)))
      cat("  A figure near 100 means C5 is the headline training result seen\n")
      cat("  through a conditional denominator and is NOT a second margin.\n")
      cat("  A figure near 0 means mothers genuinely meet fees more often.\n")
      note(sprintf(paste("T3c: denominator accounts for %.0f%% of the",
                         "mothers-against-never-mothers gap in the conditional",
                         "fee share. Read C5 accordingly."),
                   100 * (.cf - .nm) / max(.obs - .nm, 1e-9)))
      rm(.cf)
    }
    rm(.pm, .pt, .obs, .nm, .inc, .lv)
  }

  # ---- BY HORIZON AND SEX, WITH THE DENOMINATOR SHOWN -----------------
  .hz_lo <- -4L; .hz_hi <- 6L
  .hz <- .fe_d %>%
    dplyr::filter(treated == 1, !is.na(k), k >= .hz_lo, k <= .hz_hi,
                  !is.na(any_training), !is.na(training_self_funded_z)) %>%
    dplyr::group_by(k, female) %>%
    dplyr::summarise(n = dplyr::n(),
                     p_t = mean(any_training),
                     p_s = mean(training_self_funded_z),
                     .groups = "drop") %>%
    dplyr::mutate(share = ifelse(p_t > 0, 100 * p_s / p_t, NA_real_)) %>%
    as.data.frame()
  if (nrow(.hz)) {
    .hz[, c("p_t", "p_s")] <- round(.hz[, c("p_t", "p_s")], 4)
    # Quantify the gate rather than leaving the two tables to be diffed.
    .gate_lost <- nrow(.fe_d %>% dplyr::filter(
      treated == 1, !is.na(k), k >= .hz_lo, k <= .hz_hi,
      is.na(any_training) | is.na(training_self_funded_z)))
    if (.gate_lost > 0)
      cat("  ", .gate_lost, " employed person-wave(s) over k in [", .hz_lo,
          ", ", .hz_hi, "] are in the stacked\n",
          "  cells above and not in the table below: the module was never\n",
          "  asked, so _any imputes a zero and the gated column is NA. That\n",
          "  is the gate, not a discrepancy. The stacked cells also span a\n",
          "  wider window, so outside that range the counts differ for a\n",
          "  second reason.\n", sep = "")
    rm(.gate_lost)
    .hz$share <- round(.hz$share, 1)
    cat("\n  By horizon and sex. p_t is training incidence, p_s the gated\n")
    cat("  fee column, share = p_s/p_t is what C5 and the v1 table plot.\n")
    print(.hz, row.names = FALSE)
    write.csv(.hz, file.path(OUTDIR, "T3c_fee_by_horizon_decomposed.csv"),
              row.names = FALSE)
    for (.g in c(0, 1)) {
      .a <- .hz[.hz$female == .g & .hz$k <  0, ]
      .b <- .hz[.hz$female == .g & .hz$k >= 0, ]
      if (nrow(.a) && nrow(.b)) {
        .w <- function(x, d) sum(x * d$n) / sum(d$n)
        cat(sprintf(paste0("  %-5s p_t %.3f -> %.3f (%+.3f); ",
                           "p_s %.3f -> %.3f (%+.3f); share %.1f -> %.1f (%+.1f)\n"),
                    if (.g == 1) "women" else "men",
                    .w(.a$p_t, .a), .w(.b$p_t, .b), .w(.b$p_t, .b) - .w(.a$p_t, .a),
                    .w(.a$p_s, .a), .w(.b$p_s, .b), .w(.b$p_s, .b) - .w(.a$p_s, .a),
                    .w(.a$share, .a), .w(.b$share, .b),
                    .w(.b$share, .b) - .w(.a$share, .a)))
      }
    }
    cat("  READ THE TWO SERIES, NOT THE RATIO. If men's share falls while\n")
    cat("  men's p_t rises, their employers are financing more and nothing\n")
    cat("  is happening to fathers' fee behaviour. If men's p_s falls with\n")
    cat("  p_t flat, fathers really do stop paying, and that is a claim\n")
    cat("  about fathers rather than about mothers.\n")
    note(paste("T3c: the widening women-to-men fee ratio around first birth",
               "is mostly the MALE series falling, not the female series",
               "rising. Do not write it as a statement about mothers."))
    rm(.hz)
  }

  # ---- benchmarks, on this margin's own base -------------------------
  .base_fee <- if (nrow(.tr)) mean(.tr$training_self_funded) else NA_real_
  .base_fee_f <- {
    .b <- .tr$training_self_funded[.tr$mother_ever == 1]
    if (length(.b)) mean(.b) else NA_real_
  }
  .base_fee_z <- {
    .b <- .fe_d$training_self_funded_z
    if (any(!is.na(.b))) mean(.b, na.rm = TRUE) else NA_real_
  }
  .base_fee_z_f <- {
    .b <- .fe_d$training_self_funded_z[.fe_d$mother_ever == 1]
    if (any(!is.na(.b))) mean(.b, na.rm = TRUE) else NA_real_
  }
  cat(sprintf(paste0("\n  Bases: %.4f among trainees (mothers %.4f); ",
                     "%.4f on the gated column (mothers %.4f).\n"),
              .base_fee, .base_fee_f, .base_fee_z, .base_fee_z_f))

  # ---- T3c_level_mother ----------------------------------------------
  if (nrow(.tr) >= 500 && dplyr::n_distinct(.tr$training_self_funded) > 1) {
    .m3c1 <- try(fixest::feols(training_self_funded ~ mother_ever | wave,
                               data = .tr, cluster = ~person_id,
                               notes = FALSE, warn = FALSE), silent = TRUE)
    if (!inherits(.m3c1, "try-error"))
      report("T3c_level_mother", "mother, share contributing among trainees",
             .m3c1, "mother_ever", "pp", BM_PROP * .base_fee,
             BM_PROP * .base_fee_f, status = "descriptive (post-hoc)")
    else cat("  [skip] T3c_level_mother: fit failed.\n")
  }

  # ---- T3c_prebirth and its confirmation-half twin -------------------
  # WOMEN ONLY, and mothers restricted to k < 0.
  .pre <- .tr %>%
    dplyr::filter(female == 1,
                  treated == 0 | (treated == 1 & !is.na(k) & k < 0))
  if (nrow(.pre) >= 500 && dplyr::n_distinct(.pre$mother_ever) > 1) {
    .m3c2 <- try(fixest::feols(training_self_funded ~ mother_ever | wave,
                               data = .pre, cluster = ~person_id,
                               notes = FALSE, warn = FALSE), silent = TRUE)
    if (!inherits(.m3c2, "try-error"))
      report("T3c_prebirth", "mothers-to-be vs never-mothers, PRE-BIRTH only",
             .m3c2, "mother_ever", "pp", BM_PROP * .base_fee,
             BM_PROP * .base_fee_f, status = "descriptive (post-hoc)")
    else cat("  [skip] T3c_prebirth: fit failed.\n")

    # The same hash RUN_FIGURES_EDA.R uses, reproduced rather than
    # imported so this file stays standalone. Persons, not person-waves,
    # so a person's pre- and post-birth records never straddle the halves.
    .h <- vapply(as.character(.pre$person_id), function(x)
      sum(utf8ToInt(x) * seq_along(utf8ToInt(x))) %% 2L, integer(1))
    .conf <- .pre[.h == 1L, , drop = FALSE]
    cat(sprintf("  Confirmation half holds %s of %s pre-birth trainee waves.\n",
                format(nrow(.conf), big.mark = ","),
                format(nrow(.pre), big.mark = ",")))
    if (nrow(.conf) >= 300 && dplyr::n_distinct(.conf$mother_ever) > 1) {
      .m3c2b <- try(fixest::feols(training_self_funded ~ mother_ever | wave,
                                  data = .conf, cluster = ~person_id,
                                  notes = FALSE, warn = FALSE), silent = TRUE)
      if (!inherits(.m3c2b, "try-error")) {
        .se_pre_conf <- report("T3c_prebirth_conf",
               "PRE-BIRTH, CONFIRMATION HALF",
               .m3c2b, "mother_ever", "pp", BM_PROP * .base_fee,
               BM_PROP * .base_fee_f, status = "confirmation (discovery-derived)")
        cat("  This is the only row in T3c estimated on data that did not\n")
        cat("  produce the specification. If the pre-birth gap is here, the\n")
        cat("  fee difference precedes motherhood and the paper says so.\n")
      }
    } else cat("  [skip] T3c_prebirth_conf: confirmation half too thin.\n")
    rm(.h, .conf)
  } else cat("  [skip] T3c_prebirth: too few pre-birth rows.\n")

  # ---- T3c_level_z_mother: no conditional denominator ----------------
  .dz <- .fe_d %>% dplyr::filter(!is.na(training_self_funded_z))
  if (nrow(.dz) >= 500 && dplyr::n_distinct(.dz$training_self_funded_z) > 1) {
    .m3c3 <- try(fixest::feols(training_self_funded_z ~ mother_ever | wave,
                               data = .dz, cluster = ~person_id,
                               notes = FALSE, warn = FALSE), silent = TRUE)
    if (!inherits(.m3c3, "try-error"))
      report("T3c_level_z_mother", "mother, gated fee column over the employed",
             .m3c3, "mother_ever", "pp", BM_PROP * .base_fee_z,
             BM_PROP * .base_fee_z_f, status = "descriptive (post-hoc)")
    else cat("  [skip] T3c_level_z_mother: fit failed.\n")
  }

  # ---- T3c_dynamic_mde: the power statement, and nothing else --------
  # THE POINT ESTIMATE IS NOT A RESULT AND MUST NOT BE QUOTED. The ledger
  # has no estimate column, so the written record is safe by
  # construction; the console is not, because the master unblinds.
  if (nrow(.dz) >= 500 && dplyr::n_distinct(.dz$training_self_funded_z) > 1) {
    .m3c4 <- try(fixest::feols(
      stats::as.formula(paste0("training_self_funded_z ~ post + post_f | ",
                               fe_block())),
      data = .dz, cluster = ~person_id, notes = FALSE, warn = FALSE),
      silent = TRUE)
    if (!inherits(.m3c4, "try-error")) {
      .se3c <- report("T3c_dynamic_mde", "birth-wave contrast, POWER ONLY",
                      .m3c4, "post_f", "pp", BM_PROP * .base_fee_z,
                      BM_PROP * .base_fee_z_f,
                      status = "diagnostic (power only)")
      cat("  READ THE MDE, NOT THE COEFFICIENT. The loader's raw\n")
      cat("  pre-against-post difference on this margin returned |t| 0.98\n")
      cat("  with k = 0 excluded, so this design was specified already\n")
      cat("  knowing its answer and the coefficient carries no evidential\n")
      cat("  weight. Quote the MDE and the level rows; not this number.\n")
      if (!is.null(.se3c) && is.finite(.se3c) && is.finite(.base_fee_z_f))
        note(sprintf(paste("T3c: the fee dynamic has MDE %.4f against mothers'",
                           "gated base of %.4f. The level difference is",
                           "PRE-BIRTH; the birth-wave response is unmeasurable,",
                           "not absent."), mde(.se3c), .base_fee_z_f))
      rm(.se3c)
    } else cat("  [skip] T3c_dynamic_mde: fit failed.\n")
  }

  # WHAT THIS BLOCK MAY CONCLUDE, stated against what the run produced rather
  # than asserted in advance.
  cat("\n  WHAT T3c LICENSES. The LEVEL rows above are descriptive and stand\n")
  cat("  on their own: they say how often each group meets a training fee.\n")
  cat("  Whether that difference PRECEDES the first birth is T3c_prebirth's\n")
  cat("  question, and under BLIND its coefficient is sealed, so this log\n")
  cat("  cannot answer it and does not pretend to. Read the coefficient\n")
  cat("  after unblinding, against the MDE printed beside it.\n")

  # AND SAY WHETHER THE CONFIRMATION ROW COULD HAVE ANSWERED IT. It is the
  # only row estimated on data that did not produce the specification,
  # which is the whole reason it exists, and a row that cannot resolve an
  # effect the size of the one already observed confirms nothing either
  # way. Better read off the log than discovered later.
  if (exists(".se_pre_conf") && !is.null(.se_pre_conf) &&
      is.finite(.se_pre_conf)) {
    .obs_gap <- abs(.base_fee_f - .base_fee)
    cat(sprintf(paste0("\n  T3c_prebirth_conf has MDE %.4f; the observed ",
                       "mother-minus-pooled level\n  gap among trainees is ",
                       "%.4f.\n"), mde(.se_pre_conf), .obs_gap))
    if (mde(.se_pre_conf) > .obs_gap) {
      cat("  THE CONFIRMATION ROW IS UNDERPOWERED FOR ITS OWN PURPOSE: it\n")
      cat("  cannot detect a gap the size of the one the level rows report,\n")
      cat("  so it can neither confirm nor refute the discovery-derived\n")
      cat("  contrast. Report it as a bound and do not read a null off it.\n")
      note(sprintf(paste("T3c: prebirth_conf MDE %.4f exceeds the observed",
                         "level gap %.4f, so the confirmation half cannot",
                         "settle the pre-birth question. Report the bound."),
                   mde(.se_pre_conf), .obs_gap))
    }
    rm(.obs_gap)
  }
  cat("\n  WHAT T3c DOES NOT LICENSE, whatever the coefficients show: reading\n")
  cat("  the fee margin as a second channel alongside the time margin. The\n")
  cat("  two are measured on different populations and the triple\n")
  cat("  difference contrasts neither of them against this item.\n")
  rm(.fe_d, .tr, .pre, .dz, .base_fee, .base_fee_f, .base_fee_z,
     .base_fee_z_f, .fee_min_cell)
  if (exists(".se_pre_conf")) rm(.se_pre_conf)
  if (exists(".b")) rm(.b)
} else if (exists("ev")) {
  cat("\n  [skip] T3c: the fee columns are not on this frame.\n")
  cat(sprintf("  Missing: %s\n",
              paste(setdiff(.fee_need, names(ev)), collapse = ", ")))
  cat("  training_self_funded has been derived since v18; its gated twin\n")
  cat("  training_self_funded_z arrives at loader v21.43. A panel built\n")
  cat("  earlier carries the ungated column alone, and the ungated column\n")
  cat("  conditions on the outcome, so the level rows would answer a\n")
  cat("  composition question while appearing to answer a level one.\n")
  cat(sprintf("  This panel's build_tag: %s. Rebuild on v21.43 or later.\n",
              tryCatch(attr(panel, "build_tag"), error = function(e) "unknown")))
}
rm(.fee_need)
if (exists(".hz_lo")) rm(.hz_lo, .hz_hi)


source("03_finish.R")
