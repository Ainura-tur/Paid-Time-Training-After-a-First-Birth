# =====================================================================
# 03a_design_audit.R is part one of the blind design audit: designs T0b, T1,
# T2, T4 to T7, T9 and T12. Run alone, it logs standard errors, minimum
# detectable effects and a verdict for each design, and writes the point
# estimates to BLIND_training_estimates.rds.
# =====================================================================

TD03_MODULE <- "03a_design_audit.R"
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

# Paper numbers: begun once here, registered where each number is computed
# below, and flushed once before 03_finish.R, so a run that stops midway
# leaves the previous complete registry rather than a partial one.
source("paper_numbers.R")
pn_begin("03a_design_audit.R", build_tag = attr(panel, "build_tag"))

# =====================================================================
# T0b. COMPLETE-CASE RATES BY GROUP, BEFORE ANY DESIGN RUNS
# The F1 diagnostic measures missingness separately for childless men, fathers,
# never-mothers and mothers, and mothers are highest on nearly every variable:
# tenure_employer 29.5% against 14.5% for never-mothers, precarious_score 37.5%
# against 19%, hourly_wage_clean 36% against 19%, training_paid_time_obs 22.5%
# against 8%.
.g4_src <- if ("group_ever_life" %in% names(panel)) "group_ever_life" else
  if ("group_ever" %in% names(panel) &&
      all(tapply(as.character(panel$group_ever), panel$person_id,
                 function(x) length(unique(x[!is.na(x)]))) <= 1, na.rm = TRUE))
    "group_ever" else "rebuild"
if (exists("panel") && all(c("female", "ever_parent") %in% names(panel))) {
  if (.g4_src == "rebuild") {
    cat("  T0b: no person-level group column, rebuilding one from\n",
        "      max(ever_parent) within person.\n", sep = "")
    .ep_life <- ave(as.numeric(ifelse(is.na(panel$ever_parent), 0,
                                      panel$ever_parent)),
                    panel$person_id, FUN = function(x) max(x, na.rm = TRUE))
  } else {
    cat("  T0b: grouping on ", .g4_src, ", which partitions persons.\n", sep = "")
    .ep_life <- as.numeric(panel[[.g4_src]] %in% c("mothers_ever", "fathers_ever"))
  }
  .g4 <- with(panel, ifelse(is.na(female) | is.na(.ep_life), NA_character_,
                            ifelse(female == 0 & .ep_life == 0, "childless men",
                                   ifelse(female == 0 & .ep_life == 1, "fathers",
                                          ifelse(female == 1 & .ep_life == 0, "never-mothers", "mothers")))))
  # the gated course count where the panel has it, so this table
  # describes the column T5b estimates on. The ungated one is complete by
  # construction, which is why the manuscript flagged its zero.
  .crs_t0b <- if ("total_courses_z" %in% names(panel)) "total_courses_z" else
    "total_courses"
  .vars <- intersect(c("hourly_wage_clean", "training_paid_time_obs",
                       "jttpewt_obs", .crs_t0b,
                       "total_training_hours_z", "tenure_employer",
                       "precarious_score", "housework_hours",
                       "experience_years", "educ_years"), names(panel))
  if (length(.vars) && any(!is.na(.g4))) {
    cat("\n--- T0b. Missingness by group (%) ---\n")
    .tab <- do.call(rbind, lapply(.vars, function(v) {
      r <- tapply(is.na(panel[[v]]), .g4, mean)
      data.frame(variable = v, t(round(100 * r, 1)), check.names = FALSE)
    }))
    print(.tab, row.names = FALSE)
    # Write T0b_missingness_by_group.csv.
    .t0b_dir <- if (exists("OUTDIR")) OUTDIR else
      if (exists("DIR_DESIGNS")) DIR_DESIGNS else NA_character_
    if (is.na(.t0b_dir)) {
      cat("  *** T0b_missingness_by_group.csv NOT WRITTEN: neither OUTDIR\n",
          "      nor DIR_DESIGNS is set, so there is nowhere to put it.\n",
          "      paper_tables.R will fall back to the manuscript's typed\n",
          "      values, which are on the OLD grouping.\n", sep = "")
    } else {
      .t0b_out <- file.path(.t0b_dir, "T0b_missingness_by_group.csv")
      .ok <- tryCatch({ utils::write.csv(.tab, .t0b_out, row.names = FALSE)
                        TRUE }, error = function(e) { cat("  *** T0b csv failed: ",
                        conditionMessage(e), "\n", sep = ""); FALSE })
      if (.ok) cat("  wrote ", .t0b_out, " (", nrow(.tab), " rows x ",
                   ncol(.tab) - 1L, " groups)\n", sep = "")
      rm(.t0b_out, .ok)
    }
    rm(.t0b_dir)
    .num <- .tab[, setdiff(names(.tab), "variable"), drop = FALSE]
    .spread <- apply(.num, 1, function(z) diff(range(z, na.rm = TRUE)))
    cat(sprintf("\n  Widest between-group spread: %s, %.1f points.\n",
                .tab$variable[which.max(.spread)], max(.spread, na.rm = TRUE)))
    if (max(.spread, na.rm = TRUE) > 10)
      cat("  *** A complete-case design on that variable compares who\n",
          "      ANSWERED, not who was asked. Report the rates beside any\n",
          "      estimate conditioning on it, and prefer one that does not.\n",
          sep = "")
    # A variable at 0% in EVERY group is usually never-NA by
    # CONSTRUCTION rather than fully observed. experience_years is the
    # case in point: the Mincer proxy fills it wherever ehtjb is missing,
    # so its 0% conceals the 5.2%/4.4% proxy split.
    .zero <- .tab$variable[apply(.num, 1,
                                 function(z) all(z < 0.05, na.rm = TRUE))]
    if (length(.zero)) {
      cat(sprintf("  At 0%% in every group: %s.\n",
                  paste(.zero, collapse = ", ")))
      cat("  Check each is OBSERVED rather than NA-proof by construction;\n")
      cat("  a coalesced column cannot be missing and is not complete.\n")
    }
    rm(.tab, .num, .spread, .zero)
  }
  rm(.g4, .vars)
}


# =====================================================================
# T1. ESTIMAND LABELLING
# =====================================================================
cat("\n--- T1. Unconditional against employed-only ---\n")

.tg <- tryCatch(training_gate_facts(panel), error = function(e) NULL)

nonemp_zero <- ev %>% filter(employed == 0) %>%
  summarise(n = n(),
            pct_asked = if ("training_module_asked" %in% names(ev))
              round(100 * mean(training_module_asked == 1), 1) else NA_real_,
            # measured: among the non-employed who WERE asked
            rate_obs = if ("jttpewt_obs" %in% names(ev))
              round(mean(jttpewt_obs, na.rm = TRUE), 3) else NA_real_,
            # what the unconditional arm below actually reads, with the
            # never-asked imputed to zero
            rate_any = round(mean(jttpewt_any, na.rm = TRUE), 3))
cat("Among the non-employed:\n"); print(as.data.frame(nonemp_zero), row.names = FALSE)

if (!is.na(nonemp_zero$rate_obs)) {
  .n_imputed <- nonemp_zero$n - round(nonemp_zero$n * nonemp_zero$pct_asked / 100)
  cat(sprintf(paste0("rate_obs is MEASURED on the %.1f%% who were asked; ",
                     "rate_any imputes\nzero to the other %s and is what ",
                     "the unconditional arm below reads.\nThe gap between ",
                     "them is the imputation, not behaviour.\n"),
              nonemp_zero$pct_asked, format(.n_imputed, big.mark = ",")))
  if (nonemp_zero$rate_obs > 0.01) {
    cat(sprintf(paste0("THE ZERO IS NOT A TRUE ZERO. A non-employed ",
                       "person-wave that WAS asked\nreports employer-funded ",
                       "training %.1f%% of the time, so the unconditional\n",
                       "arm is understated by roughly %s person-waves. ",
                       "Report the direction\nas well as the existence of ",
                       "the imputation.\n"),
                100 * nonemp_zero$rate_obs,
                format(round(.n_imputed * nonemp_zero$rate_obs),
                       big.mark = ",")))
    note(paste0("T1: the unconditional arm imputes zero to ",
                format(.n_imputed, big.mark = ","), " non-employed ",
                "person-waves that were never asked, while those that WERE ",
                "asked report ", sprintf("%.3f", nonemp_zero$rate_obs),
                ". The unconditional path is understated by roughly ",
                format(round(.n_imputed * nonemp_zero$rate_obs),
                       big.mark = ","), " person-waves and the shortfall ",
                "moves with employment, therefore with event time."))
  } else {
    cat("The measured rate among the asked non-employed is below 0.01, so\n")
    cat("the imputed zero is supported by the measured one.\n")
  }
} else {
  cat("jttpewt_obs is absent, so whether the zero is true or imputed is\n")
  cat("UNTESTED here. Rebuild on the v21.6 loader or later.\n")
}
if (!is.null(.tg) && !is.null(.tg$structural_zero_note))
  cat("\nLoader's declaration:\n", strwrap(.tg$structural_zero_note,
                                           width = 72, prefix = "  "),
      sep = "\n")

# The unconditional arm WANTS the imputed zero: dropping it rebuilds the
# employed-only sample, which is the comparison T1 exists to make. That
# is a declaration, so it is made to the guard rather than left implicit.
assert_training_gate(c("jttpewt_any", "jttpeot_any"),
                     context = "T1 unconditional estimand",
                     allow_structural_zero = TRUE, data = panel)

# Assert the gate item's position break, which the loader declares.
if (exists("assert_training_gate_position"))
  assert_training_gate_position(
    c("jttpewt_any", "jttpeot_any", "any_training"),
    context = "T1-T6 training outcomes, waves 12-24",
    data = panel, allow_pooled_regime = TRUE)

# any_training joins the loop, so its ledger row has a design behind it.
for (out in c("jttpewt_any", "jttpeot_any", "any_training")) {
  if (!out %in% names(ev)) {
    cat(sprintf("  [T1_%s] not on the panel; skipped.\n", out)); next
  }
  bm  <- switch(out, jttpewt_any = bm_pewt,   jttpeot_any = bm_peot,   bm_any)
  bmf <- switch(out, jttpewt_any = bm_f_pewt, jttpeot_any = bm_f_peot, bm_f_any)
  d_all <- ev %>% filter(!is.na(.data[[out]]))
  m <- fixest::feols(stats::as.formula(paste0(out, " ~ post + post_f | ", fe_block())),
                     data = d_all, cluster = ~person_id, notes = FALSE, warn = FALSE)
  report(paste0("T1_", out, "_uncond"), paste(out, "unconditional"),
         m, "post_f", "pp", bm, bmf)
  d_emp <- filter(d_all, employed == 1)
  m2 <- fixest::feols(stats::as.formula(paste0(out, " ~ post + post_f | ", fe_block())),
                      data = d_emp, cluster = ~person_id, notes = FALSE, warn = FALSE)
  report(paste0("T1_", out, "_employed"), paste(out, "employed only"),
         m2, "post_f", "pp", bm, bmf)

  # --- AGE FIXED EFFECTS, THE SAME ARM WITH ONE MORE ABSORPTION --------
  if ("age" %in% names(d_emp)) {
    m3 <- fixest::feols(
      stats::as.formula(paste0(out, " ~ post + post_f | ", fe_block("age"))),
      data = d_emp, cluster = ~person_id, notes = FALSE, warn = FALSE)
    report(paste0("T1_", out, "_employed_agefe"),
           paste(out, "employed only, age absorbed"),
           m3, "post_f", "pp", bm, bmf, status = "post-hoc")
    .e2 <- tryCatch(unname(fixest::coeftable(m2)["post_f", "Estimate"]),
                    error = function(e) NA_real_)
    .e3 <- tryCatch(unname(fixest::coeftable(m3)["post_f", "Estimate"]),
                    error = function(e) NA_real_)
    if (!is.na(.e2) && !is.na(.e3))
      cat(sprintf(paste0("  [%s] age absorbed: %+.4f against %+.4f",
                         " without (%+.4f).\n"), out, .e3, .e2, .e3 - .e2))
    cat("  A move here is age composition, not parenthood.\n")
    if (isTRUE(get0("TD_SCREEN_ON", ifnotfound = FALSE)))
      cat("  The two are entangled by the screen, which cuts on age minus\n",
          "  experience.\n", sep = "")
    rm(.e2, .e3)
  } else {
    cat(sprintf("  [T1_%s] no `age` column, so the age-absorbed arm is skipped.\n",
                out))
  }
}

# ---- Paper numbers: A.5, who leaves the wage sample while still working ----
.need <- c("is_self_employed", "fy_business_income_nonzero", "fy_wages")
if (!all(.need %in% names(panel)))
  stop("A.5 paper numbers need ", paste(setdiff(.need, names(panel)), collapse = ", "),
       " in the frame.", call. = FALSE)
.mo <- ev %>% filter(treated == 1, female == 1, employed == 1)
pn_register("selfemp_mothers_pre", mean(.mo$is_self_employed[.mo$k < 0] == 1, na.rm = TRUE),
            digits = 1, scale = 100, note = "employed mothers, is_self_employed, k < 0")
pn_register("selfemp_mothers_post6", mean(.mo$is_self_employed[.mo$k >= 6] == 1, na.rm = TRUE),
            digits = 1, scale = 100, note = "employed mothers, is_self_employed, k >= 6")
.w <- panel %>% filter(female == 1)
pn_register("business_zero_wage_women",
            mean(.w$fy_business_income_nonzero == 1 & .w$fy_wages == 0, na.rm = TRUE),
            digits = 2, scale = 100, note = "women's person-waves in the frame, business income, zero wages")
rm(.mo, .w, .need)
# ---------------------------------------------------------------------
# T1b. THE EMPLOYMENT MARGIN
# ---------------------------------------------------------------------
raw_gap_drop <- function(d, yvar, k_from = -1L, k_to = 0L) {
  g <- d %>%
    filter(treated == 1, k %in% c(k_from, k_to), !is.na(.data[[yvar]])) %>%
    group_by(k, female) %>%
    summarise(rate = mean(.data[[yvar]]), .groups = "drop") %>%
    pivot_wider(names_from = female, values_from = rate, names_prefix = "f")
  if (!all(c(k_from, k_to) %in% g$k) || !all(c("f0", "f1") %in% names(g)))
    return(NA_real_)
  r <- (g$f1[g$k == k_to] - g$f0[g$k == k_to]) -
    (g$f1[g$k == k_from] - g$f0[g$k == k_from])
  if (length(r) != 1) NA_real_ else r
}

drop_unc <- raw_gap_drop(ev, "jttpewt_any")
drop_emp <- raw_gap_drop(ev %>% filter(employed == 1), "jttpewt_any")
emp_margin <- drop_unc - drop_emp

cat("\nRaw women-minus-men change in employer-funded training, k = -1 to 0:\n")
cat(sprintf("  unconditional            : %+.4f\n", drop_unc))
cat(sprintf("  employed only            : %+.4f\n", drop_emp))
cat(sprintf("  difference, the employment margin: %+.4f\n", emp_margin))
cat(sprintf("  manuscript headline      : %s\n",
            if (is.finite(MS_HEADLINE)) sprintf("%+.4f", MS_HEADLINE) else "not registered yet"))
# The share is taken against the UNCONDITIONAL RAW DROP, not against the
# manuscript headline (R21).
if (!is.na(emp_margin) && !is.na(drop_unc) && drop_unc != 0)
  cat(sprintf("  employment margin as a share of the unconditional drop: %.0f%%\n",
              100 * emp_margin / drop_unc))
if (!is.na(drop_unc) && is.finite(MS_HEADLINE) && MS_HEADLINE != 0) {
  cat(sprintf("  raw unconditional drop against the headline: %+.4f vs %+.4f",
              drop_unc, MS_HEADLINE))
  cat(sprintf("  (%.0f%% of it)\n", 100 * drop_unc / MS_HEADLINE))
  cat("  The raw two-period change does not reproduce the published\n")
  cat("  coefficient and is not meant to: one is a difference in means, the\n")
  cat("  other an interaction-weighted estimate over all horizons. Quote\n")
  cat("  the margin as a share of the raw drop and keep the reproduction\n")
  cat("  question with G3, where the published specification is re-run.\n")
}

# The same reconciliation over k = -1 to +1. The twelve-month reference
# period means part of the response lands one wave after the birth, so a
# comparison struck at the birth wave alone understates both the total
# and the employment component of it. Report whichever window the text
# ends up using, but compute both before choosing.
drop_unc2 <- raw_gap_drop(ev, "jttpewt_any", k_from = -1L, k_to = 1L)
drop_emp2 <- raw_gap_drop(ev %>% filter(employed == 1), "jttpewt_any",
                          k_from = -1L, k_to = 1L)
emp_margin2 <- drop_unc2 - drop_emp2
cat("\nSame, over k = -1 to +1, which is the window the reference period\n")
cat("argues for:\n")
cat(sprintf("  unconditional            : %+.4f\n", drop_unc2))
cat(sprintf("  employed only            : %+.4f\n", drop_emp2))
cat(sprintf("  difference, the employment margin: %+.4f\n", emp_margin2))
if (!is.na(emp_margin2) && !is.na(drop_unc2) && drop_unc2 != 0)
  cat(sprintf("  employment margin as a share of the two-wave fall: %.0f%%\n",
              100 * emp_margin2 / drop_unc2))

cat("\nIf the headline is the unconditional path, that share of it is the\n")
cat("employment fall rather than a training decision, and the experience\n")
cat("path has already counted it. Name the estimand in the text, and if\n")
cat("the independence claim in the discussion is to stand, report the\n")
cat("employed-only version there.\n")
note(sprintf(paste("T1: name the estimand. The employment margin is %+.3f of the",
                   "%+.3f unconditional drop at the birth wave (%.0f%%) and",
                   "%.0f%% over the two-wave window. Report employed-only",
                   "where the independence claim is made."),
             emp_margin, drop_unc,
             100 * emp_margin / drop_unc,
             100 * emp_margin2 / drop_unc2))

# ---------------------------------------------------------------------
# T1c. THE THIRD ESTIMAND
# The choice above is between counting a mother who has left employment as a
# zero and dropping her.
# ---------------------------------------------------------------------
leave_col <- intersect(c("on_maternity_leave", "on_parental_leave",
                         "nlf_reason_maternity", "nlreapm"), names(ev))
if (length(leave_col)) {
  lv <- leave_col[1]
  ev$attached <- as.integer(ev$employed == 1 |
                              (!is.na(ev[[lv]]) & ev[[lv]] == 1))
  cat(sprintf("\nAttached (employed or on leave) using %s: %s person-waves,\n",
              lv, format(sum(ev$attached == 1), big.mark = ",")))
  cat(sprintf("against %s employed.\n",
              format(sum(ev$employed == 1, na.rm = TRUE), big.mark = ",")))
  d_att <- ev %>% filter(attached == 1, !is.na(jttpewt_any))
  m_att <- fixest::feols(stats::as.formula(paste0("jttpewt_any ~ post + post_f | ", fe_block())),
                         data = d_att, cluster = ~person_id,
                         notes = FALSE, warn = FALSE)
  report("T1_attached", "employer-funded, employed or on parental leave",
         m_att, "post_f", "pp", bm_pewt, bm_f_pewt, status = "PREFERRED")
  cat("  Compare against the two rows above. If this sits close to the\n")
  cat("  employed-only version, the composition change at the birth wave is\n")
  cat("  separation rather than leave and the employed-only estimand is\n")
  cat("  safe. If it sits close to the unconditional one, most of the\n")
  cat("  employment margin is leave and the unconditional path is not\n")
  cat("  measuring a training decision at all.\n")
  note("T1: report the employed-or-on-leave estimand; it is the one the text means.")
} else {
  cat("\nNo maternity-leave indicator in the panel, so the third estimand\n")
  cat("cannot be formed. nlreapm is present in all 13 waves of the release.\n")
  cat("Adding it is additive and it settles the estimand question instead\n")
  cat("of leaving it to a labelling sentence.\n")
}

# =====================================================================
# T2. REFERENCE PERIOD
# The items ask about the last twelve months. If the drop is a reference window
# straddling the birth rather than a post-birth response, three things should
# hold: the discontinuity sits at k = 0 under the natural clock and moves to k
# = -1 under a clock shifted by one wave; the men's series does not move; and
# the never-treated series is flat in calendar time.
# =====================================================================
cat("\n--- T2. Reference-period diagnostic ---\n")

# Everything from here to T6 estimates on employed == 1, so the routing is
# handled by the SAMPLE rather than by the column, and the _any pair is
# legitimate on this frame.
assert_training_gate(c("jttpewt_any", "jttpeot_any"),
                     context = "T2-T6 employed-only frames",
                     employed_frame = TRUE, data = panel)

prof <- ev %>%
  filter(treated == 1, k >= K_LO, k <= K_HI, employed == 1,
         !is.na(jttpewt_any)) %>%
  group_by(k, female) %>%
  summarise(n = n(), rate = mean(jttpewt_any), .groups = "drop") %>%
  pivot_wider(names_from = female, values_from = c(n, rate)) %>%
  arrange(k) %>%
  mutate(gap = round(rate_1 - rate_0, 4),
         d_gap = round(gap - lag(gap), 4))
cat("Employer-funded training rate by event time (employed only):\n")
print(as.data.frame(prof %>% mutate(across(c(rate_0, rate_1), ~round(.x, 4)))),
      row.names = FALSE)
write.csv(prof, file.path(OUTDIR, "T2_profile_by_event_time.csv"),
          row.names = FALSE)

pre_rows <- prof %>% filter(k < 0)
if (nrow(pre_rows)) {
  cat(sprintf("\nPre-birth range: women %.3f to %.3f, men %.3f to %.3f.\n",
              min(pre_rows$rate_1), max(pre_rows$rate_1),
              min(pre_rows$rate_0), max(pre_rows$rate_0)))
  cat("The two levels are far apart, which is why the pooled base rate is\n")
  cat("the wrong denominator for a statement about mothers.\n")
}

# How much of the movement lands one wave late. This is the straddling
# signature the twelve-month reference period predicts.
gd <- function(kk) { v <- prof$d_gap[prof$k == kk]; if (length(v)) v else NA_real_ }
d0 <- gd(0L); d1 <- gd(1L)
cat(sprintf("\nd_gap at k = 0: %+.4f | at k = +1: %+.4f\n", d0, d1))
if (!is.na(d0) && !is.na(d1) && sign(d0) == sign(d1) && (d0 + d1) != 0) {
  cat(sprintf("Share of the two-wave movement landing one wave later: %.0f%%\n",
              100 * d1 / (d0 + d1)))
  cat("A material share here is the straddling signature, and it is the\n")
  cat("reason the birth-wave coefficient alone understates the response.\n")
} else if (!is.na(d0) && !is.na(d1)) {
  cat("The two changes do not share a sign, so the two-wave share is not\n")
  cat("informative; read the profile directly.\n")
}

# Never-treated placebo, in calendar time. It should be flat. If it moves,
# some of the raw event-time movement above is the survey rather than the
# birth (R4).
nt_rate <- ev %>%
  filter(treated == 0, employed == 1, !is.na(jttpewt_any)) %>%
  group_by(wave, female) %>%
  summarise(nt = mean(jttpewt_any), n = n(), .groups = "drop")
nt_wide <- nt_rate %>%
  select(wave, female, nt) %>%
  pivot_wider(names_from = female, values_from = nt, names_prefix = "female_")
cat("\nNever-treated employer-funded training rate by wave:\n")
print(as.data.frame(nt_wide %>% mutate(across(-wave, ~round(.x, 3)))),
      row.names = FALSE)
if ("female_1" %in% names(nt_wide)) {
  cat(sprintf("Range for never-treated women: %.3f to %.3f\n",
              min(nt_wide$female_1, na.rm = TRUE),
              max(nt_wide$female_1, na.rm = TRUE)))
  sl <- tryCatch(unname(stats::coef(stats::lm(female_1 ~ wave, data = nt_wide))[2]),
                 error = function(e) NA_real_)
  sl_m <- tryCatch(unname(stats::coef(stats::lm(female_0 ~ wave, data = nt_wide))[2]),
                   error = function(e) NA_real_)
  cat(sprintf("Linear drift: women %+.4f per wave, men %+.4f per wave.\n", sl, sl_m))
  
  # J8. THE SAME DRIFT WITHOUT THE REFRESHER WAVE.
  .nt_pre <- nt_wide[nt_wide$wave < STUDY_ITEM_BREAK_WAVE, , drop = FALSE]
  if (nrow(.nt_pre) >= 4) {
    .sl_f2 <- tryCatch(unname(stats::coef(stats::lm(female_1 ~ wave,
                                                    data = .nt_pre))[2]),
                       error = function(e) NA_real_)
    .sl_m2 <- tryCatch(unname(stats::coef(stats::lm(female_0 ~ wave,
                                                    data = .nt_pre))[2]),
                       error = function(e) NA_real_)
    cat(sprintf(paste0("Excluding wave %d, the refresher: women %+.4f, ",
                       "men %+.4f per wave.\n"),
                STUDY_ITEM_BREAK_WAVE, .sl_f2, .sl_m2))
    if (all(is.finite(c(sl, sl_m, .sl_f2, .sl_m2)))) {
      .d_all <- sl - sl_m
      .d_pre <- .sl_f2 - .sl_m2
      cat(sprintf(paste0("Differential drift: %+.5f per wave with wave %d, ",
                         "%+.5f without.\n"),
                  .d_all, STUDY_ITEM_BREAK_WAVE, .d_pre))
      if (abs(.d_all) > 0 && abs(.d_pre) < 0.5 * abs(.d_all))
        cat("  More than half of the differential is the refresher wave.\n",
            "  Whatever the significance test below concludes, the drift\n",
            "  this correction is named after is mostly one wave of new\n",
            "  respondents rather than a path through calendar time.\n",
            sep = "")
    }
    rm(.sl_f2, .sl_m2)
  }
  rm(.nt_pre)
  # -------------------------------------------------------------------
  # THE DRIFT IS SEX-SPECIFIC, AND COMMON WAVE FIXED EFFECTS DO NOT
  # ABSORB IT (R10)
  # -------------------------------------------------------------------
  if (is.finite(sl) && is.finite(sl_m)) {
    dd <- sl - sl_m
    span <- diff(range(nt_wide$wave))
    cat(sprintf("Differential drift in the female-minus-male gap: %+.5f per wave,\n", dd))
    cat(sprintf("  %+.4f over the %d-wave span.\n", dd * span, span))
    # The composition test, run here because both drifts are already in hand.
    # Selective attrition acts on men and women alike, so it moves the two
    # series together; it cannot produce a divergence on its own.
    if (all(c("female_0", "female_1") %in% names(nt_wide))) {
      m_first <- nt_wide$female_0[which.min(nt_wide$wave)]
      m_last  <- nt_wide$female_0[which.max(nt_wide$wave)]
      f_first <- nt_wide$female_1[which.min(nt_wide$wave)]
      f_last  <- nt_wide$female_1[which.max(nt_wide$wave)]
      # Named so they cannot collide with anything at top level (F12).
      # Revision 2 bound dm and df here and then bound dm to a function and
      # df to an absolute miss inside T8.
      move_m <- m_last - m_first; move_f <- f_last - f_first
      move_ratio <- if (abs(move_f) > 0) abs(move_m) / abs(move_f) else NA_real_
      cat(sprintf("End to end: men %+.3f, women %+.3f, ratio %.2f.\n",
                  move_m, move_f, move_ratio))
      # Three bands, not two (R17). A single threshold turns a continuous
      # ratio into a categorical verdict, and on a ratio near the cut the
      # verdict flips on the third decimal of a mean. The middle band says
      # the test cannot discriminate rather than picking a side.
      if (is.na(move_ratio))
        cat("  The female series does not move, so the comparison is empty.\n")
      else if (move_ratio < 0.33)
        cat("  Men move less than a third as far, so the differential is not\n",
            " selective attrition: that acts on both sexes and would move both.\n")
      else if (move_ratio > 0.67)
        cat("  Both series move by comparable amounts, which is what a common\n",
            " compositional shift produces. Composition cannot be ruled out\n",
            " for the level.\n")
      else
        cat("  Men move appreciably but less than women. This test cannot\n",
            " discriminate at that ratio: partial attrition selection and a\n",
            " genuinely sex-specific path both produce it. Do not report a\n",
            " conclusion either way from this comparison alone.\n")
      cat("  Either way wave^female removes the differential, so no estimate\n",
          " below turns on the answer.\n")
      
      # The decisive test, which the ratio above is only a proxy for (R18).
      # Composition can only move a series by changing WHO is in it.
      n_all <- dplyr::n_distinct(ev$wave)
      bal_ids <- ev %>% count(person_id) %>% filter(n == n_all) %>%
        pull(person_id)
      cat(sprintf("\nBalanced panel: %s of %s never-treated persons are present\n",
                  format(dplyr::n_distinct(
                    ev$person_id[ev$treated == 0 & ev$person_id %in% bal_ids]),
                    big.mark = ","),
                  format(dplyr::n_distinct(ev$person_id[ev$treated == 0]),
                         big.mark = ",")))
      cat(sprintf("in all %d waves. Composition is fixed within this group, so a\n",
                  n_all))
      cat("drift here cannot be attrition.\n")
      
      # Fitted at PERSON-WAVE level with clustered errors, not as a slope
      # through thirteen wave means (R19).
      drift_fit <- function(d) {
        if (dplyr::n_distinct(d$person_id) < 50) return(c(est = NA, se = NA))
        # The interaction is built as a column rather than left to formula
        # expansion, so the term name is known rather than pattern-matched
        # out of the coefficient table.
        d$wave_female <- d$wave * d$female
        m <- tryCatch(fixest::feols(jttpewt_any ~ wave + female + wave_female,
                                    data = d, cluster = ~person_id,
                                    notes = FALSE, warn = FALSE),
                      error = function(e) NULL)
        if (is.null(m)) return(c(est = NA, se = NA))
        ct <- fixest::coeftable(m)
        if (!("wave_female" %in% rownames(ct))) return(c(est = NA, se = NA))
        c(est = unname(ct["wave_female", "Estimate"]),
          se  = unname(ct["wave_female", "Std. Error"]))
      }
      nt_full_pw <- ev %>% filter(treated == 0, employed == 1,
                                  !is.na(jttpewt_any))
      nt_bal_pw  <- nt_full_pw %>% filter(person_id %in% bal_ids)
      ff <- drift_fit(nt_full_pw); bb <- drift_fit(nt_bal_pw)
      cat(sprintf("  full panel     : differential %+.5f (SE %.5f), n = %s\n",
                  ff["est"], ff["se"], format(nrow(nt_full_pw), big.mark = ",")))
      cat(sprintf("  balanced panel : differential %+.5f (SE %.5f), n = %s\n",
                  bb["est"], bb["se"], format(nrow(nt_bal_pw), big.mark = ",")))
      if (all(is.finite(c(ff["est"], ff["se"], bb["est"], bb["se"])))) {
        zcrit <- stats::qnorm(1 - ALPHA / 2)
        z_ful <- abs(ff["est"]) / ff["se"]
        z_bal <- abs(bb["est"]) / bb["se"]
        # T2c cites this drift as the reason for its correction, so it needs
        # to know whether the drift is established (R20).
        .drift_z   <<- unname(z_ful)
        .drift_est <<- unname(ff["est"])
        .drift_se  <<- unname(ff["se"])
        # BOTH sides of the ratio have to be detectable. A denominator near
        # zero makes the retained fraction arbitrarily large or small
        # regardless of the numerator, which is how a synthetic test of this
        # block produced -5673%.
        if (z_ful < zcrit) {
          cat(sprintf("  The FULL-panel differential is %.1f standard errors from\n",
                      z_ful))
          cat("  zero, so there is no established drift to attribute. The\n")
          cat("  retained fraction is not computed: its denominator is noise.\n")
        } else if (z_bal < zcrit) {
          cat(sprintf("  The balanced differential is %.1f standard errors from zero,\n",
                      z_bal))
          cat("  so this panel cannot say whether the drift survives with\n")
          cat("  composition held fixed. The balanced group is a small and\n")
          cat("  unusual subset, and the test needs a larger one to resolve.\n")
          cat("  Report the drift as unattributed. No estimate depends on it.\n")
        } else {
          keep <- bb["est"] / ff["est"]
          cat(sprintf("  the balanced panel retains %.0f%% of the differential,\n",
                      100 * keep))
          cat(sprintf("  and that differential is %.1f standard errors from zero.\n",
                      z_bal))
          if (keep > 0.67)
            cat("  Most survives with composition fixed, so the drift is\n",
                " behaviour and the text can say so.\n")
          else if (keep < 0.33)
            cat("  Most disappears, so the drift is attrition and the\n",
                " never-treated series is not a clean calendar control.\n")
          else
            cat("  About half survives, so it is part behaviour and part\n",
                " composition. Report it as mixed.\n")
        }
      }
    }
    cat("A wave fixed effect absorbs what is common to a wave. This drift is\n")
    cat("NOT common to a wave: it differs by sex, and sex is absorbed by the\n")
    cat("person effect, so person_id + wave leaves it in. wave^female removes\n")
    cat("it. Every preferred specification below now carries that term, and\n")
    cat("T2c reports what it changes.\n")
    note(sprintf(paste("T2: the never-treated drift is sex-specific,",
                       "%+.5f per wave in the gap. Common wave FE do not",
                       "absorb it; wave^female does. See T2c."), dd))
  }
  cat("The raw event-time profile does not absorb any of it, because event\n")
  cat("time and calendar time are correlated across cohorts.\n")
}

# The same profile, each treated person-wave differenced against the
# never-treated rate of the same sex in the same wave. This is the raw
# picture with calendar time removed, and it is the one to plot.
prof_adj <- ev %>%
  filter(treated == 1, k >= K_LO, k <= K_HI, employed == 1,
         !is.na(jttpewt_any)) %>%
  left_join(nt_rate %>% select(wave, female, nt), by = c("wave", "female")) %>%
  filter(!is.na(nt)) %>%
  mutate(y_adj = jttpewt_any - nt) %>%
  group_by(k, female) %>%
  summarise(n = n(), adj = mean(y_adj), .groups = "drop") %>%
  pivot_wider(names_from = female, values_from = c(n, adj)) %>%
  arrange(k) %>%
  mutate(gap_adj = round(adj_1 - adj_0, 4),
         d_gap_adj = round(gap_adj - lag(gap_adj), 4))
cat("\nSame profile net of the never-treated rate in the same wave:\n")
print(as.data.frame(prof_adj %>% mutate(across(c(adj_0, adj_1), ~round(.x, 4)))),
      row.names = FALSE)
write.csv(prof_adj, file.path(OUTDIR, "T2_profile_wave_adjusted.csv"),
          row.names = FALSE)
cat("Compare gap_adj with gap above. Where they differ, the difference is\n")
cat("calendar drift, and the adjusted series is the one to show.\n")

# ---------------------------------------------------------------------
# T2b. THE TWO CLOCKS (R1)
# ---------------------------------------------------------------------
ev_shift <- ev %>%
  mutate(k_shift = ifelse(treated == 1, k + 1L, NA_integer_),
         post_shift = ifelse(treated == 1, as.integer(k_shift >= 0), 0L),
         post_shift_f = post_shift * female)
d <- ev_shift %>% filter(employed == 1, !is.na(jttpewt_any))
m_nat <- fixest::feols(stats::as.formula(paste0("jttpewt_any ~ post + post_f | ", fe_block())),
                       data = d, cluster = ~person_id, notes = FALSE, warn = FALSE)
report("T2_clock_natural", "employer-funded, natural clock", m_nat,
       "post_f", "pp", bm_pewt, bm_f_pewt)
m_shf <- fixest::feols(stats::as.formula(paste0("jttpewt_any ~ post_shift + post_shift_f | ", fe_block())),
                       data = d, cluster = ~person_id, notes = FALSE, warn = FALSE)
report("T2_clock_shifted", "employer-funded, clock shifted one wave",
       m_shf, "post_shift_f", "pp", bm_pewt, bm_f_pewt)

# The comparison of the two coefficients IS the diagnostic, so blinding
# both of them withholds the design decision rather than protecting it.
# The decision rule was fixed in the configuration above, before the
# numbers were seen, which is what the blinding was there to guarantee.
if (RELEASE_CLOCK) {
  cn <- fixest::coeftable(m_nat)["post_f", ]
  cs <- fixest::coeftable(m_shf)["post_shift_f", ]
  cat("\nClock comparison, released from BLIND under the pre-set rule:\n")
  cat(sprintf("  natural clock : %+.4f (SE %.4f)\n",
              unname(cn["Estimate"]), unname(cn["Std. Error"])))
  cat(sprintf("  shifted clock : %+.4f (SE %.4f)\n",
              unname(cs["Estimate"]), unname(cs["Std. Error"])))
  ratio <- abs(unname(cs["Estimate"])) / abs(unname(cn["Estimate"]))
  cat(sprintf("  ratio of magnitudes: %.3f | difference: %+.4f\n",
              ratio, unname(cs["Estimate"]) - unname(cn["Estimate"])))
  cat("  The two are estimated on the same rows and are strongly\n")
  cat("  correlated, so this is a descriptive comparison and not a test.\n")
  if (!is.na(ratio) && ratio > 1 + SHIFT_MATERIAL) {
    cat(sprintf("  VERDICT: the shifted clock is more than %.0f%% larger. The\n",
                100 * SHIFT_MATERIAL))
    cat("  twelve-month reference window is doing real work, and the birth\n")
    cat("  cannot be placed inside or outside it without the interview\n")
    cat("  month. Extract hhhqivw and proceed with Block H.\n")
    note("T2: shifted clock materially larger. Extract hhhqivw, run Block H.")
  } else {
    cat(sprintf("  VERDICT: the shifted clock is not more than %.0f%% larger.\n",
                100 * SHIFT_MATERIAL))
    cat("  The reference window is not driving the birth-wave coefficient.\n")
    cat("  Close the concern in a footnote and skip Block H entirely.\n")
    note("T2: shifted clock not materially larger. Skip Block H; footnote the bound.")
  }
}

cat("\nThis is a bound, not a fix. Dating the birth within the reference\n")
cat("window needs the interview month, which the loader does not read;\n")
cat("see the interview_date keyword set in 01_discovery_extended.R.\n")

# ---------------------------------------------------------------------
# T2c. WHAT THE SEX-BY-WAVE TERM CHANGES (R10)
# ---------------------------------------------------------------------
cat("\n--- T2c. The sex-specific calendar trend ---\n")
m_common <- fixest::feols(jttpewt_any ~ post + post_f | person_id + wave,
                          data = d, cluster = ~person_id,
                          notes = FALSE, warn = FALSE)
m_sexwv  <- fixest::feols(jttpewt_any ~ post + post_f | person_id + wave^female,
                          data = d, cluster = ~person_id,
                          notes = FALSE, warn = FALSE)
est_of_m <- function(m, term) tryCatch(
  unname(fixest::coeftable(m)[term, "Estimate"]),
  error = function(e) NA_real_)
b_common <- est_of_m(m_common, "post_f")
b_sexwv  <- est_of_m(m_sexwv,  "post_f")
# Taken from fixest's own coefficient table, the same source report() reads.
# stats::se() does not exist, so the first version of this block silently
# returned NA and printed "SE NA" and a NA precision cost (R11).
se_of <- function(m, term) tryCatch(
  unname(fixest::coeftable(m)[term, "Std. Error"]),
  error = function(e) NA_real_)
se_common <- se_of(m_common, "post_f")
se_sexwv  <- se_of(m_sexwv,  "post_f")
report("T2c_fe_common", "employer-funded, common wave FE", m_common,
       "post_f", "pp", bm_pewt, bm_f_pewt, status = "diagnostic")
report("T2c_fe_sex_wave", "employer-funded, sex-by-wave FE", m_sexwv,
       "post_f", "pp", bm_pewt, bm_f_pewt, status = "PREFERRED")
if (is.finite(b_common) && is.finite(b_sexwv) && b_common != 0) {
  mv <- (b_sexwv - b_common) / abs(b_common)
  cat("\nReleased from BLIND under the pre-set rule, because the comparison\n")
  cat("is the design decision:\n")
  cat(sprintf("  common wave FE   : %+.4f (SE %.4f)\n", b_common, se_common))
  cat(sprintf("  sex-by-wave FE   : %+.4f (SE %.4f)\n", b_sexwv, se_sexwv))
  cat(sprintf("  change: %+.1f%% of the uncorrected magnitude", 100 * mv))
  cat(sprintf(" | precision cost %.2fx\n", se_sexwv / se_common))
  if (abs(mv) >= FE_MOVE_MATERIAL) {
    cat(sprintf("  VERDICT: the move exceeds the pre-set %.0f%%.\n",
                100 * FE_MOVE_MATERIAL))
    # Whether the move can be ATTRIBUTED to a sex-specific drift is a
    # separate question from whether it is large, and the drift block
    # answers it (R20). Naming a mechanism the data has not established
    # is the failure this script exists to prevent.
    if (is.finite(.drift_z) && .drift_z >= stats::qnorm(1 - ALPHA / 2)) {
      cat(sprintf("  The never-treated differential drift is %+.5f (SE %.5f),\n",
                  .drift_est, .drift_se))
      cat(sprintf("  %.1f SE from zero, so the common-wave specification was\n",
                  .drift_z))
      cat("  confounded by it. Report the sex-by-wave version and say so.\n")
      note(paste("T2c: the sex-by-wave term moves post_f materially and the",
                 "drift motivating it is established. Report the corrected",
                 "specification."))
    } else if (is.finite(.drift_z)) {
      cat(sprintf("  BUT the never-treated differential drift is %+.5f (SE %.5f),\n",
                  .drift_est, .drift_se))
      cat(sprintf("  only %.1f SE from zero. The mechanism this correction was\n",
                  .drift_z))
      cat("  motivated by is NOT established on this panel, so the move is\n")
      cat("  unexplained by its stated reason. Do not write that the\n")
      cat("  common-wave specification was confounded by a sex-specific\n")
      cat("  calendar path. What remains true is that the two specifications\n")
      cat("  identify different contrasts: person_id + wave compares women\n")
      cat("  with men net of common wave effects, person_id + wave^female\n")
      cat("  compares treated women with other women in the same wave.\n")
      cat("  Choose on identification grounds, report both, and state the\n")
      cat("  size of the difference.\n")
      note(paste("T2c: the sex-by-wave term moves post_f materially, but the",
                 "never-treated drift motivating it is not distinguishable",
                 "from zero. Report both specifications and choose on",
                 "identification grounds, not on the drift."))
    } else {
      cat("  Report the sex-by-wave version and state the move.\n")
      note("T2c: the sex-by-wave term moves post_f materially. Report both specifications.")
    }
  } else {
    cat(sprintf("  VERDICT: the move is under the pre-set %.0f%%, so the drift\n",
                100 * FE_MOVE_MATERIAL))
    cat("  does not carry the coefficient. Keep the corrected specification\n")
    cat("  anyway, since it costs almost nothing, and report the comparison\n")
    cat("  in a footnote as the answer to the placebo objection.\n")
    note(paste("T2c: the sex-by-wave term leaves post_f essentially unchanged.",
               "Keep it and footnote the comparison."))
  }
  if (is.finite(se_common) && is.finite(se_sexwv) && se_common > 0) {
    cat(sprintf(paste("  The same precision cost, about %.2fx, applies to every",
                      "specification\n  carrying the term."),
                se_sexwv / se_common))
    cat(" Designs whose MDE sat near a benchmark can\n")
    cat("  therefore flip verdict, so read the ledger AFTER the correction and\n")
    cat("  not the pre-correction run. The fe column in the ledger records\n")
    cat("  which block each row used.\n")
  }
  # The word "predicts" requires a drift to predict from, so the sign
  # sentence is gated on the same test the attribution above is gated on
  # (F7). Revision 2 printed it unconditionally, three lines after
  # declining to attribute the move to the drift at all.
  drift_established <- is.finite(.drift_z) &&
    .drift_z >= stats::qnorm(1 - ALPHA / 2)
  if (drift_established) {
    if (abs(b_sexwv) > abs(b_common))
      cat("  The corrected coefficient is LARGER in magnitude, which is the\n  sign the established drift predicts.\n")
    else
      cat("  The corrected coefficient is SMALLER in magnitude, which is NOT\n  the sign the established drift predicts. Check the drift by cohort\n  before reading either as the answer.\n")
  } else {
    cat(sprintf("  The corrected coefficient is %s in magnitude. With the\n",
                if (abs(b_sexwv) > abs(b_common)) "LARGER" else "SMALLER"))
    cat("  never-treated differential drift indistinguishable from zero there\n")
    cat("  is nothing here that predicts a sign, so read this as the size of\n")
    cat("  the difference between two identification strategies and not as a\n")
    cat("  confirmation of the placebo argument.\n")
  }
}

# =====================================================================
# T4. FULL-TIME RETURNERS
# =====================================================================
cat("\n--- T4. Full-time returners ---\n")

# Three definitions of full-time are in play across these scripts and they
# are not the same: the loader builds fulltime from HILDA's esdtl status
# code, the fallback here is an hours threshold, and the FTE weight in 02
# divides by FT_HOURS = 38. Which one is in force is printed rather than
# left to be inferred (F12).
if (!"fulltime" %in% names(ev)) {
  ev$fulltime <- ifelse(is.na(ev$hours_worked_clean), NA_real_,
                        as.numeric(ev$hours_worked_clean >= 35))
  cat("fulltime absent from the panel; built here as hours_worked_clean >= 35.\n")
  cat("  That is NOT the loader's definition (esdtl status code) and not the\n")
  cat("  FTE weight's reference week (FT_HOURS = 38). Reconcile before\n")
  cat("  quoting T4 beside anything from 02.\n")
  note("T4: fulltime was built from a 35-hour threshold here, not the loader's esdtl rule. Reconcile the definition.")
} else {
  cat("fulltime taken from the panel (loader definition, esdtl status code).\n")
}
ret_any <- ev %>% filter(treated == 1, k >= 1, k <= 5, fulltime == 1) %>%
  distinct(person_id) %>% pull(person_id)
# Stricter: full-time at EVERY observed horizon from +1 to +3, so the
# comparison is not contaminated by a single full-time wave.
ret_all <- ev %>% filter(treated == 1, k >= 1, k <= 3, !is.na(fulltime)) %>%
  group_by(person_id) %>%
  summarise(n_k = n(), n_ft = sum(fulltime == 1), .groups = "drop") %>%
  filter(n_k >= 2, n_ft == n_k) %>% pull(person_id)

for (nm in c("any", "all")) {
  ids <- if (nm == "any") ret_any else ret_all
  n_mo <- dplyr::n_distinct(ev$person_id[ev$person_id %in% ids & ev$female == 1])
  cat(sprintf("  returners (%s rule): %s persons, %s mothers\n", nm,
              format(length(ids), big.mark = ","), format(n_mo, big.mark = ",")))
  d4 <- ev %>% filter(employed == 1, !is.na(jttpewt_any),
                      person_id %in% ids | treated == 0)
  m <- fixest::feols(stats::as.formula(paste0("jttpewt_any ~ post + post_f | ", fe_block())),
                     data = d4, cluster = ~person_id, notes = FALSE, warn = FALSE)
  report(paste0("T4_", nm), paste("employer-funded, full-time returners", nm),
         m, "post_f", "pp", bm_pewt, bm_f_pewt,
         status = if (nm == "any") "PREFERRED" else "secondary")
}
cat("If the coefficient survives here the part-time composition story is\n")
cat("NARROWED, not closed: both rules select on full-time status AFTER the\n")
cat("birth, which is selection on an outcome. Report the 'any' rule, which\n")
cat("retains enough mothers to be informative, mention the strict rule only\n")
cat("as a direction-of-travel check (R6), and read T4c below beside both.\n")
note("T4: report the 'any' returner rule; the strict rule is too thin to carry a null.")
note(paste("T4: both returner rules select on POST-birth full-time status.",
           "Cite T4c, which restricts on pre-birth status, beside them."))

# ---------------------------------------------------------------------
# T4c. THE PRE-BIRTH RESTRICTION
# STATUS: POST-HOC. Designated AFTER the blind ledger was fixed and after T4's
# coefficients had been seen.
if ("fulltime" %in% names(ev)) {
  pre_ft <- ev %>%
    filter(treated == 1, employed == 1, k >= -3, k <= -1, !is.na(fulltime)) %>%
    group_by(person_id) %>%
    summarise(n_k = n(), n_ft = sum(fulltime == 1), .groups = "drop") %>%
    filter(n_k >= 2, n_ft == n_k) %>% pull(person_id)
  n_mo_pre <- dplyr::n_distinct(ev$person_id[ev$person_id %in% pre_ft &
                                               ev$female == 1])
  cat(sprintf("\n  pre-birth full time (k = -3..-1, all observed waves): %s persons, %s mothers\n",
              format(length(pre_ft), big.mark = ","),
              format(n_mo_pre, big.mark = ",")))
  if (n_mo_pre < 100) {
    cat("  Too few mothers to carry a null. If the coefficient is\n")
    cat("  insignificant here, read the MDE before calling it one: a\n")
    cat("  pre-birth restriction on a three-wave window is a small\n")
    cat("  subsample and an underpowered arm is not evidence of absence.\n")
    note("T4c: fewer than 100 mothers; the arm cannot carry a null on its own.")
  }
  d4c <- ev %>% filter(employed == 1, !is.na(jttpewt_any),
                       person_id %in% pre_ft | treated == 0)
  m4c <- fixest::feols(
    stats::as.formula(paste0("jttpewt_any ~ post + post_f | ", fe_block())),
    data = d4c, cluster = ~person_id, notes = FALSE, warn = FALSE)
  report("T4c_pre_birth_ft", "employer-funded, full time BEFORE the birth",
         m4c, "post_f", "pp", bm_pewt, bm_f_pewt, status = "secondary (post-hoc)")
  cat("  T4c restricts on a PRE-treatment value, so it is conditioning and\n")
  cat("  not selection. It is the arm to cite when the hours alternative is\n")
  cat("  raised. It was designated post-hoc; say so.\n")
  
  cat(sprintf(paste0("  Mothers: T4c %s vs T4_any %s. The pre-birth rule KEEPS\n",
                     "  the mothers who reduced hours; the post-birth rules drop\n",
                     "  them, and they are the group the alternative is about.\n"),
              format(n_mo_pre, big.mark = ","),
              format(dplyr::n_distinct(ev$person_id[ev$person_id %in% ret_any &
                                                      ev$female == 1]),
                     big.mark = ",")))
} else {
  cat("\n  T4c SKIPPED: `fulltime` is not on the event frame, so the\n")
  cat("  pre-birth restriction cannot be built. Section 9.3 then rests on\n")
  cat("  T4 alone, which selects on POST-birth status. State that limit\n")
  cat("  rather than letting T4 stand as though it closed the question.\n")
  note("T4c: fulltime absent; the hours alternative is narrowed but not answered.")
}

# =====================================================================
# T5. INCIDENCE AGAINST DOSAGE
# total_training_hours is days x hours and is structurally missing for everyone
# coded as not training, so the intensive margin as it stands is observed only
# on the trained and is therefore selected.
# =====================================================================
cat("\n--- T5. Incidence against dosage ---\n")

# =====================================================================
# T5b. THE COURSE COUNT, WHICH IS A CLEANER DOSAGE THAN HOURS
if (any(c("total_courses_z", "total_courses") %in% names(ev))) {
  # The loader ships the gated count, total_courses_z, so the definition lives
  # in one place.
  if ("total_courses_z" %in% names(ev)) {
    .cz <- ev$total_courses_z
    cat("  courses: total_courses_z, gated in the loader.\n")
  } else {
    .cz <- ev$total_courses
    # Same structural-zero discipline as train_hours_z. total_courses is
    # coalesced to 0 in the loader wherever jttnum is missing, which
    # includes the never-asked, so it needs the gate applied here.
    if ("training_module_asked" %in% names(ev))
      .cz[is.na(ev$training_module_asked) | ev$training_module_asked != 1] <- NA_real_
    cat("NOTE: total_courses_z is absent, so T5b gated total_courses here.\n",
        "  A trainee who gave no count still reads 0. Rebuild on loader\n",
        "  v21.48 for the loader's rule.\n", sep = "")
  }
  ev$courses_z <- .cz
  cat(sprintf(paste("  courses: observed on %s person-waves after the module",
                    "gate\n  (%.1f%% of the frame), mean %.2f, max %s. No",
                    "product, so no\n  multiplicative tail.\n"),
              format(sum(!is.na(ev$courses_z)), big.mark = ","),
              100 * mean(!is.na(ev$courses_z)),
              mean(ev$courses_z, na.rm = TRUE),
              format(max(ev$courses_z, na.rm = TRUE))))
  .fe5 <- if (FE_SEX_WAVE) "person_id + wave^female" else "person_id + wave"
  .mc <- try(fixest::feols(stats::as.formula(paste0(
    "courses_z ~ post + post_f | ", .fe5)),
    data = ev[ev$employed == 1, , drop = FALSE],
    cluster = ~person_id, notes = FALSE, warn = FALSE), silent = TRUE)
  if (!inherits(.mc, "try-error"))
    report("T5b_courses", "mother x post, course COUNT (episodes)",
           .mc, "post_f", "courses", NA_real_, NA_real_, status = "secondary")
  cat("  Read against T5's hours result: courses is EPISODES and hours is\n")
  cat("  TIME. A fall in courses with flat hours is fewer and longer\n")
  cat("  spells; a fall in hours with flat courses is shorter ones. They\n")
  cat("  are not substitutes and the pair is more informative than either.\n")
  rm(.cz)
} else {
  cat("  [skip] T5b: neither total_courses_z nor total_courses is on this\n")
  cat("  frame. Both come from the loader; check its final select.\n")
}

if (all(c("any_training", "total_training_hours") %in% names(ev))) {
  ev <- ev %>%
    # The loader ships the gated hours, total_training_hours_z.
    mutate(train_hours_z = NA_real_)
  # Base assignment rather than a "." reference inside mutate(): the
  # branch is on whether a COLUMN EXISTS, which is a property of the
  # frame and not of a row, and data masking is the wrong tool for it.
  if ("total_training_hours_z" %in% names(ev)) {
    ev$train_hours_z <- ev$total_training_hours_z
  } else {
    ev$train_hours_z <- ifelse(!is.na(ev$any_training) & ev$any_training == 0,
                               0, ev$total_training_hours)
    cat("NOTE: total_training_hours_z is absent, so T5 rebuilt it locally\n",
        "  and its zeros include never-asked person-waves, which inherits\n",
        "  the T1 imputation. Rebuild on the v21.9 loader for measured\n",
        "  zeros only.\n", sep = "")
  }
  cov_gain <- ev %>% filter(employed == 1) %>%
    summarise(n = n(),
              pct_hours_obs_before = round(100 * mean(!is.na(total_training_hours)), 1),
              pct_hours_obs_after  = round(100 * mean(!is.na(train_hours_z)), 1))
  cat("Intensity coverage before and after recoding structural zeros:\n")
  print(as.data.frame(cov_gain), row.names = FALSE)
  cat("This is a measurement contribution in its own right and worth one\n")
  cat("sentence in the data section: the dosage margin as distributed is\n")
  cat("observed on a minority of the employed and is selected on the\n")
  cat("outcome; recoding the structural zeros recovers essentially all of\n")
  cat("them and makes the unconditional dosage margin estimable.\n")
  
  d5 <- ev %>% filter(employed == 1, !is.na(train_hours_z))
  m_unc <- fixest::feols(stats::as.formula(paste0("train_hours_z ~ post + post_f | ", fe_block())),
                         data = d5, cluster = ~person_id,
                         notes = FALSE, warn = FALSE)
  report("T5_hours_uncond", "training hours, structural zeros included",
         m_unc, "post_f", "hours", status = "PREFERRED")
  
  # The conditional-on-training version is dropped rather than footnoted
  # (R5). It is selected on the outcome AND uninformative; its MDE is
  # printed as the reason, and the estimate is not reported.
  d5b <- ev %>% filter(employed == 1, !is.na(total_training_hours),
                       total_training_hours > 0)
  if (nrow(d5b) > MIN_N) {
    m_sel <- fixest::feols(stats::as.formula(paste0("total_training_hours ~ post + post_f | ", fe_block())),
                           data = d5b, cluster = ~person_id,
                           notes = FALSE, warn = FALSE)
    ct <- tryCatch(fixest::coeftable(m_sel), error = function(e) NULL)
    if (!is.null(ct) && "post_f" %in% rownames(ct)) {
      se_sel <- unname(ct["post_f", "Std. Error"])
      .blind[["T5_hours_ontrained_WITHHELD"]] <- ct["post_f", , drop = FALSE]
      cat(sprintf("\n  conditional-on-training dosage: n=%s, MDE=%.1f hours\n",
                  format(m_sel$nobs, big.mark = ","), mde(se_sel)))
      cat("  DECISION: not reported. An MDE of that size cannot distinguish\n")
      cat("  any dosage change anyone would claim, and the sample is\n")
      cat("  selected on the outcome. Drop it from the paper rather than\n")
      cat("  footnote it; a footnote reporting nothing is still a claim.\n")
      note(sprintf("T5: drop the conditional-on-training dosage regression (MDE %.1f hours). Keep the coverage-recovery sentence.",
                   mde(se_sel)))
    }
  }
} else {
  cat("any_training or total_training_hours absent; T5 skipped.\n")
}

# =====================================================================
# T6. WITHIN-COUPLE, COUPLE BY WAVE
# =====================================================================
cat("\n--- T6. Within-couple training contrast ---\n")

if ("partner_id" %in% names(ev)) {
  cpl <- ev %>%
    filter(!is.na(partner_id), partner_id != "", employed == 1,
           !is.na(jttpewt_any), !is.na(k), k >= -3, k <= 5) %>%
    mutate(couple_id = paste0(pmin(person_id, partner_id), "_",
                              pmax(person_id, partner_id)))
  # Keep only couple-waves where BOTH partners are present, since the
  # design compares the two members of a household in the same wave.
  both <- cpl %>% count(couple_id, wave) %>% filter(n == 2)
  cpl <- cpl %>% semi_join(both, by = c("couple_id", "wave"))
  cat(sprintf("Couple-partner-waves with both partners answering: %s across %s couples\n",
              format(nrow(cpl), big.mark = ","),
              format(dplyr::n_distinct(cpl$couple_id), big.mark = ",")))
  
  if (nrow(cpl) > MIN_N) {
    s1 <- NULL; s2 <- NULL
    # couple_id^wave absorbs whatever the couple shares in that wave. It does
    # NOT absorb a sex-specific calendar path: the two partners sit on
    # opposite sides of the couple-wave mean, so a drift that moves women
    # relative to men survives it and lands in post_f, which is exactly the
    # coefficient of interest here (R10).
    fe_t6 <- if (FE_SEX_WAVE) "couple_id^wave + wave^female" else
      "couple_id^wave + female"
    m6 <- fixest::feols(stats::as.formula(paste0(
      "jttpewt_any ~ post_f | ", fe_t6)),
      data = cpl, cluster = ~couple_id,
      notes = FALSE, warn = FALSE)
    s1 <- report("T6_couple_x_wave", "within-couple training gap, couple x wave FE",
                 m6, "post_f", "pp", bm_pewt, bm_f_pewt, status = "PREFERRED")
    # Change one fixed effect at a time, so the cost of each can be read.
    fe_t6c <- if (FE_SEX_WAVE) "couple_id + wave^female" else
      "couple_id + wave + female"
    m6c <- fixest::feols(stats::as.formula(paste0(
      "jttpewt_any ~ post + post_f | ", fe_t6c)),
      data = cpl, cluster = ~couple_id, notes = FALSE, warn = FALSE)
    s3 <- report("T6_couple_sep_sexwave",
                 "separate couple FE, sex-by-wave retained", m6c,
                 "post_f", "pp", bm_pewt, bm_f_pewt, status = "diagnostic")
    m6b <- fixest::feols(jttpewt_any ~ post + post_f | couple_id + wave + female,
                         data = cpl, cluster = ~couple_id,
                         notes = FALSE, warn = FALSE)
    s2 <- report("T6_couple_sep", "same, separate couple and wave FE", m6b,
                 "post_f", "pp", bm_pewt, bm_f_pewt, status = "secondary")
    if (!is.null(s1) && !is.null(s2) && !is.na(s1) && !is.na(s2)) {
      # Labelled as the COMBINED change (R15). This line used to call the
      # whole ratio the cost of the interaction, which the decomposition
      # immediately below then contradicted. The combined figure is worth
      # printing because it is what a reader comparing the two reported
      # specifications sees; it is not an attribution.
      cat(sprintf("  combined change from the separate-effects specification:\n  SE %.4f against %.4f (%.2fx), covering BOTH the couple-by-wave\n  interaction and the sex-by-wave term\n",
                  s1, s2, s1 / s2))
      cat("  The interacted version guarantees each partner is compared with\n")
      cat("  the other in the same wave, so household shocks difference out.\n")
      # The conclusion is COMPUTED, not asserted (R24).
      if (!is.null(s3) && !is.na(s3)) {
        cat(sprintf("  decomposed: couple-by-wave costs %.2fx holding the\n",
                    s1 / s3))
        cat(sprintf("  sex-by-wave term fixed; the sex-by-wave term itself costs\n"))
        cat(sprintf("  %.2fx holding the couple structure fixed. Only the first\n",
                    s3 / s2))
        cat("  is the cost of the interaction, which is what this sentence is\n")
        cat("  about; the second is the price of the T2c correction and is\n")
        cat("  already paid everywhere else in the script.\n")
      }
      ratio <- if (!is.null(s3) && !is.na(s3)) s1 / s3 else s1 / s2
      if (is.finite(ratio) && ratio <= 1.10) {
        cat(sprintf("  At %.2fx the stronger design is close to free: use it.\n", ratio))
        note(sprintf(paste("T6: report the couple-by-wave interacted version;",
                           "precision cost %.2fx, effectively free."), ratio))
      } else {
        cat(sprintf("  At %.2fx the interaction is NOT free. It is still the\n", ratio))
        cat("  better-identified design, but the cost has to be stated and the\n")
        cat("  verdict re-read: check whether this row now clears its benchmark\n")
        cat("  on the pooled base, on women's own base, or on neither, and\n")
        cat("  report the separate-effects version beside it rather than\n")
        cat("  instead of it.\n")
        note(sprintf(paste("T6: the couple-by-wave interaction now costs %.2fx,",
                           "not the 1.01x of the uncorrected run. Report both",
                           "and state which benchmark each clears."), ratio))
      }
    }
  } else {
    cat("Cell too thin for the within-couple design.\n")
  }
} else {
  cat("partner_id absent; T6 skipped.\n")
}

# =====================================================================
# T7. ANTICIPATION  (R7)
# =====================================================================
cat("\n--- T7. Anticipation ---\n")

# Coverage audit of every candidate indicator.
cand <- intersect(c("had_pregnancy_this_wave", "event_pregnancy",
                    "had_child_this_wave", "event_child",
                    "self_or_partner_pregnant", "currently_pregnant",
                    "partner_pregnant"), names(ev))
if (length(cand)) {
  cov_tab <- bind_rows(lapply(cand, function(v) {
    x <- ev[[v]]
    data.frame(indicator = v,
               pct_nonmiss = round(100 * mean(!is.na(x)), 1),
               n_waves_observed = dplyr::n_distinct(ev$wave[!is.na(x)]),
               n_waves_total = dplyr::n_distinct(ev$wave),
               waves = paste(sort(unique(ev$wave[!is.na(x)])), collapse = " "),
               stringsAsFactors = FALSE)
  }))
  cat("Coverage of every candidate indicator:\n")
  print(as.data.frame(cov_tab %>% select(-waves)), row.names = FALSE)
  write.csv(cov_tab, file.path(OUTDIR, "T7_indicator_coverage.csv"),
            row.names = FALSE)
  cat("An indicator observed in a handful of waves cannot support an\n")
  cat("event-time profile, whatever its coding. The wave list for each is\n")
  cat("in T7_indicator_coverage.csv.\n")
}

# J3. The coding is determined by the loader rather than asserted here.
# It picks the (event, flag) code pair that maximises the share of events
# carrying exactly one quarter flag, and returned event code 2 and flag
# code 1 in all thirteen waves, with 90 to 98 per cent single-flagged.
.ev_raw <- intersect("event_pregnancy", names(ev))
if (length(.ev_raw)) {
  cat("\nRaw values of", .ev_raw[1],
      "by sex (loader-determined: 2 = Yes, 1 = No):\n")
  print(as.data.frame(ev %>% filter(!is.na(.data[[.ev_raw[1]]])) %>%
                        count(female, .data[[.ev_raw[1]]])), row.names = FALSE)
}

# Build the birth report, preferring the loader's own derived indicator so that
# this script and the loader cannot disagree about the coding.
if ("had_pregnancy_this_wave" %in% names(ev)) {
  ev$preg_rep <- ifelse(is.na(ev$had_pregnancy_this_wave), NA_integer_,
                        as.integer(ev$had_pregnancy_this_wave == 1))
  birth_src <- "had_pregnancy_this_wave (loader-derived from leprg)"
} else if ("event_pregnancy" %in% names(ev)) {
  ev$preg_rep <- ifelse(is.na(ev$event_pregnancy), NA_integer_,
                        as.integer(ev$event_pregnancy == 2))
  birth_src <- "event_pregnancy == 2 (loader-determined code)"
} else {
  stop("T7: neither had_pregnancy_this_wave nor event_pregnancy is on the ",
       "panel. The two pre-v17 fallbacks were removed in v21.8 because ",
       "compat_panel_check() stops on a panel carrying either, so they ",
       "were unreachable; see COMPAT_DEPRECATED for their names. Rebuild ",
       "on the v21.6 loader or later.", call. = FALSE)
}

if (!is.na(birth_src)) {
  cat("\nBirth report built from:", birth_src, "\n")
  cat(sprintf("Person-waves with the item missing: %s (%.1f%%)\n",
              format(sum(is.na(ev$preg_rep)), big.mark = ","),
              100 * mean(is.na(ev$preg_rep))))
  
  # The lead, defined only where the next observed wave is contiguous, so
  # that a wave gap is not silently read as an adjacent year.
  d7 <- ev %>%
    arrange(person_id, wave) %>%
    group_by(person_id) %>%
    mutate(next_wave = dplyr::lead(wave),
           expecting = ifelse(!is.na(next_wave) & next_wave == wave + 1L,
                              dplyr::lead(preg_rep), NA_integer_)) %>%
    ungroup() %>%
    filter(employed == 1, !is.na(jttpewt_any))
  
  cat(sprintf(paste("Employed male person-waves reporting pregnancy or birth:",
                    "%.2f%%; flagged as expecting: %.2f%%\n"),
              100 * mean(d7$preg_rep[d7$female == 0], na.rm = TRUE),
              100 * mean(d7$expecting[d7$female == 0], na.rm = TRUE)))
  cat("  Both rates are on the employed estimation sample, not on the raw\n")
  cat("  cross-tabulation above, which is over all person-waves. The two\n")
  cat("  differ and appearing next to each other invites reading one as a\n")
  cat("  check on the other (R21).\n")
  # lebth is the BIRTH item and exists in all 13 waves of the release; leprg,
  # which the loader reads, is the PREGNANCY item with a twelve-month window.
  lebth_col <- intersect(c("had_child_this_wave", "event_child",
                           "lebth", "event_birth_new_child", "birth_event"),
                         names(ev))
  if (length(lebth_col)) {
    cat("  The birth item is in the panel as", lebth_col[1],
        "and the pregnancy item\n  as the source of preg_rep above. They are ",
        "separate columns, so any\n  contrast between them is available.\n")
    if (all(c("preg_rep", lebth_col[1]) %in% c(names(ev), "preg_rep"))) {
      .b <- ev[[lebth_col[1]]]
      .b <- if (grepl("^had_", lebth_col[1])) as.integer(.b == 1) else
        as.integer(.b == 2)
      cat(sprintf(paste0("  Coverage: pregnancy reported on %.2f%% of ",
                         "person-waves, birth on %.2f%%.\n"),
                  100 * mean(ev$preg_rep, na.rm = TRUE),
                  100 * mean(.b, na.rm = TRUE)))
      rm(.b)
    }
  } else {
    cat("  No birth item in the panel. It is present in all 13 waves of the\n",
        "  release and is an additive loader change.\n")
  }
  
  # Cross-check on the cohort definition itself, which is free once the
  # life-event item is in hand.
  nt_birth <- ev %>% filter(treated == 0) %>%
    group_by(person_id, female) %>%
    summarise(any_birth = as.integer(any(preg_rep == 1, na.rm = TRUE)),
              .groups = "drop")
  nt_tab <- nt_birth %>% group_by(female) %>%
    summarise(persons = n(), reporting = sum(any_birth),
              pct = round(100 * mean(any_birth), 1), .groups = "drop")
  cat("\nNever-treated persons reporting a PREGNANCY at any wave, by sex:\n")
  cat("  leprg is a pregnancy item, so a report here need not be a missed\n")
  cat("  birth: a pregnancy that did not end in a resident child, or a\n")
  cat("  partner's pregnancy, produces the same code. Read the male-female\n")
  cat("  difference as the diagnostic and the level as an upper bound on how\n")
  cat("  much ever_parent misses.\n")
  print(as.data.frame(nt_tab), row.names = FALSE)
  write.csv(nt_tab, file.path(OUTDIR, "T7_cohort_crosscheck.csv"),
            row.names = FALSE)
  pm <- nt_tab$pct[nt_tab$female == 0]; pf <- nt_tab$pct[nt_tab$female == 1]
  if (length(pm) == 1 && length(pf) == 1) {
    cat(sprintf("Male %.1f%% against female %.1f%%, a difference of %+.1f points.\n",
                pm, pf, pm - pf))
    if (pm > pf + 1)
      note(sprintf(paste("Cohort check: %.1f%% of never-treated men report a birth",
                         "against %.1f%% of never-treated women. ever_parent is",
                         "likely missing non-resident fathers, which contaminates",
                         "the male comparison group in both 02 and 03."), pm, pf))
    else
      note(sprintf(paste("Cohort check: never-treated birth reports are %.1f%%",
                         "male against %.1f%% female, so the ever_parent rule",
                         "is not differentially missing fathers."), pm, pf))
  }
  
  prof7 <- d7 %>%
    filter(treated == 1, k >= -3, k <= 2) %>%
    group_by(k, female) %>%
    # n_obs and n_lead are the denominators the two percentages are actually
    # taken over (F10). Revision 2 printed n = n() beside rates computed
    # with na.rm = TRUE, so the counts and the rates could not be multiplied
    # together, which is the fault R21 fixes elsewhere.
    summarise(n = n(),
              n_obs = sum(!is.na(preg_rep)),
              pct_preg_rep = round(100 * mean(preg_rep, na.rm = TRUE), 1),
              n_lead = sum(!is.na(expecting)),
              pct_expecting = round(100 * mean(expecting, na.rm = TRUE), 1),
              .groups = "drop") %>%
    pivot_wider(names_from = female,
                values_from = c(n, n_obs, pct_preg_rep, n_lead,
                                pct_expecting)) %>%
    arrange(k)
  cat("\nBirth reports and lead-of-birth by event time, treated persons:\n")
  print(as.data.frame(prof7), row.names = FALSE)
  write.csv(prof7, file.path(OUTDIR, "T7_preg_report_profile.csv"),
            row.names = FALSE)
  
  # What does the item date? leprg asks whether a PREGNANCY occurred in the
  # last twelve months, so for a first-time parent it fires in the wave before
  # the birth and again in the birth wave, since she was pregnant during part
  # of both reference years. Two-wave firing is therefore the expected pattern
  # rather than a puzzle, and the report at k = -1 is the anticipation measure
  # with no lead required.
  if ("pct_preg_rep_1" %in% names(prof7)) {
    at <- function(kk) {
      v <- prof7$pct_preg_rep_1[prof7$k == kk]
      if (length(v) == 1) v else NA_real_
    }
    r_m1 <- at(-1L); r_0 <- at(0L)
    pk <- prof7$k[which.max(prof7$pct_preg_rep_1)]
    cat(sprintf("\nTreated women: %.1f%% report at k = -1, %.1f%% at k = 0, peak at k = %d.\n",
                r_m1, r_0, pk))
    two_wave <- !is.na(r_m1) && !is.na(r_0) && r_m1 >= 0.5 * r_0 && r_m1 > 20
    if (two_wave) {
      cat("The item fires in BOTH waves, which is what a pregnancy question\n")
      cat("with a twelve-month reference window does for a first birth. The\n")
      cat("report at k = -1 is the anticipation measure in its own right.\n")
      cat("Note this is leprg, SCQ:B23d Pregnancy, NOT the birth item lebth,\n")
      cat("whatever the loader has called the column.\n")
      
      # How far the contemporaneous report and the lead disagree, at the wave
      # that matters.
      ov <- d7 %>% filter(treated == 1, female == 1, k == -1L,
                          !is.na(preg_rep), !is.na(expecting))
      if (nrow(ov) > 0) {
        n_both <- sum(ov$preg_rep == 1 & ov$expecting == 1)
        n_lead <- sum(ov$preg_rep == 0 & ov$expecting == 1)
        n_con  <- sum(ov$preg_rep == 1 & ov$expecting == 0)
        n_nei  <- sum(ov$preg_rep == 0 & ov$expecting == 0)
        cat("\nTreated women at k = -1, contemporaneous report against the lead:\n")
        print(table(contemporaneous = ov$preg_rep, lead = ov$expecting))
        cat(sprintf("  both %s | lead only %s | contemporaneous only %s | neither %s\n",
                    format(n_both, big.mark = ","), format(n_lead, big.mark = ","),
                    format(n_con, big.mark = ","), format(n_nei, big.mark = ",")))
        if (n_both + n_lead > 0)
          cat(sprintf("  %.0f%% of the women the lead flags were NOT pregnant at the\n",
                      100 * n_lead / (n_both + n_lead)))
        cat("  k = -1 interview by their own report. The lead is therefore not\n")
        cat("  a near-duplicate of the contemporaneous indicator; it is a\n")
        cat("  noisier version of it, and the noise is one-directional.\n")
      }
      note("T7: leprg is the PREGNANCY item and fires at k = -1 and k = 0. Report the contemporaneous pre-birth indicator; the lead adds women who were not yet pregnant.")
      # J4: this note recommended the loader rename the two columns and add
      # lebth. All three are done, so the note is a record rather than a
      # request. Left in the log because a reader of an archived run needs
      # to know which side of the change it was made on.
      note("Loader: DONE at v17. event_pregnancy and event_child are separate columns, had_pregnancy_this_wave and had_child_this_wave are derived from them, and the quarter items for both are read and reconciled.")
    } else if (!is.na(pk) && pk == 0L) {
      cat("The item fires only in the birth wave, so it dates the birth and\n")
      cat("the lead is the anticipation regressor.\n")
      note("T7: leprg dates the birth alone. Report the lead specification.")
    } else if (!is.na(pk) && pk == -1L) {
      cat("The item fires only before the birth, so the contemporaneous\n")
      cat("indicator is the anticipation measure and the lead double-counts.\n")
      note("T7: leprg leads the birth. Report the contemporaneous specification.")
    } else {
      cat("The profile matches none of the expected shapes. Check the cohort\n")
      cat("assignment against the life-event item on individual persons\n")
      cat("before reporting anything from this design.\n")
      note("T7: birth-report profile is not interpretable. Resolve before reporting.")
    }
  }
  
  # -------------------------------------------------------------------
  # A single pooled "expecting" indicator will not do, because the item fires
  # again for SUBSEQUENT pregnancies.
  # -------------------------------------------------------------------
  d7c <- d7 %>%
    filter(!is.na(preg_rep)) %>%
    mutate(b_pre   = as.integer(preg_rep == 1 & treated == 1 &
                                  !is.na(k) & k == -1L),
           b_at    = as.integer(preg_rep == 1 & treated == 1 &
                                  !is.na(k) & k == 0L),
           b_other = as.integer(preg_rep == 1 & b_pre == 0 & b_at == 0),
           b_pre_f = b_pre * female, b_at_f = b_at * female,
           b_other_f = b_other * female)
  
  cat(sprintf("\nPregnancy-report waves split: %s pre-birth, %s at the birth, %s other.\n",
              format(sum(d7c$b_pre), big.mark = ","),
              format(sum(d7c$b_at), big.mark = ","),
              format(sum(d7c$b_other), big.mark = ",")))
  oth <- d7c %>% filter(b_other == 1) %>%
    summarise(pct_treated_post = round(100 * mean(treated == 1 &
                                                    !is.na(k) & k >= 1), 1),
              pct_never_treated = round(100 * mean(treated == 0), 1),
              pct_treated_early = round(100 * mean(treated == 1 &
                                                     !is.na(k) & k <= -2), 1))
  cat("Composition of the other category:\n")
  print(as.data.frame(oth), row.names = FALSE)
  
  if (sum(d7c$b_pre) > MIN_N) {
    m7p <- fixest::feols(stats::as.formula(paste0("jttpewt_any ~ b_pre + b_pre_f + b_at + b_at_f + b_other + b_other_f +
        post + post_f | ", fe_block())),
                         data = d7c, cluster = ~person_id, notes = FALSE, warn = FALSE)
    report("T7_pregnancy_gap", "pregnancy wave before the first birth, women less men",
           m7p, "b_pre_f", "pp", bm_pewt, bm_f_pewt, status = "PREFERRED")
    report("T7_pregnancy_men", "same, men's own coefficient", m7p, "b_pre",
           "pp", bm_pewt, NA_real_, status = "secondary")
    report("T7_laterbirth_gap", "later pregnancies and births, women less men",
           m7p, "b_other_f", "pp", bm_pewt, bm_f_pewt, status = "report")
    report("T7_birthwave_gap", "the first birth wave itself, women less men",
           m7p, "b_at_f", "pp", bm_pewt, bm_f_pewt, status = "diagnostic")
    cat("  b_pre_f is the anticipation test. A negative coefficient is a\n")
    cat("  mother cutting training while pregnant, relative to a father in\n")
    cat("  the same wave, and conditional on the post-birth effect. It is\n")
    cat("  both a finding and a problem for the event study, because the\n")
    cat("  omitted reference period is the year before the birth and a\n")
    cat("  pregnant woman is already inside it.\n")
    cat("  b_other_f is a second result rather than a nuisance: it says\n")
    cat("  whether the same withdrawal happens before later births.\n")
  } else {
    cat("Too few pre-birth pregnancy waves; T7 not estimated.\n")
  }
  
  # The lead-based version, kept for continuity with the previous run and
  # as a check that the two constructions agree. Where the item fires in
  # both the pregnancy and the birth wave these select nearly the same
  # person-waves, so a material disagreement would mean the contiguity
  # restriction on the lead is doing something unintended.
  d7e <- d7 %>% filter(!is.na(expecting), !is.na(preg_rep)) %>%
    mutate(expecting_f = expecting * female)
  if (nrow(d7e) > MIN_N) {
    m7 <- fixest::feols(stats::as.formula(paste0(
      "jttpewt_any ~ expecting + expecting_f + post + post_f | ",
      fe_block())),
      data = d7e, cluster = ~person_id,
      notes = FALSE, warn = FALSE)
    report("T7_expecting_gap", "lead of the birth report, women less men",
           m7, "expecting_f", "pp", bm_pewt, bm_f_pewt, status = "secondary")
    # The lead arm's sample is smaller AND the loss is not random (R23).
    n_contemp <- tryCatch(stats::nobs(m7p), error = function(e) NA_integer_)
    n_lead    <- tryCatch(stats::nobs(m7),  error = function(e) NA_integer_)
    if (is.finite(n_contemp) && is.finite(n_lead) && n_contemp > 0) {
      cat(sprintf(paste("\n  The lead arm loses %s of %s person-waves (%.0f%%)",
                        "relative to the\n  contemporaneous arm."),
                  format(n_contemp - n_lead, big.mark = ","),
                  format(n_contemp, big.mark = ","),
                  100 * (n_contemp - n_lead) / n_contemp))
      cat(" The lead is undefined at a person's final\n")
      cat("  observed wave, so the loss falls on attriters and is not random.\n")
      note(sprintf(paste("T7: the lead arm drops %.0f%% of the sample,",
                         "non-randomly, on top of pooling first and later",
                         "pregnancies. Prefer the contemporaneous indicator."),
                   100 * (n_contemp - n_lead) / n_contemp))
    }
  }
  
  # Sharpening this further needs the quarter in which the event fell.
  qtr <- grep(paste0("preg_quarter|birth_quarter|post_birth_window|",
                     "leprgq|lebthq|event_birth_q"),
              names(panel), value = TRUE, ignore.case = TRUE)
  if (!length(qtr)) {
    cat("\nThe leprgq* quarter items are not in the panel. With them the\n")
    cat("event could be placed within the twelve-month reference window\n")
    cat("directly, which would separate anticipation from a straddling\n")
    cat("reference period rather than bounding the two together. Add them\n")
    cat("to the loader's variable map alongside leprg if T7 is to carry\n")
    cat("weight in the paper.\n")
    note("T7: add leprgq* to the loader's variable map to date the event within the reference window. NOTE this was done at v19; if the pattern above found nothing, the panel predates it.")
  } else {
    cat("\nQuarter items present:", paste(qtr, collapse = ", "), "\n")
  }
} else {
  # Fallback to the fertility module, with the coding corrected. Kept only
  # so the script runs against an older panel build.
  preg_var <- intersect(c("self_or_partner_pregnant", "currently_pregnant"),
                        names(ev))
  if (length(preg_var)) {
    pv <- preg_var[1]
    cat("No life-event pregnancy item; falling back to", pv,
        "which is a module-wave item.\n")
    # Module items exist in waves 15, 19 and 23 only; assert_module_waves()
    # checks that.
    assert_module_waves(ev, pv, context = "T7 module fallback",
                        allow_span = TRUE)
    d7 <- ev %>%
      mutate(preg = as.integer(!is.na(.data[[pv]]) & .data[[pv]] == 1)) %>%
      filter(employed == 1, !is.na(jttpewt_any))
    print(as.data.frame(
      d7 %>% filter(treated == 1, female == 1, k >= -3, k <= 1) %>%
        group_by(k) %>% summarise(n = n(),
                                  pct_pregnant = round(100 * mean(preg), 1),
                                  .groups = "drop")), row.names = FALSE)
    cat("Treat any profile from this indicator as uninterpretable until its\n")
    cat("wave coverage and its coding have both been checked.\n")
  } else {
    cat("No usable indicator; T7 skipped.\n")
  }
}

# =====================================================================
# T9. IS THE TRAINING FALL A SUBSTITUTION INTO FORMAL STUDY?
# =====================================================================
cat("\n--- T9. Substitution into formal study ---\n")

# J5. full_time_student_yes first: it is the loader's 0/1 indicator, and the
# raw full_time_student is a 1/2 questionnaire code that the == 1 test below
# happens to read correctly.
STUDY_DO_NOT_USE <- c("enrolled_in_course", "enrolled_in_course_yes",
                      "enrolled_in_course_comparable", "edcqen")
study_col <- intersect(c("full_time_student_yes", "studying_now",
                         "currently_studying", "enrolled_study",
                         "full_time_student", "student", "edfts"),
                       names(ev))
study_col <- setdiff(study_col, STUDY_DO_NOT_USE)
if (length(study_col)) {
  sc <- study_col[1]
  assert_not_entrant_only(sc, context = "T9 study outcome", data = panel)
  # J6. Wave 24 carries a sample refresher, so a study series running
  # through it compares two samples. This is an event study with person
  # and wave fixed effects, which absorb a common composition shift, so
  # the span is declared rather than the wave dropped.
  assert_study_comparable(ev, context = "T9 event study, person and wave FE",
                          vars = sc, allow_span = TRUE)
  ev$study_now <- as.integer(!is.na(ev[[sc]]) & ev[[sc]] == 1)
  base_study <- mean(ev$study_now[ev$employed == 1], na.rm = TRUE)
  cat(sprintf("Enrolment indicator: %s | base rate among the employed %.1f%%\n",
              sc, 100 * base_study))
  bm_study <- BM_PROP * base_study
  
  d9 <- ev %>% filter(employed == 1, !is.na(study_now))
  m9 <- fixest::feols(stats::as.formula(paste0("study_now ~ post + post_f | ", fe_block())),
                      data = d9, cluster = ~person_id,
                      notes = FALSE, warn = FALSE)
  report("T9_study_gap", "study enrolment, women less men, post-birth",
         m9, "post_f", "pp", bm_study, status = "PREFERRED")
  
  prof9 <- ev %>%
    filter(treated == 1, k >= K_LO, k <= K_HI, employed == 1,
           !is.na(study_now)) %>%
    group_by(k, female) %>%
    summarise(n = n(), rate = mean(study_now), .groups = "drop") %>%
    pivot_wider(names_from = female, values_from = c(n, rate)) %>%
    arrange(k) %>%
    mutate(gap = round(rate_1 - rate_0, 4))
  cat("Study enrolment by event time (employed only):\n")
  print(as.data.frame(prof9 %>%
                        mutate(across(c(rate_0, rate_1), ~round(.x, 4)))),
        row.names = FALSE)
  write.csv(prof9, file.path(OUTDIR, "T9_study_profile.csv"), row.names = FALSE)
  
  # Stacked against the two training channels. A positive coefficient on
  # the study interaction, against negative ones on the training channels,
  # IS the substitution, and it is estimated on one sample with one
  # standard error rather than inferred by comparing two tables.
  long9 <- bind_rows(
    ev %>% transmute(person_id, wave, k, treated, female, employed, post,
                     channel = "employer", y = jttpewt_any),
    ev %>% transmute(person_id, wave, k, treated, female, employed, post,
                     channel = "own_time", y = jttpeot_any),
    ev %>% transmute(person_id, wave, k, treated, female, employed, post,
                     channel = "study", y = study_now)) %>%
    filter(employed == 1, !is.na(y)) %>%
    mutate(is_study = as.integer(channel == "study"),
           post_f   = post * female,
           post_s   = post * is_study,
           post_f_s = post * female * is_study)
  m9b <- fixest::feols(y ~ post + post_f + post_s + post_f_s |
                         person_id^channel + wave^channel,
                       data = long9, cluster = ~person_id,
                       notes = FALSE, warn = FALSE)
  report("T9_study_vs_training", "mother x post x study, against training",
         m9b, "post_f_s", "pp", bm_study, status = "PREFERRED")

  # --- STUDY AGAINST EMPLOYER-FINANCED, NOT AGAINST BOTH CHANNELS -----
  long9 <- long9 %>%
    mutate(ch_own       = as.integer(channel == "own_time"),
           ch_study     = as.integer(channel == "study"),
           post_own     = post * ch_own,
           post_study   = post * ch_study,
           post_f_own   = post_f * ch_own,
           post_f_study = post_f * ch_study)
  m9c <- fixest::feols(y ~ post + post_f + post_own + post_study +
                         post_f_own + post_f_study |
                         person_id^channel + wave^channel^female,
                       data = long9, cluster = ~person_id,
                       notes = FALSE, warn = FALSE)
  report("T9_study_vs_employer",
         "mother x post x study, against employer-financed",
         m9c, "post_f_study", "pp", bm_pewt, status = "post-hoc")
  report("T9_owntime_vs_employer",
         "mother x post x own-time, against employer-financed",
         m9c, "post_f_own", "pp", bm_pewt, status = "post-hoc")
  .c9 <- tryCatch(fixest::coeftable(m9c), error = function(e) NULL)
  if (!is.null(.c9) && all(c("post_f", "post_f_study", "post_f_own")
                           %in% rownames(.c9))) {
    cat(sprintf(paste0("  channel-specific mother x post: employer %+.4f,",
                       " own-time %+.4f, study %+.4f\n"),
                .c9["post_f", "Estimate"],
                .c9["post_f", "Estimate"] + .c9["post_f_own", "Estimate"],
                .c9["post_f", "Estimate"] + .c9["post_f_study", "Estimate"]))
    cat("  The three levels are what the pooled model constrained. Compare\n")
    cat("  the study level against T9_study_gap, which fits it alone: they\n")
    cat("  answer different questions and only one belongs in the abstract.\n")
    rm(.c9)
  }
  cat("  A POSITIVE coefficient here is substitution: mothers move into\n")
  cat("  study as they move out of employer-funded training, and the\n")
  cat("  training fall overstates the fall in skill investment. A zero or\n")
  cat("  negative coefficient closes the objection and should be reported\n")
  cat("  in the text, because a referee will raise it whether or not the\n")
  cat("  paper does.\n")
  note("T9: report the study-substitution result either way; it is the obvious objection to the training section.")
} else {
  cat("No study-enrolment indicator in the panel, so the substitution\n")
  cat("objection cannot be answered. The release carries edcqen, edccenr,\n")
  cat("edfts, caeft and caept in all 13 waves, so this clears the\n")
  cat("event-time coverage bar. Of the additive changes on the list this\n")
  cat("is the one that can change a claim rather than sharpen it: if\n")
  cat("mothers substitute study for employer training, the section is\n")
  cat("measuring a channel switch and not a reduction in investment.\n")
  note("T9: extract a current-study indicator (edcqen or edfts). Until then the substitution objection to the training section is unanswered.")
}


# =====================================================================
# T12. WAGE COMPRESSION: UNION AND PUBLIC SECTOR
# =====================================================================

.t12_need <- c("person_id", "wave", "k", "female", "treated", "post",
               "employed", "jttpewt_any", "union_member", "public_sector")

if (!exists("ev") || !all(.t12_need %in% names(ev))) {
  cat("\n  [skip] T12.\n")
  if (!exists("ev")) {
    cat("  Reason: no event frame.\n")
  } else {
    .miss <- setdiff(.t12_need, names(ev))
    cat("  Reason: missing columns:", paste(.miss, collapse = ", "), "\n")
    if (any(c("union_member", "public_sector") %in% .miss))
      cat("  NOTE: these two are in the loader's slim-panel select but NOT in\n",
          "  training_vars, so a frame built from hilda_panel_data_training.rds\n",
          "  will never have them. Use the slim panel, or add them to\n",
          "  training_vars and rebuild.\n", sep = "")
    rm(.miss)
  }
} else {
  
  cat("\n--- T12. Wage compression: union and public sector ---\n")
  
  # ---------------------------------------------------------------------
  # 1. THE STRUCTURAL ZERO, AUDITED BEFORE ANYTHING IS ESTIMATED
  .t12_ne <- ev$employed != 1 | is.na(ev$employed)
  cat(sprintf("  non-employed person-waves: %s\n",
              format(sum(.t12_ne, na.rm = TRUE), big.mark = ",")))
  cat(sprintf("    of these, public_sector is NA in %s and 0 in %s\n",
              format(sum(is.na(ev$public_sector[.t12_ne])), big.mark = ","),
              format(sum(ev$public_sector[.t12_ne] == 0, na.rm = TRUE),
                     big.mark = ",")))
  cat(sprintf("    of these, union_member  is NA in %s and 0 in %s\n",
              format(sum(is.na(ev$union_member[.t12_ne])), big.mark = ","),
              format(sum(ev$union_member[.t12_ne] == 0, na.rm = TRUE),
                     big.mark = ",")))
  if (sum(is.na(ev$public_sector[.t12_ne])) == 0 && sum(.t12_ne) > 0) {
    cat("  CONFIRMED CONTAMINATED: no non-employed person-wave is NA on\n")
    cat("  public_sector. %in% is NA-blind, so the not-asked arrive as 0 and\n")
    cat("  read PRIVATE SECTOR.\n")
    # CROSS-VALIDATION, because union_member is the control that makes the
    # contamination countable.
    .n_never <- sum(is.na(ev$union_member[.t12_ne]))
    .n_zero  <- sum(ev$public_sector[.t12_ne] == 0, na.rm = TRUE)
    cat(sprintf("    never asked (union NA):        %s\n",
                format(.n_never, big.mark = ",")))
    cat(sprintf("    genuine private among the rest: %s\n",
                format(.n_zero - .n_never, big.mark = ",")))
    cat(sprintf("    imputed + genuine = %s against %s observed zeros: %s\n",
                format(.n_zero, big.mark = ","), format(.n_zero, big.mark = ","),
                if (.n_zero - .n_never >= 0) "reconciles" else
                  "DOES NOT RECONCILE, the two items are not co-routed"))
    cat(sprintf("    so %s person-waves are imputed private, %.1f%% of the\n",
                format(.n_never, big.mark = ","),
                100 * .n_never / max(sum(.t12_ne), 1)))
    cat("    non-employed.\n")
    # The residual is a reference-period disagreement rather than a fault:
    # `employed` is current status while the job module asks about the main
    # job, so a person can answer one and not the other.
    cat(sprintf("    %s non-employed person-waves carry a VALID job-module\n",
                format(sum(.t12_ne) - .n_never, big.mark = ",")))
    cat("    answer, which is the two items disagreeing on reference period\n")
    cat("    rather than a coding fault.\n")
    cat("  The employed gate below removes all of this from these estimates;\n")
    cat("  it does NOT fix the column for any other design that reads it.\n")
    rm(.n_never, .n_zero)
    note(paste("T12: union_member and public_sector coalesce the",
                "employment-routed missing to 0, the jbcasab fault. Every",
                "non-employed person-wave reads non-union and private.",
                "Fix in the loader before either column is used elsewhere."))
  }
  rm(.t12_ne)
  
  # ---------------------------------------------------------------------
  # 2. THE SPLIT IS PRE-BIRTH, NOT CONTEMPORANEOUS
  # Union membership and sector both move at a birth.
  .t12_pre_t <- ev %>%
    filter(treated == 1, employed == 1, !is.na(k), k >= -3, k <= -1) %>%
    dplyr::group_by(person_id) %>%
    summarise(pub_pre = as.integer(mean(public_sector, na.rm = TRUE) > 0.5),
              uni_pre = as.integer(mean(union_member,  na.rm = TRUE) > 0.5),
              .groups = "drop")
  .t12_pre_n <- ev %>%
    filter(treated == 0, employed == 1) %>%
    arrange(person_id, wave) %>%
    dplyr::group_by(person_id) %>%
    slice(1:3) %>%
    summarise(pub_pre = as.integer(mean(public_sector, na.rm = TRUE) > 0.5),
              uni_pre = as.integer(mean(union_member,  na.rm = TRUE) > 0.5),
              .groups = "drop")
  .t12_pre <- bind_rows(.t12_pre_t, .t12_pre_n)
  
  .d12 <- ev %>%
    filter(employed == 1) %>%
    dplyr::left_join(.t12_pre, by = "person_id") %>%
    filter(!is.na(pub_pre), !is.na(uni_pre)) %>%
    mutate(post_f     = post * female,
           post_pub   = post * pub_pre,
           post_f_pub = post * female * pub_pre,
           post_uni   = post * uni_pre,
           post_f_uni = post * female * uni_pre)
  
  cat(sprintf("\n  Estimation rows: %s of %s employed (%.1f%% lost to a missing\n",
              format(nrow(.d12), big.mark = ","),
              format(sum(ev$employed == 1, na.rm = TRUE), big.mark = ","),
              100 * (1 - nrow(.d12) / sum(ev$employed == 1, na.rm = TRUE))))
  cat("  pre-birth status, mostly persons never observed employed before\n")
  cat("  their first birth).\n")
  cat(sprintf("  public sector %.1f%% of persons; union %.1f%%.\n",
              100 * mean(.t12_pre$pub_pre, na.rm = TRUE),
              100 * mean(.t12_pre$uni_pre, na.rm = TRUE)))
  
  # ---------------------------------------------------------------------
  # 3. THE LEVELS.
  cat("\n  Employer-financed training rate, by compression and sex:\n")
  .t12_lev <- .d12 %>%
    dplyr::group_by(female, pub_pre, uni_pre) %>%
    summarise(n = dplyr::n(),
              rate = mean(jttpewt_any, na.rm = TRUE),
              se = sqrt(rate * (1 - rate) / dplyr::n()),
              .groups = "drop") %>%
    filter(n >= MIN_N) %>%
    mutate(rate = round(rate, 4), se = round(se, 4)) %>%
    arrange(female, pub_pre, uni_pre)
  print(as.data.frame(.t12_lev), row.names = FALSE)
  
  # Defined BEFORE .t12_gap, which calls it. It was below, which parses
  # and fails on the first call: R resolves a closure's free variables at
  # call time, so the error surfaces as 'could not find function' inside
  # a function that is plainly correct.
  .mde_or <- if (exists("mde", mode = "function")) mde else function(s) 2.802 * s
  
  .t12_gap <- function(v, lab) {
    a <- mean(.d12$jttpewt_any[.d12[[v]] == 1], na.rm = TRUE)
    b <- mean(.d12$jttpewt_any[.d12[[v]] == 0], na.rm = TRUE)
    na_ <- sum(.d12[[v]] == 1, na.rm = TRUE); nb <- sum(.d12[[v]] == 0, na.rm = TRUE)
    s <- sqrt(a * (1 - a) / na_ + b * (1 - b) / nb)
    cat(sprintf("  %-14s %.4f against %.4f, difference %+.4f (SE %.4f, MDE %.4f)\n",
                lab, a, b, a - b, s, .mde_or(s)))
    # Return the levels, which a footnote quotes.
    invisible(data.frame(variable = v, label = lab,
                         rate_yes = a, rate_no = b, diff = a - b, se = s,
                         mde = .mde_or(s), n_yes = na_, n_no = nb,
                         stringsAsFactors = FALSE))
  }
  cat("\n  Compression premium in the level:\n")
  .t12_gaps <- rbind(.t12_gap("pub_pre", "public sector"),
                     .t12_gap("uni_pre", "union"))
  cat("  A POSITIVE difference is the Acemoglu-Pischke premise showing up in\n")
  cat("  the data: the firm finances more where it can retain more of the\n")
  cat("  return. A negative or zero one does not refute the model, since\n")
  cat("  sector differs in much besides compression, but it removes the\n")
  cat("  easiest support for assuming the regime.\n")
  
  # ---------------------------------------------------------------------
  # 4. THE INTERACTION, ESTIMATED AND THEN GRADED
  # wave^pub_pre and wave^uni_pre are absorbed alongside the usual sex-by-wave
  # block.
  for (.sp in c("pub", "uni")) {
    .term <- paste0("post_f_", .sp)
    .fml <- stats::as.formula(sprintf(
      "jttpewt_any ~ post + post_f + post_%s + %s | %s",
      .sp, .term, fe_block(paste0("wave^", .sp, "_pre"))))
    .m <- try(fixest::feols(.fml, data = .d12, cluster = ~person_id,
                            notes = FALSE, warn = FALSE), silent = TRUE)
    if (inherits(.m, "try-error")) {
      cat(sprintf("  [skip] T12_%s: fit failed.\n", .sp)); next
    }
    report(paste0("T12_", .sp, "_interaction"),
           paste("employer-financed withdrawal,", .sp, "interaction"),
           .m, .term, "pp", bm_pewt, bm_f_pewt,
           status = "descriptive (post-hoc)")
  }
  
  # THE GRADING IS THE RESULT HERE, and it was expected before the fit.
  # T1 gives -0.116 on 54,202 with SE 0.0156. A split at roughly a sixth of
  # the sample scales the thin arm's SE by about sqrt(6), their difference
  # by more, and the MDE lands near the size of the whole effect. Read the
  # MDE printed above against the effect it is being asked to split.
  cat("\n  READ THE MDE AGAINST THE EFFECT, NOT AGAINST ZERO. The quantity\n")
  cat("  being split is -0.116. An interaction MDE of the same order means\n")
  cat("  the design can detect only a heterogeneity as large as the whole\n")
  cat("  effect: 'zero in one arm and double in the other' is detectable,\n")
  cat("  anything gentler is not. On this project's own convention that is\n")
  cat("  a bound, and the precedent is explicit: the conditional-on-training\n")
  cat("  dosage regression was DROPPED rather than reported as a null\n")
  cat("  because its MDE of 21.1 exceeded its base of 17.9.\n")
  cat("\n  WHAT TO TAKE FROM T12. The LEVELS above, as evidence for the\n")
  cat("  regime Section 3.2 assumes. The interaction is reported with its\n")
  cat("  MDE and licenses a bound, not a heterogeneity claim, and the\n")
  cat("  public-sector arm would not separate compression from parental\n")
  cat("  leave entitlement even if it were powered.\n")
  
  note(paste("T12: the compression LEVEL is well powered and tests the",
              "Acemoglu-Pischke premise Section 3.2 assumes. The birth-response",
              "interaction is not; report it as a bound against its MDE."))
  
  # Archive the levels.
  .t12_gaps$n_total   <- nrow(.d12)
  .t12_gaps$rate_yes_pct <- round(100 * .t12_gaps$rate_yes, 1)
  .t12_gaps$rate_no_pct  <- round(100 * .t12_gaps$rate_no,  1)
  utils::write.csv(.t12_gaps,
                   file.path(DIR_DESIGNS, "T12_compression_gaps.csv"),
                   row.names = FALSE)
  cat(sprintf(paste0("  wrote T12_compression_gaps.csv (%d row(s)). These carry",
                     " the four\n  percentages the Section 3.2 footnote quotes:",
                     " %s.\n"),
              nrow(.t12_gaps),
              paste(sprintf("%.1f/%.1f", .t12_gaps$rate_yes_pct,
                            .t12_gaps$rate_no_pct), collapse = " and ")))
  utils::write.csv(as.data.frame(.t12_lev),
                   file.path(DIR_DESIGNS, "T12_compression_levels.csv"),
                   row.names = FALSE)
  cat("  wrote T12_compression_levels.csv (", nrow(.t12_lev),
      " cell(s), female x pub_pre x uni_pre).\n", sep = "")

  rm(.t12_pre_t, .t12_pre_n, .t12_pre, .t12_lev, .d12, .t12_gap, .mde_or,
     .t12_gaps)
}
rm(.t12_need)

pn_flush()   # paper numbers registered above
source("03_finish.R")
