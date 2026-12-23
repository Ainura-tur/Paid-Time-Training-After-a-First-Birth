# =============================================================================
# paper_numbers_derived.R declares the numbers that the paper prints in a form no
# table holds: a ratio of two estimates, a percentage, an interval, a phrase. Each
# is one pn_derive() call, a formula over registered keys. pn_write_tex() reads the
# file and computes them each time it writes paper_numbers.tex.
# =============================================================================

# pn_write_tex() clears the declarations before it reads this file. The line below
# does the same for a source() by hand, which would otherwise stop at the first key
# as "declared twice".
if (exists(".PN") && is.environment(.PN)) .PN$derive <- list()

# ---- training ---------------------------------------------------------------------
# The ledger's benchmark is a quarter of each base, so the base is four times it.
pn_derive("ledger.base_f", ~ 4 * ledger.T1_attached.benchmark_f, digits = 3,
          note = "women's paid-time rate before the birth, employed person-waves")
pn_derive("ledger.T1_attached.se.d4", ~ ledger.T1_attached.se, digits = 4,
          note = "static estimate, employed or on leave, beside the couple-robust standard error")
pn_derive("ledger.T3_ddd.se.d4", ~ ledger.T3_ddd.se, digits = 4)
pn_derive("ledger.T5_hours_uncond.est.d2", ~ ledger.T5_hours_uncond.est, digits = 2)
pn_derive("ledger.T5_hours_uncond.se.d2", ~ ledger.T5_hours_uncond.se, digits = 2)
pn_derive("ledger.T12.mde_mean.d2", ~ (ledger.T12_pub_interaction.mde + ledger.T12_uni_interaction.mde) / 2,
          digits = 2, note = "minimum detectable effect of the two sector interactions, on average")

# Formal study, with its 95 percent interval (Online Appendix F.5).
pn_derive("R4.all.kge0.STUDY.full_time_student.est.d4", ~ R4.all.kge0.STUDY.full_time_student.est, digits = 4)
pn_derive("R4.all.kge0.STUDY.full_time_student.se.d4", ~ R4.all.kge0.STUDY.full_time_student.se, digits = 4)
pn_derive("R4.all.kge0.STUDY.full_time_student.ci_lo.d4",
          ~ R4.all.kge0.STUDY.full_time_student.est - qnorm(0.975) * R4.all.kge0.STUDY.full_time_student.se,
          digits = 4)
pn_derive("R4.all.kge0.STUDY.full_time_student.ci_hi.d4",
          ~ R4.all.kge0.STUDY.full_time_student.est + qnorm(0.975) * R4.all.kge0.STUDY.full_time_student.se,
          digits = 4)

# ---- hours ------------------------------------------------------------------------
pn_derive("hoursarm.BC.attenuation.words",
          ~ 1 - (hoursarm.B.est + hoursarm.C.est) / (2 * hoursarm.A.est), words = "about a third",
          note = "how much smaller the static estimate is with a control for hours, on average")
# Training by band of usual hours, women with no birth, against 35 to 44 hours, in points.
pn_derive("R7stage1.E1.women.1_15.pp", ~ -100 * R7stage1.E1.women.1_15, digits = 1)
pn_derive("R7stage1.E1.women.25_34.pp", ~ -100 * R7stage1.E1.women.25_34, digits = 1)

# ---- wages ------------------------------------------------------------------------
pn_derive("R6.pre_specified.m8.abs_t", ~ abs(R6.pre_specified.m8.gap / R6.pre_specified.m8.gap_se), digits = 2)
pn_derive("R6.pre_specified.post_0_4.min",
          ~ min(R6.pre_specified.0.gap, R6.pre_specified.1.gap, R6.pre_specified.2.gap,
                R6.pre_specified.3.gap, R6.pre_specified.4.gap), digits = 3)
pn_derive("R6.pre_specified.post_0_4.max",
          ~ max(R6.pre_specified.0.gap, R6.pre_specified.1.gap, R6.pre_specified.2.gap,
                R6.pre_specified.3.gap, R6.pre_specified.4.gap), digits = 3)
pn_derive("R6.pre_specified.10.gap.pct", ~ -100 * (exp(R6.pre_specified.10.gap) - 1), digits = 0,
          note = "the wage gap ten years after the birth, in percent")
pn_derive("wptest.plain.gap_net_of_the_lead_drift_k10.abs_t",
          ~ abs(wptest.plain.gap_net_of_the_lead_drift_k10.estimate / wptest.plain.gap_net_of_the_lead_drift_k10.se),
          digits = 2)
pn_derive("wptest.plain.late_window_minus_early_window.se.d4",
          ~ wptest.plain.late_window_minus_early_window.se, digits = 4,
          note = "years 5 to 10 less years 0 to 4, beside the couple-robust standard error")
