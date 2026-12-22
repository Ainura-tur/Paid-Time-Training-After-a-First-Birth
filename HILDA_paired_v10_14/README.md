# Estimation notes

## Inputs

Use the original, unscreened Release 24 event roster, one row per person and wave. The default input is `run/handoff/ev.rds`, which stage 03a writes. Do not apply an employment restriction before calling the code.

| Column | Meaning |
|---|---|
| person_id, wave | Stable person identifier and numeric HILDA wave 12–24 |
| female, treated | Binary sex indicator and time-invariant indicator of an observed first birth |
| k | Numeric event time for parents. Wave minus k gives the birth cohort. Controls have no observed birth. |
| employed, training_module_asked | Binary employment at interview and survey routing indicator |
| jttpewt_any, jttpeot_any | Cleaned indicators for paid-time and own-time training at the workplace |

The code uses the actual wave before first birth, not the previous available interview. It rejects duplicate keys, invalid cohorts, unknown employment or routing, inconsistent sex or cohort and missing responses on employed, asked observations. An unasked training module is coded as no affirmative report. The sensitivity analysis requires both modules to have been asked. A missing interview is never imputed as an observed absence from work.

## Main and paired comparisons

1. Form four exhaustive annual states from the two binary workplace items. A worker reporting neither can still train elsewhere. The change in any workplace participation is minus the change in neither. The change in paid-time training adds the changes in paid time only and both. The difference between overall and paid-time changes therefore equals the own-time-only change.
2. Fit sex-specific Sun–Abraham event studies with person and wave fixed effects and reference period −1. Estimate all four outcomes directly. Check identical records and cohort-by-horizon support across outcomes. Validate the derived changes against separate fits in the original sample. Use the paper's pooled cohort weights and include all supported post-birth horizons.
3. Within each cohort and horizon, keep the same people employed at both dates. Allow gaps between the two dates. For each sex subtract the mean change for controls with no observed birth, employed at both corresponding calendar dates, from that for parents. Subtract the fathers' difference from the mothers' difference. Keep cells with all four groups. Pool using counts of paired mothers plus paired fathers.
4. The aligned estimate averages the main regression coefficients over the paired support with paired weights. It holds that mix fixed when comparing methods. Main minus paired includes the change in weights. Aligned minus paired uses common weights; the exported table, the sentences for Online Appendix E.9 and the Conclusion, and Panel C of the multiple-testing table report it as "reweighted main minus two dates". Counts summed across cells are pairs, not distinct workers.
5. Separately estimate employment, employment and paid-time training, employment and any workplace training, and employment and own-time-only training on the full roster. Code these joint outcomes as zero outside employment even when respondents trained earlier in the year. Use person-clustered standard errors and normal intervals, matching Online Appendix E.8. Also repeat after omitting employed skips. A comparison of joint and conditional outcomes does not isolate selection bias.

## Inference

Resample complete person histories with replacement within sex and parent status. Retain each repeated selection with a fresh identifier. Use the same resample for all four outcomes, refitting the models and rebuilding eligible pairs, cells and weights. Form contrasts and estimator differences inside each replication. The reported standard errors are bootstrap standard deviations and the intervals use the 2.5th and 97.5th percentiles. A pooled failure stops the run. No horizon interval is reported if that horizon is absent in any draw.

The first three annual categories span the four changes. Use their covariance for a three-degree-of-freedom Wald test of equality across estimators, conditional on full rank. The paired lead tests cover years −8 through −2. Each multiple-testing family is adjusted separately. Holm uses two-sided normal tests with person-clustered SEs for main effects and bootstrap SEs for paired effects and estimator differences. The Romano–Wolf procedure centres common bootstrap draws, uses the bootstrap SD of each outcome, takes the maximum absolute standardised statistic among remaining hypotheses and enforces monotonicity. Neither and its complement are tested once. These exploratory adjustments do not correct for the choice of outcomes after examining the data.

The original paid-time comparison in Online Appendix E.9 used 499 draws. This extension uses 1,999 joint draws, so its intervals need not match the earlier ones exactly. The code does not estimate an effect for those employed under both potential birth scenarios.

## Saved aggregates

| File in final/ | Content |
|---|---|
| benchmark_checks.csv | 28 replication checks on existing counts, effects and standard errors. No new category-specific paired result is prescribed. |
| comparison_pp.csv | Four categories, overall participation, inclusive rates and two contrasts. Estimates, SEs and intervals in percentage points. |
| pooled.csv, paths.csv | Pooled and horizon-specific estimates in probability units, including separate changes for mothers and fathers and the asked-at-both-dates check. |
| coverage.csv, draw_support.csv | Cell counts, weight coverage and paired observation counts. The latter file tracks changing support in the bootstrap. |
| joint_outcomes.csv | Full-roster outcomes in probability units, including the joint employment and overall workplace indicator. |
| paired_covariance.csv | Covariance of the four paired estimates, in squared probability units. Multiply by 10,000 for squared percentage points. |
| joint_comparisons.csv, paired_leads.csv | Joint equality and pre-birth Wald tests. A missing value indicates unavailable inference. |
| multiplicity.csv, displayed_holm.csv | Multiple-testing results and a separate arithmetic check using printed estimates. The latter uses percentage points. |
| run.txt, checkpoints/ | Software versions, seed, completion record and optional internal bootstrap blocks. |
| paired_four.tex, paired_multiplicity.tex | Manuscript-ready aggregate fragments for disclosure review. The first holds the sentences and the table with the common-weight differences; the second holds the adjusted tests. |

The optional low-level call `run_training_pairs(..., transitions = TRUE)` also writes a 16-cell table of annual state transitions. Keep this diagnostic inside the secure environment. A survey year can contain multiple courses, so a change of state cannot identify the movement of a particular course.

## Reproducibility

The folder holds a copy of `R/shared/sa_common_weights.R`, an invented panel and independent tests. The bootstrap can take substantial time. The checkpoint digest compares the in-memory input and analysis configuration. Checkpoint files contain aggregate draws, random-generator state, support counts and a run signature. They contain no person histories and must remain internal. See START_HERE.md for the supported entry point, the review function, rebuilding tables from a finished run and the restart procedure.
