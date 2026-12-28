# Two-date estimates for the four training groups

This folder writes Online Appendix Tables 16 and 19, and the two-date sentences in Online Appendix E.8 and E.9. It holds R source, documentation and an invented test panel. It holds no HILDA records. `README.md` describes the estimates, the inference and every output file.

Run it inside the approved HILDA environment, after the real-mode run in Section 6 of the main README.

## 1. Check the inputs

In R, set the working directory to the repository root, the folder that holds `run_all.R`.

```r
stopifnot(file.exists("HILDA_paired_v10_14/generate_tables.R"), file.exists("run/handoff/ev.rds"))
sapply(c("fixest", "dplyr", "digest"), requireNamespace, quietly = TRUE)
```

The input is the event roster that stage 03a writes to `run/handoff/ev.rds`: everyone in the event-study sample in Waves 12 to 24, employed or not. Do not use a table of employed workers or a roster already restricted to pairs. The launcher stops unless the roster is the full Release 24 one (68,361 person-waves, 10,902 people), and it refuses a synthetic roster.

The first two packages are required. With `digest`, the final run saves a checkpoint every 50 draws. Without it the run still works, but a restart needs a new folder. No packages are downloaded.

## 2. Generate both tables

```r
source("HILDA_paired_v10_14/generate_tables.R")
folder <- "run/output/two_dates/v10_14"
files  <- generate_paired_tables(run_dir = folder)
```

The launcher first runs a 19-draw pilot, which must pass 28 checks against published values, and then 1,999 joint bootstrap draws with seed 20261218. Both stages write their own files. Never report the pilot's results as final inference. Use a new folder name for each new run.

To use a roster saved elsewhere, set `roster = "path/to/ev.rds"`. To use one already in memory, set `ev`.

## 3. Review the results inside the secure environment

```r
review_paired_results(folder)
```

This reads the saved CSV files only. It prints, in percentage points, the main, reweighted and two-date estimates for the four groups, overall participation and the two totals, with the two-date intervals and both differences (common weights, and main minus two dates). It then prints the two joint tests, an identity check (the difference for overall participation equals the paid-time difference plus the own-time-only difference), four prompts and the paid-time row against the printed values.

Each prompt names the places in the paper that rest on the main estimates. `OK` means the prompt did not fire. `REVIEW` means that those places should be reread against the new numbers. The prompts use the yardstick of Section 5.2, a move of about a sixth. A small difference or a large p-value cannot establish equality or rule out selection at the later date.

The CSV files remain the full record. `comparison_pp.csv` uses percentage points. `joint_outcomes.csv`, `paths.csv` and `pooled.csv` use probabilities.

## 4. Add the two files to the paper

After the applicable disclosure review, copy both files from the same final run into the two tables folders, and keep their names.

```r
for (d in c("run/output/tables", "run/els-cas-templates/tables"))
  file.copy(files, d, overwrite = TRUE)
```

- `paired_four.tex` holds the joint outcome for workplace training in paid or own time in Online Appendix E.8, and the joint tests, Table 19 and the two-date paragraph in E.9. It also defines a sentence for the Conclusion, which the paper does not use.
- `paired_multiplicity.tex` holds Table 16 and its paragraph in Online Appendix E.7. The net_participation stage takes the two-date estimate for any workplace training from its Panel B, so run that stage next (step 5 of Section 6 in the main README). The text and Table 4 quote that estimate.

The paper also types numbers from Table 19: the interval for the paid-time difference in Section 5.3 and Online Appendix E.9, the change in own time only in Section 5.3, and a sentence on all own-time training in E.9. If the run is ever redone, `R/checks/check_text_numbers.R` compares them with the new values.

Compile the paper until the cross-references settle, and confirm that Table 19 matches the review printout. Keep the roster, CSV files, checkpoints and logs inside the authorised environment. The paper compiles without either file, using its existing results and scope statements.

## Rewriting the tables from a finished run

```r
source("HILDA_paired_v10_14/generate_tables.R")
rebuild_paired_tables("run/output/two_dates/v10_14")
```

This rewrites both tables from the CSV files of a completed final run, without new estimation. The new files go to `final/tables_v10_14/` inside that run, and the original files stay as they are. The function refuses files from a synthetic run, a run with failed checks or a run with fewer than 999 draws.

## Interrupted runs

With `digest` installed, an interrupted final run can reuse completed blocks once the first 50 draws are saved. Use the same input, run folder, R and package versions, thread count and seed. Do not run two processes in the same folder.

```r
source("HILDA_paired_v10_14/generate_tables.R")
files <- generate_paired_tables(run_dir = "run/output/two_dates/v10_14", resume = TRUE)
```

The code checks the run signature, redoes incomplete blocks and never replaces completed tables. If a check against the published values fails, the run stops before the bootstrap. Look at the failing rows in `benchmark_checks.csv`, check the sample and the package versions, and then use a new run folder. Do not use results from a different release or bypass a mismatch.

## Software test

Run `Rscript --vanilla test_synthetic.R` inside this folder, in a separate session. It uses invented data only, takes under a minute and ends with PASS. It checks the two-date comparison against an independent join, the identities, missing interviews, the joint outcomes, the bootstrap inference, the tables and sentences against the saved values, rebuilding from CSV files, the review printout and, with `digest`, recovery from an interruption. It does not validate the restricted estimates.
