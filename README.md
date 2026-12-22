# Replication Package

## Which Training Do Mothers Lose? Paid-Time Training After a First Birth

Ainura Tursunalieva (CSIRO) and Ratbek Dzhumashev (Monash University)

This README follows the Social Science Data Editors template. The analysis data
are confidential, so the package holds code only; Section 2 explains how to
obtain the data. A generator for a synthetic HILDA panel lets the whole pipeline
run without them (Section 1).

---

## 1. Overview

The code, written in R, builds the analysis panel from the raw HILDA release and
reproduces the paper's exhibits. `run_all.R` runs the pipeline in one of two
modes:

```sh
Rscript run_all.R                      # synthetic mode, the default
DATA_MODE=real Rscript run_all.R       # real mode, restricted data
```

**Synthetic mode** writes a synthetic panel with the schema of the real one
(`R/data/00b_make_synthetic_hilda.R`), checks it
(`tests/00c_check_synthetic_panel.R`) and runs the analysis stages on it. It
needs no access to HILDA. **Its results are illustrative and do not reproduce
the paper's estimates.** Its output says so: every figure prints "Synthetic data:
not a result", every table file that `run_all.R` leaves carries the same words in
a comment, and a draft compiled with those files prints a notice under its title.
**Real mode** builds the panel from the restricted release
(`R/data/01_build_panel.R`) and runs the authors' verified sequence. Only approved
HILDA users can run it (Section 2). It stops if `run/` holds the output of a
synthetic run.

### 1a. How a run works

The scripts source one another by bare file name, so they must run from one
flat folder. `config.R` therefore copies every script from `R/` into `run/`,
and the pipeline runs there. Everything a run writes stays in `run/`, which git
ignores. Edit scripts in `R/`, not in `run/`: each run copies `R/` over `run/`,
and it stops rather than overwrite a copy in `run/` that was edited after its
source.

In synthetic mode, `run_all.R` installs and version-checks the packages
(`PACKAGES.R`), reads the settings (`config.R`), builds and checks the
synthetic panel, and runs the analysis stages in the order of the authors'
build, each in its own R process: `02 -> 03a -> 03b -> 03c -> 04 -> master ->
employer_checks -> 05 -> pre_analysis -> robust -> couple_clustering -> 06 ->
07 -> sensitivity -> four_states -> selection -> identification ->
net_participation -> screen -> figures -> tables`. It skips the steps that need
the raw release or the real data: the loader, the Wave 24 calendar check, the
panel from Wave 7, the two reconciliations and the check of the numbers typed in
the text. It also shortens the slow steps:
03c fits its DML arms with a quick lasso pass, and every bootstrap uses 49
replicates. `SYNTH_FULL=1` runs them at the published settings.

Many scripts compare their results with the published values and warn when the
two differ. On synthetic data these comparisons fail by design and do not stop
the run. The checks that guard the pipeline itself compare one stage with
another stage of the same run, so they still apply: `robust_30_49.R`,
`screen_audit.R` and the selection stage stop if they cannot reproduce this
run's own estimates, and `couple_clustering.R` checks its roster against 03a's.

| Variable | Default | Effect |
| --- | --- | --- |
| `DATA_MODE` | `synthetic` | `real` uses the restricted release |
| `N_PERSONS` | `6000` | persons drawn for the synthetic panel |
| `SYNTH_SEED` | `20261021` | seed of the synthetic panel |
| `SYNTH_REBUILD` | unset | `1` rebuilds the synthetic panel and removes the previous synthetic run's outputs |
| `SYNTH_FULL` | unset | `1` runs the slow steps at published settings |
| `SYNTH_KEEP_GOING` | unset | `1` runs every stage after one fails |
| `HILDA_ROOT` | `run/` | the root the pipeline's contract resolves; if set, it must name `run/`, or `config.R` stops |
| `HILDA_DATA_DIR` | `data/raw` | the raw release (real mode) |
| `MASTER_HH_THREADS` | up to 4 | threads for fixest, ranger and grf |

### 1b. The synthetic panel

The synthetic panel is random data with the schema of the analysis panel that
`01_build_panel.R` (build v21.49) writes: the same 414 columns, types, factor
levels and panel attributes, plus `attr(, "synthetic") = TRUE`. It builds in
the structure the designs depend on and plants effects of the kind the paper
studies, so the estimates carry sensible signs; the generator documents both.
Its numbers change with the seed and the panel size, and must not be reported
or cited. One exception: if `paper_tables.R` cannot build
`tab_training_coverage` or `tab_which_side` from its inputs, it writes a typed
fallback that holds the published values, and its log says so. Every result in
the manuscript comes from real mode on HILDA General Release 24.

---

## 2. Data availability and provenance statements

### 2.1 Rights and license

The authors have legitimate access to, and permission to use, the data in this
manuscript, under a confidentiality deed with the Australian Data Archive. The
HILDA Survey data are governed by that deed and the conditions of the
Department of Social Services. They cannot be redistributed, so they are not
included in this package.

### 2.2 Data availability statement

The analysis uses unit-record data from the HILDA Survey, General Release 24
(DOI 10.26193/6M1BMR), managed by the Melbourne Institute and funded by the
Australian Government Department of Social Services (DSS). The data are
confidential and cannot be redistributed. Approved researchers, including
researchers outside Australia, can apply for them free of charge through the
DSS Longitudinal Studies Dataverse in the Australian Data Archive
(https://dataverse.ada.edu.au/dataverse/hilda), subject to a signed
confidentiality deed. All code needed to build the analysis sample from the
raw release and to reproduce every table and figure is in this repository; the
raw data are not.

Note to the editor and Data Editor: the deed bars the authors from providing
the microdata, even privately. The Data Editor can obtain identical data by
signing the same deed with DSS through the Australian Data Archive. The authors
commit to keeping the code for at least five years and to answering reasonable
requests for clarification.

### 2.3 Details on the data source

| Item | Detail |
| --- | --- |
| Dataset | HILDA Survey, General Release 24, Waves 12 to 24 (2012 to 2024); one robustness check starts in Wave 7 (2007) |
| Provider | Australian Data Archive (ADA), DSS Longitudinal Studies Dataverse |
| DOI | 10.26193/6M1BMR (citation in Section 9) |
| Access | Restricted; free to approved researchers under a confidentiality deed |
| Format expected | Stata files `Combined_l240c.dta` to `Combined_x240c.dta`; the wave7 stage also reads `Combined_g240c.dta` to `Combined_k240c.dta` |
| Location in package | `data/raw/`, or the folder named by `HILDA_DATA_DIR`; gitignored |

The HILDA release is the only source dataset.

---

## 3. Dataset list

The loader (real mode) or the generator (synthetic mode) writes the analysis
panels to `run/`. The pipeline then writes derived files under `run/output/`,
`run/handoff/` and `run/run_logs/`. All of them are gitignored.

| File | Written by | Used by |
| --- | --- | --- |
| `run/hilda_panel_data_W12_W24_slim.rds` | `01_build_panel.R` / `00b_make_synthetic_hilda.R` | every design |
| `run/hilda_panel_data_extended.rds` | `01_build_panel.R` / `00b_make_synthetic_hilda.R` | the wave 15 to 24 subset |
| `run/wave7/hilda_panel_data_W07_W24_slim.rds` | `wave7_panel.R` (real mode only) | the same script |
| `run/output/fte_experience/panel_fte_addendum.rds` | `02fte_experience.R` | 03c, the experience arms |
| `run/handoff/*.rds` | the contract's registry | later stages: the frame, the event roster (`ev`), the ledger |
| `run/output/designs/training_ledger.csv` | 03a, 03b, 03c, 04 | the master, which registers its rows as the `ledger.*` numbers; the tables |
| `run/output/results/cs_event_study_results.rds` | `CS_event_study.R`, through the master | the wage path, 05, the tables |
| `run/output/diagnostics/` | 05, robust, couple_clustering, 06, 07, sensitivity, four_states, selection, identification, net_participation, screen, wave7 | the appendix tables, the figures, the macros and the check of the typed numbers |
| `run/output/numbers/*.csv` | the master, 05, 07, sensitivity, four_states, selection, identification, net_participation and other stages | `paper_numbers.tex`, the numbers the text quotes |
| `run/output/multiple_testing/` | `multiple_testing_v10.R`, run by hand (Section 6) | Table 15 |
| `run/output/two_dates/` | `HILDA_paired_v10_14/`, run by hand (Section 6) | Tables 16 and 19, the two-date sentences in Online Appendix E.8 and E.9, and net_participation, which takes one estimate from it |

---

## 4. Computational requirements

### 4.1 Software

The reference results were produced with R 4.5.2 on Windows 11 x64 (build
26100), with fixest 0.14.2. `PACKAGES.R` installs and version-checks the CRAN
packages: tidyverse, fixest, lmtest, sandwich, patchwork, HonestDiD, DoubleML,
mlr3, mlr3learners, ranger, glmnet, grf, lgr, haven and digest. Synthetic mode
also ran on Linux with R 4.4.3 and with R 4.3.3, with fixest 0.14.2 in both.

HonestDiD supplies the Rambachan-Roth intervals for the wage path in Online
Appendix G. Without it the master skips them and prints only a note. The four
numbers they give are then unregistered, and the manuscript does not compile.

### 4.2 Controlled randomness

The synthetic panel uses its own seed (`SYNTH_SEED`), so a given seed and panel
size always give the same panel. The pipeline sets its own seeds: the master
sets `set.seed(42)`, the DML learners in 03c use fixed seeds, and each
bootstrap sets its seed where it runs. The selection stage's bootstrap uses
`SEL_SEED`, default 20261215, and the two-date package uses 20261218. The
net_participation stage uses the seed of 07's block Q, so the two draw the same
samples of people and their intervals must agree.

### 4.3 Memory and runtime

| Run | Machine | Time |
| --- | --- | --- |
| Real mode, full pass | reference machine (Section 4.1) | about 5 hours |
| Synthetic mode, default | Linux, 2 cores, 7 GB RAM | about 21 minutes |
| Synthetic mode, `SYNTH_FULL=1` | the same | much longer; 03c alone takes roughly 75 minutes |

On the real data, 03c's twenty DML arms took 103 and 110 minutes in two runs,
with the forests on four threads. Stage 07 took 111 minutes, 109 of them in
block Q's person bootstrap of 199 replicates; `V7_Q_BOOT_B=0` skips it, and its
numbers are then missing. 05 took 51 minutes, the master 11, 06 8, the
selection stage 7 (`SEL_B` sets its 499 replicates) and the employer checks 5.
The net_participation stage took 12 minutes (`NPC_B` sets its 199 replicates)
and the identification stage 19 seconds. The sensitivity stage fits seven
models and no bootstrap; it took 4 seconds on the synthetic panel and has not
yet been timed on the real data. The first run of wave7 builds a second panel
from eighteen waves of the raw release, which has not been timed; later runs
use that panel again and took 15 seconds. Every other timed stage took under a
minute. There is no recorded time on the real data for four_states,
pre_analysis, the Wave 24 check, the multiple-testing step or the two-date
package. 03c gives its forests one thread fewer than the machine has cores, up
to four, unless `MASTER_HH_THREADS` sets the number.

Peak memory on the real data was not recorded. In a synthetic run it was about
4 GB, in the master. The real panel has about three times as many person-waves
(134,131 against 43,153), so a workstation with at least 16 GB of RAM is
recommended.

---

## 5. Description of programs and code

```
repo-root/
├── run_all.R, config.R, PACKAGES.R   entry point, settings and packages
├── R/                                the scripts, by role (below)
├── HILDA_paired_v10_14/              the two-date estimates (Tables 16 and 19)
├── tests/                            the check of the synthetic panel
├── tools/                            the authors' sync tool
├── data/raw/                         the HILDA release goes here (real mode)
└── run/                              made by config.R; holds every output (gitignored)
```

| Folder | What it holds |
| --- | --- |
| `R/data/` | `01_build_panel.R`, which builds the two panels from the raw release (real mode), and `00b_make_synthetic_hilda.R`, which writes synthetic stand-ins (synthetic mode) |
| `R/shared/` | code that the stages source: `00_contract.R` (paths, the handoff registry and shared helpers), `00compat.R` (guards on the panel's restrictions), `paths.R` (a fallback for scripts run outside the contract), the 03 modules (`03_logging.R`, `03_common.R`, which builds the event roster, and `03_finish.R`), `sa_common_weights.R` (women-minus-men contrasts on common cohort weights), `paper_numbers.R` with `paper_numbers_derived.R` (the registry of the numbers the text quotes), and `synthetic_mark.R`, which marks the output of a synthetic run |
| `R/stages/` | the analysis stages, listed below |
| `R/exhibits/` | `RUN_FIGURES_PAPER.R`, which draws the figures that 07, selection and identification do not, and `paper_tables.R`, which writes the remaining table fragments and the macro files and copies every fragment to the paper's folder |
| `R/checks/` | real-mode steps: the Wave 24 leave check, which reads the raw Wave 24 file; the two reconciliations, which are the source of some counts the text quotes and assert them on the real data; and `check_text_numbers.R`, which recomputes every number that the authors typed into the paper and compares the two (Section 6, step 5) |
| `R/drivers/` | the authors' real-mode drivers: `clean_session_run.R`, the full build, and `RUN_ALL.R`, which runs named stages and checks each log against the verified run |
| `HILDA_paired_v10_14/` | the two-date estimates for the four training groups, with a guide (`START_HERE.md`), notes on the estimates and a test. The folder runs from the repository root. It sits outside `R/` because it carries a copy of `sa_common_weights.R`, and `config.R` stops when two scripts under `R/` share a name |

The stages, in run order:

| Stage | Script | What it does |
| --- | --- | --- |
| 02 | `02fte_experience.R` | full-time-equivalent experience |
| 03a, 03b, 03c | `03a_design_audit.R`, `03b_fee_descriptives.R`, `03c_experience_units.R` | the blind design audit: designs T0b, T1, T2, T4 to T7, T9 and T12 (03a); the fee designs T3 to T3c and the triple difference (03b); the twenty DML arms of design T8 (03c) |
| 04 | `04_place_time_fees.R` | designs T10 and T11: place and time of training, by fee |
| master | `MASTER_training_y.R` | the event studies, the wage path and the cross-partial profile, through `CS_event_study.R`, `training_event_study.R`, `paid_own_divergence.R` and `MASTER_paper_numbers.R` |
| employer_checks | `employer_profile_checks.R` | checks A to G, including Table 2's pre-birth shares |
| 05 | `05_mechanisms.R` | further analyses and the tables of Online Appendix H |
| pre_analysis | `pre_analysis_diagnostics.R` | `headline_figures.csv`, which the tables read |
| robust | `robust_30_49.R` | the conventional 30 to 49 age window |
| couple_clustering | `couple_clustering.R` | couple-robust standard errors |
| 06 | `06_inference.R` | the couple block bootstrap and the paid-less-own event study |
| 07 | `07_channels.R` | second births, hours, job stage, leave, the illustrative wage calculation and Table 1 |
| sensitivity | `sensitivity_checks.R` | the checks of the December 2026 presubmission review: the post-birth average with the birth wave left out, the overlap of the hours weights, and the wage calculation at other returns and with depreciation (Section 5.2, Tables 3, 12, 14, 26 and 28) |
| four_states | `four_states.R` | Table 2 and the proportional contrast, through `HILDA_four_states.R` and `register_v10_four_states.R` |
| selection | `employment_selection_checks.R` | who enters the employed-only fit, the paired check and the full-roster outcome (Figure 1(b), Tables 4 and 18, Online Appendix E.8 and E.9) |
| identification | `identification_checks.R` | what the test of the leads can detect, the estimates net of a linear trend and with the birth cohorts held fixed, the event-study coefficients, and Figures 1(a), 3 and 7 (Section 5.2, Tables 3, 11 and 12, Online Appendix E.4) |
| net_participation | `net_participation_checks.R` | any workplace training beside paid-time training: the share that own time offsets, the first two years, everyone interviewed, the hours adjustments, and training with and without a contribution to its cost (Tables 4, 5, 8, 25 and 26). In real mode it runs after the two-date package (Section 6) |
| screen | `screen_audit.R` | estimates with and without the experience screen |
| wave7 | `wave7_panel.R` | the main estimates on a panel that starts in Wave 7 (Table 14 and Online Appendix C.5). Real mode only: it builds its own panel from the raw release with a changed copy of the loader |
| by hand | `multiple_testing_v10.R` | Table 15: Holm and Romano-Wolf adjusted p-values for six training outcomes. No driver runs it (Section 6) |
| by hand | `HILDA_paired_v10_14/generate_tables.R` | Tables 16 and 19: the four training groups among workers employed at both dates, their differences from the main estimates on common weights, and adjusted p-values. No driver runs it (Section 6) |

`07_channels.R` runs in blocks, which the top of the script lists. `V7_BLOCKS`
runs some of them, for example `V7_BLOCKS=S,C,Q`; the other blocks keep the
numbers of their last run. Block L also computes trimming bounds for selection
into employment, which the paper does not report (Online Appendix E.8 says why).

`tests/00c_check_synthetic_panel.R` tests the generator, not the paper: it
checks the synthetic panel's schema and invariants, and that simplified
versions of the paper's designs recover the planted effects.

The scripts in `R/` have the same names as in the authors' project folder,
where they sit in one flat folder. `tools/sync_from_project.R` copies changed
scripts from that folder into their places in `R/`.

### 5.1 What was fixed in advance, and what came later

The three 03 stages form a blind design audit. Run on their own, they log only
standard errors, minimum detectable effects and a verdict for each design, and
they write their point estimates to `BLIND_training_estimates.rds`. The audit
compared nine designs for the mother-father difference before any point
estimate was seen, and fixed the static comparisons in Table 3, the
within-couple design, the reference-period clock and the tests for
anticipation. The master turns the blind off, and its log records that it did.
As Section 4.3 of the paper says, the four training groups in Table 2, the
log-odds comparisons, the hours adjustments, the illustrative wage calculation
in Section 6.3, the checks on employment, trends and cohorts (Online Appendix
E.4, E.8 and E.9), the event studies of training costs and the analyses in Online
Appendix H came later, after the initial estimates had been seen. So did the
two-date estimates for the four groups (Tables 16 and 19) and the choice of the
six comparisons that Table 15 adjusts for multiple testing (Online Appendix E.7),
and the panel from Wave 7 (Table 14 and Online Appendix C.5).
Stages 05, 07, four_states and selection, `multiple_testing_v10.R` and the
two-date package were written after that point. Three stages answer presubmission
reviews of December 2026: sensitivity (the birth wave left out, overlap
diagnostics and the wage calculation at other returns), identification (trends
and the mix of cohorts) and net_participation (any workplace training, hours and
the cost of training).

### 5.2 Edits for this package

Three scripts carry an edit that only this package needs, marked
`v-replication`. `01_build_panel.R` reads the raw data from `HILDA_DATA_DIR`,
`CS_event_study.R` accepts the synthetic panel, which is smaller than its floor
of 15,000 persons, and on synthetic data `paper_numbers.R` warns instead of
stopping when a phrase such as "seven-tenths" no longer fits its number. None of
these edits changes a result on the real data. Every other change is recorded
in the git history.

---

## 6. Instructions to replicators

### Synthetic mode (no restricted data)

Run `Rscript run_all.R`. Figures go to `run/els-cas-templates/figures/`, the
folder the manuscript reads; table fragments go to `run/output/tables/`, and
`paper_tables.R` copies each finished one to `run/els-cas-templates/tables/`.
The summary at the end lists each stage as ok, ERROR or absent, and
`run/run_logs/` holds each stage's log. `run/SYNTHETIC_DATA.txt` says that
nothing in the folder is a result. Table 15 needs one more step, step 3 of
real mode below; `B = 49` is enough on synthetic data, and the file it writes
carries no mark. Tables 16 and 19 cannot be built on synthetic data, because
the two-date package accepts only the full Release 24 roster. The two numbers
that net_participation takes from the package are then missing too. The
package has its own test on an invented panel: run
`Rscript --vanilla test_synthetic.R` inside `HILDA_paired_v10_14/`. It takes
under a minute and ends with PASS.

### Real mode (reproduces the published results)

1. Obtain HILDA General Release 24 from the Australian Data Archive (Section 2).
   Put the Stata files in `data/raw/`, or set `HILDA_DATA_DIR` to their folder.
2. Run `DATA_MODE=real Rscript run_all.R`. It builds the panel with the loader
   if it is not on disk, runs `clean_session_run.R`, then the post-pass stages
   through `RUN_ALL.R`: robust, couple_clustering, 06, 07, sensitivity,
   four_states, selection, identification, screen, wave7, figures, tables and
   the count reconciliation. `RUN_ALL.R` compares each stage's log with the
   values from the verified run and stops at the first stage whose numbers
   differ. The Wave 24 calendar check reads the raw Wave 24 file from
   `HILDA_W24_FILE`.
3. Run the multiple-testing step, which writes Table 15 and which no driver
   runs. In R, from the repository root:

   ```r
   source("config.R"); setwd(PIPELINE_DIR)
   source("00_contract.R"); source("sa_common_weights.R"); source("multiple_testing_v10.R")
   multiple_testing_v10(td_get("ev"), out = "output/multiple_testing", B = 499)
   for (d in c("output/tables", "els-cas-templates/tables"))
     file.copy("output/multiple_testing/multiple_testing_table.tex", d, overwrite = TRUE)
   ```

   The output folder must not exist yet. The bootstrap has its own seed
   (20261216) and refits the six outcomes for women and for men in each of
   its 499 samples, so the step is slow; a smaller `B` gives a quick trial.
4. Run the two-date package, which writes Tables 16 and 19 and the two-date
   sentences, and which no driver runs. In a new R session, from the repository
   root:

   ```r
   source("HILDA_paired_v10_14/generate_tables.R")
   folder <- "run/output/two_dates/v10_14"
   files  <- generate_paired_tables(run_dir = folder)
   review_paired_results(folder)
   for (d in c("run/output/tables", "run/els-cas-templates/tables"))
     file.copy(files, d, overwrite = TRUE)
   ```

   It reads the event roster that 03a wrote, `run/handoff/ev.rds`. A 19-draw
   pilot must pass 28 checks against published values before the 1,999 draws
   start. `HILDA_paired_v10_14/START_HERE.md` covers interrupted runs and the
   review of the output.

   Before another full pass, delete the three hand-run fragments
   (`multiple_testing_table.tex`, `paired_four.tex` and
   `paired_multiplicity.tex`) from both tables folders, then repeat steps 3
   to 5. `clean_session_run.R` stops when it finds a fragment that the pass
   did not write.
5. Run the net_participation stage, which reads one estimate from the two-date
   package's `paired_multiplicity.tex`, write the tables again and check the
   numbers typed in the text. In a new R session, from the repository root:

   ```r
   Sys.setenv(DATA_MODE = "real")
   source("config.R"); setwd(PIPELINE_DIR)
   RUN_STAGES <- c("net_participation", "tables", "text_numbers"); source("RUN_ALL.R")
   ```

   The bootstrap takes about 12 minutes. Afterwards every table fragment,
   figure and number that the paper reads is in `run/els-cas-templates/`. The last
   stage, `check_text_numbers.R`, covers the numbers that the paper does not read
   from a file because the authors typed them. It recomputes each one from this
   run and ends with ALL AGREE, or lists the numbers that differ or have no source
   on disk.
6. Two steps look at the LaTeX source, which this repository does not hold.
   07 checks the `v7.*` keys that each `Motherhood_training*.tex` beside the
   tables folder uses, and `paper_tables.R` reports the macros that the draft
   named by `MANUSCRIPT` in `00_contract.R` (`Motherhood_training_v10.23.tex`)
   uses but no stage wrote. Without the source both say so and go on. The text
   checks at the end of 07 test the readings of the v9 text and have not been
   updated for the current draft. None of these steps produces an exhibit.

To run some stages only, use the authors' driver. In R, from the repository
root:

```r
Sys.setenv(DATA_MODE = "real")   # config.R assumes synthetic data otherwise
source("config.R")      # copies R/ into run/ and points the contract there
setwd(PIPELINE_DIR)     # run/, where every stage runs
RUN_STAGES <- c("four_states", "selection"); source("RUN_ALL.R")
```

---

## 7. Exhibits and the code that produces them

This map follows the current draft, `Motherhood_training_v10.23.tex`. Table 6 is
in Appendix A. Tables 7 to 35 and Figures 2 to 8 are in the online appendix. The
file column names a table fragment in `run/els-cas-templates/tables/` or a figure
in `run/els-cas-templates/figures/`. "Typed" means that the draft builds the table
from registered numbers, which `paper_tables.R` writes to `paper_numbers.tex`
with every other number the text quotes.

| Exhibit | File | Source |
| --- | --- | --- |
| Table 1, the event-study sample before and after the birth | `ch_roster` | 07, block T |
| Table 2, workplace training in paid time only, own time only, both or neither | typed | four_states; employer_checks, check G (pre-birth shares); selection (last row) |
| Table 3, paid-time and own-time training after the birth | typed | master, 06, sensitivity (the birth wave left out), identification (years 0 to 3), selection (counts) |
| Table 4, what each estimate measures | typed | master, four_states, selection, net_participation (any workplace training) |
| Table 5, workplace training at pre-birth hours | typed | net_participation, part H |
| Table 6, the model's predictions and the comparisons | typed | 07, block Q |
| Table 7, parents with a second child | `ch_second_births` | 07 |
| Table 8, training with and without a contribution to its cost | typed | net_participation, part C |
| Table 9, module coverage by wave | `tab_training_coverage` | `paper_tables.R`, from 03a |
| Table 10, raw training rate by event time | `tab_t2_profile` | `paper_tables.R`, from 03a |
| Table 11, event-study coefficients | `ch_event_study` | identification, part F |
| Table 12, checks on timing, cohorts and trends | typed | identification, parts T and C; master, 07, sensitivity, four_states |
| Table 13, estimates censored at a second birth | `ch_censored` | 07 |
| Table 14, robustness | typed | master, 05, robust, 06, 07, sensitivity (the birth wave left out), wave7 (the panel from Wave 7) |
| Table 15, adjusted p-values for the training outcomes | `multiple_testing_table` | `multiple_testing_v10.R`, run by hand (Section 6) |
| Table 16, adjusted p-values for the main and two-date estimates | `paired_multiplicity` | `HILDA_paired_v10_14/`, run by hand (Section 6) |
| Table 17, employment histories around the birth | typed | 07, blocks L and T; robust (age-window counts, through `paper_tables.R`); selection (parents in a pair with the wave before the birth) |
| Table 18, who enters the employed-only estimates | `PH_selection_counts` | selection |
| Table 19, the four training groups among workers employed at both dates | `paired_four` | `HILDA_paired_v10_14/`, run by hand (Section 6) |
| Table 20, job stage | `ch_job_stage` | 07 |
| Table 21, which side moves at the birth wave | `tab_which_side` | `paper_tables.R`, from the master |
| Table 22, paid less own time on the log-odds scale | typed | 07, blocks I and G |
| Table 23, the hours specifications | typed | master |
| Table 24, what each hours adjustment changes and assumes | text only | none |
| Table 25, workplace training at pre-birth hours from the second year | typed | net_participation, part H |
| Table 26, overlap of weekly hours before and after the birth | typed | sensitivity, part O; net_participation, part W (the cap) |
| Table 27, the wage gap around the birth | `wagepath_table` | `paper_tables.R`, from the master |
| Table 28, the wage calculation under other returns and depreciation | typed | sensitivity, part W; 07, block W (the return) |
| Tables 29 to 35, further analyses of hours, leave and attachment | `PH_appendix_section` and its `PH_` tables | 05, block R16 |
| Figure 1(a), training around the birth | `ch_training_path` | identification |
| Figure 1(b), parents employed at both dates | `selection_paths` | selection |
| Figure 2, wage-sample coverage | `P4_wage_sample_selection` | `RUN_FIGURES_PAPER.R` |
| Figure 3, paid-time training, later births and age | `ch_training_later_births` | identification |
| Figure 4, paid-time less own-time training | `SA_paid_own_contrast` | `RUN_FIGURES_PAPER.R`, from 06 |
| Figure 5, job outcomes around the birth | `ch_job_outcomes` | 07 |
| Figure 6, which side moves | `ch_which_side` | 07 |
| Figure 7, log hourly wages around the birth | `ch_wage_path` | identification |
| Figure 8, wage differences and the illustration | `ch_wage_bound` | 07 |

---

## 8. License

The code is released under the BSD-3-Clause license; see `LICENSE`. The license
covers this repository only. It does not extend to the HILDA data, which remain
subject to the ADA confidentiality deed.

---

## 9. References

Chernozhukov, Victor, Denis Chetverikov, Mert Demirer, Esther Duflo, Christian
Hansen, Whitney Newey, and James Robins. 2018. "Double/Debiased Machine Learning
for Treatment and Structural Parameters." *Econometrics Journal* 21 (1): C1-C68.

Department of Social Services; Melbourne Institute of Applied Economic and Social
Research. 2024. *The Household, Income and Labour Dynamics in Australia (HILDA)
Survey, General Release 24.* ADA Dataverse. https://doi.org/10.26193/6M1BMR.

Lee, David S. 2009. "Training, Wages, and Sample Selection: Estimating Sharp
Bounds on Treatment Effects." *Review of Economic Studies* 76 (3): 1071-1102.

Rambachan, Ashesh, and Jonathan Roth. 2023. "A More Credible Approach to
Parallel Trends." *Review of Economic Studies* 90 (5): 2555-2591.

Sun, Liyang, and Sarah Abraham. 2021. "Estimating Dynamic Treatment Effects in
Event Studies with Heterogeneous Treatment Effects." *Journal of Econometrics*
225 (2): 175-199.
