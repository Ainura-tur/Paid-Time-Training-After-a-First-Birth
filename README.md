# Replication Package

## Which Training Do Mothers Lose? Paid-Time Training After a First Birth

Ainura Tursunalieva (CSIRO) and Ratbek Dzhumashev (Monash University)

This README follows the Social Science Data Editors template. The analysis data
are confidential, so the package holds code only; Section 2 explains how to
obtain the data. A generator for a synthetic HILDA panel lets the code run
without them (Section 1).

---

## 1. Overview

The code, written in R, builds the analysis panel from the raw HILDA release and
reproduces the paper's exhibits. `run_all.R` runs it in one of two modes:

```sh
Rscript run_all.R                      # synthetic mode, the default
DATA_MODE=real Rscript run_all.R       # real mode, restricted data
```

- **Synthetic mode** runs the analysis stages on a synthetic panel and needs no access to
  HILDA. **Its results are illustrative and do not reproduce the paper's estimates.**
- **Real mode** builds the panel from the restricted release and runs the same stages on
  it. Only approved HILDA users can run it (Section 2).

Section 6 gives the steps for each mode and the settings.

### 1a. How a run works

The scripts source one another by bare file name, so they must run from one
flat folder. `config.R` therefore copies every script from `R/` into `run/`,
and every stage runs there. Everything a run writes stays in `run/`, which git
ignores. Edit scripts in `R/`, not in `run/`: each run copies `R/` over `run/`,
and it stops rather than overwrite a copy in `run/` that was edited after its
source.

### 1b. The synthetic panel

The synthetic panel is random data with the schema of the analysis panel that
`01_build_panel.R` (build v21.56) writes: the same 412 columns, types, factor
levels and panel attributes, plus `attr(, "synthetic") = TRUE`. It builds in
the structure the designs depend on and plants effects of the kind the paper
studies, so the estimates carry sensible signs; the generator documents both.
Its numbers change with the seed and the panel size, and must not be reported
or cited. Every result in the manuscript comes from real mode on HILDA General
Release 24.

The paper uses about ninety of the 412 columns. The loader was written for a wider set of
questions about work and family, and its other columns take no part in any estimate.

---

## 2. Data availability and provenance statements

### 2.1 Rights and license

The authors have legitimate access to, and permission to use, the data in this
manuscript, under a confidentiality deed with the Department of Social Services
that they signed through the Australian Data Archive. The HILDA Survey data are
governed by that deed and the department's conditions. They cannot be
redistributed, so they are not included in this package.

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
panel to `run/`. The stages then write derived files under `run/output/`,
`run/handoff/` and `run/run_logs/`. Git ignores all of them.

| File | Written by | Used by |
| --- | --- | --- |
| `run/hilda_panel_data_W12_W24_slim.rds` | `01_build_panel.R` / `00b_make_synthetic_hilda.R` | every design |
| `run/wave7/hilda_panel_data_W07_W24_slim.rds` | `wave7_panel.R` (real mode only) | the same script |
| `run/handoff/*.rds` | `00_contract.R`, for the stages | later stages: the analysis frame (`frame`) and the event-study sample (`ev`) |
| `run/output/designs/training_ledger.csv` | 03a, 03b | the master, which registers its rows as the `ledger.*` numbers; the tables |
| `run/output/results/cs_event_study_results.rds` | `CS_event_study.R`, through the master | the wage path, 05, the tables |
| `run/output/diagnostics/` | 05, robust, 06, 07, sensitivity, four_states, selection, identification, net_participation, wave7 | the appendix tables, the figures and the check of the typed numbers |
| `run/output/numbers/*.csv` | the master, 05, 07, sensitivity, four_states, selection, identification, net_participation and other stages | `paper_numbers.tex`, the numbers the text quotes |
| `run/output/multiple_testing/` | `multiple_testing_v10.R`, run by hand (Section 6) | Table 15 |
| `run/output/two_dates/` | `HILDA_paired_v10_14/`, run by hand (Section 6) | Tables 16 and 19, the two-date sentences in Online Appendix E.8 and E.9, one interval in Section 5.3, and net_participation, which takes one estimate from it |

---

## 4. Computational requirements

### 4.1 Software

The reference results were produced with R 4.5.2 on Windows 11 x64 (build
26100), with fixest 0.14.2. `PACKAGES.R` installs and version-checks the CRAN
packages: tidyverse, fixest, patchwork, HonestDiD, haven and digest. Synthetic
mode also ran on Linux, with R 4.3.3 and with R 4.5.3, both with fixest 0.14.2.

HonestDiD supplies the Rambachan-Roth intervals for the main results (Table 12,
Panel C, from the identification stage) and for the wage path in Online Appendix G
(from the master). Without it both stages skip them and print a note, and the paper
prints a red rule where each of those numbers belongs. HonestDiD installs and uses
CVXR; the intervals in Table 12 come from HonestDiD 0.2.8 with CVXR 1.9.2.

### 4.2 Controlled randomness

The synthetic panel has its own seed, so a given seed and panel size always give the same
panel. Each bootstrap sets its seed where it runs: 20261215 in the selection stage, for
example, and 20261218 in the two-date package. The net_participation stage uses the seed
of 07's block Q, so its first 199 samples of people are block Q's. It checks that the
intervals on those samples agree.

### 4.3 Memory and runtime

| Run | Stage | Time |
| --- | --- | --- |
| Real mode | everything, with the steps run by hand (Section 6) | about 7 hours and 40 minutes |
| | all stages | about 3 hours and 30 minutes |
| | net_participation, with 1,999 bootstrap samples | 2 hours |
| | 07 | 24 minutes |
| | 05 | 23 minutes |
| | identification, with the bounds on trends | 13 minutes |
| | 06 and the master | 9 minutes each |
| | selection, with 499 bootstrap samples | 7 minutes |
| | each of the others | 2 minutes or less |
| Synthetic mode | all stages, default settings | about 45 minutes, or 17 without HonestDiD |

In real mode, most of the time goes into the person bootstraps. These times come from the
reference machine (Section 4.1) between 23 and 29 December 2026, and they vary from run to
run. The synthetic runs used Linux with 2 cores and 7 GB of RAM. The multiple-testing step
and the two-date package were not timed on their own.

Peak memory on the real data was not recorded. The real panel has about three times
as many person-waves as the synthetic one (134,131 against 43,153), so a workstation
with at least 16 GB of RAM is recommended.

---

## 5. Description of programs and code

`run_all.R` runs the analysis. The scripts sit in `R/`, by role. Section 7 lists the
script behind each table and figure.

```
repo-root/
├── run_all.R               entry point
├── config.R                settings; copies the scripts into run/
├── PACKAGES.R              installs and checks the packages
├── R/
│   ├── data/               builds the real panel or the synthetic one
│   ├── shared/             code that the stages source
│   ├── stages/             the analysis stages
│   ├── exhibits/           writes the figures and table files
│   ├── checks/             two checks that need the real data
│   └── drivers/            runs the stages on the real data
├── HILDA_paired_v10_14/    the two-date estimates, run by hand
├── tests/                  the check of the synthetic panel
├── data/raw/               the HILDA release goes here (real mode)
└── run/                    every output; made by config.R, ignored by git
```

### Analysis stages, in run order

The scripts are in `R/stages/`, except the last one.

| Stage | Script | What it does |
| --- | --- | --- |
| 03a | `03a_design_audit.R` | blind audit of designs T0b, T1, T2, T4 to T7, T9 and T12 |
| 03b | `03b_fee_descriptives.R` | blind audit of the fee designs T3 to T3c and the triple difference |
| master | `MASTER_training_y.R` | main event studies, wage path, which side moves, courses, hours specifications |
| employer_checks | `employer_profile_checks.R` | pre-birth shares; static estimate for parents who stay with an employer |
| 05 | `05_mechanisms.R` | further analyses, in Online Appendix H |
| robust | `robust_30_49.R` | main estimates at ages 30 to 49 |
| 06 | `06_inference.R` | couple-robust standard errors, couple bootstrap, paid-less-own event study |
| 07 | `07_channels.R` | second births, hours, job stage, leave, illustrative wage calculation, sample table |
| sensitivity | `sensitivity_checks.R` | birth wave left out, overlap of the hours weights, other returns and depreciation |
| four_states | `four_states.R` | the four training groups and the proportional contrast |
| selection | `employment_selection_checks.R` | who enters the employed-only fit, the two-date check, the full-roster outcome |
| identification | `identification_checks.R` | what the test of the leads can detect, linear trends, bounds on other departures from parallel trends, fixed birth cohorts, event-study coefficients |
| net_participation | `net_participation_checks.R` | any workplace training: own-time offset, first two years, everyone interviewed, hours adjustments, training costs |
| wave7 | `wave7_panel.R` | main estimates on a panel that starts in Wave 7 |
| by hand | `multiple_testing_v10.R` | Holm and Romano-Wolf adjusted p-values for six training outcomes |
| by hand | `generate_tables.R` in `HILDA_paired_v10_14/` | the four training groups among workers employed at both dates, compared with the main estimates on common weights, with adjusted p-values |

- The master works through `CS_event_study.R`, `training_event_study.R` and
  `MASTER_paper_numbers.R`, and four_states through `HILDA_four_states.R` and
  `register_v10_four_states.R`.
- No driver runs the two steps marked "by hand". Section 6 says when to run them.
- In real mode, net_participation runs after the two-date package (Section 6).
- wave7 runs in real mode only. It builds its own panel from the raw release with a
  changed copy of the loader.
- 07 runs in blocks, listed at the top of the script. `V7_BLOCKS` picks some of them (see
  the settings in Section 6).

### Supporting scripts

| Folder | Script | What it does |
| --- | --- | --- |
| `R/data/` | `01_build_panel.R` | builds the panel from the raw release (real mode) |
| | `00b_make_synthetic_hilda.R` | writes the synthetic panel (synthetic mode) |
| `R/shared/` | `00_contract.R` | folders, logs, shared helpers, and the objects that one stage hands to the next |
| | `00compat.R` | guards on the panel's restrictions |
| | `03_logging.R`, `03_common.R`, `03_finish.R` | shared parts of 03a and 03b; `03_common.R` builds the event-study sample |
| | `sa_common_weights.R` | women-minus-men contrasts on common cohort weights |
| | `paper_numbers.R`, `paper_numbers_derived.R` | registry of the numbers the text quotes |
| | `synthetic_mark.R` | marks the output of a synthetic run |
| `R/exhibits/` | `RUN_FIGURES_PAPER.R` | figures stage: draws the figures that 07 and identification do not |
| | `paper_tables.R` | tables stage: writes the remaining table files and the macro files, and copies every table file to the paper's folder |
| `R/checks/` | `w24_calendar_check.R` | Wave 24 leave check, from the raw Wave 24 file (real mode) |
| | `check_text_numbers.R` | text_numbers stage: recomputes every number typed in the paper and compares the two (real mode; Section 6, step 5) |
| `R/drivers/` | `RUN_ALL.R` | runs all stages, or the ones that you name, on the real data, and checks each log against the verified run |
| `tests/` | `00c_check_synthetic_panel.R` | tests the generator, not the paper: the panel's schema and invariants, and whether simplified versions of the paper's designs recover the planted effects |

`HILDA_paired_v10_14/` has its own guide (`START_HERE.md`), notes on the estimates and a
test, and runs from the repository root. It sits outside `R/` because it carries a copy of
`sa_common_weights.R`, and `config.R` stops when two scripts under `R/` share a name.

### 5.1 What was fixed in advance, and what came later

Stages 03a and 03b form a blind design audit. Run on their own, they log only standard
errors, minimum detectable effects and a verdict for each design, and they write their
point estimates to `BLIND_training_estimates.rds`. The master reads these sealed
estimates afterwards and prints them.

- Fixed before any point estimate was seen: the audit compared nine designs for the
  mother-father difference and fixed the static comparisons in Table 3, the within-couple
  design, the reference-period clock and the tests for anticipation.
- Came later, as Section 4.3 of the paper says: the four training groups in Table 2, the
  log-odds comparisons, the hours adjustments, the illustrative wage calculation in
  Section 6.3 of the paper, the checks on employment, trends and cohorts (Online Appendix
  E.4, E.8 and E.9), the event studies of training costs, and the analyses in Online
  Appendix H.
- Also came later: the two-date estimates for the four groups (Tables 16 and 19), the
  choice of the six comparisons that Table 15 adjusts for multiple testing (Online
  Appendix E.7), and the panel from Wave 7 (Table 14 and Online Appendix C.5).
- Also came later: two corrections to the panel, on 28 December 2026. Employed people
  whose usual hours are unknown now count as employed, and a degree sets a minimum for the
  years of education. The main estimate was -9.76 percentage points before and is -9.72 now.
- Also came later: the bounds on trends (Table 12, Panel C, and Online Appendix E.4), on
  29 December 2026. The outcomes, horizons, leads and the wording for each possible result
  were written down before the run on HILDA, but after a trial that combined the published
  estimates with correlations from the synthetic panel.
- Code written after that point: stages 05, 07, four_states and selection,
  `multiple_testing_v10.R`, the two-date package, and three stages of December 2026:
  sensitivity, identification and net_participation.
- In the code but not in the paper: blocks R5, R8, R9 and R13 of 05, designs T3b and T4 of
  the audit, and some variants of the other designs. They stay so that readers can see
  what was run.

### 5.2 The run behind the paper

One run of this code on the real data, on 28 and 29 December 2026, produced every number
and table in the paper and the series behind every figure, except the bounds on trends
(Table 12, Panel C). It includes Tables 15, 16 and 19, which need the steps run by hand
(Section 6). The run used commit `e8013a5` with the loader of commit `5f7eb83` (build
v21.51). The bounds come from a second run of the identification stage alone, on the same
panel, on 29 December 2026.

Six things changed in the code after the first run, and none of them changes an estimate
from it:

- `identification_checks.R`, whose part H computes the bounds on trends. The second run
  repeated the stage's 34 earlier numbers exactly;
- the loader, now build v21.56. Its corrections change 22 of the 415 columns, add the
  weekly hours of errands and of outdoor tasks, and drop five columns that were always
  empty. They concern firm size, housework and unpaid hours, the flexibility indicator, the
  life event "fired or made redundant", the number of step, foster and grandchildren, the
  date of the interview, public transfers, the total of the work history, and the labels
  for the highest qualification and for the years before the pandemic. No stage reads any
  of these columns. On 30 December 2026 the new loader built the panel for Waves 7 to 24
  again. That panel holds every person-wave of the main one, and the other 388 columns were
  the same. `RUN_ALL.R` expects the new loader's count for firm size;
- the values that the checks expect, which now come from these two runs. They are in
  `RUN_ALL.R`, four stages, `check_text_numbers.R` and the two-date package;
- one word in the note to Table 33, which `05_mechanisms.R` writes;
- `RUN_FIGURES_PAPER.R`, which also draws the intervals for any workplace training in
  panel (a) of Figure 1;
- the synthetic panel, which follows build v21.56.

Two lines apply in synthetic mode only. `CS_event_study.R` accepts the synthetic panel,
which is smaller than its floor of 15,000 persons, and `paper_numbers.R` warns instead of
stopping when a phrase such as "about a third" does not fit its number.

---

## 6. Instructions to replicators

### Synthetic mode (no restricted data)

Run `Rscript run_all.R`. It installs the packages, builds and checks the synthetic panel,
and runs the stages in the order of Section 5, then the figures and the tables. It skips
the steps that need the raw release or the real data: the loader, the Wave 24 calendar
check, the panel from Wave 7 and the check of the numbers typed in the text. Every
bootstrap draws 49 samples.

- Figures go to `run/els-cas-templates/figures/` and finished table files to
  `run/els-cas-templates/tables/`, the folders that the manuscript reads.
- The summary at the end lists each stage as ok, ERROR or absent. `run/run_logs/` holds
  each stage's log.
- Every figure prints "Synthetic data: not a result". The table files say so in a comment,
  `run/SYNTHETIC_DATA.txt` says so for the whole folder, and a draft compiled with these
  files prints a notice under its title.
- Many scripts warn when a result differs from the published value. On synthetic data that
  is expected and does not stop the run. A stage still stops if it cannot reproduce
  another stage's estimates from the same run.
- Table 15 needs one more step, step 3 of real mode below. `B = 49` is enough here, and the
  file it writes carries no mark.
- Tables 16 and 19 cannot be built, because the two-date package accepts only the full
  Release 24 roster. The two numbers that net_participation takes from the package are
  then missing too. The package has its own test on an invented panel: run
  `Rscript --vanilla test_synthetic.R` inside `HILDA_paired_v10_14/`. It takes under a
  minute and ends with PASS.

### Real mode (reproduces the published results)

1. Obtain HILDA General Release 24 from the Australian Data Archive (Section 2).
   Put the Stata files in `data/raw/`, or set `HILDA_DATA_DIR` to their folder.
2. Run `DATA_MODE=real Rscript run_all.R`. It builds the panel if the panel is not on disk
   and then runs every stage except net_participation and the check of the typed numbers,
   which wait for step 5. It compares each stage's log with the values from the verified
   run. It stops if `run/` holds the output of a synthetic run, if a stage fails, or if the
   panel or the event-study sample is not the paper's, and it lists every other difference
   at the end.
3. Run the multiple-testing step, which writes Table 15. In R, from the repository root:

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
4. Run the two-date package, which writes Tables 16 and 19 and the two-date sentences. In
   a new R session, from the repository root:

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

   Before you run everything again, delete the three files that these two steps
   wrote (`multiple_testing_table.tex`, `paired_four.tex` and
   `paired_multiplicity.tex`) from both tables folders, so that an old table cannot
   stand in for a new one. Then repeat steps 3 to 5.
5. Run the net_participation stage, which reads one estimate from the two-date
   package's `paired_multiplicity.tex`, write the tables again and check the
   numbers typed in the text. In a new R session, from the repository root:

   ```r
   Sys.setenv(DATA_MODE = "real")
   source("config.R"); setwd(PIPELINE_DIR)
   RUN_STAGES <- c("net_participation", "tables", "text_numbers"); source("RUN_ALL.R")
   ```

   The bootstrap takes almost two hours. Afterwards every table fragment,
   figure and number that the paper reads is in `run/els-cas-templates/`. The last
   stage, `check_text_numbers.R`, covers the numbers that the paper does not read
   from a file because the authors typed them. It recomputes each one from this
   run and ends with ALL AGREE, or lists the numbers that differ or have no source
   on disk.
6. Three steps look at the LaTeX source, which this repository does not hold.
   07 checks the `v7.*` keys that each `Motherhood_training*.tex` beside the
   tables folder uses, `paper_tables.R` reports the macros that the draft named by
   `MANUSCRIPT` in `00_contract.R` (`Motherhood_training_v10.28.tex`) uses but no
   stage wrote, and `check_text_numbers.R` looks for each sentence that it checks.
   Without the source they say so and go on. None of these steps produces an
   exhibit.

To run some stages only, name them. In R, from the repository root:

```r
Sys.setenv(DATA_MODE = "real")   # config.R assumes synthetic data otherwise
source("config.R")      # copies R/ into run/ and points the contract there
setwd(PIPELINE_DIR)     # run/, where every stage runs
RUN_STAGES <- c("four_states", "selection"); source("RUN_ALL.R")
```

### Settings

These are environment variables. Set them in a shell, as in
`SYNTH_FULL=1 Rscript run_all.R`, or in R with `Sys.setenv()` before
`source("run_all.R")`.

| Setting | Mode | Default | Effect |
| --- | --- | --- | --- |
| `DATA_MODE` | both | `synthetic` | `real` uses the restricted release |
| `HILDA_ROOT` | both | `run/` | the folder in which every stage reads and writes; if set, it must name `run/` |
| `N_THREADS` | both | up to 4 | threads for fixest in the main script |
| `V7_BLOCKS` | both | `all` | the blocks of 07 to run, for example `S,C,Q`; the others keep the numbers of their last run |
| `SEL_SEED` | both | `20261215` | seed of the selection stage's bootstrap |
| `SEL_B` | real | `499` | bootstrap samples in the selection stage |
| `V7_Q_BOOT_B` | both | `199`; `49` in synthetic mode | bootstrap samples in block Q of 07; `0` skips them |
| `NPC_B` | both | `1999`; `49` in synthetic mode | bootstrap samples in net_participation; `0` skips them |
| `HILDA_DATA_DIR` | real | `data/raw` | the folder that holds the raw release |
| `HILDA_W24_FILE` | real | `Combined_x240c.dta` in that folder | the raw Wave 24 file, which the Wave 24 calendar check reads |
| `N_PERSONS` | synthetic | `6000` | persons drawn for the synthetic panel |
| `SYNTH_SEED` | synthetic | `20261021` | seed of the synthetic panel |
| `SYNTH_REBUILD` | synthetic | unset | `1` rebuilds the synthetic panel and removes the previous synthetic run's outputs |
| `SYNTH_FULL` | synthetic | unset | `1` runs every bootstrap at its published size |
| `SYNTH_KEEP_GOING` | synthetic | unset | `1` runs every stage after one fails |

If you skip a bootstrap, the numbers that rest on it are missing.

---

## 7. Exhibits and the code that produces them

This map follows the draft `Motherhood_training_v10.28.tex`. The files are in
`run/els-cas-templates/`, under `tables/` or `figures/`. A "typed" table has no file of its
own: the draft builds it from the registered numbers in `paper_numbers.tex`, which
`paper_tables.R` writes.

### Main text

| Exhibit | File | Source |
| --- | --- | --- |
| Table 1, the event-study sample before and after the birth | `ch_roster` | 07, block T |
| Table 2, workplace training in paid time only, own time only, both or neither | typed | four_states; employer_checks (pre-birth shares); selection (last row) |
| Table 3, paid-time and own-time training after the birth | typed | master, 06, sensitivity (the birth wave left out), identification (years 0 to 3), selection (counts) |
| Table 4, what each estimate measures | typed | master, four_states, selection, net_participation (any workplace training) |
| Table 5, workplace training at pre-birth hours | typed | net_participation, part H |
| Figure 1(a), training around the birth | `ch_training_path` | `RUN_FIGURES_PAPER.R`, from identification |
| Figure 1(b), parents employed at both dates | `selection_paths` | `RUN_FIGURES_PAPER.R`, from selection |

### Appendices

Table 6 is in Appendix A. The other exhibits are in the online appendix.

<details>
<summary>Show Tables 6 to 35 and Figures 2 to 8</summary>

| Exhibit | File | Source |
| --- | --- | --- |
| Table 6, the model's predictions and the comparisons | typed | 07, block Q |
| Table 7, parents with a second child | `ch_second_births` | 07 |
| Table 8, training with and without a contribution to its cost | typed | net_participation, part C |
| Table 9, module coverage by wave | `tab_training_coverage` | `paper_tables.R`, from 03a |
| Table 10, raw training rate by event time | `tab_t2_profile` | `paper_tables.R`, from 03a |
| Table 11, event-study coefficients | `ch_event_study` | identification, part F |
| Table 12, checks on timing, cohorts and trends | typed | identification, parts T, C and H; master, 07, sensitivity, four_states |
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
| Figure 2, wage-sample coverage | `P4_wage_sample_selection` | `RUN_FIGURES_PAPER.R` |
| Figure 3, paid-time training, later births and age | `ch_training_later_births` | identification |
| Figure 4, paid-time less own-time training | `SA_paid_own_contrast` | `RUN_FIGURES_PAPER.R`, from 06 |
| Figure 5, job outcomes around the birth | `ch_job_outcomes` | 07 |
| Figure 6, which side moves | `ch_which_side` | 07 |
| Figure 7, log hourly wages around the birth | `ch_wage_path` | identification |
| Figure 8, wage differences and the illustration | `ch_wage_bound` | 07 |

</details>

---

## 8. License

The code is released under the BSD-3-Clause license; see `LICENSE`. The license
covers this repository only. It does not extend to the HILDA data, which remain
subject to the confidentiality deed (Section 2.1).

---

## 9. References

Department of Social Services; Melbourne Institute of Applied Economic and Social
Research. 2025. *The Household, Income and Labour Dynamics in Australia (HILDA)
Survey, General Release 24.* ADA Dataverse. https://doi.org/10.26193/6M1BMR.

Rambachan, Ashesh, and Jonathan Roth. 2023. "A More Credible Approach to
Parallel Trends." *Review of Economic Studies* 90 (5): 2555-2591.

Sun, Liyang, and Sarah Abraham. 2021. "Estimating Dynamic Treatment Effects in
Event Studies with Heterogeneous Treatment Effects." *Journal of Econometrics*
225 (2): 175-199.
