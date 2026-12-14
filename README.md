# pn-TTC analysis code (R)

R code for a statistical analysis of a longitudinal neuroimaging cohort.
I am looking for help to make this code cleaner and more elegant: structure, naming,
repetition, idiomatic R, readability.

**Start here: [`pnTTC_analysis_v21_functions.R`](pnTTC_analysis_v21_functions.R).**
It holds all the logic (about 2,200 lines). The other files are short.

## Files

| File | Lines | Content |
|---|---|---|
| [`pnTTC_analysis_v21_functions.R`](pnTTC_analysis_v21_functions.R) | 2,167 | All functions. This is the file to review. |
| [`pnTTC_analysis_v21.R`](pnTTC_analysis_v21.R) | 243 | Configuration list (`CFG`) and the call that runs a stage. |
| [`pnTTC_analysis_v21_simulate.R`](pnTTC_analysis_v21_simulate.R) | 340 | Simulated data with the structure of the real data. |
| [`pnTTC_analysis_v21_tests.R`](pnTTC_analysis_v21_tests.R) | 829 | Tests on simulated data. |

## Map of the functions file

| Line | Block |
|---|---|
| 24 | 0. Run state and small utilities |
| 167 | 1. Lock and output guards |
| 371 | 2. Import and variable mapping |
| 516 | 3. Exposure: questionnaire score and first-step mixed model |
| 687 | 4. Covariate rules |
| 741 | 5. Outcomes and samples |
| 944 | 6. Analysis 1: `mgcv::gam` with robust (HC3) standard errors |
| 1081 | 7. Analysis 2: `lme4::lmer` with cluster-robust (CR2) standard errors |
| 1238 | 8. Sensitivity analyses |
| 1402 | 9. Precision simulations |
| 1490 | 10. Missing data, flow and comparisons |
| 1603 | 11. Frozen decisions and gates |
| 1686 | 12. Data checks and descriptive reports |
| 1856 | 13. Figures |
| 1894 | 14. Stage runners (`run_stage` is the entry point) |

## How the code is organised

- `pnTTC_analysis_v21.R` defines `CFG`, sources the functions and calls `run_stage(CFG, CODE_FILES)`.
- A run has one of two stages, set by `CFG$STAGE`: `pre_registration` (data checks and
  simulations) or `registered` (the two analyses and the sensitivity analyses).
- In the first stage a lock stops any model that contains both the exposure and an outcome.
- Each run writes its tables to `export/` and a `manifest.csv` that lists them.
- Base R only, plus `lme4`, `Matrix`, `nloptr`, `sandwich`, `clubSandwich` and `mgcv`.
  No tidyverse.
- Codes in the comments such as `s.8`, `R5`, `C3` or `H10` point to sections and rules of the
  study protocol and to a log of implementation decisions. They can be ignored when reading.

## What kind of help I am looking for

- Functions that are too long or do more than one thing.
- Repeated code that could become one helper.
- Names that are unclear or inconsistent.
- Constructs that have a simpler or more idiomatic form in R.
- Comments that are missing, redundant or hard to follow.

One constraint: **a change must not alter any numerical result.** The statistical models
are fixed by a protocol and are not open to change. The tests exist to check this.

## How to run it

No real data are needed and none are in this repository. The code runs on simulated data.

1. Install R (4.3 or later) and the six packages listed above.
2. Put the four R files in one folder and make it the working folder.
3. In `pnTTC_analysis_v21.R`, set `SIMULATE = TRUE`.
4. Run `Rscript pnTTC_analysis_v21.R`. Output goes to `pnTTC_v21_output/simulated/`.

Tests: `Rscript pnTTC_analysis_v21_tests.R quick` (a few minutes) or without `quick`
(about 45 minutes; the reference run). In quick mode two Monte Carlo
checks (2.c and 2.d) use only 20 replicates and can fail by chance.

## How to send suggestions

Open an issue, or comment on a line of the file. Small pull requests are welcome,
one topic each.

## What is not here

The script that builds the input tables from the laboratory's own files is not included,
because it describes files that are not mine to share. The code runs without it. The tests
skip the one check that needs it ("Check P").
