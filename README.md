# Replication package

**Does a Bonus for Charity Motivate Like a Bonus in Pay? Evidence from a Real-Effort Experiment with Paid Leisure**
Eldar Dadon

This package reproduces every table, every figure and every number in the paper from the raw
z-Tree session files. Everything runs in R. The experiment was pre-registered at AsPredicted
(#125173, https://aspredicted.org/62F_DPN).

## How to run

1. Install R (4.3 or later) and the packages listed below.
2. Open R in this folder (the folder that contains `run_all.R`) and run

   ```r
   source("run_all.R")
   ```

   or, from a terminal in this folder, `Rscript run_all.R`. The run takes under a minute.
3. To see everything in one document, rebuild the notebook with

   ```r
   rmarkdown::render("notebook.Rmd")
   ```

   The notebook reruns the analysis and shows each number next to the sentence of the paper
   that quotes it, followed by the tables and figures.

Packages: `dplyr`, `tidyr`, `ggplot2`, `fixest`, and for the notebook `rmarkdown` and `knitr`.
To install them:

```r
install.packages(c("dplyr", "tidyr", "ggplot2", "fixest", "rmarkdown", "knitr"))
```

The results in the paper were produced with R 4.5.3, dplyr 1.2.1, tidyr 1.3.2, ggplot2 4.0.3
and fixest 0.14.2 (`output/sessionInfo.txt`). The permutation tests and the bootstrap use a fixed seed
(20230319), and two runs give identical output.

## How the paper uses the output

The paper contains no typed results.

* Every number in the text is written as `\rn{key}` (a value) or `\rp{key}` (a p-value).
  LaTeX reads the values from `output/numbers.tex`, which the scripts write.
  `output/number_map.csv` lists every key with its value, the script that computes it, the
  section of the paper that quotes it and the sentence around it.
* Every table is a file in `output/tables/`, and every figure a file in `output/figures/`.
* `05_paper_map.R` stops with an error if the paper uses a key that the package does not
  compute, and copies the output into `paper/`, where `main.tex` can be compiled
  (pdfLaTeX and BibTeX).

To find where a number in the paper comes from: look up the sentence in
`output/number_map.csv`, or search the paper source for the key and then search the script
named in the `script` column for the same key.

## Folders

| Folder | Content |
|---|---|
| `data/sessions/` | The nine z-Tree subjects tables (`session_1.csv` to `session_9.csv`), one per session, in date order. |
| `data/questionnaires/` | The z-Tree questionnaire files (`.sbj`), one per session, named by the date and time of the session. They hold gender and age (answers in Hebrew, Windows-1255). For this public copy, the field of study, the free-text comments and the lab computer names were removed from these files, and the field-of-study column was removed from the session files; the analysis does not use them. |
| `R/` | The scripts. |
| `output/` | Everything the scripts write. Safe to delete; `run_all.R` recreates it. |
| `paper/` | The source of the paper (`main.tex`, `refs.bib`). Its `tables/` and `figures/` folders are filled by the scripts. |

## Scripts

| Script | What it does | Paper |
|---|---|---|
| `00_setup.R` | Packages, paths, the registry of numbers, and the estimators (see below). Sourced by every script. | |
| `01_build_data.R` | Reads the session and questionnaire files and builds `panel.csv` (one row per subject and paid period) and `subjects.csv` (one row per subject). | Section 3 |
| `02_analysis.R` | Sample and balance, descriptive statistics, the pre-registered regressions (with the test of CD against the average of MI and UP), subject-level tests (pairwise and MI and UP pooled against CD), power, robustness regressions, the analysis of subjects who used leisure in the baseline block, intensity over periods worked, and the ratio of the CD response to the monetary response with its bootstrap interval. | Sections 3 and 5; Tables 1 to 4, A1 and A2 |
| `03_figures.R` | Working time and output by period; subject-level changes. | Figures 1 and 2 |
| `04_check_against_stata.R` | Compares 20 estimates with the tables of the original Stata code and stops if any differs. | |
| `05_paper_map.R` | Checks the paper against the output and writes `number_map.csv`. | |

| Output | File | Script |
|---|---|---|
| Table 1 | `output/tables/table1_balance.tex` | `02_analysis.R` |
| Table 2 | `table3_preregistered.tex` | `02_analysis.R` |
| Table 3 | `table4_subject_level.tex` | `02_analysis.R` |
| Table 4 | `table5_robustness.tex` | `02_analysis.R` |
| Table A1 | `tableA1_draft_interaction_spec.tex` | `02_analysis.R` |
| Table A2 | `tableA2_rested_subjects.tex` | `02_analysis.R` |
| Figure 1 | `output/figures/fig1_effort_by_period.pdf` (and `.png` for the notebook) | `03_figures.R` |
| Figure 2 | `fig2_subject_changes.pdf` (and `.png`) | `03_figures.R` |

The file names follow the numbering of the working paper, which had a descriptive table
(`table2_descriptives.csv`) that the paper now reports in the text. Every table is also saved
as `.csv` with the full precision. The tables in Appendix B (the translated instructions) are
text and are not generated.

## Data

Each session file is the z-Tree subjects table of one session. The variables used are:

| z-Tree variable | Meaning |
|---|---|
| `Period` | Period, 1 to 22. Periods 1 and 2 are practice; 3 to 12 are the baseline block; 13 to 22 the bonus block. |
| `Subject` | Subject number within the session. |
| `treat` | Treatment of the bonus block: 1 = MI (higher piece rate), 2 = UP (separate account), 3 = CD (charity donation). |
| `restProfit` | Points earned from leisure in the period, at 1.5 points per second. |
| `balanced_sliders` | Sliders completed in the period. |
| `charity_name` | The charity the subject chose. |
| `MoneyToPay`, `TotalToDonate` | Final payment and donation, in ILS. |

The built files use these names: `sid` (subject), `group` (MI, UP or CD), `block`
(1 = baseline, 2 = bonus), `wperiod` (1 to 10 within the block), `work_time`
(90 seconds minus leisure seconds), `output` (sliders), `output_wt` (sliders per working
second), and in `subjects.csv` the block means (`_1`, `_2`), their changes (`d_`), `female`
and `age`.

### Sample

117 participants in 9 sessions (14 to 26 March 2023), 39 per treatment, 20 paid periods each.
As pre-registered, the first pilot session (9 March 2023, 15 participants, run with different
parameters) is not part of the sample and its file is not included; the second pilot session
(14 March 2023, 6 participants) ran with the final parameters and is included as session 1.

## Estimators

The original analysis was run in Stata (`Analysis.do`). The functions in `00_setup.R` follow
the same conventions, and `04_check_against_stata.R` confirms that they reproduce the original
estimates.

* `est()`: OLS or fixed-effects regressions with `fixest::feols`, standard errors clustered on
  subjects with Stata's small-sample correction (`ssc(K.adj = TRUE, K.fixef = "full", G.adj = TRUE)`).
* `lincom()`: differences between coefficients and their tests, as Stata's `lincom`.
* Subject-level tests: Wilcoxon signed-rank tests within groups; Mann-Whitney, Fisher exact and
  permutation tests (20,000 draws) between groups, with Holm's correction across the three pairs.
* Balance: chi-squared test for the female share, Fisher's exact test for charity choice, Kruskal-Wallis tests otherwise.
* Ratio of the CD response to the monetary response (Section 5.4): mean change in output under CD divided by the mean change under MI and UP together; 90% percentile bootstrap interval from 5,000 resamples of subjects within groups (seed 20230319).

## What the package does not compute

The show-up fee (20 ILS) and the exchange rate (100 points = 1.5 ILS) in Section 3 come from the
session procedures and not from the data files. The donation transfers come from the receipts of the four charities:
408 ILS in total, of which 47 ILS came from the first pilot session and 361 ILS from the
analysed sessions. The data files record 366 ILS for the analysed sessions; the difference of
5 ILS arises because z-Tree rounds each donation up when it converts points to shekels.
