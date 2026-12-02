# Where Opportunity to Learn Is Sorted: A Two-Level Iron Triangle of SES, OTL and Achievement in US PISA 2012

The code, Mplus inputs and outputs, and results behind every number in the preprint: a two-level analysis of socioeconomic status (SES), opportunity to learn (OTL) and achievement, within and between US schools.

[Qiu Wang](https://orcid.org/0000-0003-1635-8050) (Syracuse University) and [Yue Zhang](https://orcid.org/0000-0002-9070-9990) (Google) · Version 1.0.0 · December 2026 · Software archive: Zenodo, DOI to be added after release

[![Preprint: EdArXiv](https://img.shields.io/badge/preprint-EdArXiv-1f6feb)](#how-to-cite)
![Analyses: exploratory, not preregistered](https://img.shields.io/badge/analyses-exploratory%20%C2%B7%20not%20preregistered-e36209)
![Mplus 9.1](https://img.shields.io/badge/Mplus-9.1-6f42c1)
![R 4.5.1](https://img.shields.io/badge/R-4.5.1-276DC3?logo=r&logoColor=white)
![Mplus runs: 568](https://img.shields.io/badge/Mplus%20runs-568-8250df)
![Tests: 44 passed](https://img.shields.io/badge/tests-44%20passed-2da44e)
![Data: PISA 2012, OECD](https://img.shields.io/badge/data-PISA%202012%20%C2%B7%20OECD-0969da)
[![Code: MIT](https://img.shields.io/badge/code-MIT-2da44e)](LICENSE)
[![Text, figures, results: CC BY 4.0](https://img.shields.io/badge/text%2C%20figures%2C%20results-CC%20BY%204.0-bf8700)](LICENSE-results)

**Paper (preprint):** EdArXiv, DOI to be added after posting. Please cite the paper (see *How to cite*). Its supplement (S1–S17), posted with the preprint, is cited below as "Supplement".

> [!IMPORTANT]
> The analyses are **exploratory and were not preregistered**: they were chosen after the results of the authors' earlier two-level analysis of these data (Paper 1; Wang & Zhang, 2026a) were known. Every decision is dated in Supplement S2 and, with the full procedures for decisions 7–9 and 16, in [`paper2/decisions.md`](paper2/decisions.md); the plan (committed at `ae693a4` in the authors' private working repository; see *Provenance and timeline*) and the original working log of the decisions (under an older numbering, which S2 maps) are available from the authors on request.

Model names: the paper's labels (PM1, PM2, PM3, SEM2, SEM3) are the code names M1, M3, M3B, M2 and M2B in the scripts and the run folders (`paper2/mplus/m1/`, `m3/`, `m3b/`, `m2/`, `m2b/`); Supplement S11 gives the map.

## Key findings

In the PISA 2012 US sample (4,460 students in 139 schools; six outcomes, five plausible values each):

1. **Within schools, SES is only weakly associated with OTL.** About 15–19% of the association between SES and achievement goes through OTL.
2. **Between schools, school SES is associated with school OTL about four times as strongly.** In mathematics, science and the two reading domains, 39–56% of the school-level association between SES and achievement goes through OTL in the primary model (PM1), and 50–75% with latent school means (SEM2).
3. **More of the association goes through OTL between schools than within them.** The indirect path is statistically larger between than within schools (95% CI above 0) in all 30 outcome-by-model cells, and the proportion mediated in 26 (one of them, problem solving in PM2, only at the boundary of its interval). All four exceptions are in problem solving.
4. **The two layers' shares of the total variance in achievement accounted for by SES and OTL cannot be told apart**, except in digital reading; only about a quarter of the variance in achievement lies between schools, which limits the precision.
5. **How robust it is.** The between-school indirect path is larger in every point estimate with every OTL measure. The larger proportion holds with PISA's correction of the OTL index for overclaiming, and when the student-level reliability of OTL is about .70 or more (Supplement S16–S17).

The data are observational and cross-sectional. "Indirect effect" and "proportion mediated" are the usual names for parts of a statistical decomposition of these associations; they do not show that SES or OTL causes achievement (paper, Discussion).

<p align="center"><img src="paper2/figures/p2_fig2_shares.png" alt="Proportion mediated within and between schools, six outcomes, PM1 and SEM2" width="720"></p>

<p align="center"><em>Paper, Figure 5. The share of the association between SES and achievement that goes through OTL (proportion mediated): within schools (blue circles) and between schools (gold diamonds), for PM1 (observed school means) and SEM2 (latent school means), with 95% Monte Carlo intervals.</em></p>

## Overview

The code reproduces every table and figure of the paper and the supplement from the PISA 2012 US file. This README follows the template of Vilhuber et al. (2022).

- **The main analysis:** five two-level models, three path models with observed school means (PM1–PM3) and two structural equation models with latent school means (SEM2, SEM3), each fitted for 6 outcomes × 5 plausible values: 150 runs in Mplus.
- **Decisions 7–16** (Supplement S2): Monte Carlo intervals, fit indices, an alternative OTL index, the sensitivity checks asked for in review, a doubly latent model and an item-level decomposition of OTL. With the main runs these make 568 Mplus runs.
- **Paper 1** supplies the PM1 template, the data preparation and the runs the paper compares with (see *Files from Paper 1*).

### The analysis at a glance

<p align="center"><img src="paper2/figures/p2_models_in_flow.png" alt="The analysis flow and the model ladder: data, inputs, Mplus runs, pooling, Monte Carlo intervals, fit, contrasts and displays, with the five models and the research questions they answer" width="100%"></p>

<p align="center"><em>Supplement, Figure S1. The analysis flow (blue boxes, from the data to the displays) and the model ladder (gold panel): each arrow between models names the one thing that changes, and the dashed gold arrows point to the research questions each model answers.</em></p>

Every number in the preprint is in `paper2/results/`, indexed by [`paper2/results/README.md`](paper2/results/README.md); these files can be read without Mplus or the data. Rebuilding them needs the PISA file and Mplus: `p2_run_all()` takes about 4 minutes and refits 70 runs whose data files it rebuilds. Refitting all 568 runs takes about 6.5 minutes more with 7 Mplus processes in parallel (see *Instructions*).

## Data availability and provenance

### Statement about rights

- [x] The authors have legitimate access to and permission to use the data used in this paper.
- [ ] The authors have documented permission to redistribute the data. *Not applicable: the PISA data are not redistributed here.*

### License for data

> [!NOTE]
> The PISA 2012 data are © OECD and are used under the OECD's terms. They are not covered by this repository's licences, and they are not in this repository (see *Details on each data source* for how to obtain them).

### Summary of availability

- [x] All data **are** publicly available.

### Details on each data source

**PISA 2012, United States (OECD, 2014).** The analysis uses a US extract of the PISA 2012 international database: the student questionnaire file merged with the school questionnaire file by `SCHOOLID`, with 4,978 students in 162 schools. It is free to download from the PISA 2012 database page on oecd.org.

- **To rebuild it:** download the student and school questionnaire files, keep `CNT == "USA"`, merge the school records onto the student records by `SCHOOLID`, and save the result as SPSS at `data/raw/pisa2012/user_sav/US_PISA_2012_STSCH.sav`.
- **To check it:** its SHA-256 must be `b95b4160d190569961e8d98ebe8dcc8e6ee319fa7ea9532ee7d3de0138fcc818` (16,711,410 bytes). `R/b_01_prepare_pisa2012.R` checks this before it builds anything.
- [`data/README.md`](data/README.md) gives the layout.

The analysis sample is 4,460 students in 139 schools (14–40 per school, median 33): 23 schools failed the inclusion rules, and within the included schools students without an SES score were dropped (the paper's Method gives the rules). Of these, 2,901 answered the OTL questions (PISA's rotated design), and FIML uses all 4,460.

### Files from Paper 1

Paper 2 reuses part of Paper 1's code and runs, copied unchanged from Paper 1's repository, https://github.com/wangqiu-syr/ses-x-ict-otl-achievement-multilevel-PISA2012, release v1.0.1 (commit `cf9f40e`; archived as that version at https://doi.org/10.5281/zenodo.24665539). Every copied file is identical to that release (checked by git blob hash on 2026-11-29). They keep their original paths, so the scripts run as they are.

| File | Used for |
|---|---|
| `R/b_01_prepare_pisa2012.R` | building `data/derived/` from the PISA file (sample, weights, measures) |
| `R/b_02_power_mplus.R`, `R/b_03_models_mplus.R`, `R/b_04_models_more.R`, `R/b_measures.R` | calling Mplus, reading outputs, the retry rule, pooling over plausible values, the model templates |
| `mplus/b4/` (Paper 1's folder as released: the PM1 template `s3r_cre_res_pv1.inp`, and the sensitivity runs, which Paper 1 labels S1, S2, S4 and S7–S9) | PM1, and the comparison runs of Supplement S5 |
| `results/b/b_01_variables.csv`, `b_01_samples.csv`, `b03_estimates.csv`, `b03_convergence.csv`, `b04_estimates.csv`, `b04_pooled.csv` | names, school counts, the 126 checks of PM1 against Paper 1, Supplement S5 |

### What is not in this repository

- The PISA file and every file derived from it (`data/derived/`). They are rebuilt by step 1 of *Instructions*.
- The paper and its supplement: they are the preprint (EdArXiv).
- The internal review rounds. The decisions that came out of them are public in Supplement S2 and S16–S17.
- The authors' working notes: the plan (`paper2/plan.md`), the original decision log (`paper2/deviations.md`), the notes on the formulas (`methods_math.md`), the choice of software (`software.md`) and the covariates (`covariates.md`), and the simulation pilot of Supplement S1 (`paper2/sim_pilot/`). Some code comments and result notes name these files. Every decision they record is in Supplement S2 and `paper2/decisions.md`; the notes themselves are available from the authors on request.

## Dataset list

| Data file | Source | Provided |
|---|---|---|
| `data/raw/pisa2012/user_sav/US_PISA_2012_STSCH.sav` | OECD PISA 2012, US extract (4,978 students, 162 schools) | No; see above |
| `data/derived/mplus/b_res_fiml.dat` and the other analysis files | `R/b_01_prepare_pisa2012.R` (`b01_main()`) | No; rebuilt by step 1 |
| `data/derived/mplus/p2_*.dat` | the Paper 2 scripts (decisions 9, 13, 15, 16) | No; rebuilt by `p2_run_all()` |
| `paper2/mplus/**/*.out` | Mplus 9.1 | Yes (568 outputs) |
| `paper2/results/` | the Paper 2 scripts | Yes |

## Computational requirements

### Software

- **Mplus 9.1** (Muthén & Muthén, 1998–2017; the reference is the user's guide), a commercial program: needed for `p2_run_all()` (it refits 70 runs) and for any refit. Reading the committed outputs and results needs neither Mplus nor the data.
- **R 4.5.1** (R Core Team, 2025) with:
  - MplusAutomation 1.4 (Hallquist & Wiley, 2018; running Mplus and reading its outputs);
  - haven 2.5.5 (reading the PISA file);
  - digest 0.6.39 (the SHA-256 check of the PISA file; without it, `sha256sum` is used if present);
  - MASS 7.3-65 (Monte Carlo draws);
  - DiagrammeR 1.0.12, DiagrammeRsvg 0.1 and rsvg 2.7.0 (the diagrams; Graphviz is not needed).

  Package versions are listed here; there is no lock file (`renv`). Install the packages once:

```r
install.packages(c("MplusAutomation", "haven", "digest", "MASS", "DiagrammeR", "DiagrammeRsvg", "rsvg"))
```

### Controlled randomness

Mplus estimation (MLR) uses no random numbers. The Monte Carlo intervals do:

| Part | Script | Seed |
|---|---|---|
| Main analysis (decision 7) | `paper2/R/p2_04_mc.R` | 20261125 + run index |
| Decision 9 | `paper2/R/p2_08_d9.R` | 20261126 + run index |
| Decisions 11–14 | `paper2/R/p2_09_review_checks.R` | 20261128 + run index |
| Decision 15 | `paper2/R/p2_10_doubly_latent.R` | 20261129 + run index |
| Decision 16 | `paper2/R/p2_11_dl_decomposition.R` | 20261130 + run index |

Each run draws 10,000 times from the normal distribution of its estimates. The seeds are fixed numbers written in date form when each script was written; they are labels, not the dates of the decisions or the runs. No other script draws random numbers (`p2_07_figures.R` and `p2_13_s7cba.R` included).

### Memory, run time and storage

| Step | Run time |
|---|---|
| Build the analysis files (`b01_main()`) | under a minute |
| `p2_run_all()` with the committed outputs (70 runs refitted: decision 15 and the replicate-weight check) | about 4 minutes |
| Refit all 568 Mplus runs | about 6.5 minutes with 7 Mplus processes in parallel, then `p2_run_all()` |

Times are from a Windows 11 laptop with 14 logical cores. Memory use was not measured. The Mplus outputs and results take about 46 MB.

## Description of programs

| Program | What it does |
|---|---|
| `paper2/run_all.R` | runs every step below in order, then the tests |
| `paper2/R/p2_01_write_inputs.R` | writes the 150 main Mplus inputs from Paper 1's tested templates, runs them and applies the convergence rule |
| `paper2/R/p2_02_pool.R` | pools over the five plausible values (Rubin's rules, Barnard–Rubin df); the reproduction check against Paper 1 (gate D) |
| `paper2/R/p2_03_r2_sensitivity.R` | explained variance at each level and the omitted-confounder sensitivity |
| `paper2/R/p2_04_mc.R` | Monte Carlo intervals and their check (decision 7) |
| `paper2/R/p2_05_displays.R` | the tables and Figure 5 |
| `paper2/R/p2_06_fit.R` | fit indices (decision 8) |
| `paper2/R/p2_07_figures.R` | Figure 4, Supplement Figure S1, the standardized paths (`p2_std.csv`) |
| `paper2/R/p2_08_d9.R` | Schmidt et al.'s index and EXPUREM (decision 9); `p2_d9_sum_data()` rebuilds the data of its archived first version |
| `paper2/R/p2_09_review_checks.R` | the checks after review (decisions 11–14) |
| `paper2/R/p2_10_doubly_latent.R`, `p2_11_dl_decomposition.R` | the doubly latent model (decision 15) and OTL as a factor of its items (decision 16) |
| `paper2/R/p2_12_fig_models.R` | Figures 1–3 and Supplement Figure S2 |
| `paper2/R/p2_13_s7cba.R` | pools the 12 decision-10 runs (PM1 for the computer-test takers) into `p2_s7_cba.csv`; their inputs were written by an earlier script that is not kept |
| `paper2/tests/test_p2.R` | 44 tests (43 without the analysis files in `data/derived/`: one test checks that they exist) |

## Instructions

In R, with the repository root as the working directory:

```r
# 1. Build the analysis files from the PISA file (once)
source("R/b_01_prepare_pisa2012.R"); b01_main()

# 2. Rebuild every result, table and figure, and run the tests (needs Mplus)
source("paper2/run_all.R"); p2_run_all()
```

Runs whose output exists and is newer than its input are not refitted. With the committed outputs, step 2 therefore re-pools, redraws and refits only the 70 runs whose data files the scripts rebuild. `p2_run_all(rerun = TRUE)` also refits the 150 main runs.

**To refit all 568 runs**, first run steps 1 and 2 (step 2 also builds the `p2_*.dat` files that the runs of decisions 9, 13, 15 and 16 read), then delete the `.out` files under `paper2/mplus/` and run:

```r
library(MplusAutomation)
inps <- list.files("paper2/mplus", pattern = "[.]inp$", recursive = TRUE, full.names = TRUE)
sum_runs <- grepl("d9_[^/]*_sum/", inps)
# 1. every run except the 20 archived runs of decision 9 (d9_*_sum/)
for (f in inps[!sum_runs]) runModels(f)
# 2. the data of decision 9's archived first version (a sum-scored index; the same file names as now)
source("paper2/R/p2_08_d9.R"); p2_d9_sum_data()
# 3. the 20 archived runs
for (f in inps[sum_runs]) runModels(f)
# 4. restore the current data files of decision 9
p2_d9_data()
# 5. step 2 again, on the refitted outputs
source("paper2/run_all.R"); p2_run_all()
```

`runModels()` runs one input at a time; running several Mplus processes in parallel (7 at a time: about 6.5 minutes) gives the same outputs. The 12 decision-10 runs (`paper2/mplus/s7cba/`) are refitted from their committed inputs, which were written by an earlier script that is not kept; `p2_13_s7cba.R` pools them.

### Reproducibility and verification

Before release, the pipeline was checked from a clean copy of the repository plus the PISA file:

- **Exact output match (2026-11-29, on the files of this repository).** `b01_main()` and `p2_run_all()` rebuilt the four analysis files byte for byte. All 41 CSV files in `paper2/results/` (34 at the top level and 7 in `displays/`), its README and the figures were byte-identical to the committed ones. The other two of its 44 files, the text reports `p2_gate.md` and `displays/displays.md`, differ only in their "run on" date.
- **Model refitting (2026-11-28, on the working repository).** All 568 Mplus runs were refitted from scratch. Every estimate, standard error and log-likelihood matched the committed outputs: 548 runs directly, and the 20 archived runs of decision 9 with their own data (see *Instructions*). Runs that needed the retry rule are listed in `paper2/results/p2_convergence.csv` and the other convergence files.
- **Test suite.** All 44 tests passed. Without the analysis files in `data/derived/`, 43 tests run and pass (one test checks that those files exist).

### Provenance and timeline

This public repository starts from a fresh commit history. The full development history stays in the authors' private working repository because it also holds the code and materials of Paper 1. The commit hashes below belong to that repository, so they cannot be looked up here; the history can be shown to reviewers or editors on request.

- **2026-11-24:** the analysis plan (`paper2/plan.md`) was frozen at commit `ae693a4` (21:48 UTC), before any Paper 2 model was run. The file as committed there (9,460 bytes, LF line endings) has the SHA-256 `acf5d3150e9cce9c5d872c72151f1005af6a7881dabce31f4e2adf22f445fd1e`, which anyone given the file on request can check. Decisions S, 1 and 2 were made with the plan.
- **2026-11-25 to 2026-11-28:** decisions 3–16 were made after seeing results: during the main runs (3–9), after the first author's question (10) and after the internal review (11–16). These include the Monte Carlo intervals (7), the alternative OTL index (9) and the sensitivity checks (6, 11–14). Decision 16 was written down before any of its runs.
- **2026-11-28 and 2026-11-29:** the refit and the clean-copy checks above.

The plan does not make this a preregistered study: it was written after the results of Paper 1 were known (see the note at the top). Supplement S2 dates every decision, and [`paper2/decisions.md`](paper2/decisions.md) gives the full procedures for decisions 7–9 and 16.

## List of tables and figures

| Exhibit | Content | Script | Output (under `paper2/`) |
|---|---|---|---|
| Table 1 | The two earlier estimates and this study | — (text, from the published papers) | — |
| Table 2 | The five models | `p2_05_displays.R` | `results/displays/table_models.csv` |
| Table 3 | The triangle within and between schools, six outcomes (PM1) | `p2_02`, `p2_04`, `p2_05` | `results/displays/table1_m1.csv`, `results/p2_pooled.csv`, `results/p2_mc.csv` |
| Table 4 | Observed vs latent school means | `p2_05_displays.R` | `results/displays/table2_centring.csv` |
| Table 5 | Explained variance at each level (SEM3) | `p2_03`, `p2_04`, `p2_05` | `results/displays/table4_r2_icc.csv`, `results/p2_r2.csv` |
| Table 6 | Where the between-school indirect path is larger | `p2_04_mc.R`, `p2_08_d9.R` | `results/p2_mc.csv`, `results/p2_d9.csv` |
| Table 7 | The school-means estimate and the two-level models (standardized paths) | `p2_07_figures.R` | `results/p2_std.csv` (also Table S4c) |
| Figures 1–3 | PM1, PM2 and SEM2 (path diagrams) | `p2_12_fig_models.R` | `figures/p2_fig1a_pm1.png`, `p2_fig1b_pm2.png`, `p2_fig1c_sem2.png` |
| Figure 4 | The analysis procedure | `p2_07_figures.R` | `figures/p2_fig2_procedure.png` |
| Figure 5 | Proportion mediated within and between schools | `p2_05_displays.R` | `figures/p2_fig2_shares.png` |
| — | File names are historical (for example `p2_fig2_procedure.png` is Figure 4, `p2_fig2_shares.png` Figure 5, `p2_figS4_*.png` Figures S2C and S2E, `table1_m1.csv` Table 3, `table2_centring.csv` Table 4, `table4_r2_icc.csv` Table 5); this table maps them. | | |
| Supplement | Tables S4–S17; Figure S1 (model ladder), Figure S2A–E (the five models) | as named in each section; file map in Supplement S11 | `results/`, `figures/p2_models_in_flow.png`, `figures/p2_fig1*.png`, `figures/p2_figS4_*.png` |

## Repository layout

| Path | Contents |
|---|---|
| `paper2/run_all.R` | runs every step in order |
| `paper2/R/` | the programs (see *Description of programs*) |
| `paper2/mplus/` | inputs and outputs of all 568 runs, one folder per model or check |
| `paper2/results/` | every result file the preprint cites, indexed by its `README.md` |
| `paper2/figures/` | figures (.dot, .svg, .png) |
| `paper2/tests/` | `test_p2.R` (44 tests) and fixtures |
| `paper2/decisions.md` | the dated decisions and the full procedures for decisions 7–9 and 16 |
| `R/`, `mplus/b4/`, `results/b/` | the files from Paper 1 (see above) |
| `data/` | `README.md` only; the data are not in the repository |
| `LICENSE`, `LICENSE-results` | the licences (see *License*) |
| `CITATION.cff`, `.zenodo.json` | citation metadata; Zenodo reads `.zenodo.json` (software, licence MIT for the code; the text, results and figures are CC BY 4.0). The link to the preprint ("is supplement to") is added once the preprint has its DOI. |

## How to cite

Please cite the paper:

> Wang, Q., & Zhang, Y. (2026c). *Where opportunity to learn is sorted: A two-level iron triangle of SES, OTL and achievement in US PISA 2012* [Preprint]. EdArXiv. DOI to be added after posting

and, for the code and results, the software:

> Wang, Q., & Zhang, Y. (2026d). *Where opportunity to learn is sorted: Code, Mplus runs and results* (Version 1.0.0) [Computer software]. Zenodo. DOI to be added after release

```bibtex
@misc{wang_zhang_2026_otl_sorted,
  author    = {Wang, Qiu and Zhang, Yue},
  title     = {Where Opportunity to Learn Is Sorted: A Two-Level Iron Triangle of SES, OTL and Achievement in US PISA 2012},
  year      = {2026},
  publisher = {EdArXiv},
  doi       = {to be added}
}
@software{wang_zhang_2026_otl_sorted_code,
  author    = {Wang, Qiu and Zhang, Yue},
  title     = {Where Opportunity to Learn Is Sorted: Code, Mplus Runs and Results},
  version   = {1.0.0},
  year      = {2026},
  publisher = {Zenodo},
  doi       = {to be added}
}
```

Please also cite the studies this one builds on: Zhang and Wang (2020), the one-level triangle in TIMSS 2011; Wang and Zhang (2026a), Paper 1, the earlier two-level analysis; and Wang and Zhang (2026b), the school-means estimate (see *References*).

Code: https://github.com/wangqiu-syr/ses-otl-achievement-two-level-PISA2012. Citation metadata: [`CITATION.cff`](CITATION.cff).

## License

- Code: MIT ([`LICENSE`](LICENSE)).
- Text, figures and results (including this documentation): CC BY 4.0 ([`LICENSE-results`](LICENSE-results)).
- Copyright (c) 2026 Qiu Wang (code) and Qiu Wang and Yue Zhang (text, figures and results), as in Paper 1's repository.

## Acknowledgements

The analyses use the OECD's PISA 2012 data (OECD, 2014). The OECD bears no responsibility for the analyses or their interpretation.

## AI assistance

Code, analyses, documentation and drafts of the paper were developed with Claude (Anthropic) as a coding and writing assistant, under the authors' direction. The authors designed the study, checked the results and are responsible for the content.

## References

Hallquist, M. N., & Wiley, J. F. (2018). MplusAutomation: An R package for facilitating large-scale latent variable analyses in Mplus. *Structural Equation Modeling, 25*(4), 621–638. https://doi.org/10.1080/10705511.2017.1402334

Muthén, L. K., & Muthén, B. O. (1998–2017). *Mplus user's guide* (8th ed.). Muthén & Muthén.

OECD. (2014). *PISA 2012 technical report*. OECD Publishing. https://www.oecd.org/content/dam/oecd/en/about/programmes/edu/pisa/publications/technical-report/PISA-2012-technical-report-final.pdf

R Core Team. (2025). *R: A language and environment for statistical computing* (Version 4.5.1). R Foundation for Statistical Computing. https://www.R-project.org/

Vilhuber, L., Connolly, M., Koren, M., Llull, J., & Morrow, P. (2022). *A template README for social science replication packages* (Version 1.1). Zenodo. https://doi.org/10.5281/zenodo.7293838

Wang, Q., & Zhang, Y. (2026a). *Do school ICT resources bend the within-school socioeconomic gradient? A two-level test with US PISA 2012* [Preprint submitted to EdArXiv]. Code, Mplus files and report: Zenodo. https://doi.org/10.5281/zenodo.24665331

Wang, Q., & Zhang, Y. (2026b). *Opportunity to learn, socioeconomic status and school ICT in US achievement: From TIMSS 2011 to PISA 2012* [Preprint]. EdArXiv. https://doi.org/10.35542/osf.io/xsv5g_v1 (code: https://doi.org/10.5281/zenodo.24407221)

Zhang, Y., & Wang, Q. (2020). Content learning opportunities, computer-based instruction, and students' mathematics and science achievement. *International Journal of Mathematical Education in Science and Technology, 51*(8), 1164–1180. https://doi.org/10.1080/0020739X.2020.1717659
