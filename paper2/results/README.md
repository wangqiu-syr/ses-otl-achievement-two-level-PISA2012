# paper2/results: the result files

Every number in the preprint and its supplement comes from a file here. All files are written by the scripts in `paper2/R/` (run in order by `paper2/run_all.R`). In the files, models keep their code names (M1 = PM1, M3 = PM2, M3B = PM3, M2 = SEM2, M2B = SEM3), and quantities keep theirs: `a_w`, `b_b`, `c_w` (paths), `ind` (indirect effect), `tot` (total), `pm` (proportion mediated), `dind` = ΔIE, `dpm` = ΔPM, `f1`, `f2` = f_W, f_B. Outcomes: MAT mathematics, SCI science, REA print reading, CRE digital reading, CMA computer-based mathematics, CPR problem solving. Paths in PISA points are on the Mplus scale (Y = PV/10) in the files: multiply by 10.

## Main analysis

| File | Content | Written by | Used in |
|---|---|---|---|
| `p2_estimates.csv` | every quantity of every run (per PV) | `p2_02_pool.R` | Supplement S4 |
| `p2_pooled.csv` | pooled over the five PVs (Rubin's rules): estimate, SE, df, delta-method CI | `p2_02_pool.R` | Tables 3–4, S4a–b |
| `p2_mc.csv`, `p2_mc_check.csv` | Monte Carlo CIs (proportions, ΔPM, R², shares, ICCs) and their check (decision 7) | `p2_04_mc.R` | Tables 3–6, S4 |
| `p2_r2.csv` | R² at each level and the shares of total variance | `p2_03_r2_sensitivity.R` | Table 5, S4d |
| `p2_sensitivity.csv` | robustness values, ITCV and % bias for every path | `p2_03_r2_sensitivity.R` | Supplement S6 |
| `p2_fit.csv`, `p2_fit_summary.csv` | fit indices for every run, and their summary (decision 8) | `p2_06_fit.R` | Model Fit, S14 |
| `p2_std.csv` | standardized paths (STDYX, mean over the PVs) of PM2, PM3, SEM2, SEM3 | `p2_07_figures.R` | Table 7, S4c |
| `p2_convergence.csv` | convergence and retries of the 150 runs | `p2_02_pool.R` | Supplement S8 |
| `p2_gate.csv`, `p2_gate.md` | the 126 checks of PM1 against Paper 1 (gate D) | `p2_02_pool.R` | Supplement S8 |
| `p2_bridge.csv`, `p2_bridge_sources.csv` | the one-level triangle implied by SEM3, and the earlier estimates next to it | `p2_03_r2_sensitivity.R`, `p2_05_displays.R` | Table 1, S9 |
| `displays/` | the tables as CSV (`table*.csv`) and `displays.md` | `p2_05_displays.R` | Tables 2–5 |

## Decisions 9–16

| File | Content | Written by | Used in |
|---|---|---|---|
| `p2_d9*.csv` | Schmidt et al.'s index and EXPUREM: estimates, Monte Carlo check, fit, one-level triangle, the index itself; `*_sum.csv`: the archived first version (sum-scored index) | `p2_08_d9.R` | Table 6, S12 |
| `p2_s7_cba.csv` | PM1 refitted to the computer-test takers (decision 10) | `p2_13_s7cba.R` (runs in `paper2/mplus/s7cba/`) | Supplement S5 |
| `p2_reliability.csv` | reliability λ of the observed school means: n per school from the data, ICCs from `p2_mc.csv` and decision 9; checks Table S15.1 (λ from the printed n and ICC) and gives λ from the unrounded values | `p2_14_reliability.R` | S15.1 |
| `p2_e2.csv` | between-school checks: ESCS, complete cases, school weights (decision 11) | `p2_09_review_checks.R` | S16a |
| `p2_e3.csv` | measurement error in OTL, reliabilities .89 to .50 (decision 12) | `p2_09_review_checks.R` | S16b |
| `p2_e4.csv` | replicate-weight check of the one-level triangle (decision 13) | `p2_09_review_checks.R` | S16c |
| `p2_e56.csv` | OTL variance explained by SES at each level; latent school-level correlations (decision 14) | `p2_09_review_checks.R` | S16d |
| `p2_e_convergence.csv` | convergence of the decision 11–13 runs | `p2_09_review_checks.R` | S16 |
| `p2_dl_convergence.csv`, `p2_dl_diagnostics.csv` | the doubly latent model (decision 15; failed its Monte Carlo check) | `p2_10_doubly_latent.R` | S17 |
| `p2_d16.csv`, `p2_d16_convergence.csv`, `p2_d16_diagnostics.csv` | OTL as a factor of its items, five versions (decision 16) | `p2_11_dl_decomposition.R` | S17 |
