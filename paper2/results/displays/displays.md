# Paper 2 displays (plan section 6)

Built by `paper2/R/p2_05_displays.R` on 2026-11-25 from `paper2/results/` (no Mplus run). Exploratory; never preregistered. Units: b in PISA points per OTL unit; c′, indirect and total in PISA points per SD of student SES; a in OTL units per SD of SES; shares as proportions. Five plausible values pooled (Rubin; Barnard–Rubin df). CIs for the shares (marked ᴹᶜ in Table 2), R², f and ICCs are Monte Carlo (decision 7, `paper2/decisions.md`); the CIs for a, b, c′, indirect, total and dind use the delta method.

## Model table. The five models: two-level path models (PM1–PM3) and two-level SEM (SEM2, SEM3)

| Model | Family | Level-1 variables | School means | Random effects | School covariates | Extra between paths | Fit (mathematics, median over PVs) | Role | Research question | Literature | Files (code name) |
|---|---|---|---|---|---|---|---|---|---|---|---|
| PM1 | two-level path model (observed school means) | group-mean centred SESW, OTLW | observed | intercept + SES slope (s ON ICT SESB) | ICT, PRIV, TCSH, DISC, COGA (+ SBXI) | PRIV ON … (its missing values) | LL/AIC/BIC only (AIC 35,851) | reported model; gate D against Phase B's B2 | RQ1–RQ2 | Enders & Tofighi (2007); Zhang, Zyphur & Preacher (2009); Bauer, Preacher & Gil (2006) | M1: p2_model_m1.png |
| PM2 | two-level path model (observed school means) | group-mean centred SESW, OTLW | observed | intercept | ICT, PRIV, TCSH, DISC, COGA | PRIV ON … (its missing values) | χ² 9.63 (df 4), CFI .991, TLI .952, RMSEA .018, SRMR_B .049 | centring contrast with SEM2, observed half | RQ3 | Enders & Tofighi (2007); Zhang, Zyphur & Preacher (2009) | M3: p2_model_m3.png |
| PM3 | two-level path model (observed school means) | group-mean centred SESW, OTLW | observed | intercept | none | none | saturated (df 0) | bare, like Phase A; contrast with SEM3 | RQ3, bridge | Enders & Tofighi (2007); Zhang, Zyphur & Preacher (2009) | M3B: p2_model_m3b.png |
| SEM2 | two-level SEM (latent school means; MSEM) | latent decomposition of SESR, OTLR | latent | intercept | ICT, PRIV, TCSH, DISC, COGA | PRIV ON …; SESR ON ICT TCSH DISC COGA (decision 8) | χ² 8.08 (df 4), CFI .994, TLI .960, RMSEA .015, SRMR_B .035 | centring contrast with PM2, latent half | RQ3 | Lüdtke et al. (2008, 2011); Preacher, Zyphur & Zhang (2010) | M2: p2_model_m2.png |
| SEM3 | two-level SEM (latent school means; MSEM) | latent decomposition of SESR, OTLR | latent | intercept | none | none | saturated (df 0) | bare latent; contrast with PM3; Σ_T bridge and R² split | RQ3, RQ4, bridge | Lüdtke et al. (2008, 2011); Preacher, Zyphur & Zhang (2010); Rights & Sterba (2019) | M2B: p2_model_m2b.png |

*Notes.* Numbers pair the families: PM2 vs SEM2 and PM3 vs SEM3 differ only in the school means (observed vs latent). Code names (M1, M3, M3B, M2, M2B) are used only in file names and in the `model` column of the CSVs. Fit from `paper2/results/p2_fit_summary.csv` (all outcomes and the range over PVs there; every run in `p2_fit.csv`). PM1 uses TYPE = TWOLEVEL RANDOM, for which Mplus prints only the log-likelihood, AIC and BIC. PM3 and SEM3 are saturated (df 0), so their fit indices carry no information. Log-likelihoods, AIC and BIC are not compared across the two families: in the two-level SEM the distribution of SES and OTL is part of the likelihood, while in the path models the school means are observed covariates. In SEM2, latent school SES is regressed on the complete covariates (decision 8, `paper2/decisions.md`), so their covariances with it are free, as with the observed school SES in PM2.

## Figure 1. The two-level triangle, digital reading (PM1)

![Figure 1](../../figures/p2_fig1_triangle_m1.png)

Source: `paper2/figures/p2_fig1_triangle_m1.dot`, rendered with Graphviz.

## Table 1. The triangle within and between schools, six outcomes (PM1)

### Within schools (the iron layer)

| Outcome | a (within) | b (within) | c′ (within) | Indirect [95% CI] (within) | Total (within) | Share [95% CI] (within) |
|---|---|---|---|---|---|---|
| digital reading | 0.142 (0.023) | 25.85 (2.09) | 16.43 (2.05) | 3.68 [2.26, 5.10] | 20.10 | 0.18 [0.12, 0.27] |
| print reading | 0.139 (0.023) | 31.04 (2.18) | 18.14 (2.36) | 4.33 [2.67, 5.98] | 22.46 | 0.19 [0.13, 0.27] |
| mathematics | 0.131 (0.023) | 30.04 (2.33) | 21.53 (1.92) | 3.94 [2.45, 5.43] | 25.47 | 0.15 [0.10, 0.21] |
| science | 0.137 (0.023) | 31.68 (2.34) | 22.60 (2.21) | 4.35 [2.76, 5.94] | 26.95 | 0.16 [0.11, 0.22] |
| computer-based mathematics | 0.135 (0.023) | 24.56 (2.52) | 16.65 (1.89) | 3.31 [1.92, 4.69] | 19.96 | 0.17 [0.11, 0.24] |
| problem solving | 0.134 (0.023) | 25.22 (2.18) | 16.04 (2.59) | 3.38 [2.03, 4.72] | 19.42 | 0.17 [0.11, 0.26] |

### Between schools (the gold layer)

| Outcome | a (between) | b (between) | c′ (between) | Indirect [95% CI] (between) | Total (between) | Share [95% CI] (between) |
|---|---|---|---|---|---|---|
| digital reading | 0.573 (0.072) | 93.64 (18.91) | 41.46 (11.08) | 53.61 [26.25, 80.98] | 95.08 | 0.56 [0.34, 0.78] |
| print reading | 0.573 (0.072) | 62.08 (7.35) | 36.96 (7.05) | 35.55 [23.24, 47.85] | 72.51 | 0.49 [0.36, 0.64] |
| mathematics | 0.573 (0.072) | 46.57 (7.11) | 41.73 (6.37) | 26.66 [17.07, 36.25] | 68.39 | 0.39 [0.28, 0.52] |
| science | 0.573 (0.072) | 51.91 (9.37) | 41.13 (7.64) | 29.72 [17.45, 41.99] | 70.85 | 0.42 [0.28, 0.59] |
| computer-based mathematics | 0.573 (0.072) | 50.76 (9.33) | 49.24 (9.47) | 29.06 [15.83, 42.29] | 78.30 | 0.37 [0.25, 0.52] |
| problem solving | 0.573 (0.072) | 47.43 (17.05) | 55.52 (10.93) | 27.15 [5.01, 49.30] | 82.67 | 0.33 [0.12, 0.51] |

### Gold minus iron

| Outcome | dind [95% CI] | dpm [95% CI] |
|---|---|---|
| digital reading | 49.94 [22.52, 77.36] | 0.38 [0.17, 0.59] |
| print reading | 31.22 [18.60, 43.84] | 0.30 [0.15, 0.46] |
| mathematics | 22.72 [12.68, 32.76] | 0.23 [0.11, 0.37] |
| science | 25.37 [13.04, 37.69] | 0.26 [0.11, 0.43] |
| computer-based mathematics | 25.75 [12.17, 39.34] | 0.21 [0.05, 0.37] |
| problem solving | 23.78 [1.33, 46.23] | 0.15 [-0.08, 0.35] |

*Notes.* Shares and dpm: Monte Carlo 95% CIs (decision 7); other CIs: delta method. PM1 = the B2 model of Phase B with labels (two-level path model: observed school means, random SES slope, ICT resources and four school covariates). c′_w is the mean SES slope (γ10). a_b is the same for all outcomes: it comes from one school-level regression of OTL on SES, which does not involve Y. dind = ind_b − ind_w; dpm = pm_b − pm_w. Reading rule (plan section 3.6): "stronger" if dind's 95% CI is above 0 in PM1 and SEM2.

## Figure 2. Share via OTL, within vs between schools (PM1 and SEM2)

![Figure 2](../../figures/p2_fig2_shares.png)

## Table 2. Observed vs latent school means (between-school triangle)

| Outcome | Model | Indirect, between [95% CI] | Share, between [95% CI] | dind [95% CI] | dpm [95% CI] |
|---|---|---|---|---|---|
| digital reading | PM1 (path model, observed means, random slope) | 53.61 [26.25, 80.98] | 0.56 [0.34, 0.78] ᴹᶜ | 49.94 [22.52, 77.36] | 0.38 [0.17, 0.59] ᴹᶜ |
| digital reading | PM2 (path model, observed means) | 55.87 [26.98, 84.75] | 0.59 [0.35, 0.82] ᴹᶜ | 52.21 [23.29, 81.13] | 0.40 [0.18, 0.62] ᴹᶜ |
| digital reading | SEM2 (two-level SEM, latent means) | 84.54 [50.07, 119.01] | 0.75 [0.53, 0.98] ᴹᶜ | 80.93 [46.24, 115.62] | 0.57 [0.35, 0.80] ᴹᶜ |
| digital reading | SEM3 (two-level SEM, latent means, no school covariates) | 77.12 [44.80, 109.45] | 0.85 [0.56, 1.17] ᴹᶜ | 73.50 [40.99, 106.00] | 0.66 [0.38, 0.98] ᴹᶜ |
| print reading | PM1 (path model, observed means, random slope) | 35.55 [23.24, 47.85] | 0.49 [0.36, 0.64] ᴹᶜ | 31.22 [18.60, 43.84] | 0.30 [0.15, 0.46] ᴹᶜ |
| print reading | PM2 (path model, observed means) | 36.84 [23.77, 49.90] | 0.51 [0.38, 0.66] ᴹᶜ | 32.52 [19.16, 45.88] | 0.32 [0.16, 0.48] ᴹᶜ |
| print reading | SEM2 (two-level SEM, latent means) | 54.47 [37.07, 71.87] | 0.65 [0.48, 0.85] ᴹᶜ | 50.18 [32.34, 68.02] | 0.46 [0.25, 0.68] ᴹᶜ |
| print reading | SEM3 (two-level SEM, latent means, no school covariates) | 52.31 [34.90, 69.72] | 0.64 [0.45, 0.84] ᴹᶜ | 48.04 [30.21, 65.87] | 0.44 [0.22, 0.67] ᴹᶜ |
| mathematics | PM1 (path model, observed means, random slope) | 26.66 [17.07, 36.25] | 0.39 [0.28, 0.52] ᴹᶜ | 22.72 [12.68, 32.76] | 0.23 [0.11, 0.37] ᴹᶜ |
| mathematics | PM2 (path model, observed means) | 28.46 [18.07, 38.85] | 0.43 [0.31, 0.57] ᴹᶜ | 24.52 [13.67, 35.38] | 0.27 [0.13, 0.43] ᴹᶜ |
| mathematics | SEM2 (two-level SEM, latent means) | 38.88 [23.30, 54.46] | 0.50 [0.34, 0.69] ᴹᶜ | 35.00 [19.02, 50.98] | 0.35 [0.17, 0.55] ᴹᶜ |
| mathematics | SEM3 (two-level SEM, latent means, no school covariates) | 36.67 [20.94, 52.40] | 0.52 [0.33, 0.74] ᴹᶜ | 32.78 [16.68, 48.89] | 0.36 [0.16, 0.60] ᴹᶜ |
| science | PM1 (path model, observed means, random slope) | 29.72 [17.45, 41.99] | 0.42 [0.28, 0.59] ᴹᶜ | 25.37 [13.04, 37.69] | 0.26 [0.11, 0.43] ᴹᶜ |
| science | PM2 (path model, observed means) | 31.24 [17.92, 44.57] | 0.45 [0.29, 0.64] ᴹᶜ | 26.91 [13.54, 40.28] | 0.28 [0.12, 0.48] ᴹᶜ |
| science | SEM2 (two-level SEM, latent means) | 43.73 [25.81, 61.66] | 0.54 [0.37, 0.75] ᴹᶜ | 39.43 [21.34, 57.52] | 0.37 [0.19, 0.60] ᴹᶜ |
| science | SEM3 (two-level SEM, latent means, no school covariates) | 40.98 [25.07, 56.89] | 0.55 [0.36, 0.77] ᴹᶜ | 36.67 [20.51, 52.84] | 0.38 [0.18, 0.62] ᴹᶜ |
| computer-based mathematics | PM1 (path model, observed means, random slope) | 29.06 [15.83, 42.29] | 0.37 [0.25, 0.52] ᴹᶜ | 25.75 [12.17, 39.34] | 0.21 [0.05, 0.37] ᴹᶜ |
| computer-based mathematics | PM2 (path model, observed means) | 33.09 [21.00, 45.18] | 0.43 [0.31, 0.58] ᴹᶜ | 29.79 [17.23, 42.34] | 0.26 [0.11, 0.43] ᴹᶜ |
| computer-based mathematics | SEM2 (two-level SEM, latent means) | 47.39 [30.73, 64.05] | 0.51 [0.35, 0.73] ᴹᶜ | 44.14 [27.16, 61.12] | 0.35 [0.15, 0.58] ᴹᶜ |
| computer-based mathematics | SEM3 (two-level SEM, latent means, no school covariates) | 40.64 [22.49, 58.79] | 0.53 [0.31, 0.79] ᴹᶜ | 37.38 [19.05, 55.71] | 0.37 [0.12, 0.64] ᴹᶜ |
| problem solving | PM1 (path model, observed means, random slope) | 27.15 [5.01, 49.30] | 0.33 [0.12, 0.51] ᴹᶜ | 23.78 [1.33, 46.23] | 0.15 [-0.08, 0.35] ᴹᶜ |
| problem solving | PM2 (path model, observed means) | 28.44 [9.91, 46.98] | 0.35 [0.20, 0.53] ᴹᶜ | 25.06 [6.22, 43.91] | 0.18 [0.00, 0.35] ᴹᶜ |
| problem solving | SEM2 (two-level SEM, latent means) | 37.09 [10.56, 63.63] | 0.39 [0.19, 0.62] ᴹᶜ | 33.77 [6.91, 60.64] | 0.22 [-0.01, 0.46] ᴹᶜ |
| problem solving | SEM3 (two-level SEM, latent means, no school covariates) | 29.21 [4.92, 53.51] | 0.39 [0.12, 0.69] ᴹᶜ | 25.86 [1.27, 50.45] | 0.22 [-0.08, 0.53] ᴹᶜ |

*Notes.* PM2 vs SEM2 isolates the centring (observed vs latent school means); SEM3 drops the school covariates (decision 4). A share above 1 means c′_b < 0; an upper limit above 1 means the data cannot rule that out.

## Table 3. The within-school triangle in Phase B's sensitivity runs (digital reading × ICT resources)

| Run | a_w (SE) | b_w (SE) | c′_w (SE) | Indirect | Share |
|---|---|---|---|---|---|
| Primary (PM1 = Phase B's B2 with labels) | 0.142 (0.023) | 25.85 (2.09) | 16.43 (2.05) | 3.68 | 0.18 |
| S1 ESCS instead of SES | 0.140 (0.028) | 26.12 (2.07) | 16.00 (1.60) | 3.65 | 0.19 |
| S2 complete cases | 0.125 (0.025) | 26.36 (2.14) | 14.49 (2.20) | 3.29 | 0.19 |
| S4 other OTL measure (optl) | 0.079 (0.011) | 10.84 (3.69) | 19.11 (2.06) | 0.86 | 0.04 |
| S4 other OTL measure (exp) | 0.174 (0.043) | 18.29 (2.30) | 16.90 (2.29) | 3.19 | 0.16 |
| S4 other OTL measure (exa) | 0.166 (0.030) | 3.64 (2.74) | 19.31 (1.98) | 0.60 | 0.03 |
| S8 school weights only | 0.143 (0.023) | 25.77 (2.13) | 16.40 (2.06) | 3.69 | 0.18 |
| S9 unweighted | 0.169 (0.019) | 29.04 (1.52) | 17.09 (1.32) | 4.90 | 0.22 |

*Notes.* Existing Phase B runs, no new run. a, b, c′ pooled by Rubin's rules with Phase B's df; indirect and share are means over the PVs (point estimates). The OTL measures are on different scales (OTL_PT is a raw mean of 1–4 items), so compare their shares, not a and b. Formal mathematics (exp = EXPUREM, share 0.16) gives nearly the primary triangle (FAMCONC, 0.18); OTL_PT (optl, 0.04) and applied problems (exa = EXAPPLM, 0.03) give a weak one; for EXAPPLM because b_w is near 0.

## Table 4. Explained variance and intraclass correlations (SEM3; Monte Carlo 95% CIs)

| Outcome | R²_W | R²_B | R²_B − R²_W | f1 (within) | f2 (between) | Δf = f2 − f1 | ICC SES | ICC OTL | ICC Y |
|---|---|---|---|---|---|---|---|---|---|
| digital reading | 0.16 [0.13, 0.20] | 0.79 [0.59, 0.93] | 0.63 [0.41, 0.78] | 0.09 [0.06, 0.13] | 0.33 [0.18, 0.49] | 0.23 [0.06, 0.43] | 0.20 [0.13, 0.26] | 0.17 [0.08, 0.25] | 0.41 [0.29, 0.55] |
| print reading | 0.18 [0.14, 0.23] | 0.88 [0.74, 0.98] | 0.70 [0.53, 0.82] | 0.14 [0.10, 0.18] | 0.22 [0.14, 0.29] | 0.08 [-0.03, 0.18] | 0.20 [0.13, 0.26] | 0.16 [0.07, 0.24] | 0.25 [0.18, 0.31] |
| mathematics | 0.20 [0.16, 0.24] | 0.74 [0.56, 0.88] | 0.54 [0.34, 0.70] | 0.16 [0.12, 0.20] | 0.16 [0.10, 0.22] | 0.00 [-0.08, 0.09] | 0.20 [0.13, 0.26] | 0.17 [0.07, 0.25] | 0.22 [0.16, 0.27] |
| science | 0.20 [0.17, 0.24] | 0.77 [0.62, 0.90] | 0.57 [0.40, 0.71] | 0.16 [0.13, 0.19] | 0.17 [0.11, 0.24] | 0.01 [-0.07, 0.10] | 0.20 [0.13, 0.26] | 0.17 [0.07, 0.26] | 0.22 [0.17, 0.28] |
| computer-based mathematics | 0.15 [0.11, 0.21] | 0.62 [0.41, 0.79] | 0.47 [0.24, 0.66] | 0.10 [0.07, 0.15] | 0.20 [0.11, 0.29] | 0.10 [-0.02, 0.20] | 0.20 [0.13, 0.26] | 0.17 [0.07, 0.25] | 0.32 [0.24, 0.39] |
| problem solving | 0.13 [0.10, 0.17] | 0.45 [0.22, 0.66] | 0.32 [0.07, 0.54] | 0.09 [0.06, 0.12] | 0.14 [0.05, 0.25] | 0.05 [-0.06, 0.18] | 0.20 [0.13, 0.26] | 0.17 [0.07, 0.25] | 0.31 [0.18, 0.43] |

*Notes.* R² per level from Mplus (STANDARDIZED); f1, f2 = Rights & Sterba (2019) shares of the total variance of Y explained within and between schools. ICCs are model-implied. All CIs from 10,000 Monte Carlo draws per PV, stacked over PVs (decision 7); R², f and ICC are computed in SEM3 only, where every variance is a parameter. R²_W and R²_B have different denominators (the within- and between-school variance of Y), so R²_B − R²_W does not say where more of Y is explained; f1 and f2 share one denominator (the total variance of Y), so Δf = f2 − f1 is the comparison (named Δf, not df, which the fit uses for degrees of freedom).

## Bridge table. The triangle at one level

| Study | Outcome | Data | Level | Estimator | N | Units | a | b | c′ | Indirect | Share via OTL | R² of Y |
|---|---|---|---|---|---|---|---|---|---|---|---|---|
| Zhang & Wang (2020), Model 1: computer as information tool | mathematics | TIMSS 2011 | class means (one level; students aggregated to their mathematics or science teacher's class) | WarpPLS 5.0 factor-based PLS | 183 classes (3398 students) | standardized | 0.12 | 0.20 | 0.65 | 0.02† | 0.04† | 0.50 |
| Zhang & Wang (2020), Model 1: computer as information tool | science | TIMSS 2011 | class means (one level; students aggregated to their mathematics or science teacher's class) | WarpPLS 5.0 factor-based PLS | 363 classes (3989 students) | standardized | 0.12 | 0.09 | 0.68 | 0.01† | 0.02† | 0.48 |
| Zhang & Wang (2020), Model 2: computer as learning tool | mathematics | TIMSS 2011 | class means (one level; students aggregated to their mathematics or science teacher's class) | WarpPLS 5.0 factor-based PLS | 183 classes (3398 students) | standardized | 0.13 | 0.21 | 0.64 | 0.03† | 0.04† | 0.50 |
| Zhang & Wang (2020), Model 2: computer as learning tool | science | TIMSS 2011 | class means (one level; students aggregated to their mathematics or science teacher's class) | WarpPLS 5.0 factor-based PLS | 363 classes (3989 students) | standardized | 0.11 | 0.10 | 0.69 | 0.01† | 0.02† | 0.48 |
| P0 = Phase A (Wang & Zhang, 2026), Model 2: ICT resources | mathematics | US PISA 2012 | school (one level) | SmartPLS 4 PLS-SEM, 5000 bootstrap | 139 | standardized | 0.61 | 0.38 | 0.55 | 0.23† | 0.30† | 0.69 |
| P0 = Phase A (Wang & Zhang, 2026), Model 2: ICT resources | science | US PISA 2012 | school (one level) | SmartPLS 4 PLS-SEM, 5000 bootstrap | 139 | standardized | 0.61 | 0.33 | 0.59 | 0.20 | 0.25 | 0.68 |
| P0 = Phase A (Wang & Zhang, 2026), Model 2: ICT resources | print reading | US PISA 2012 | school (one level) | SmartPLS 4 PLS-SEM, 5000 bootstrap | 139 | standardized | 0.61 | 0.41 | 0.53 | 0.25 | 0.32 | 0.70 |
| Paper 2, SEM3 (two-level SEM, latent school means, no school covariates) | mathematics | US PISA 2012 | students within schools | Mplus MLR, two-level, weighted, 5 PVs | 4,460 students in 139 schools | standardized (computed from SEM3) | 0.12 | 0.35 | 0.24 |  | 0.15 | 0.20 |
| Paper 2, SEM3 (two-level SEM, latent school means, no school covariates) | mathematics | US PISA 2012 | schools (latent means) | Mplus MLR, two-level, weighted, 5 PVs | 4,460 students in 139 schools | standardized (computed from SEM3) | 0.67 | 0.58 | 0.36 |  | 0.52 | 0.74 |
| Paper 2, SEM3 (two-level SEM, latent school means, no school covariates) | mathematics | US PISA 2012 | one level implied (Σ_T = Σ_W + Σ_B) | Mplus MLR, two-level, weighted, 5 PVs | 4,460 students in 139 schools | standardized (computed from SEM3) | 0.22 | 0.40 | 0.29 |  | 0.23 | 0.29 |
| Paper 2, SEM3 (two-level SEM, latent school means, no school covariates) | science | US PISA 2012 | students within schools | Mplus MLR, two-level, weighted, 5 PVs | 4,460 students in 139 schools | standardized (computed from SEM3) | 0.13 | 0.35 | 0.24 |  | 0.16 | 0.20 |
| Paper 2, SEM3 (two-level SEM, latent school means, no school covariates) | science | US PISA 2012 | schools (latent means) | Mplus MLR, two-level, weighted, 5 PVs | 4,460 students in 139 schools | standardized (computed from SEM3) | 0.66 | 0.62 | 0.34 |  | 0.55 | 0.77 |
| Paper 2, SEM3 (two-level SEM, latent school means, no school covariates) | science | US PISA 2012 | one level implied (Σ_T = Σ_W + Σ_B) | Mplus MLR, two-level, weighted, 5 PVs | 4,460 students in 139 schools | standardized (computed from SEM3) | 0.23 | 0.41 | 0.29 |  | 0.24 | 0.30 |
| Paper 2, SEM3 (two-level SEM, latent school means, no school covariates) | print reading | US PISA 2012 | students within schools | Mplus MLR, two-level, weighted, 5 PVs | 4,460 students in 139 schools | standardized (computed from SEM3) | 0.13 | 0.36 | 0.19 |  | 0.19 | 0.18 |
| Paper 2, SEM3 (two-level SEM, latent school means, no school covariates) | print reading | US PISA 2012 | schools (latent means) | Mplus MLR, two-level, weighted, 5 PVs | 4,460 students in 139 schools | standardized (computed from SEM3) | 0.67 | 0.73 | 0.28 |  | 0.64 | 0.88 |
| Paper 2, SEM3 (two-level SEM, latent school means, no school covariates) | print reading | US PISA 2012 | one level implied (Σ_T = Σ_W + Σ_B) | Mplus MLR, two-level, weighted, 5 PVs | 4,460 students in 139 schools | standardized (computed from SEM3) | 0.23 | 0.43 | 0.26 |  | 0.27 | 0.30 |
| Paper 2, SEM3 (two-level SEM, latent school means, no school covariates) | digital reading | US PISA 2012 | students within schools | Mplus MLR, two-level, weighted, 5 PVs | 4,460 students in 139 schools | standardized (computed from SEM3) | 0.13 | 0.33 | 0.19 |  | 0.18 | 0.16 |
| Paper 2, SEM3 (two-level SEM, latent school means, no school covariates) | digital reading | US PISA 2012 | schools (latent means) | Mplus MLR, two-level, weighted, 5 PVs | 4,460 students in 139 schools | standardized (computed from SEM3) | 0.67 | 0.82 | 0.10 |  | 0.85 | 0.79 |
| Paper 2, SEM3 (two-level SEM, latent school means, no school covariates) | digital reading | US PISA 2012 | one level implied (Σ_T = Σ_W + Σ_B) | Mplus MLR, two-level, weighted, 5 PVs | 4,460 students in 139 schools | standardized (computed from SEM3) | 0.23 | 0.42 | 0.25 |  | 0.28 | 0.29 |

*Notes.* Bridge 1 = Zhang & Wang (2020), TIMSS 2011, US eighth grade; student data aggregated to the teacher's class (their p. 6; WarpPLS is one-level), so the unit is the class mean, and the teacher's reports (content coverage as OTL; in-class computer use) are class-level variables (checked against the PDF and with the author); two models (their Model 1: computer as information tool; their Model 2: computer as learning tool); paths from their Figure 2 (p. 11); significance only, no SEs. It is a different study (TIMSS), so it is read for the triangle only (the signs and relative sizes of a, b and c′); its level and sample are not compared with PISA. Bridge 2 = P0 (Phase A; Wang & Zhang, 2026), US PISA 2012, its Model 2 (ICT resources), school means of the same 139 schools: the like-for-like comparison. Share via OTL = indirect / (indirect + c′). All paths in this table are standardized; Paper 2's are computed from SEM3 per level (points: the table below). † = indirect computed as a·b (the source reports none). P0 analysed school means, and its a (0.61) and R² of Y (0.68–0.70) match Paper 2's between-school level (a 0.66–0.67; R² 0.74–0.88), not the one-level implied triangle (a 0.22–0.23; R² 0.29–0.30). P0's share (0.25–0.32) is lower than Paper 2's between-school share (0.52–0.64 with latent means, SEM3; 0.43–0.51 with observed means, PM2) because its b is smaller (0.33–0.41 vs 0.58–0.73) and its c′ larger (0.53–0.59 vs 0.28–0.36), not because it sits at one level; that its share is close to the one-level implied shares (0.23–0.28) is a coincidence. P0 also differs in estimator (PLS on composites): school means of 139 schools, weighted by the student weights, but the school-level model unweighted (no school weights). Schmidt et al. (2015), an earlier two-level estimate, are described in the paper's section 1.2 and their US shares compared in supplement S12 (decision 9). Values and their files: `paper2/results/p2_bridge_sources.csv`.

### Paper 2, all outcomes (SEM3, Σ_T = Σ_W + Σ_B)

| Outcome | Share via OTL: within / between / one level | Indirect (points): within / between / one level | R² of Y, one level | ICC SES |
|---|---|---|---|---|
| digital reading | 0.18 / 0.85 / 0.28 | 3.6 / 77.1 / 9.6 | 0.29 | 0.20 |
| print reading | 0.19 / 0.64 / 0.27 | 4.3 / 52.3 / 9.2 | 0.30 | 0.20 |
| mathematics | 0.15 / 0.52 / 0.23 | 3.9 / 36.7 / 8.0 | 0.29 | 0.20 |
| science | 0.16 / 0.55 / 0.24 | 4.3 / 41.0 / 8.8 | 0.30 | 0.20 |
| computer-based mathematics | 0.16 / 0.53 / 0.24 | 3.3 / 40.6 / 7.3 | 0.25 | 0.20 |
| problem solving | 0.17 / 0.39 / 0.23 | 3.3 / 29.2 / 7.1 | 0.20 | 0.20 |

*Notes.* The one-level triangle is implied by the bare two-level SEM, SEM3 (decision 4; `paper2/methods_math.md` section 2), for comparison with one-level studies.
