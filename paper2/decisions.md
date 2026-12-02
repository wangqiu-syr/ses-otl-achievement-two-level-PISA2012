# Paper 2: decision procedures

Paper 2 is exploratory and never preregistered. Its plan (committed at `ae693a4` in the authors' private working repository; available from the authors on request; its SHA-256 is in the repository's PROVENANCE.md) is a starting point. Each later choice was made by the authors at a stated point in the analysis, with a stated reason. The authors call these **decision procedures** (2026-11-25). Each entry gives what was known when it was decided, so a reader can judge it. The table lists all of them (S and 1–16; the same as Supplement S2); the sections below give the full procedures for decisions 7, 8, 9 and 16, and Supplement S12, S16 and S17 report decisions 9–16. The original working log, under an older numbering that Supplement S2 maps, is available from the authors on request. The paper's Methods report these decisions as procedures, and the 16 gate-D gaps as they are.

**Names.** Rows 1–9 and the sections below use the code names of the scripts: M1 = PM1, M3 = PM2, M3B = PM3, M2 = SEM2, M2B = SEM3 (Supplement S11); rows 10–15 use the paper's labels. Phase B and B2 are Paper 1, the earlier two-level analysis (Wang & Zhang, 2026a), and its model; P0 is the school-means estimate (Wang & Zhang, 2026b). The outcome is on the Mplus scale, Y = PV/10 (decision 2).

| No. | Date | Decided after seeing | Decision | Why | Alternatives considered |
|---|---|---|---|---|---|
| S | 2026-11-24 | Phase B (Mplus), P0 (SmartPLS); a cloud pilot of lavaan and brms on simulated data | **R drives Mplus** (MplusAutomation) | only Mplus combines two-level weights, FIML, latent school means and MODEL CONSTRAINT; R makes the 90–150 runs reproducible | lavaan (no two-level weights with FIML), brms (no latent means), blavaan, Stata `gsem`, MLwiN, WeMix |
| 1 | 2026-11-24 | the plan only (no run) | add M3 (observed-mean random intercept) and dpm; P0 as the one-level comparison | M2 vs M3 isolates the centering effect; the story is about shares | add M3 only after M2 (post hoc) |
| 2 | 2026-11-24 | the plan only | scale wording: the outcome in Mplus is Y = PV/10 (the Mplus scale), so effects on Y × 10 = points | the `.dat` file stores PV/100 and the inputs define Y as 10 times that value | none |
| 3 | 2026-11-25 | run 1: gate D failed 16/126, all in retried PVs; largest absolute gap 0.040 in Mplus units, which was 0.05 of that estimate's SE | gate tolerance: an absolute gap of 0.05 in Mplus units in retried PVs only; 0.001 elsewhere | the labels' neutrality is exact in every PV without a retry; the retried runs stop at slightly different points of a flat likelihood | refit B2 (Phase B files are read-only here); keep failing |
| 4 | 2026-11-25 | P0 used no school covariates | bare models M2B, M3B; the one-level triangle implied by M2B | a like-for-like bridge to P0 | a one-level Mplus model (TYPE = COMPLEX) on the same data: new runs and a total weight built from W1RAW × W2RAW; the implied triangle needs no new run |
| 5 | 2026-11-25 | run 1 | R² per level (STANDARDIZED) and the Rights & Sterba shares of total variance | explained variance at each level, comparable with P0's R² | R² per level only (different denominators) |
| 6 | 2026-11-25 | run 1 | omitted-confounder sensitivity: RV (Cinelli & Hazlett), ITCV (Frank), % bias | a quantitative safeguard for the between-school paths | a limitation only |
| 7 | 2026-11-25 | run 2: a delta-method CI for pm_b above 1 (M2B, digital reading: 0.54 to 1.155) | **Monte Carlo inference** for ratios, R², their differences and ICCs (below) | see below | delta method; cluster bootstrap; PISA replicate weights; capping; ICC > 0 test |
| 8 | 2026-11-25 | the fit indices of the 150 runs, read for the first time while outlining the paper: M2 PV1 maths χ² 62.3 (df 8), CFI .919, TLI .747, SRMR_B .201; M3 χ² 9.6 (df 4), CFI .991 | **M2: free the covariances of the school covariates with latent school SES** (`SESR ON ICTR TCSH DISC COGA;`), rerun M2; report fit indices for all models | in M2 the four complete covariates were x's of `Y ON` only, so their covariances with the latent between parts of SESR and OTLR were fixed at 0 (the 8 df); M3 has them free. M2 and M3 then differed in two things, not only centering. The fix makes them differ in centering only (expected df 4, as M3) | drop M2 and use M3 (leaves RQ3 without a latent-mean model); `WITH` statements (same model, needs the covariates brought into the model); also regress OTLR on the covariates (saturates M2 but not M3, breaking the symmetry) |
| 9 | 2026-11-25 | Schmidt et al. (2015), checked against the PDF: for US mathematics their shares via OTL are 0.47 within and 0.38 between schools (formal-mathematics index, ESCS; Σ_W and Σ_B), against Paper 2's 0.15 and 0.39–0.52 | **Re-run the mathematics triangle with their OTL index** (and with EXPUREM), in PM1, SEM2 and SEM3; their SES (ESCS) in SEM3; report whatever it shows | the OTL measure is the most likely source of the difference; the within-school share barely moves with ESCS or EXPUREM in Phase B's runs (S1, S4), so only a two-level run can show whether the measure matters between schools | discuss the difference only (a guess); rerun all six outcomes (their study is mathematics only) |
| 10 | 2026-11-27 | all results; the first author's question whether the imputed PVs of the students without a computer-based test drive the computer-based results | **refit PM1 to the 2,270 computer-test takers** in computer-based mathematics and problem solving (digital reading had such a run in the earlier analysis) | a direct check of the imputation, in the two domains with unusual results | none |
| 11 | 2026-11-28 | all results; a reviewer's report: the sensitivity checks of S5 cover the within-school layer only | **between-school sensitivity**: PM1 and SEM2 with ESCS, complete cases and school weights only; mathematics and digital reading (S16) | the conclusions rest on the between-school layer | all six outcomes (not needed for a check) |
| 12 | 2026-11-28 | the same report: measurement error in student OTL (the phantom effect) is the main threat to the contrast | **SEM2 with the within-school error variance of OTL fixed** at reliabilities .89, .80, .70, .60, .50; four focus domains (S16) | shows how unreliable OTL would have to be to remove ΔIE or ΔPM | a doubly latent model on the 13 items (a larger project) |
| 13 | 2026-11-28 | the same report: with 139 schools the robust SEs may be too small | **replicate-weight check**: the one-level triangle with PISA's 80 replicate weights against cluster-robust SEs (S16) | the only design-based SEs Mplus allows | a delete-a-school jackknife (about 700 runs per model pair), only if this check showed a gap |
| 14 | 2026-11-28 | the same report | from the stored SEM3 runs, no new run: the share of OTL variance explained by SES at each level, and the latent school-level correlations (S16) | direct support for "more strongly between schools"; the overlap of the school-level variables | none |
| 15 | 2026-11-28 | the same report: correct measurement error in student OTL with a doubly latent model | **OTL as a factor of its 13 items at both levels**, with an overclaiming factor of the 3 fictitious concepts at both levels; six outcomes (S17) | corrects measurement error in student OTL directly | items as ordinal (numerical integration over four factors; impractical) |

Decision 16 is in its own section below.

## Decision 7: Monte Carlo inference, and why not the alternatives

### The problem
pm = a·b / (a·b + c′), the R² values, the Rights & Sterba shares and the ICCs are non-linear, bounded functions of the model parameters. Mplus's delta-method SE assumes the function is roughly linear and normal near the estimate. For a ratio whose denominator (the total effect) is imprecise, that fails: the CI is symmetric and can leave the possible range (pm_b above 1 in M2B, digital reading). The same applies to R² and ICCs near 0 or 1. The authors also asked how to test R²_B against R²_W and the ICCs.

### Alternatives compared
| Method | What it would take here | Why it was set aside, or chosen |
|---|---|---|
| Delta method (Mplus's SE) | nothing new | symmetric, normal CIs for bounded ratios; it already gave an impossible CI |
| Capping the delta CI at 0 and 1 | nothing new | hides the problem; the CI is still wrong inside the bounds |
| Cluster bootstrap of schools, run from R | about 1,000 Mplus refits per outcome × PV × model (tens of thousands); Mplus has no BOOTSTRAP for TWOLEVEL | costly, and the resampling ignores PISA's stratified design and weights |
| PISA's BRR replicate weights (Fay, 80 replicates) | rebuild the data with W_FSTR1–80, then 80 refits per cell | the design-correct standard, but a new data build and many runs; a future check |
| A test of ICC > 0 | an LRT on the boundary (a mixed χ²) | uninformative: ICC_Y ≈ 0.41 with 139 schools is certain to be > 0. The size of the ICC, with a CI, is what matters |
| A test of R²_B − R²_W | a CI for the difference | possible, but the two R² have different denominators. Reported, with f2 − f1 (same denominator: total variance) as the meaningful comparison |
| **Monte Carlo CI** (MacKinnon, Lockwood & Williams, 2004; Preacher & Selig, 2012) | one rerun with TECH3 (seconds per run); draws in R | **chosen:** it uses the model's own sandwich (MLR) covariance, so the weights and clustering are respected; it respects the shape and bounds of each function; it is cheap; and the same draws serve pm, R², f1, f2, their differences and the ICCs |

### The procedure
1. **Output.** Mplus prints TECH3, the estimated (MLR) covariance matrix of the free parameters, for every model of a cell. The model itself is unchanged, so estimates and gate D must come out identical. The test that compares M1 with Paper 1's template allows for the added OUTPUT line.
2. **Draws.** For each model, outcome and PV, take 10,000 draws θ* ~ N(θ̂, ACOV_TECH3). For each draw, compute:
   - pm_w, pm_b and dpm (all models);
   - in M2B, where every variance is a parameter: R²_W, R²_B, R²_B − R²_W, f1, f2, f2 − f1, and ICC_SES, ICC_OTL and ICC_Y (Supplement S13).
3. **Pooling over the 5 PVs:** stack equal numbers of draws from each PV (an approximation to the multiple-imputation posterior; Zhou & Reiter, 2010, *The American Statistician*, 64(2), 159–163). The point estimate is the mean of the five per-PV estimates. The 95% CI is the 2.5th and 97.5th percentiles of the stacked draws, which stay inside the range the function can take.
4. **Check (built in):** per PV, the mean of the MC draws for ind_b must be within **0.1 SE** of Mplus's IND_B estimate, and the MC SD must be within 10% of Mplus's delta-method SE of IND_B (ind is nearly linear, so the two methods should agree there). If not, stop and report.
   - **Why 0.1 SE** (set at the first run and approved by the authors on 2026-11-25; the plan gave no number). Two sources make the MC mean differ from IND_B = âb̂:
     - *Monte Carlo error:* with R = 10,000 draws, the SE of the MC mean is SD/√R ≈ SE/100 = 0.01 SE (Koehler, Brown & Haneuse, 2009, *The American Statistician*, 63(2), 155–162).
     - *Product bias:* for normal draws, E[a*b*] = âb̂ + Cov(â, b̂), so the gap is Cov(â, b̂)/SE(ind), small when a and b are nearly uncorrelated (MacKinnon, Lockwood & Williams, 2004; Preacher & Selig, 2012, *Communication Methods and Measures*, 6(2), 77–98).
   - So 0.1 SE allows about 10 MC SEs plus a small covariance term; a larger gap means the wrong rows of TECH3 were drawn. Observed: at most 0.054 SE; SD ratio 0.989–1.026 (`paper2/results/p2_mc_check.csv`, 150 runs).
5. **Reporting:** MC CIs for the shares, R², f and ICC; the delta-method CIs stay for a, b, c′, ind, tot and dind. pm > 1 inside a CI is possible only if c′ < 0 in some draws (inconsistent mediation), and is then reported as such.

Output: `paper2/results/p2_mc.csv`.

**Recorded for later (2026-11-25), and what happened:** replicate weights were later used as a design-based check of the one-level triangle (decision 13, Supplement S16); item-level measurement models were later fitted (decisions 15–16, Supplement S17). Still for later, not in Paper 2: MAIHDA strata for school resources; a simulation study.

## Decision 8: the M2 covariate restriction (2026-11-25, approved by the authors)

- **Found:** while outlining the paper, the fit indices were read for the first time. The plan's checks were convergence (E1) and agreement with Phase B (gate D, M1 only); fit was never extracted. That was a gap in the checks, and the paper says so.
- **Cause:** in `p2_01_write_inputs.R`, M2's %BETWEEN% has `Y ON ICTR PRIV TCSH DISC COGA` and, because PRIV has missing values at level 2, `PRIV ON SESR OTLR ICTR TCSH DISC COGA`. ICTR, TCSH, DISC and COGA are therefore x's whose covariances with the latent between parts of SESR and OTLR are fixed at 0 (8 df). In M3, SESB is an observed x, so those covariances are free (4 df: OTLB is not regressed on the covariates).
- **Fix:** in M2 (not M2B), add `SESR ON ICTR TCSH DISC COGA;` (the complete covariates; PRIV keeps its own line). Expected df 4, as M3. The labelled paths and MODEL CONSTRAINT are unchanged. M1, M3, M2B and M3B are unaffected (M2B/M3B have no covariates and are saturated).
- **Rerun:** the 30 M2 runs with TECH3; then pooling, the Monte Carlo, the sensitivity values and the displays for M2. Fit indices (χ², df, scaling, CFI, TLI, RMSEA, SRMR within/between, log-likelihood, AIC, BIC) are extracted for all 150 runs.
- **Reading rule:** the plan's rule (dind > 0 in M1 and M2) is re-read with the corrected M2 and reported both ways (old and new M2).

## Decision 9: Schmidt et al.'s OTL index (2026-11-25, approved by the authors)

- **Seen first:** Schmidt et al. (2015, Tables A2–A3), US mathematics: share via OTL 0.47 within, 0.38 between (indirect 11 vs 25 points). Paper 2: 0.15 within, 0.39–0.52 between. Exploratory, chosen after both results were known; reported whatever it shows.
- **Runs (mathematics, 5 PVs each):** (A) OTL = their formal-mathematics index, SES composite: PM1, SEM2, SEM3 (15 runs); (B) the same index with ESCS, SEM3 (5 runs; closest to their design: latent decomposition, no covariates); (C) OTL = EXPUREM, SES composite: PM1, SEM2, SEM3 (15 runs). 35 runs; same weights, FIML, pooling, Monte Carlo and fit extraction as the 150.
- **Their index** (p. 373, quoting OECD 2014, pp. 172–173): mean familiarity (0–4) with exponential functions, quadratic functions, linear equations (algebra) and with vectors, polygons, congruent figures, cosines (geometry), plus the formal-mathematics frequency item dichotomized (frequently/sometimes/rarely = 1, never = 0); the three are combined into a 0–3 index. Use the database variable if PISA 2012 has it; otherwise build it from the items, and record which.
- **Reading:** compare pm_W, pm_B, dind, dpm with FAMCONC's; if the within-school share rises toward 0.47 or dpm turns negative, the measure explains the difference.
- **Outcome (2026-11-25; Supplement S12):** with their index the within-school share rises 0.15 → 0.33–0.35 (either SES measure); dpm falls to about 0 (CIs include 0); dind stays > 0; the SEM3 one-level share is 0.36 (theirs 0.37). EXPUREM behaves like FAMCONC within schools. The OTL measure explains most of the difference. Cell C SEM3 (EXPUREM, ICC 0.04) failed the Monte Carlo check: reported in the supplement with delta CIs and a flag (the authors' decision).
- **Amendment (the authors, 2026-11-25):** Schmidt et al. averaged the three parts (p. 373); the first build summed 0–1 parts. Cells A and B were re-run with the average. The frequency item was checked on 2026-11-27: ST74Q01 is the lessons item of "OTL – Procedural Task" (OECD, 2014, p. 57), as Supplement S12.1 reports.
- **Rerun with the average (`c244dba`, 2026-11-25):** the first build's sum put the 1.3% with frequency = 0 about two SDs below the rest; with the average: within-school share 0.36–0.38, between 0.35–0.59, dpm −0.03 to 0.23 (all CIs include 0), dind 13–29 points with the CI above 0 only in SEM3, one-level share 0.38–0.39 (theirs 0.37). These replace the first build's numbers in the paper.

## Decision 16: where the within-school jump of the doubly latent model comes from (2026-11-28, the authors' choice, written before any run)

**Known when decided.** The doubly latent model (decision 15) converged in all 30 runs but failed the decision-7 Monte Carlo check in 26. The school-level overclaiming factor is nearly empty (foil ICCs .02–.05), which leaves the school-level paths unidentified. Within schools its proportion mediated was 0.40–0.57, against 0.15–0.19 with FAMCONC. The omega of the 13-item factor is .89 within schools, so measurement error alone should move the proportion little. Schmidt et al.'s uncorrected index raised the within-school proportion to 0.36–0.38 (S12). Decision 15 stays in the record as a failed run and is reported in the supplement.

**Grid.** All cells have SEM2's structure: latent school means, the same school covariates and the same weights. Four focus domains × 5 PVs.

| Cell | OTL | Measurement error | Overclaiming | Runs |
|---|---|---|---|---|
| C1 | FAMCONC (PISA's index) | not corrected | PISA's correction | none: the reported SEM2 |
| C2 | the mean of the 13 real items | not corrected | none | 20 |
| C3 | a factor of the 13 real items at both levels, loadings equal across levels | corrected | none | 20 |
| C4 | as C3, plus an overclaiming factor of the 3 foils at the student level only (the foils are within-level variables) | corrected | estimated, within schools | 20 |
| C5 | a factor of Schmidt et al.'s 7 topics (ST62Q01, Q03, Q06, Q07, Q12, Q15, Q16) at both levels | corrected | none | 20 |

**What each comparison would mean (stated before the runs).**
- **C3 − C2 (correcting measurement error).** With omega .89 this should be small: |ΔPM_W| < .05. A larger change would be a surprise and would be reported as one.
- **C2 − C1 (dropping PISA's overclaiming correction).** This is expected to raise PM_W, as Schmidt et al.'s index did. If it does, it supports the Discussion's reading that uncorrected familiarity carries self-concept and overclaiming.
- **C4 − C3 (handling overclaiming with an estimated factor rather than PISA's fixed subtraction).** This shows whether the 0.45 of decision 15 comes from this step.
- **C5 − C3 (the 7 topics against the 13 concepts).** This is an item-set effect.
- **Reading rule.** The jump of decision 15 is attributed to the comparisons whose ΔPM_W is .05 or more. ΔPM (between minus within) is reported for every cell.

**Rules carried over.**
- E1 convergence with one retry (S8).
- The Heywood rule of decision 15: a negative between-level residual variance is fixed at 0 in all runs of that cell, and the number fixed is reported.
- The decision-7 Monte Carlo check per run. A cell with any failed run is reported with delta-method CIs and flagged, as EXPUREM in S12, and is not interpreted at the school level.

**Reporting.**
- Every cell, failed or not, goes in the supplement.
- PM1 and SEM2 with FAMCONC remain the main-text estimates.
- The decomposition qualifies the Discussion of the OTL measure and is not a new headline.
- The phantom-effect answer remains E3 (decision 12).
- Results: Supplement S17.
