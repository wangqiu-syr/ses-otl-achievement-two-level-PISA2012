# Provenance, timeline and verification

This file keeps the audit trail of the repository: where its history lives, when the plan and the decisions were made, how the files from Paper 1 were checked, and what was verified before release. The [README](README.md) explains what the code does and how to run it.

## Why the history starts fresh

This public repository starts from a fresh commit history. The full development history stays in the authors' private working repository, because that repository also holds the code and materials of Paper 1 (Wang & Zhang, 2026a; its own public repository is https://github.com/wangqiu-syr/ses-x-ict-otl-achievement-multilevel-PISA2012). The commit hashes below belong to the private repository, so they cannot be looked up here. The working history can be shown to reviewers or editors on request.

## Timeline

The dates in Supplement S2 come from the commits of the private working repository.

- **2026-11-24:** the analysis plan (`paper2/plan.md`) was frozen at commit `ae693a4` (21:48 UTC), before any Paper 2 model was run. Decisions S, 1 and 2 were made with the plan.
- **2026-11-25 to 2026-11-28:** decisions 3–16 were made after seeing results: during the main runs (3–9), after the first author's question (10) and after the internal review (11–16). These include the Monte Carlo intervals (7), the alternative OTL index (9) and the sensitivity checks (6, 11–14). Decision 16 was written down before any of its runs.
- **2026-11-28:** all 568 Mplus runs refitted from scratch (see *Verification*).
- **2026-11-29:** the clean-copy check on the files of this repository (see *Verification*).

The plan does not make this a preregistered study: it was written after the results of Paper 1 were known. The analyses are exploratory. Supplement S2 dates every decision, and [`paper2/decisions.md`](paper2/decisions.md) gives the full procedures for decisions 7–9 and 16.

## The frozen plan

| | |
|---|---|
| File | `paper2/plan.md` in the private working repository |
| Commit | `ae693a4`, 2026-11-24 21:48 UTC |
| Size | 9,460 bytes, LF line endings |
| SHA-256 | `acf5d3150e9cce9c5d872c72151f1005af6a7881dabce31f4e2adf22f445fd1e` |

The plan is available from the authors on request; anyone given the file can check it against this hash.

## Files from Paper 1

The files listed in the README under *Files from Paper 1* are copied unchanged from Paper 1's repository, release v1.0.1 (commit `cf9f40e`; archived as that version at https://doi.org/10.5281/zenodo.24665539). Every copied file was checked to be identical to that release by git blob hash on 2026-11-29. They keep their original paths, so the scripts run as they are.

## Verification before release

The pipeline was checked from a clean copy of the repository plus the PISA file.

- **Exact output match (2026-11-29, on the files of this repository).** `b01_main()` and `p2_run_all()` rebuilt the four analysis files byte for byte. All 41 CSV files in `paper2/results/` (34 at the top level and 7 in `displays/`), its README and the figures were byte-identical to the committed ones. The other two of its 44 files, the text reports `p2_gate.md` and `displays/displays.md`, differ only in their "run on" date. (A first check on 2026-11-28 compared the 33 CSV files the folder held then, with the same result; the figures then differed only in line endings.)
- **Model refitting (2026-11-28, on the working repository).** All 568 Mplus runs were refitted from scratch. Every estimate, standard error and log-likelihood matched the committed outputs: 548 runs directly, and the 20 archived runs of decision 9 with their own data (see the README, *Instructions*). On the refitted outputs, 40 of the 42 files the results folder held then were byte-identical; `p2_gate.md` and `displays/displays.md` differ only in their "run on" date. Runs that needed the retry rule are listed in `paper2/results/p2_convergence.csv` and the other convergence files.
- **Test suite.** All 44 tests passed. Without the analysis files in `data/derived/`, 43 tests run and pass (one test checks that those files exist).

## What is kept private

- **The authors' working notes:**
  - the plan (`paper2/plan.md`);
  - the original decision log (`paper2/deviations.md`, under an older numbering, which Supplement S2 maps);
  - the notes on the formulas (`methods_math.md`), the choice of software (`software.md`) and the covariates (`covariates.md`);
  - the simulation pilot of Supplement S1 (`paper2/sim_pilot/`).

  Some code comments and result notes name these files. Every decision they record is in Supplement S2 and `paper2/decisions.md`. The notes themselves are available from the authors on request.
- **The internal review rounds.** The decisions that came out of them are public in Supplement S2 and S16–S17.

## Reference

Wang, Q., & Zhang, Y. (2026a). *Do school ICT resources bend the within-school socioeconomic gradient? A two-level test with US PISA 2012* [Preprint submitted to EdArXiv]. Code, Mplus files and report: Zenodo. https://doi.org/10.5281/zenodo.24665331
