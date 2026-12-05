# Paper 2: every step in order, from the analysis files to the tables, figures and checks.
# Exploratory; never preregistered. Decisions and their dates: supplement S2 and paper2/decisions.md.
#
# Before: put the PISA 2012 US .sav at data/raw/pisa2012/user_sav/US_PISA_2012_STSCH.sav and build the
# analysis files once:  source("R/b_01_prepare_pisa2012.R"); b01_main()
# Then, in R with the repository root as the working directory:
#   source("paper2/run_all.R"); p2_run_all()
# Runs whose output exists and is newer than its input are not refitted (the committed outputs are reused);
# p2_run_all(rerun = TRUE) refits the 150 main runs as well. To refit all 568 runs, run Mplus on every .inp under
# paper2/mplus/ first (the 20 archived runs in d9_*_sum/ need the data of decision 9's first version, built by
# p2_d9_sum_data(); see the README's Instructions).

p2_run_all <- function(rerun = FALSE, figures = TRUE) {
  step <- function(msg, expr) { message("\n== ", msg); force(expr) }
  step("1-3  main runs (150), convergence, gate D, pooling, R², sensitivity",
       { source("paper2/R/p2_01_write_inputs.R"); p2_main(rerun = rerun) })
  step("4    Monte Carlo CIs (decision 7)", { source("paper2/R/p2_04_mc.R"); p2_mc_main() })
  step("6    fit indices (decision 8)", { source("paper2/R/p2_06_fit.R"); p2_fit() })
  step("8    Schmidt et al.'s index and EXPUREM (decision 9)", { source("paper2/R/p2_08_d9.R"); p2_d9_main() })
  step("8b   computer-test takers (decision 10)", { source("paper2/R/p2_13_s7cba.R"); p2_s7cba() })
  step("8c   reliability of the observed school means (Supplement S15.1)", { source("paper2/R/p2_14_reliability.R"); p2_reliability() })
  step("9    checks after review: E2, E3, E5, E6 (decisions 11, 12, 14)", { source("paper2/R/p2_09_review_checks.R"); p2e_main() })
  step("9    replicate-weight check E4 (decision 13)", p2e_e4())
  step("10   doubly latent model (decision 15; reported as failed)",
       { source("paper2/R/p2_10_doubly_latent.R"); tryCatch(p2dl_main(), error = function(e) message("Decision 15 stops by its decision-7 check, as reported in S17: ", conditionMessage(e))) })
  step("11   OTL as a factor of its items (decision 16)", { source("paper2/R/p2_11_dl_decomposition.R"); p2d16_main() })
  step("5    tables and Figure 5", { source("paper2/R/p2_05_displays.R"); p2_displays() })
  if (figures) step("7    model diagrams and flow figures", { source("paper2/R/p2_07_figures.R"); p2_figures(); source("paper2/R/p2_12_fig_models.R"); p2_fig_models() })
  step("tests", source("paper2/tests/test_p2.R"))
  message("\nDone. Results: paper2/results/; figures: paper2/figures/.")
  invisible(TRUE)
}
