# Paper 2, Supplement S15.1: the reliability of an observed school mean, lambda = n ICC / (1 + (n - 1) ICC)
# (Raudenbush & Bryk, 2002, ch. 3; Ludtke et al., 2008). Table S15.1 was filled by hand; this script recomputes it.
#   n per school: counted from the analysis files (students with a value, averaged over the 139 schools);
#   ICC: from the committed results, SEM3 (M2B) in mathematics for SES, OTL (FAMCONC) and the PV (p2_04_mc.R,
#        p2_mc.csv), SEM3 of decision 9's cell C for EXPUREM (p2_08_d9.R, p2_d9_bridge.csv), and the one-way ANOVA ICC
#        of Schmidt et al.'s index for FMO (p2_08_d9.R, p2_d9_index.csv).
# The table printed n as "about" a whole number and the ICC to 2 decimals, and computed lambda from those printed values.
# The check: n and ICC round to the printed values, and lambda from the printed n and ICC equals the printed lambda.
# lambda from the unrounded n and ICC is written next to it (lambda, lambda_diff); it differs from the table by at most
# 0.02 (EXPUREM), because the table used the rounded ICCs.
# Needs data/derived/mplus/b_res_fiml.dat and the decision 9 files p2_d9_A.dat and p2_d9_C.dat (p2_d9_data()).
# Output: paper2/results/p2_reliability.csv.  In R (repo root):  source("paper2/R/p2_14_reliability.R"); p2_reliability()

p2_lambda <- function(n, icc) n * icc / (1 + (n - 1) * icc)

p2_reliability <- function(path = file.path("paper2", "results", "p2_reliability.csv")) {
  dir <- file.path("data", "derived", "mplus")
  files <- c(main = "b_res_fiml.dat", fmo = "p2_d9_A.dat", exp = "p2_d9_C.dat")
  miss <- files[!file.exists(file.path(dir, files))]
  if (length(miss)) stop("S15.1: missing ", paste(miss, collapse = ", "), " in ", dir,
                         ". Run b01_main() and then p2_d9_data() (paper2/R/p2_08_d9.R) first.")
  nm <- utils::read.csv(file.path("results", "b", "b_01_variables.csv"))$name
  rd <- function(f) { d <- utils::read.table(file.path(dir, f), na.strings = "-999"); names(d) <- nm; d }
  main <- rd(files[["main"]]); fmo <- rd(files[["fmo"]]); exp <- rd(files[["exp"]])
  per_school <- function(d, v) { k <- tapply(!is.na(d[[v]]), d$SCHID, sum); c(mean(k), min(k), max(k), sum(k), length(k)) }
  # decision 9 writes each measure into the OTL columns (p2_d9_data): OTLR is FMO in cell A and EXPUREM in cell C
  cnt <- rbind(ses = per_school(main, "SESR"), otl = per_school(main, "OTLR"), otl_min = c(10, NA, NA, NA, NA),
               mat = per_school(main, "MAT1"), exp = per_school(exp, "OTLR"), fmo = per_school(fmo, "OTLR"))

  res <- file.path("paper2", "results")
  mc <- utils::read.csv(file.path(res, "p2_mc.csv")); mc <- mc[mc$model == "m2b" & mc$outcome == "MAT", ]
  icc_mc <- function(q) mc$est[mc$quantity == q]
  br <- utils::read.csv(file.path(res, "p2_d9_bridge.csv")); br <- br[br$cell == "C" & br$level == "between", ]
  ix <- utils::read.csv(file.path(res, "p2_d9_index.csv"))
  icc <- c(ses = icc_mc("icc_ses"), otl = icc_mc("icc_otl"), otl_min = icc_mc("icc_otl"), mat = icc_mc("icc_y"),
           exp = br$icc_otl, fmo = ix$icc_anova[ix$measure == "FMO"])
  if (length(icc) != 6 || anyNA(icc)) stop("S15.1: an ICC is missing from the committed results.")

  out <- data.frame(
    variable = c("SES", "OTL (FAMCONC)", "OTL, the inclusion minimum", "Mathematics (PV)",
                 "EXPUREM (OTL check measure, S12)", "Schmidt et al.'s index, as reconstructed (FMO, S12)"),
    n_mean = cnt[, 1], n_min = cnt[, 2], n_max = cnt[, 3], students = cnt[, 4], schools = cnt[, 5],
    icc = icc,
    icc_source = c(rep("p2_mc.csv: SEM3 (m2b), MAT, model-based", 4), "p2_d9_bridge.csv: SEM3, cell C, model-based",
                   "p2_d9_index.csv: one-way ANOVA ICC"),
    lambda = p2_lambda(cnt[, 1], icc),
    n_s15 = c(32, 21, 10, 32, 21, 21), icc_s15 = c(0.20, 0.17, 0.17, 0.22, 0.04, 0.12),
    lambda_s15 = c(0.89, 0.81, 0.67, 0.90, 0.47, 0.74), row.names = NULL)
  out$lambda_from_s15 <- p2_lambda(out$n_s15, out$icc_s15)
  out$lambda_diff <- out$lambda - out$lambda_s15
  out$check_n <- round(out$n_mean) == out$n_s15
  out$check_icc <- abs(round(out$icc, 2) - out$icc_s15) < 1e-9
  out$check_lambda <- abs(round(out$lambda_from_s15, 2) - out$lambda_s15) < 1e-9
  out$pass <- out$check_n & out$check_icc & out$check_lambda
  if (cnt["otl", 2] < 10) stop("S15.1: a school has fewer than 10 OTL respondents (the inclusion minimum).")

  num <- vapply(out, is.numeric, TRUE); num[c("n_min", "n_max", "students", "schools", "n_s15")] <- FALSE
  out[num] <- lapply(out[num], round, 4)
  utils::write.csv(out, path, row.names = FALSE)
  message(sprintf("S15.1: %d of %d rows reproduce the table to 2 decimals; lambda from unrounded n and ICC differs by at most %.3f.",
                  sum(out$pass), nrow(out), max(abs(out$lambda_diff))))
  if (!all(out$pass)) stop("S15.1 not reproduced: ", paste(out$variable[!out$pass], collapse = "; "))
  invisible(out)
}
