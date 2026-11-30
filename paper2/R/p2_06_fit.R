# Paper 2, step 6: model fit for all 150 final runs (and the pre-decision-8 M2 runs in paper2/mplus/m2_old/).
# Decision 8 (paper2/decisions.md): fit was never extracted before; it is now reported for every model.
# Exploratory; never preregistered.
#
# In RStudio (project = the repo folder), in the Console:
#   source("paper2/R/p2_06_fit.R"); p2_fit()
# Writes paper2/results/p2_fit.csv (one row per run) and p2_fit_summary.csv (model x outcome: median, min, max
# over the 5 PVs). NA where Mplus prints nothing: M1 (TYPE = TWOLEVEL RANDOM) prints only LL/AIC/BIC;
# saturated models (M2B, M3B: df 0) print chi-square 0 and CFI/TLI 1, which are kept but carry no information.

if (!exists("P2")) source(file.path("paper2", "R", "p2_01_write_inputs.R"))

P2FIT <- c(npar = "Parameters", ll = "LL", ll_scale = "LLCorrectionFactor", aic = "AIC", bic = "BIC",
           abic = "aBIC", chisq = "ChiSqM_Value", df = "ChiSqM_DF", p = "ChiSqM_PValue",
           chisq_scale = "ChiSqM_ScalingCorrection", rmsea = "RMSEA_Estimate", cfi = "CFI", tli = "TLI",
           srmr_w = "SRMR.Within", srmr_b = "SRMR.Between")

# One run's fit: the summaries MplusAutomation reads from the final .out (after retries).
p2_fit_one <- function(out) {
  s <- MplusAutomation::readModels(out, what = "summaries", quiet = TRUE)$summaries
  vapply(P2FIT, function(f) if (!is.null(s[[f]]) && length(s[[f]])) as.numeric(s[[f]][1]) else NA_real_, numeric(1))
}

p2_fit <- function(cells = p2_cells(), old = file.path(P2$dir, "m2_old")) {
  if (!requireNamespace("MplusAutomation", quietly = TRUE)) stop("Install MplusAutomation.")
  runs <- cells[, c("model", "out", "k", "name", "dir")]
  if (dir.exists(old)) {
    o <- cells[cells$model == "m2", c("model", "out", "k", "name", "dir")]
    o$model <- "m2_old"; o$dir <- old; runs <- rbind(runs, o)
  }
  rows <- lapply(seq_len(nrow(runs)), function(i) {
    x <- runs[i, ]; f <- b03_final(x$dir, x$name)      # the run that passed E1 (base or retry)
    if (!isTRUE(f$ok)) stop(x$name, " (", x$model, "): no final run that passed E1.")
    data.frame(model = x$model, outcome = x$out, k = x$k, run = sub("\\.out$", "", basename(f$out)),
               t(p2_fit_one(f$out)), check.names = FALSE)
  })
  fit <- do.call(rbind, rows); rownames(fit) <- NULL
  fit$p[!is.na(fit$df) & fit$df == 0] <- NA   # Mplus prints p = 0.0000 for a saturated model; it means nothing
  # Note: the log-likelihoods (and AIC/BIC) of M2/M2B and M3/M3B are not comparable: in M2 SESR and OTLR are
  # modelled on both levels (their distribution is in the likelihood); in M3 the SES parts are x's.
  utils::write.csv(fit, file.path(P2$results, "p2_fit.csv"), row.names = FALSE)
  v <- names(P2FIT)
  summ <- do.call(rbind, lapply(split(fit, list(fit$model, fit$outcome), drop = TRUE), function(d) {
    data.frame(model = d$model[1], outcome = d$outcome[1], stat = c("median", "min", "max"),
               rbind(apply(d[, v], 2, stats::median), apply(d[, v], 2, min), apply(d[, v], 2, max)),
               check.names = FALSE)
  }))
  ord <- c("m1", "m3", "m3b", "m2", "m2b", "m2_old")
  summ <- summ[order(match(summ$model, ord), match(summ$outcome, P2$outcomes), match(summ$stat, c("median", "min", "max"))), ]
  rownames(summ) <- NULL
  utils::write.csv(summ, file.path(P2$results, "p2_fit_summary.csv"), row.names = FALSE)
  message("Done: paper2/results/p2_fit.csv (", nrow(fit), " runs), p2_fit_summary.csv")
  invisible(list(fit = fit, summary = summ))
}

if (sys.nframe() == 0L) p2_fit()
