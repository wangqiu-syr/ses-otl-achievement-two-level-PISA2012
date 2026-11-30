# Paper 2, step 4: decision 7, Monte Carlo inference (paper2/decisions.md, "The procedure"; implemented as specified there).
#   1. Output: every model prints TECH3 (p2_01 writes OUTPUT: ... TECH3); estimates and gate D are unchanged.
#   2. Draws: per model, outcome and PV, 10,000 draws theta* ~ N(theta_hat, ACOV_TECH3). For each draw:
#      pm_w, pm_b, dpm (all models); in M2B also R2_W, R2_B, R2_B - R2_W, f1, f2, f2 - f1, ICC_SES, ICC_OTL, ICC_Y
#      (paper2/methods_math.md sections 2-3; the model-implied variances of p2_sigma in p2_03).
#   3. Pooling: equal numbers of draws stacked over the 5 PVs; point estimate = mean of the five per-PV estimates;
#      95% CI = 2.5th and 97.5th percentiles of the stacked draws.
#   4. Built-in check, per PV: the MC mean of ind_b matches Mplus's IND_B (within 0.1 of its SE), and the MC SD
#      matches Mplus's delta-method SE of IND_B within 10%. Otherwise stop and report.
# Only the parameters a quantity needs are drawn (their block of TECH3: the exact marginal of the joint normal).
# Outputs  paper2/results/p2_mc.csv        pooled (model, outcome, quantity, est, lo95, hi95, draws)
#          paper2/results/p2_mc_check.csv  check 4 per run
# Exploratory; never preregistered. In R (repo root): source("paper2/R/p2_04_mc.R"); p2_mc_main()

if (!exists("P2")) source(file.path("paper2", "R", "p2_01_write_inputs.R"))
if (!exists("p2_collect")) source(file.path("paper2", "R", "p2_02_pool.R"))
if (!exists("p2_sigma")) source(file.path("paper2", "R", "p2_03_r2_sensitivity.R"))

P2MC <- list(draws = 10000, seed = 20261125, check_mean = 0.1, check_sd = 0.10,
             share = c("pm_w", "pm_b", "dpm"),
             m2b = c("r2_w", "r2_b", "dr2", "f1", "f2", "df21", "icc_ses", "icc_otl", "icc_y"))

# Keys (quantity, level, header, param) of the parameters a model's quantities need: the six paths (p2_keys),
# and in M2B the variance of SES and the residual variances of OTL and Y at each level.
p2_mc_keys <- function(model) {
  k <- p2_keys(model); k <- k[k$quantity %in% c("a_w", "b_w", "c_w", "a_b", "b_b", "c_b"), c("quantity", "level", "header", "param")]
  if (model == "m2b") k <- rbind(k, data.frame(
    quantity = c("vs_w", "po_w", "py_w", "vs_b", "po_b", "py_b"), level = rep(c("Within", "Between"), each = 3),
    header = rep(c("Variances", "Residual Variances", "Residual Variances"), 2), param = rep(c("SESR", "OTLR", "Y"), 2)))
  rownames(k) <- NULL; k
}
# TECH1 number of a parameter given by its key: beta for "X ON", alpha for intercepts/means, psi for variances.
p2_mc_number <- function(spec, level, header, param) {
  s <- spec[[toupper(level)]]
  n <- if (grepl(" ON$", header)) s$beta[sub(" ON$", "", header), param]
       else if (header %in% c("Intercepts", "Means")) s$alpha[1, param]
       else if (header %in% c("Variances", "Residual Variances")) s$psi[param, param] else NA
  if (is.null(n) || is.na(n) || n == 0) stop("TECH1: no free parameter for ", level, " ", header, " ", param, ".")
  n
}

# Quantities from a matrix of draws (columns named by the p2_mc_keys quantities); vectorised over draws.
p2_mc_quantities <- function(D, model) {
  pm <- function(a, b, c) a * b / (a * b + c)
  q <- cbind(pm_w = pm(D[, "a_w"], D[, "b_w"], D[, "c_w"]), pm_b = pm(D[, "a_b"], D[, "b_b"], D[, "c_b"]))
  q <- cbind(q, dpm = q[, "pm_b"] - q[, "pm_w"])
  if (model == "m2b") {
    # model-implied variances per level, as in p2_sigma: var(OTL) = a^2 vs + po; var(Y) = b^2 var(OTL) + c^2 vs + 2 b c a vs + py
    vo <- function(a, vs, po) a^2 * vs + po
    vy <- function(a, b, c, vs, po, py) b^2 * vo(a, vs, po) + c^2 * vs + 2 * b * c * a * vs + py
    yw <- vy(D[, "a_w"], D[, "b_w"], D[, "c_w"], D[, "vs_w"], D[, "po_w"], D[, "py_w"])
    yb <- vy(D[, "a_b"], D[, "b_b"], D[, "c_b"], D[, "vs_b"], D[, "po_b"], D[, "py_b"])
    r2w <- 1 - D[, "py_w"] / yw; r2b <- 1 - D[, "py_b"] / yb; v <- yw + yb
    f1 <- (yw - D[, "py_w"]) / v; f2 <- (yb - D[, "py_b"]) / v
    ow <- vo(D[, "a_w"], D[, "vs_w"], D[, "po_w"]); ob <- vo(D[, "a_b"], D[, "vs_b"], D[, "po_b"])
    q <- cbind(q, r2_w = r2w, r2_b = r2b, dr2 = r2b - r2w, f1 = f1, f2 = f2, df21 = f2 - f1,
               icc_ses = D[, "vs_b"] / (D[, "vs_w"] + D[, "vs_b"]), icc_otl = ob / (ow + ob), icc_y = yb / v)
  }
  q
}

p2_mc_one <- function(out, model, seed, draws = P2MC$draws) {
  m <- MplusAutomation::readModels(out, what = c("tech1", "tech3"), quiet = TRUE)
  spec <- m$tech1$parameterSpecification; V <- m$tech3$paramCov
  if (is.null(V) || !length(V)) stop(out, ": no TECH3 in the output.")
  V[upper.tri(V)] <- t(V)[upper.tri(V)]
  k <- p2_mc_keys(model); e <- b03_parse(out)
  k$n <- mapply(function(l, h, p) p2_mc_number(spec, l, h, p), k$level, k$header, k$param)
  k$est <- mapply(function(l, h, p) p2_get(e, l, h, p), k$level, k$header, k$param)
  if (anyNA(k$est)) stop(out, ": an estimate is missing for ", paste(k$quantity[is.na(k$est)], collapse = ", "), ".")
  set.seed(seed); D <- MASS::mvrnorm(draws, k$est, V[k$n, k$n, drop = FALSE]); colnames(D) <- k$quantity
  Q <- p2_mc_quantities(D, model)
  q0 <- p2_mc_quantities(matrix(k$est, 1, dimnames = list(NULL, k$quantity)), model)[1, ]
  q0[P2MC$share] <- vapply(toupper(P2MC$share), function(p) p2_get(e, "New", "New", p), 0)   # Mplus's own share estimates
  ib <- D[, "a_b"] * D[, "b_b"]; ie <- e[e$level == "New" & e$param == "IND_B", ]                # check 4: ind_b
  chk <- data.frame(mc_mean = mean(ib), est = ie$est, mc_sd = stats::sd(ib), se = ie$se)
  chk$mean_gap_se <- abs(chk$mc_mean - chk$est) / chk$se; chk$sd_ratio <- chk$mc_sd / chk$se
  r2 <- if (model == "m2b") { r <- p2_parse_r2(out)      # recorded, not a stop rule: estimates are printed to 3 decimals
    max(abs(q0[c("r2_w", "r2_b")] - c(r$est[r$level == "Within" & r$param == "Y"], r$est[r$level == "Between" & r$param == "Y"]))) } else NA
  list(est = q0, draws = Q, check = chk, r2_gap = r2)
}

p2_mc_main <- function() {
  cells <- p2_cells(); dir.create(P2$results, showWarnings = FALSE, recursive = TRUE)
  fits <- lapply(seq_len(nrow(cells)), function(i) {
    f <- b03_final(cells$dir[i], cells$name[i]); if (!f$ok) stop(cells$name[i], ": the final run fails E1.")
    p2_mc_one(f$out, cells$model[i], seed = P2MC$seed + i) })
  chk <- do.call(rbind, lapply(seq_len(nrow(cells)), function(i)
    cbind(cells[i, c("model", "out", "k", "name")], fits[[i]]$check, r2_gap = fits[[i]]$r2_gap, row.names = NULL)))
  utils::write.csv(chk, file.path(P2$results, "p2_mc_check.csv"), row.names = FALSE)
  bad <- chk$mean_gap_se > P2MC$check_mean | abs(chk$sd_ratio - 1) > P2MC$check_sd
  if (any(bad)) stop("Decision 7 check failed (ind_b: MC vs Mplus) in ", sum(bad), " runs: ", paste(chk$name[bad], collapse = ", "),
                     ". Stop and report: paper2/results/p2_mc_check.csv.")
  grid <- unique(cells[, c("model", "out")])
  pooled <- do.call(rbind, lapply(seq_len(nrow(grid)), function(g) {
    idx <- which(cells$model == grid$model[g] & cells$out == grid$out[g])
    do.call(rbind, lapply(colnames(fits[[idx[1]]]$draws), function(q) {
      d <- unlist(lapply(idx, function(i) fits[[i]]$draws[, q]))
      data.frame(model = grid$model[g], outcome = grid$out[g], quantity = q,
                 est = mean(vapply(idx, function(i) fits[[i]]$est[[q]], 0)),
                 lo95 = unname(stats::quantile(d, .025)), hi95 = unname(stats::quantile(d, .975)), draws = length(d), row.names = NULL) }))
  }))
  utils::write.csv(pooled, file.path(P2$results, "p2_mc.csv"), row.names = FALSE)
  message(sprintf("Done: paper2/results/p2_mc.csv (%d runs x %d draws). Check 4 passed: max |MC mean - IND_B| = %.3f SE; MC SD / SE %.3f to %.3f.",
                  nrow(cells), P2MC$draws, max(chk$mean_gap_se), min(chk$sd_ratio), max(chk$sd_ratio)))
  invisible(pooled)
}
