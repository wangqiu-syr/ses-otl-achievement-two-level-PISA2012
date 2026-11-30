# Paper 2, step 2: check E1 for every run, collect the estimates, apply validation gate D, and pool over the
# 5 PVs (Rubin's rules, Barnard-Rubin df) with Phase B's own functions (b03_parse, b03_final, b03_pool).
# Called by p2_main() in paper2/R/p2_01_write_inputs.R; p2_results(run = FALSE) reads existing outputs only.
# Exploratory; never preregistered. No tables, figures or paper text here until gate D passes (spec F).
#
# Outputs  paper2/results/p2_convergence.csv   check E1 per run (original run; final attempt used)
#          paper2/results/p2_estimates.csv     every parameter of every final run (Mplus scale, Y = PV/10)
#          paper2/results/p2_gate.csv, .md      gate D: M1 against B2 (results/b/b03_estimates.csv) and a_b
#          paper2/results/p2_pooled.csv        key quantities pooled over the PVs (points; written only if gate D passes)

if (!exists("P2")) source(file.path("paper2", "R", "p2_01_write_inputs.R"))

# Key quantities per model: name, level, header, parameter (Mplus upper case), scale multiplier.
# b, c', ind, tot, dind: x 10 = PISA points (deviation 2). a, pm, dpm: unscaled.
p2_keys <- function(model) {
  model <- sub("b$", "", model)   # m2b, m3b: same parameters as m2, m3
  v <- switch(model, m1 = c(sw = "SESW", ow = "OTLW", sb = "SESB", ob = "OTLB"),
                     m2 = c(sw = "SESR", ow = "OTLR", sb = "SESR", ob = "OTLR"),
                     m3 = c(sw = "SESW", ow = "OTLW", sb = "SESB", ob = "OTLB"))
  s <- B03$scale
  k <- rbind(
    c("a_w", "Within", paste(v[["ow"]], "ON"), v[["sw"]], 1),
    c("b_w", "Within", "Y ON", v[["ow"]], s),
    if (model == "m1") c("c_w", "Between", "Intercepts", "S", s) else c("c_w", "Within", "Y ON", v[["sw"]], s),
    c("a_b", "Between", paste(v[["ob"]], "ON"), v[["sb"]], 1),
    c("b_b", "Between", "Y ON", v[["ob"]], s),
    c("c_b", "Between", "Y ON", v[["sb"]], s),
    if (model == "m1") c("gamma11", "Between", "S ON", P2$ict, s),
    c("ind_w", "New", "New", "IND_W", s), c("ind_b", "New", "New", "IND_B", s),
    c("tot_w", "New", "New", "TOT_W", s), c("tot_b", "New", "New", "TOT_B", s),
    c("pm_w", "New", "New", "PM_W", 1), c("pm_b", "New", "New", "PM_B", 1),
    c("dind", "New", "New", "DIND", s), c("dpm", "New", "New", "DPM", 1))
  data.frame(quantity = k[, 1], level = k[, 2], header = k[, 3], param = k[, 4], mult = as.numeric(k[, 5]))
}
# Complete-data df for Barnard-Rubin: schools - school-level predictors of Y - 1, as in R/b_04.
# M1 (= s3r): SESB OTLB ICTR, 4 controls, SBXI = 8. M2/M3: SES, OTL, ICTR, 4 controls = 7. M2B/M3B: SES, OTL = 2.
p2_dfcom <- function(model) {
  s <- utils::read.csv(file.path("results", "b", "b_01_samples.csv"))
  s$schools[s$file == P2$file] - c(m1 = 8, m2 = 7, m3 = 7, m2b = 2, m3b = 2)[[model]] - 1
}

# ---- E1 and estimates -----------------------------------------------------------------------------
p2_collect <- function(cells = p2_cells()) {
  fin <- lapply(seq_len(nrow(cells)), function(i) b03_final(cells$dir[i], cells$name[i]))
  conv <- do.call(rbind, lapply(seq_len(nrow(cells)), function(i)
    data.frame(model = cells$model[i], out = cells$out[i], k = cells$k[i], name = cells$name[i],
               t(b03_convergence(file.path(cells$dir[i], paste0(cells$name[i], ".out")))),
               final_attempt = fin[[i]]$attempt, ok_final = fin[[i]]$ok, final_out = fin[[i]]$out)))
  est <- do.call(rbind, lapply(seq_len(nrow(cells)), function(i) {
    p <- if (fin[[i]]$ok) b03_parse(fin[[i]]$out) else b03_parse("")
    if (nrow(p)) cbind(cells[i, c("model", "out", "k", "name")], attempt = fin[[i]]$attempt, p, row.names = NULL) else NULL }))
  if (is.null(est)) est <- cbind(cells[0, c("model", "out", "k", "name")], attempt = numeric(0), b03_parse(""))
  list(conv = conv, est = est)
}
p2_get <- function(est, level, header, param) {   # one value per row group; NA if absent
  e <- est[est$level == level & est$header == header & est$param == param, ]
  if (nrow(e)) e$est[1] else NA_real_
}

# ---- gate D ---------------------------------------------------------------------------------------
# M1 must reproduce B2 / S3-ref within Mplus's printed precision (0.001 on the Mplus scale = 0.01 points):
# per PV and outcome, b_w, b_b, c'_b and gamma10 (and gamma11 for CRE) equal B2's estimates in
# results/b/b03_estimates.csv; the pooled CRE a_b equals 0.573 (S3-ref). tol_retry (default: tol) applies to
# a PV where M1 or B2 needed a retry; it is never loosened unless the user asks (stop and report).
p2_gate <- function(est, tol = 0.001, tol_retry = NULL, a_b_ref = 0.573,
                    b2_est = utils::read.csv(file.path("results", "b", "b03_estimates.csv")),
                    b2_conv = utils::read.csv(file.path("results", "b", "b03_convergence.csv"))) {
  if (is.null(tol_retry)) tol_retry <- tol
  keys <- rbind(c("b_w", "Within", "Y ON", "OTLW"), c("b_b", "Between", "Y ON", "OTLB"),
                c("c_b", "Between", "Y ON", "SESB"), c("gamma10", "Between", "Intercepts", "S"),
                c("gamma11", "Between", "S ON", P2$ict))
  m1 <- est[est$model == "m1", ]; b2 <- b2_est[b2_est$model == "b2" & b2_est$ict == "res", ]
  rows <- list()
  for (o in P2$outcomes) for (k in P2$pvs) for (j in seq_len(nrow(keys))) {
    if (keys[j, 1] == "gamma11" && o != "CRE") next
    e1 <- m1[m1$out == o & m1$k == k, ]; e2 <- b2[b2$out == o & b2$k == k, ]
    a1 <- if (nrow(e1)) e1$attempt[1] else NA
    a2 <- b2_conv$final_attempt[b2_conv$name == sprintf("b2_%s_res_pv%d", tolower(o), k)]
    retry <- isTRUE(a1 > 0) || isTRUE(a2 > 0)
    x1 <- p2_get(e1, keys[j, 2], keys[j, 3], keys[j, 4]); x2 <- p2_get(e2, keys[j, 2], keys[j, 3], keys[j, 4])
    t <- if (retry) tol_retry else tol
    rows[[length(rows) + 1]] <- data.frame(check = keys[j, 1], outcome = o, k = k, m1 = x1, ref = x2,
      diff = x1 - x2, tol = t, retry = retry, pass = !is.na(x1) && !is.na(x2) && abs(x1 - x2) <= t + 1e-9)
  }
  ab <- m1[m1$out == "CRE" & m1$level == "Between" & m1$header == "OTLB ON" & m1$param == "SESB", ]
  ab <- ab[match(P2$pvs, ab$k), ]
  r <- b03_pool(ab$est, ab$se, p2_dfcom("m1"))
  rows[[length(rows) + 1]] <- data.frame(check = "a_b_pooled", outcome = "CRE", k = NA, m1 = r[["est"]], ref = a_b_ref,
    diff = r[["est"]] - a_b_ref, tol = tol, retry = any(m1$attempt[m1$out == "CRE"] > 0),
    pass = !is.na(r[["est"]]) && r[["m"]] == length(P2$pvs) && abs(r[["est"]] - a_b_ref) <= tol + 1e-9)
  do.call(rbind, rows)
}
p2_gate_report <- function(g, path) {
  f <- function(x) ifelse(is.na(x), "", formatC(x, format = "f", digits = 4))
  bad <- g[!g$pass, ]
  rep <- c("# Paper 2 gate D: M1 against B2 / S3-ref", "",
    sprintf("Run on %s. Exploratory; not preregistered. Mplus scale (Y = PV/10): printed precision 0.001.", Sys.Date()), "",
    sprintf("Tolerance: %s in PVs where neither M1 nor B2 needed a retry; %s where one did (%s).",
            min(g$tol), max(g$tol), if (max(g$tol) > min(g$tol)) "deviation 3, `paper2/deviations.md`" else "the same rule"), "",
    sprintf("**Gate D %s.** %d of %d checks pass.", if (nrow(bad)) "FAILED: stop and report; no result is used" else "passed",
            sum(g$pass), nrow(g)), "",
    if (nrow(bad)) c(sprintf("Failed checks where M1 or B2 needed a retry (E1): %d of %d.", sum(bad$retry), nrow(bad)), "",
                     "| Check | Outcome | PV | M1 | B2 / ref | Diff | Tol | Retry |", "|---|---|---|---|---|---|---|---|",
                     sprintf("| %s | %s | %s | %s | %s | %s | %s | %s |", bad$check, bad$outcome, ifelse(is.na(bad$k), "pooled", bad$k),
                             f(bad$m1), f(bad$ref), f(bad$diff), f(bad$tol), bad$retry), ""),
    "Every check is in `paper2/results/p2_gate.csv`.")
  writeLines(rep, path)
}

# ---- pooling --------------------------------------------------------------------------------------
p2_pool_all <- function(est) {
  grid <- unique(est[, c("model", "out")])
  do.call(rbind, lapply(seq_len(nrow(grid)), function(i) {
    g <- grid[i, ]; keys <- p2_keys(g$model); e <- est[est$model == g$model & est$out == g$out, ]
    do.call(rbind, lapply(seq_len(nrow(keys)), function(j) {
      kk <- keys[j, ]; s <- e[e$level == kk$level & e$header == kk$header & e$param == kk$param, ]
      s <- s[match(P2$pvs, s$k), ]
      r <- b03_pool(s$est * kk$mult, s$se * kk$mult, p2_dfcom(g$model))
      hw <- if (is.na(r[["df"]])) NA else stats::qt(.975, r[["df"]]) * r[["se"]]
      data.frame(model = g$model, outcome = g$out, quantity = kk$quantity, t(r),
                 lo95 = r[["est"]] - hw, hi95 = r[["est"]] + hw, row.names = NULL)
    }))
  }))
}

# ---- results (called by p2_main) --------------------------------------------------------------------
p2_results <- function(cells = p2_cells(), tol_retry = NULL) {
  dir.create(P2$results, showWarnings = FALSE, recursive = TRUE)
  x <- p2_collect(cells)
  utils::write.csv(x$conv, file.path(P2$results, "p2_convergence.csv"), row.names = FALSE)
  failed <- x$conv$name[!x$conv$ok_final]
  if (length(failed)) stop(length(failed), " runs failed check E1 after the retries: ", paste(failed, collapse = ", "),
                           ". Stop and report (no Bayes without asking). See paper2/results/p2_convergence.csv.")
  utils::write.csv(x$est, file.path(P2$results, "p2_estimates.csv"), row.names = FALSE)
  g <- p2_gate(x$est, tol_retry = tol_retry)
  utils::write.csv(g, file.path(P2$results, "p2_gate.csv"), row.names = FALSE)
  p2_gate_report(g, file.path(P2$results, "p2_gate.md"))
  if (!all(g$pass)) {
    if (file.exists(file.path(P2$results, "p2_pooled.csv"))) file.remove(file.path(P2$results, "p2_pooled.csv"))
    stop("Gate D failed: ", sum(!g$pass), " checks (", sum(!g$pass & g$retry), " in retried runs). ",
         "Stop and report: paper2/results/p2_gate.md. No result is used.")
  }
  pooled <- p2_pool_all(x$est)
  utils::write.csv(pooled, file.path(P2$results, "p2_pooled.csv"), row.names = FALSE)
  message("Gate D passed. Done: paper2/results/p2_pooled.csv")
  invisible(pooled)
}
