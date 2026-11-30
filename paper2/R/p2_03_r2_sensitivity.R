# Paper 2, step 3 (deviations 4-6): explained variance, the bridge to P0 and the omitted-confounder
# sensitivity analysis. No new Mplus runs: everything comes from the M1-M3B outputs and the pooled
# estimates. Called by p2_main() after gate D passes. Math: paper2/methods_math.md. Exploratory.
#
# Outputs  paper2/results/p2_r2.csv           level-specific R2 (Mplus STANDARDIZED) and the Rights & Sterba
#                                             shares of total variance, per model and outcome (mean over PVs)
#          paper2/results/p2_bridge.csv       the one-level triangle implied by the bare latent model M2B
#                                             (Sigma_T = Sigma_W + Sigma_B), for comparison with P0
#          paper2/results/p2_sensitivity.csv  robustness value (Cinelli & Hazlett), ITCV (Frank) and % bias
#                                             to invalidate (Frank et al.) for the triangle paths

if (!exists("P2")) source(file.path("paper2", "R", "p2_01_write_inputs.R"))
if (!exists("p2_collect")) source(file.path("paper2", "R", "p2_02_pool.R"))

# ---- R-square --------------------------------------------------------------------------------------
# The R-SQUARE section of an Mplus output: level, variable, estimate, SE.
p2_parse_r2 <- function(out) {
  empty <- data.frame(level = character(0), param = character(0), est = numeric(0), se = numeric(0))
  if (!file.exists(out)) return(empty)
  L <- readLines(out, warn = FALSE); i0 <- grep("^R-SQUARE\\s*$", L)[1]; if (is.na(i0)) return(empty)
  L <- L[(i0 + 1):length(L)]
  stop_at <- grep("^[A-Z][A-Z0-9 /()-]{6,}$", L)[1]; if (!is.na(stop_at)) L <- L[seq_len(stop_at - 1)]
  level <- ""; rows <- list()
  for (l in L) {
    if (grepl("^(Within|Between) Level", l)) { level <- sub(" Level.*", "", l); next }
    tok <- strsplit(trimws(l), "\\s+")[[1]]
    if (length(tok) >= 2 && grepl("^\\s{4}\\S", l)) {
      v <- suppressWarnings(as.numeric(tok[2:3]))
      if (!is.na(v[1])) rows[[length(rows) + 1]] <- data.frame(level = level, param = toupper(tok[1]), est = v[1], se = v[2])
    }
  }
  if (length(rows)) do.call(rbind, rows) else empty
}
# Rights & Sterba (2019) shares of the total variance of Y from the level-specific R2 and residual variances:
# V_w = psi_w / (1 - R2_w), V_b = psi_b / (1 - R2_b); f1 = R2_w V_w / V, f2 = R2_b V_b / V, m = (1 - R2_b) V_b / V.
p2_rs_shares <- function(r2_w, r2_b, psi_w, psi_b) {
  vw <- psi_w / (1 - r2_w); vb <- psi_b / (1 - r2_b); v <- vw + vb
  c(icc_y = vb / v, f1_within = r2_w * vw / v, f2_between = r2_b * vb / v, m_school = (1 - r2_b) * vb / v,
    resid_within = (1 - r2_w) * vw / v, explained_total = (r2_w * vw + r2_b * vb) / v)
}
p2_r2_table <- function(cells = p2_cells(), est) {
  cells <- cells[cells$model != "m1", ]   # M1 has a random slope: R2 not used (paper2/methods_math.md)
  rows <- lapply(seq_len(nrow(cells)), function(i) {
    x <- cells[i, ]; f <- b03_final(x$dir, x$name); r <- p2_parse_r2(f$out)
    e <- est[est$name == x$name, ]
    get_r <- function(l, p) { z <- r$est[r$level == l & r$param == p]; if (length(z)) z[1] else NA }
    psi <- function(l) p2_get(e, l, "Residual Variances", "Y")
    data.frame(model = x$model, out = x$out, k = x$k, r2_y_w = get_r("Within", "Y"), r2_y_b = get_r("Between", "Y"),
               r2_otl_w = get_r("Within", if (grepl("^m2", x$model)) "OTLR" else "OTLW"),
               r2_otl_b = get_r("Between", if (grepl("^m2", x$model)) "OTLR" else "OTLB"),
               t(p2_rs_shares(get_r("Within", "Y"), get_r("Between", "Y"), psi("Within"), psi("Between"))))
  })
  r <- do.call(rbind, rows)
  agg <- stats::aggregate(r[, -(1:3)], by = list(model = r$model, outcome = r$out), FUN = mean)
  agg$m <- stats::aggregate(r$r2_y_w, by = list(r$model, r$out), FUN = function(z) sum(!is.na(z)))$x
  agg
}

# ---- bridge to P0: the one-level triangle implied by the bare latent model ---------------------------
# Model-implied covariance of (SES, OTL, Y) at one level from a, b, c, var(SES) and the residual variances.
p2_sigma <- function(a, b, c, vs, psi_o, psi_y) {
  so <- a * vs; oo <- a^2 * vs + psi_o; sy <- c * vs + b * so; oy <- b * oo + c * so
  yy <- b^2 * oo + c^2 * vs + 2 * b * c * so + psi_y
  matrix(c(vs, so, sy, so, oo, oy, sy, oy, yy), 3, dimnames = list(c("S", "O", "Y"), c("S", "O", "Y")))
}
# One-level paths from a covariance matrix: a = OTL on SES; (b, c) = Y on OTL and SES; R2 of Y.
p2_paths <- function(S) {
  a <- S["S", "O"] / S["S", "S"]
  bc <- solve(S[c("O", "S"), c("O", "S")], S[c("O", "S"), "Y"])
  c(a = a, b = bc[[1]], c = bc[[2]], ind = a * bc[[1]], tot = a * bc[[1]] + bc[[2]],
    pm = a * bc[[1]] / (a * bc[[1]] + bc[[2]]), r2_y = sum(bc * S[c("O", "S"), "Y"]) / S["Y", "Y"])
}
p2_bridge <- function(est) {
  e <- est[est$model == "m2b", ]
  rows <- lapply(split(e, list(e$out, e$k), drop = TRUE), function(z) {
    lev <- function(l) p2_sigma(p2_get(z, l, "OTLR ON", "SESR"), p2_get(z, l, "Y ON", "OTLR"), p2_get(z, l, "Y ON", "SESR"),
                                p2_get(z, l, "Variances", "SESR"), p2_get(z, l, "Residual Variances", "OTLR"),
                                p2_get(z, l, "Residual Variances", "Y"))
    sw <- lev("Within"); sb <- lev("Between"); st <- sw + sb
    pw <- p2_paths(sw); pb <- p2_paths(sb); pt <- p2_paths(st)
    data.frame(outcome = z$out[1], k = z$k[1], level = c("within", "between", "one_level_implied"),
               rbind(pw, pb, pt), icc_ses = sb["S", "S"] / st["S", "S"], icc_otl = sb["O", "O"] / st["O", "O"],
               icc_y = sb["Y", "Y"] / st["Y", "Y"], row.names = NULL)
  })
  r <- do.call(rbind, rows)
  agg <- stats::aggregate(r[, -(1:3)], by = list(outcome = r$outcome, level = r$level), FUN = mean)
  for (q in c("b", "c", "ind", "tot")) agg[[q]] <- agg[[q]] * B03$scale   # points
  agg
}

# ---- sensitivity to an omitted confounder ---------------------------------------------------------------
# From a pooled estimate: t = est / se, df = Barnard-Rubin df. Cinelli & Hazlett (2020): partial f = t / sqrt(df);
# RV_q = (sqrt(f_q^4 + 4 f_q^2) - f_q^2) / 2 with f_q = q |f|; RV_{q,alpha} uses f* = f_q - t*_{alpha, df - 1} / sqrt(df - 1).
# Frank (2000): ITCV = (r - r#) / (1 - r#), r = |t| / sqrt(t^2 + df), r# = t* / sqrt(t*^2 + df).
# Frank et al. (2013): share of the estimate that would have to be bias to invalidate it = 1 - t* / |t|.
p2_rv <- function(f) ifelse(f > 0, (sqrt(f^4 + 4 * f^2) - f^2) / 2, 0)
p2_sens_one <- function(est, se, df, q = 1, alpha = 0.05) {
  t <- est / se; tc <- stats::qt(1 - alpha / 2, df); tc1 <- stats::qt(1 - alpha / 2, df - 1)
  f <- q * abs(t) / sqrt(df); r <- abs(t) / sqrt(t^2 + df); rc <- tc / sqrt(tc^2 + df)
  c(t = t, rv = p2_rv(f), rv_alpha = p2_rv(f - tc1 / sqrt(df - 1)),
    itcv = ifelse(r > rc, (r - rc) / (1 - rc), 0), pct_bias = ifelse(abs(t) > tc, 1 - tc / abs(t), 0))
}
p2_sensitivity <- function(pooled, quantities = c("a_w", "b_w", "c_w", "a_b", "b_b", "c_b")) {
  p <- pooled[pooled$quantity %in% quantities & !is.na(pooled$se), ]
  cbind(p[, c("model", "outcome", "quantity", "est", "se", "df")],
        t(mapply(p2_sens_one, p$est, p$se, p$df)), row.names = NULL)
}

p2_extras <- function(pooled) {
  est <- utils::read.csv(file.path(P2$results, "p2_estimates.csv"))
  utils::write.csv(p2_r2_table(p2_cells(), est), file.path(P2$results, "p2_r2.csv"), row.names = FALSE)
  utils::write.csv(p2_bridge(est), file.path(P2$results, "p2_bridge.csv"), row.names = FALSE)
  utils::write.csv(p2_sensitivity(pooled), file.path(P2$results, "p2_sensitivity.csv"), row.names = FALSE)
  message("Done: paper2/results/p2_r2.csv, p2_bridge.csv, p2_sensitivity.csv")
  invisible(TRUE)
}
