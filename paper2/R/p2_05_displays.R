# Paper 2, step 5: the displays of plan section 6, from the committed results only (no Mplus run).
#   Table 1  the triangle within and between schools, six outcomes (M1)
#   Table 2  observed vs latent school means: ind_b, pm_b, dind, dpm (M1, M3, M2, M2B)
#   Table 3  the within-school triangle in Phase B's existing sensitivity runs (S1, S2, S4, S8, S9; digital reading)
#   Table 4  explained variance and ICCs (M2B; Monte Carlo CIs, decision 7)
#   Bridge   Zhang & Wang (2020) and P0 (from p2_bridge_sources.csv) beside Paper 2 (one level implied by M2B); Paper 2, all outcomes
#   Figure 1 the two-layer triangle with M1 estimates (Graphviz .dot; render where dot is installed)
#   Figure 2 share via OTL within vs between, six outcomes (M1 observed, M2 latent; Monte Carlo CIs)
# CIs: shares (all models), R2, f and ICCs (M2B) from the Monte Carlo (p2_mc.csv, decision 7); paths, ind, tot, dind from p2_pooled.csv
# (Rubin, Barnard-Rubin df; delta method for the NEW parameters). Exploratory; never preregistered.
#
# In R (repo root):  source("paper2/R/p2_05_displays.R"); p2_displays()

if (!exists("P2")) source(file.path("paper2", "R", "p2_01_write_inputs.R"))
if (!exists("p2_collect")) source(file.path("paper2", "R", "p2_02_pool.R"))

P2D <- list(out = file.path("paper2", "results", "displays"), fig = file.path("paper2", "figures"),
            iron = "#2a78d6", gold = "#9a7b0a", ink = "#0b0b0b", ink2 = "#52514e", grid = "#e4e3df", surface = "#fcfcfb",
            # the paper's labels (outline 2.2): PM = two-level path model, SEM = two-level SEM; code names stay in files
            lab = c(m1 = "PM1", m3 = "PM2", m3b = "PM3", m2 = "SEM2", m2b = "SEM3"),
            models = c(m1 = "PM1 (path model, observed means, random slope)", m3 = "PM2 (path model, observed means)",
                       m2 = "SEM2 (two-level SEM, latent means)", m2b = "SEM3 (two-level SEM, latent means, no school covariates)"))

p2_f <- function(x, d = 2) ifelse(is.na(x), "", formatC(x, format = "f", digits = d))
p2_ci <- function(lo, hi, d = 2) ifelse(is.na(lo), "", sprintf("[%s, %s]", p2_f(lo, d), p2_f(hi, d)))
p2_md <- function(df) c(paste0("| ", paste(names(df), collapse = " | "), " |"), paste0("|", paste(rep("---", ncol(df)), collapse = "|"), "|"),
                        apply(df, 1, function(r) paste0("| ", paste(r, collapse = " | "), " |")))
p2_lab <- function(o) unname(B03$outcomes[o])

p2_disp_data <- function() {
  r <- P2$results
  list(pool = utils::read.csv(file.path(r, "p2_pooled.csv")), mc = utils::read.csv(file.path(r, "p2_mc.csv")),
       bridge = utils::read.csv(file.path(r, "p2_bridge.csv")))
}
# one quantity: est, se, CI; for shares in M2/M2B the CI is the Monte Carlo one
p2_q <- function(d, model, out, q, mc_first = TRUE) {
  if (mc_first) { m <- d$mc[d$mc$model == model & d$mc$outcome == out & d$mc$quantity == q, ]
    if (nrow(m)) return(list(est = m$est, se = NA_real_, lo = m$lo95, hi = m$hi95, mc = TRUE)) }
  p <- d$pool[d$pool$model == model & d$pool$outcome == out & d$pool$quantity == q, ]
  if (!nrow(p)) return(list(est = NA, se = NA, lo = NA, hi = NA, mc = FALSE))
  list(est = p$est, se = p$se, lo = p$lo95, hi = p$hi95, mc = FALSE)
}

# ---- Table 1 (M1) -------------------------------------------------------------------------------------
p2_table1 <- function(d) {
  rows <- lapply(P2$outcomes, function(o) {
    g <- function(q) p2_q(d, "m1", o, q)   # shares: Monte Carlo; the rest: p2_pooled
    lev <- function(l) { a <- g(paste0("a_", l)); b <- g(paste0("b_", l)); cc <- g(paste0("c_", l)); i <- g(paste0("ind_", l)); t <- g(paste0("tot_", l)); p <- g(paste0("pm_", l))
      c(sprintf("%s (%s)", p2_f(a$est, 3), p2_f(a$se, 3)), sprintf("%s (%s)", p2_f(b$est), p2_f(b$se)), sprintf("%s (%s)", p2_f(cc$est), p2_f(cc$se)),
        sprintf("%s %s", p2_f(i$est), p2_ci(i$lo, i$hi)), p2_f(t$est), sprintf("%s %s", p2_f(p$est), p2_ci(p$lo, p$hi))) }
    di <- g("dind"); dp <- g("dpm")
    c(p2_lab(o), lev("w"), lev("b"), sprintf("%s %s", p2_f(di$est), p2_ci(di$lo, di$hi)), sprintf("%s %s", p2_f(dp$est), p2_ci(dp$lo, dp$hi)))
  })
  m <- as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE)
  names(m) <- c("Outcome", paste(c("a", "b", "c′", "Indirect [95% CI]", "Total", "Share [95% CI]"), "(within)"),
                paste(c("a", "b", "c′", "Indirect [95% CI]", "Total", "Share [95% CI]"), "(between)"), "dind [95% CI]", "dpm [95% CI]")
  m
}

# ---- Table 2 (observed vs latent) -----------------------------------------------------------------------
p2_table2 <- function(d) {
  rows <- list()
  for (o in P2$outcomes) for (md in names(P2D$models)) {
    i <- p2_q(d, md, o, "ind_b", FALSE); p <- p2_q(d, md, o, "pm_b"); di <- p2_q(d, md, o, "dind", FALSE); dp <- p2_q(d, md, o, "dpm")
    rows[[length(rows) + 1]] <- c(p2_lab(o), P2D$models[[md]], sprintf("%s %s", p2_f(i$est), p2_ci(i$lo, i$hi)),
      sprintf("%s %s%s", p2_f(p$est), p2_ci(p$lo, p$hi), if (p$mc) " ᴹᶜ" else ""), sprintf("%s %s", p2_f(di$est), p2_ci(di$lo, di$hi)),
      sprintf("%s %s%s", p2_f(dp$est), p2_ci(dp$lo, dp$hi), if (dp$mc) " ᴹᶜ" else ""))
  }
  m <- as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE)
  names(m) <- c("Outcome", "Model", "Indirect, between [95% CI]", "Share, between [95% CI]", "dind [95% CI]", "dpm [95% CI]"); m
}

# ---- Table 3 (Phase B's existing sensitivity runs; within-school triangle, digital reading) ---------------
p2_table3 <- function(d) {
  if (!exists("b04_cells")) source(file.path("R", "b_04_models_more.R"))
  est <- utils::read.csv(file.path("results", "b", "b04_estimates.csv"))
  labs <- c(s1 = "S1 ESCS instead of SES", s2 = "S2 complete cases", s4 = "S4 other OTL measure", s8 = "S8 school weights only", s9 = "S9 unweighted")
  cells <- Filter(function(x) x$set %in% names(labs) && grepl("^cre_res", sub("^s[0-9]+_", "", x$name)) && grepl("^s[0-9]+_cre_res", x$name), b04_cells())
  grp <- unique(sub("_pv[0-9]+$", "", vapply(cells, `[[`, "", "name")))
  schools <- function(f) length(unique(utils::read.csv(file.path("data", "derived", paste0(f, ".csv")))$SCHID))
  rows <- lapply(grp, function(g) {
    xs <- Filter(function(x) sub("_pv[0-9]+$", "", x$name) == g, cells); xs <- xs[order(vapply(xs, `[[`, 0, "k"))]; x <- xs[[1]]
    dfc <- schools(x$file) - (length(c(x$sesb, x$otlb[nzchar(x$otlb)], x$ict, x$l2)) + 1) - 1
    per <- t(vapply(xs, function(z) { e <- est[est$name == z$name, ]
      ah <- grep("^\\S+W ON$", unique(e$header[e$level == "Within"]), value = TRUE); ah <- setdiff(ah, "Y ON")
      if (length(ah) != 1) stop(z$name, ": no unique within-school OTL regression.")
      ov <- sub(" ON$", "", ah); a <- e[e$level == "Within" & e$header == ah, ]; b <- e[e$level == "Within" & e$header == "Y ON" & e$param == ov, ]
      cc <- e[e$level == "Between" & e$header == "Intercepts" & e$param == "S", ]
      c(a = a$est, a_se = a$se, b = b$est * B03$scale, b_se = b$se * B03$scale, c = cc$est * B03$scale, c_se = cc$se * B03$scale) }, numeric(6)))
    pa <- b03_pool(per[, "a"], per[, "a_se"], dfc); pb <- b03_pool(per[, "b"], per[, "b_se"], dfc); pc <- b03_pool(per[, "c"], per[, "c_se"], dfc)
    ind <- mean(per[, "a"] * per[, "b"]); pm <- mean(per[, "a"] * per[, "b"] / (per[, "a"] * per[, "b"] + per[, "c"]))
    lab <- labs[[x$set]]; if (x$set == "s4") lab <- paste0(lab, " (", sub(".*_res_", "", g), ")")
    c(lab, sprintf("%s (%s)", p2_f(pa[["est"]], 3), p2_f(pa[["se"]], 3)), sprintf("%s (%s)", p2_f(pb[["est"]]), p2_f(pb[["se"]])),
      sprintf("%s (%s)", p2_f(pc[["est"]]), p2_f(pc[["se"]])), p2_f(ind), p2_f(pm))
  })
  g <- function(q) p2_q(d, "m1", "CRE", q, FALSE)
  prim <- c("Primary (PM1 = Phase B's B2 with labels)", sprintf("%s (%s)", p2_f(g("a_w")$est, 3), p2_f(g("a_w")$se, 3)), sprintf("%s (%s)", p2_f(g("b_w")$est), p2_f(g("b_w")$se)),
            sprintf("%s (%s)", p2_f(g("c_w")$est), p2_f(g("c_w")$se)), p2_f(g("ind_w")$est), p2_f(g("pm_w")$est))
  m <- as.data.frame(rbind(prim, do.call(rbind, rows)), stringsAsFactors = FALSE)
  names(m) <- c("Run", "a_w (SE)", "b_w (SE)", "c′_w (SE)", "Indirect", "Share"); rownames(m) <- NULL; m
}

# ---- Table 4 (R2 and ICCs; MC) -------------------------------------------------------------------------
p2_table4 <- function(d) {
  qs <- c(r2_w = "R²_W", r2_b = "R²_B", dr2 = "R²_B − R²_W", f1 = "f1 (within)", f2 = "f2 (between)", df21 = "Δf = f2 − f1",
          icc_ses = "ICC SES", icc_otl = "ICC OTL", icc_y = "ICC Y")
  rows <- list()
  for (o in P2$outcomes) for (md in "m2b") {
    v <- vapply(names(qs), function(q) { z <- p2_q(d, md, o, q); sprintf("%s %s", p2_f(z$est), p2_ci(z$lo, z$hi)) }, "")
    rows[[length(rows) + 1]] <- c(p2_lab(o), v)
  }
  m <- as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE); names(m) <- c("Outcome", unname(qs)); m
}

# ---- Bridge table --------------------------------------------------------------------------------------
p2_bridge_table <- function(d) {
  b <- d$bridge; lv <- c(within = "within schools", between = "between schools", one_level_implied = "one level (implied)")
  rows <- lapply(P2$outcomes, function(o) { z <- b[b$outcome == o, ]; z <- z[match(names(lv), z$level), ]
    c(p2_lab(o), sprintf("%s / %s / %s", p2_f(z$pm[1]), p2_f(z$pm[2]), p2_f(z$pm[3])),
      sprintf("%s / %s / %s", p2_f(z$ind[1], 1), p2_f(z$ind[2], 1), p2_f(z$ind[3], 1)), p2_f(z$r2_y[3]), p2_f(z$icc_ses[1])) })
  m <- as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE)
  names(m) <- c("Outcome", "Share via OTL: within / between / one level", "Indirect (points): within / between / one level", "R² of Y, one level", "ICC SES"); m
}

# the three studies side by side. Sources: p2_bridge_sources.csv (transcribed from the P0 repo at f30a883, file and table per value).
# Share = indirect / (indirect + c'), unit-free, so comparable across standardized PLS and Paper 2's points; the paths are not.
# Where a source gives no indirect effect (Zhang & Wang 2020; P0 mathematics), indirect = a*b, marked with a dagger.
p2_bridge_studies <- function(d) {
  s <- utils::read.csv(file.path(P2$results, "p2_bridge_sources.csv"), stringsAsFactors = FALSE)
  ord <- c("mathematics", "science", "print reading", "digital reading")
  key <- unique(s[, c("source", "subject")]); key <- key[order(match(key$source, unique(s$source)), match(key$subject, ord)), ]
  rows <- lapply(seq_len(nrow(key)), function(i) {
    z <- s[s$source == key$source[i] & s$subject == key$subject[i], ]
    g <- function(q) { v <- z$value[z$quantity == q]; if (length(v)) v[1] else NA_real_ }
    a <- g("a"); b <- g("b"); cp <- g("c_prime"); ind <- g("indirect"); fl <- ""
    if (is.na(ind)) { ind <- a * b; fl <- "†" }
    c(sub(", M([0-9]) ", ", Model \\1: ", key$source[i]), key$subject[i], if (startsWith(key$source[i], "Zhang & Wang (2020)")) "TIMSS 2011" else "US PISA 2012", z$level[1], z$estimator[1], z$n[1], "standardized",
      p2_f(a), p2_f(b), p2_f(cp), paste0(p2_f(ind), fl), paste0(p2_f(ind / (ind + cp)), fl), p2_f(g("r2_ACH")))
  })
  # Schmidt et al. (2015) are not a row here (refocus, 2026-11-25): they are in the paper's 1.2 (Table 1) and in supplement S12.
  # Paper 2 (M2B): standardized paths per level, from the unstandardized ones, R²_OTL and R²_Y per level and ICC_SES.
  # Var(SES_w) = 1 - ICC, Var(SES_b) = ICC; Var(OTL_l) = a_l^2 Var(SES_l) / R²_OTL,l; Var(Y_l) = Var(c SES + b OTL) / R²_Y,l;
  # one level: Σ_T = Σ_W + Σ_B. Standardized values do not depend on the SES scale.
  b <- d$bridge; r2 <- utils::read.csv(file.path(P2$results, "p2_r2.csv")); r2 <- r2[r2$model == "m2b", ]
  lab <- c(MAT = "mathematics", SCI = "science", REA = "print reading", CRE = "digital reading")
  lvl <- c(within = "students within schools", between = "schools (latent means)", one_level_implied = "one level implied (Σ_T = Σ_W + Σ_B)")
  for (o in names(lab)) {
    z <- lapply(names(lvl), function(l) b[b$outcome == o & b$level == l, ]); names(z) <- names(lvl); q <- r2[r2$outcome == o, ]
    vS <- c(within = 1 - z$within$icc_ses, between = z$within$icc_ses); r2o <- c(within = q$r2_otl_w, between = q$r2_otl_b)
    vO <- vY <- cv <- c(within = NA, between = NA); st <- list()
    for (l in c("within", "between")) { x <- z[[l]]
      vO[l] <- x$a^2 * vS[l] / r2o[l]; cv[l] <- x$a * vS[l]
      vY[l] <- (x$c^2 * vS[l] + x$b^2 * vO[l] + 2 * x$c * x$b * cv[l]) / x$r2_y
      st[[l]] <- c(sqrt(r2o[l]), x$b * sqrt(vO[l] / vY[l]), x$c * sqrt(vS[l] / vY[l])) }
    x <- z$one_level_implied
    st$one_level_implied <- c(sum(cv) / sqrt(sum(vO)), x$b * sqrt(sum(vO) / sum(vY)), x$c * sqrt(1 / sum(vY)))
    for (l in names(lvl)) rows[[length(rows) + 1]] <- c("Paper 2, SEM3 (two-level SEM, latent school means, no school covariates)", unname(lab[o]), "US PISA 2012",
      unname(lvl[l]), "Mplus MLR, two-level, weighted, 5 PVs", "4,460 students in 139 schools", "standardized (computed from SEM3)",
      p2_f(st[[l]][1]), p2_f(st[[l]][2]), p2_f(st[[l]][3]), "", p2_f(z[[l]]$pm), p2_f(z[[l]]$r2_y))
  }
  m <- as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE)
  names(m) <- c("Study", "Outcome", "Data", "Level", "Estimator", "N", "Units", "a", "b", "c′", "Indirect", "Share via OTL", "R² of Y"); m
}

# ---- Model table (the five models, their roles, fit and literature; outline 3.5a) ------------------------
p2_table_models <- function() {
  fs <- utils::read.csv(file.path(P2$results, "p2_fit_summary.csv"))
  fit <- function(m) { z <- fs[fs$model == m & fs$outcome == "MAT" & fs$stat == "median", ]
    if (!nrow(z)) return("")
    if (is.na(z$df)) return(sprintf("LL/AIC/BIC only (AIC %s)", formatC(z$aic, format = "f", digits = 0, big.mark = ",")))
    if (z$df == 0) return("saturated (df 0)")
    sprintf("χ² %s (df %d), CFI %s, TLI %s, RMSEA %s, SRMR_B %s", p2_f(z$chisq), as.integer(z$df), sub("^0", "", p2_f(z$cfi, 3)),
            sub("^0", "", p2_f(z$tli, 3)), sub("^0", "", p2_f(z$rmsea, 3)), sub("^0", "", p2_f(z$srmr_b, 3))) }
  path <- "two-level path model (observed school means)"; msem <- "two-level SEM (latent school means; MSEM)"
  cov <- "ICT, PRIV, TCSH, DISC, COGA"
  lit_obs <- "Enders & Tofighi (2007); Zhang, Zyphur & Preacher (2009)"
  lit_lat <- "Lüdtke et al. (2008, 2011); Preacher, Zyphur & Zhang (2010)"
  m <- data.frame(
    Model = unname(P2D$lab[c("m1", "m3", "m3b", "m2", "m2b")]),
    Family = c(path, path, path, msem, msem),
    `Level-1 variables` = c(rep("group-mean centred SESW, OTLW", 3), rep("latent decomposition of SESR, OTLR", 2)),
    `School means` = c("observed", "observed", "observed", "latent", "latent"),
    `Random effects` = c("intercept + SES slope (s ON ICT SESB)", rep("intercept", 4)),
    `School covariates` = c(paste0(cov, " (+ SBXI)"), cov, "none", cov, "none"),
    `Extra between paths` = c("PRIV ON … (its missing values)", "PRIV ON … (its missing values)", "none",
                              "PRIV ON …; SESR ON ICT TCSH DISC COGA (decision 8)", "none"),
    `Fit (mathematics, median over PVs)` = vapply(c("m1", "m3", "m3b", "m2", "m2b"), fit, ""),
    Role = c("reported model; gate D against Phase B's B2", "centring contrast with SEM2, observed half", "bare, like Phase A; contrast with SEM3",
             "centring contrast with PM2, latent half", "bare latent; contrast with PM3; Σ_T bridge and R² split"),
    `Research question` = c("RQ1–RQ2", "RQ3", "RQ3, bridge", "RQ3", "RQ3, RQ4, bridge"),
    Literature = c(paste0(lit_obs, "; Bauer, Preacher & Gil (2006)"), lit_obs, lit_obs, lit_lat, paste0(lit_lat, "; Rights & Sterba (2019)")),
    `Files (code name)` = sprintf("%s: p2_model_%s.png", c("M1", "M3", "M3B", "M2", "M2B"), c("m1", "m3", "m3b", "m2", "m2b")),
    check.names = FALSE, stringsAsFactors = FALSE)
  rownames(m) <- NULL; m
}

# ---- Figure 2 (dumbbell) -------------------------------------------------------------------------------
p2_fig2 <- function(d, path = file.path(P2D$fig, "p2_fig2_shares.png")) {
  rl <- function(h) { v <- grDevices::col2rgb(h)[, 1] / 255; v <- ifelse(v <= 0.04045, v / 12.92, ((v + 0.055) / 1.055)^2.4); sum(c(.2126, .7152, .0722) * v) }
  cr <- function(x) (max(rl(x), rl(P2D$surface)) + .05) / (min(rl(x), rl(P2D$surface)) + .05)
  if (cr(P2D$gold) < 3 || cr(P2D$iron) < 3) stop("Figure 2: a mark colour has contrast < 3:1 against the surface.")
  mods <- c(m1 = "PM1 (observed means)", m2 = "SEM2 (latent means)")
  ord <- c(intersect(c("MAT", "SCI", "REA"), P2$outcomes), setdiff(P2$outcomes, c("MAT", "SCI", "REA")))   # focus domains first (top)
  rows <- expand.grid(model = names(mods), out = ord, stringsAsFactors = FALSE)
  rows <- rows[nrow(rows):1, ]; y <- seq_len(nrow(rows)) + rep(seq_along(ord) - 1, each = 2) * 0.6
  get <- function(i, q) p2_q(d, rows$model[i], rows$out[i], q)
  grDevices::png(path, width = 1900, height = 1500, res = 220, bg = P2D$surface)
  op <- graphics::par(mar = c(4.2, 13.5, 1.6, 1.2), family = "sans", fg = P2D$ink2, col.axis = P2D$ink2); on.exit({ graphics::par(op); grDevices::dev.off() })
  graphics::plot(NA, xlim = c(0, 1.2), ylim = c(min(y) - 0.6, max(y) + 1.1), axes = FALSE, xlab = "", ylab = "")
  graphics::abline(v = seq(0, 1.2, 0.2), col = P2D$grid, lwd = 1); graphics::abline(v = 1, col = P2D$ink2, lty = 2, lwd = 1)
  graphics::axis(1, at = seq(0, 1.2, 0.2), labels = paste0(seq(0, 120, 20), "%"), lwd = 0, lwd.ticks = 0, cex.axis = 0.8)
  graphics::mtext("Proportion mediated: share of the SES effect that runs through OTL (95% CI)", 1, 2.6, cex = 0.85, col = P2D$ink)
  for (i in seq_len(nrow(rows))) {
    w <- get(i, "pm_w"); b <- get(i, "pm_b")
    graphics::segments(w$est, y[i], b$est, y[i], col = P2D$grid, lwd = 4)
    graphics::segments(w$lo, y[i], w$hi, y[i], col = P2D$iron, lwd = 1.2); graphics::segments(b$lo, y[i], b$hi, y[i], col = P2D$gold, lwd = 1.2)
    graphics::points(w$est, y[i], pch = 21, bg = P2D$iron, col = P2D$surface, cex = 1.5, lwd = 1.5)
    graphics::points(b$est, y[i], pch = 23, bg = P2D$gold, col = P2D$surface, cex = 1.6, lwd = 1.5)
  }
  graphics::axis(2, at = y, labels = mods[rows$model], las = 1, lwd = 0, cex.axis = 0.7, col.axis = P2D$ink2, line = -0.6)
  mid <- tapply(y, rows$out, mean); graphics::mtext(sub("based ", "based\n", p2_lab(names(mid))), 2, 7.2, at = mid, las = 1, adj = 1, cex = 0.8, col = P2D$ink, font = 2, padj = 0.5)
  # no title in the image: the paper's caption carries it (reviewer, 2026-11-28)
  graphics::legend(x = 0, y = max(y) + 0.6, c("within schools", "between schools"), pch = c(21, 23), pt.bg = c(P2D$iron, P2D$gold),
                   col = P2D$surface, pt.cex = c(1.4, 1.5), bty = "n", cex = 0.75, text.col = P2D$ink, horiz = TRUE, xpd = TRUE, yjust = 0, x.intersp = 0.6, text.width = 0.38)
  invisible(path)
}

# ---- Figure 1 (.dot with M1 estimates, digital reading) ------------------------------------------------
p2_fig1 <- function(d, path = file.path(P2D$fig, "p2_fig1_triangle_m1.dot")) {
  L <- readLines(file.path(P2D$fig, "p2_triangle_path.dot"), encoding = "UTF-8")
  g <- function(q, dd = 2) { z <- p2_q(d, "m1", "CRE", q, FALSE); sprintf("%s (%s)", p2_f(z$est, dd), p2_f(z$se, dd)) }
  rep1 <- function(L, from, to) { i <- grep(from, L, fixed = TRUE); if (length(i) != 1) stop("Figure 1 template: '", from, "' not unique."); L[i] <- sub(from, to, L[i], fixed = TRUE); L }
  L <- rep1(L, "label=<  a<SUB>b</SUB>>", sprintf("label=<  a<SUB>b</SUB> = %s>", g("a_b", 3)))
  L <- rep1(L, "label=<  b<SUB>b</SUB>>", sprintf("label=<  b<SUB>b</SUB> = %s>", g("b_b")))
  L <- rep1(L, "label=<c′<SUB>b</SUB>>", sprintf("label=<c′<SUB>b</SUB> = %s>", g("c_b")))
  L <- rep1(L, "label=<  a<SUB>w</SUB>>", sprintf("label=<  a<SUB>w</SUB> = %s>", g("a_w", 3)))
  L <- rep1(L, "label=<  b<SUB>w</SUB>>", sprintf("label=<  b<SUB>w</SUB> = %s>", g("b_w")))
  L <- rep1(L, "label=<c′<SUB>w</SUB>>", sprintf("label=<c′<SUB>w</SUB> = %s>", g("c_w")))
  # M1-specific fixes (cloud review 2026-11-25): all six school covariates; no M3 line; panels side by side
  L <- rep1(L, "ICT resources · PRIV · TCSH · DISC · COGA</FONT>", "ICT resources · PRIV · TCSH · DISC · COGA · SBXI (SESB × ICT)</FONT>")
  L <- rep1(L, "<B>M3:</B> random intercept only · MLR · weights W1/W2", "MLR · weights W1/W2")
  L <- rep1(L, "<B>M1:</B> c′", "<B>PM1:</B> c′")   # the paper's label
  L <- rep1(L, "  sesb -> sesw [style=invis, weight=20]; yb -> yw [style=invis, weight=20];",
            "  {rank=same; sesb; yb; sesw; yw}   // the two panels side by side: between left, within right\n  yb -> sesw [style=invis, weight=10];\n  otlb -> note [style=invis, weight=5];")
  # layout (cloud render 2026-11-25 put between on the right, panels uneven, b_w label on the border):
  # covariate box below Y (school), arrow still into Y, so both panels have two rows; wider panel margins;
  # the within cluster defined before the between cluster (dot placed the first-defined cluster on the right)
  L <- rep1(L, "    cov  -> yb   [style=dashed, color=\"#a9a8a3\"];", "    yb -> cov [dir=back, style=dashed, color=\"#a9a8a3\"];   // drawn cov -> Y; ranked below Y")
  L <- gsub("margin=16; penwidth=1.4;", "margin=26; penwidth=1.4;", L, fixed = TRUE)
  cb <- grep("^  subgraph cluster_b \\{", L); cw <- grep("^  subgraph cluster_w \\{", L)
  if (length(cb) != 1 || length(cw) != 1 || cw < cb) stop("Figure 1 template: cluster blocks not found in the expected order.")
  endb <- cb - 1 + which(L[cb:length(L)] == "  }")[1]; endw <- cw - 1 + which(L[cw:length(L)] == "  }")[1]
  L <- c(L[seq_len(cb - 1)], L[cw:endw], "", L[cb:endb], L[(endb + 1):(cw - 1)], L[(endw + 1):length(L)])
  L <- sub("The two-level iron triangle: multilevel path model", "The two-level triangle, digital reading (PM1)", L, fixed = TRUE)
  L <- sub("observed school means (M1, M3) · squares = observed variables",
           "PM1 estimates (SE), PISA points per SD of SES; a in OTL SD; 5 PVs pooled", L, fixed = TRUE)
  ind <- function(l) { z <- p2_q(d, "m1", "CRE", paste0("ind_", l), FALSE); p <- p2_q(d, "m1", "CRE", paste0("pm_", l), FALSE)
    sprintf("indirect %s [%s, %s], share %s", p2_f(z$est, 1), p2_f(z$lo, 1), p2_f(z$hi, 1), p2_f(p$est)) }
  L <- sub("<B>Per level:</B> indirect = a × b · total = a × b + c′ · share = indirect / total",
           sprintf("<B>Within:</B> %s · <B>Between:</B> %s<BR ALIGN=\"LEFT\"/><B>Per level:</B> indirect = a × b · total = a × b + c′ · share = indirect / total", ind("w"), ind("b")), L, fixed = TRUE)
  L[1:5] <- c("// Paper 2: the two-level triangle with PM1 (code name M1) estimates for digital reading. Generated by",
              "// paper2/R/p2_05_displays.R from paper2/figures/p2_triangle_path.dot and paper2/results/p2_pooled.csv.",
              "// Render from the repo root (Graphviz):",
              "//   dot -Tpng -Gdpi=200 paper2/figures/p2_fig1_triangle_m1.dot -o paper2/figures/p2_fig1_triangle_m1.png",
              "//   dot -Tsvg           paper2/figures/p2_fig1_triangle_m1.dot -o paper2/figures/p2_fig1_triangle_m1.svg")
  writeLines(L, path, useBytes = TRUE); invisible(path)
}

# ---- main ------------------------------------------------------------------------------------------------
p2_displays <- function() {
  dir.create(P2D$out, showWarnings = FALSE, recursive = TRUE); d <- p2_disp_data()
  t1 <- p2_table1(d); t2 <- p2_table2(d); t3 <- p2_table3(d); t4 <- p2_table4(d); tb <- p2_bridge_table(d); ts <- p2_bridge_studies(d)
  tm <- p2_table_models()
  for (x in list(list(tm, "table_models"), list(t1, "table1_m1"), list(t2, "table2_centring"), list(t3, "table3_sensitivity"), list(t4, "table4_r2_icc"), list(tb, "table_bridge"), list(ts, "table_bridge_studies")))
    utils::write.csv(x[[1]], file.path(P2D$out, paste0(x[[2]], ".csv")), row.names = FALSE, fileEncoding = "UTF-8")
  p2_fig2(d); p2_fig1(d)
  half <- function(t, side) t[, c(1, grep(paste0("\\(", side, "\\)$"), names(t)))]
  md <- c("# Paper 2 displays (plan section 6)", "",
    sprintf("Built by `paper2/R/p2_05_displays.R` on %s from `paper2/results/` (no Mplus run). Exploratory; never preregistered. Units: b in PISA points per OTL unit; c′, indirect and total in PISA points per SD of student SES; a in OTL units per SD of SES; shares as proportions. Five plausible values pooled (Rubin; Barnard–Rubin df). CIs for the shares (marked ᴹᶜ in Table 2), R², f and ICCs are Monte Carlo (decision 7, `paper2/decisions.md`); the CIs for a, b, c′, indirect, total and dind use the delta method.", Sys.Date()), "",
    "## Model table. The five models: two-level path models (PM1–PM3) and two-level SEM (SEM2, SEM3)", "", p2_md(tm), "",
    "*Notes.* Numbers pair the families: PM2 vs SEM2 and PM3 vs SEM3 differ only in the school means (observed vs latent). Code names (M1, M3, M3B, M2, M2B) are used only in file names and in the `model` column of the CSVs. Fit from `paper2/results/p2_fit_summary.csv` (all outcomes and the range over PVs there; every run in `p2_fit.csv`). PM1 uses TYPE = TWOLEVEL RANDOM, for which Mplus prints only the log-likelihood, AIC and BIC. PM3 and SEM3 are saturated (df 0), so their fit indices carry no information. Log-likelihoods, AIC and BIC are not compared across the two families: in the two-level SEM the distribution of SES and OTL is part of the likelihood, while in the path models the school means are observed covariates. In SEM2, latent school SES is regressed on the complete covariates (decision 8, `paper2/decisions.md`), so their covariances with it are free, as with the observed school SES in PM2.", "",
    "## Figure 1. The two-level triangle, digital reading (PM1)", "",
    "![Figure 1](../../figures/p2_fig1_triangle_m1.png)", "", "Source: `paper2/figures/p2_fig1_triangle_m1.dot`, rendered with Graphviz.", "",
    "## Table 1. The triangle within and between schools, six outcomes (PM1)", "",
    "### Within schools (the iron layer)", "", p2_md(half(t1, "within")), "",
    "### Between schools (the gold layer)", "", p2_md(half(t1, "between")), "",
    "### Gold minus iron", "", p2_md(t1[, c("Outcome", "dind [95% CI]", "dpm [95% CI]")]), "",
    "*Notes.* Shares and dpm: Monte Carlo 95% CIs (decision 7); other CIs: delta method. PM1 = the B2 model of Phase B with labels (two-level path model: observed school means, random SES slope, ICT resources and four school covariates). c′_w is the mean SES slope (γ10). a_b is the same for all outcomes: it comes from one school-level regression of OTL on SES, which does not involve Y. dind = ind_b − ind_w; dpm = pm_b − pm_w. Reading rule (plan section 3.6): \"stronger\" if dind's 95% CI is above 0 in PM1 and SEM2.", "",
    "## Figure 2. Share via OTL, within vs between schools (PM1 and SEM2)", "", "![Figure 2](../../figures/p2_fig2_shares.png)", "",
    "## Table 2. Observed vs latent school means (between-school triangle)", "", p2_md(t2), "",
    "*Notes.* PM2 vs SEM2 isolates the centring (observed vs latent school means); SEM3 drops the school covariates (decision 4). A share above 1 means c′_b < 0; an upper limit above 1 means the data cannot rule that out.", "",
    "## Table 3. The within-school triangle in Phase B's sensitivity runs (digital reading × ICT resources)", "", p2_md(t3), "",
    "*Notes.* Existing Phase B runs, no new run. a, b, c′ pooled by Rubin's rules with Phase B's df; indirect and share are means over the PVs (point estimates). The OTL measures are on different scales (OTL_PT is a raw mean of 1–4 items), so compare their shares, not a and b. Formal mathematics (exp = EXPUREM, share 0.16) gives nearly the primary triangle (FAMCONC, 0.18); OTL_PT (optl, 0.04) and applied problems (exa = EXAPPLM, 0.03) give a weak one; for EXAPPLM because b_w is near 0.", "",
    "## Table 4. Explained variance and intraclass correlations (SEM3; Monte Carlo 95% CIs)", "", p2_md(t4), "",
    "*Notes.* R² per level from Mplus (STANDARDIZED); f1, f2 = Rights & Sterba (2019) shares of the total variance of Y explained within and between schools. ICCs are model-implied. All CIs from 10,000 Monte Carlo draws per PV, stacked over PVs (decision 7); R², f and ICC are computed in SEM3 only, where every variance is a parameter. R²_W and R²_B have different denominators (the within- and between-school variance of Y), so R²_B − R²_W does not say where more of Y is explained; f1 and f2 share one denominator (the total variance of Y), so Δf = f2 − f1 is the comparison (named Δf, not df, which the fit uses for degrees of freedom).", "",
    "## Bridge table. The triangle at one level", "",
    p2_md(ts), "",
    "*Notes.* Bridge 1 = Zhang & Wang (2020), TIMSS 2011, US eighth grade; student data aggregated to the teacher's class (their p. 6; WarpPLS is one-level), so the unit is the class mean, and the teacher's reports (content coverage as OTL; in-class computer use) are class-level variables (checked against the PDF and with the author); two models (their Model 1: computer as information tool; their Model 2: computer as learning tool); paths from their Figure 2 (p. 11); significance only, no SEs. It is a different study (TIMSS), so it is read for the triangle only (the signs and relative sizes of a, b and c′); its level and sample are not compared with PISA. Bridge 2 = P0 (Phase A; Wang & Zhang, 2026), US PISA 2012, its Model 2 (ICT resources), school means of the same 139 schools: the like-for-like comparison. Share via OTL = indirect / (indirect + c′). All paths in this table are standardized; Paper 2's are computed from SEM3 per level (points: the table below). † = indirect computed as a·b (the source reports none). P0 analysed school means, and its a (0.61) and R² of Y (0.68–0.70) match Paper 2's between-school level (a 0.66–0.67; R² 0.74–0.88), not the one-level implied triangle (a 0.22–0.23; R² 0.29–0.30). P0's share (0.25–0.32) is lower than Paper 2's between-school share (0.52–0.64 with latent means, SEM3; 0.43–0.51 with observed means, PM2) because its b is smaller (0.33–0.41 vs 0.58–0.73) and its c′ larger (0.53–0.59 vs 0.28–0.36), not because it sits at one level; that its share is close to the one-level implied shares (0.23–0.28) is a coincidence. P0 also differs in estimator (PLS on composites): school means of 139 schools, weighted by the student weights, but the school-level model unweighted (no school weights). Schmidt et al. (2015), an earlier two-level estimate, are described in the paper's section 1.2 and their US shares compared in supplement S12 (decision 9). Values and their files: `paper2/results/p2_bridge_sources.csv`.", "",
    "### Paper 2, all outcomes (SEM3, Σ_T = Σ_W + Σ_B)", "", p2_md(tb), "",
    "*Notes.* The one-level triangle is implied by the bare two-level SEM, SEM3 (decision 4; `paper2/methods_math.md` section 2), for comparison with one-level studies.")
  writeLines(md, file.path(P2D$out, "displays.md"), useBytes = TRUE)
  message("Done: ", file.path(P2D$out, "displays.md"), ", 6 tables (.csv), ", file.path(P2D$fig, "p2_fig2_shares.png"), ", p2_fig1_triangle_m1.dot")
  invisible(list(models = tm, t1 = t1, t2 = t2, t3 = t3, t4 = t4, bridge = tb, bridge_studies = ts))
}
