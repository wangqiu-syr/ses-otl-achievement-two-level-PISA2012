# Paper 2, step 8: decision 9 (paper2/decisions.md), the triangle with Schmidt et al.'s (2015) OTL index.
# Exploratory: chosen after both results were known; reported whatever it shows. Never preregistered.
#
# The index (Schmidt et al., 2015, p. 373, from OECD 2014, pp. 172-173) is not a variable of the PISA 2012 file, so it is
# built here from the student items (data/raw/.../US_PISA_2012_STSCH.sav, read-only):
#   algebra   = mean familiarity with ST62Q01 exponential function, ST62Q03 quadratic function, ST62Q06 linear equation
#   geometry  = mean familiarity with ST62Q07 vectors, ST62Q12 polygon, ST62Q15 congruent figure, ST62Q16 cosine
#               (familiarity 1-5 -> 0-4; each component on its 0-4 scale; at least 2 of 3 / 3 of 4 items)
#   frequency = ST74Q01, formal (procedural) mathematics tasks in mathematics lessons: frequently, sometimes, rarely = 1;
#               never = 0 [ASSUMPTION: ST74 is PISA's "formal mathematics" task item; check against OECD 2014, pp. 172-173]
#   FMO = (algebra + geometry + frequency) / 3, 0-3: the parts "were averaged to form the index ... which ranged in values
#   from 0 to 3" (Schmidt et al., 2015, p. 373, quoting OECD 2014); missing if a component is missing. (First version,
#   commit c660f1e: a sum of 0-1 parts; replaced by the average, 2026-11-25.)
# Cells (mathematics, 5 PVs): A = FMO with the SES composite: PM1, SEM2, SEM3 (code m1, m2, m2b); B = FMO with ESCS:
# SEM3; C = EXPUREM with the SES composite: PM1, SEM2, SEM3. 35 runs.
# Same code path as the 150: the new measure is written into the OTL columns (OTLW, OTLB, OTLR; cell B also ESCS into
# SESR) of a copy of b_res_fiml.dat, so the inputs are p2_input()'s with only FILE and TITLE changed, and the existing
# E1 / retry, pooling (p2_pool_all), Monte Carlo (p2_mc_one) and fit (p2_fit_one) functions apply unchanged.
# Data files (data/derived/mplus/p2_d9_<cell>.dat) are never committed.
#
# In R (repo root):  source("paper2/R/p2_08_d9.R"); p2_d9_main()

if (!exists("P2")) source(file.path("paper2", "R", "p2_01_write_inputs.R"))
if (!exists("p2_collect")) source(file.path("paper2", "R", "p2_02_pool.R"))
if (!exists("p2_sigma")) source(file.path("paper2", "R", "p2_03_r2_sensitivity.R"))
if (!exists("p2_mc_one")) source(file.path("paper2", "R", "p2_04_mc.R"))
if (!exists("p2_fit_one")) source(file.path("paper2", "R", "p2_06_fit.R"))

P2D9 <- list(sav = file.path("data", "raw", "pisa2012", "user_sav", "US_PISA_2012_STSCH.sav"),
             alg = c("ST62Q01", "ST62Q03", "ST62Q06"), geo = c("ST62Q07", "ST62Q12", "ST62Q15", "ST62Q16"), freq = "ST74Q01",
             cells = list(A = c("m1", "m2", "m2b"), B = "m2b", C = c("m1", "m2", "m2b")),
             label = c(A = "formal-mathematics index (FMO), SES composite", B = "FMO, ESCS", C = "EXPUREM, SES composite"),
             out = "MAT", seed = 20261126)

p2_wmean <- function(x, w) { ok <- !is.na(x) & !is.na(w); if (!any(ok)) NA_real_ else sum(x[ok] * w[ok]) / sum(w[ok]) }
p2_wcor <- function(x, y, w) { ok <- !is.na(x) & !is.na(y) & !is.na(w); stats::cov.wt(cbind(x[ok], y[ok]), w[ok], cor = TRUE)$cor[1, 2] }

# The index for every student of the file (STID = row number, as in R/b_01).
p2_d9_index <- function(sav = P2D9$sav) {
  d <- haven::read_sav(sav, col_select = c("SCHOOLID", "W_FSTUWT", "FAMCONC", "EXPUREM", P2D9$alg, P2D9$geo, P2D9$freq))
  num <- function(v) as.numeric(haven::zap_labels(d[[v]]))
  fam <- function(v) { x <- num(v); ifelse(x %in% 1:5, x - 1, NA) }                     # 1-5 -> 0-4; 7/8/9 = missing
  comp <- function(items, min_n) { m <- sapply(items, fam); n <- rowSums(!is.na(m))
    ifelse(n >= min_n, rowMeans(m, na.rm = TRUE), NA) }                                   # 0-4
  f <- num(P2D9$freq); freq <- ifelse(f %in% 1:3, 1, ifelse(f == 4, 0, NA))
  alg <- comp(P2D9$alg, 2); geo <- comp(P2D9$geo, 3)
  data.frame(STID = seq_len(nrow(d)), SCHOOLID = as.character(d$SCHOOLID), W = num("W_FSTUWT"),
             alg = alg, geo = geo, freq = freq, FMO = (alg + geo + freq) / 3, FAMCONC = num("FAMCONC"), EXPUREM = num("EXPUREM"))
}

# Three data files from b_res_fiml.dat: the new measure in the OTL columns (cell B: ESCS also in SESR).
p2_d9_data <- function(ix = p2_d9_index(), names = p2_names()) {
  src <- file.path("data", "derived", "mplus", paste0(P2$file, ".dat"))
  a <- utils::read.table(src, col.names = names, na.strings = "-999")
  st <- utils::read.csv(file.path("data", "derived", "b_student.csv"))   # STID -> SCHID as in R/b_01
  ix$SCHID <- st$SCHID[match(ix$STID, st$STID)]
  sm <- vapply(split(seq_len(nrow(ix)), ix$SCHID), function(i) p2_wmean(ix$FMO[i], ix$W[i]), 0)   # all students, as R/b_01
  sch <- unique(a[, c("SCHID", "W2RAW")]); m_j <- sm[as.character(sch$SCHID)]
  if (anyNA(m_j)) stop("Decision 9: ", sum(is.na(m_j)), " analysed schools have no FMO school mean.")
  gm <- p2_wmean(m_j, sch$W2RAW)                                                                     # grand mean over the file's schools (W_FSCHWT)
  fmo <- ix$FMO[match(a$STID, ix$STID)]; mj <- sm[as.character(a$SCHID)]
  A <- a; A$OTLW <- fmo - mj; A$OTLB <- mj - gm; A$OTLR <- fmo
  B <- A; B$SESR <- a$ESCW + a$ESCB                                                                  # ESCS (uncentred up to a constant)
  C <- a; C$OTLW <- a$EXPW; C$OTLB <- a$EXPB; C$OTLR <- a$EXPW + a$EXPB
  for (x in list(list(A, "A"), list(B, "B"), list(C, "C")))
    utils::write.table(x[[1]], file.path("data", "derived", "mplus", sprintf("p2_d9_%s.dat", x[[2]])), sep = " ", na = "-999",
                       row.names = FALSE, col.names = FALSE)
  w <- ix$W; i_f <- which(ix$STID %in% a$STID)
  icc <- function(x, s) { ok <- !is.na(x); v <- stats::anova(stats::lm(x[ok] ~ factor(s[ok])))
    n0 <- mean(table(s[ok])); msb <- v[1, 3]; msw <- v[2, 3]; (msb - msw) / (msb + (n0 - 1) * msw) }
  data.frame(measure = c("FMO", "algebra (0-4)", "geometry (0-4)", "frequency (0/1)"),
             n = c(sum(!is.na(fmo)), sum(!is.na(ix$alg[i_f])), sum(!is.na(ix$geo[i_f])), sum(!is.na(ix$freq[i_f]))),
             mean = c(p2_wmean(fmo, a$W1RAW * a$W2RAW), p2_wmean(ix$alg[i_f], w[i_f]), p2_wmean(ix$geo[i_f], w[i_f]), p2_wmean(ix$freq[i_f], w[i_f])),
             sd = c(sqrt(stats::cov.wt(cbind(fmo[!is.na(fmo)]), (a$W1RAW * a$W2RAW)[!is.na(fmo)])$cov[1]), NA, NA, NA),
             icc_anova = c(icc(fmo, a$SCHID), NA, NA, NA),
             r_famconc = c(p2_wcor(ix$FMO[i_f], ix$FAMCONC[i_f], w[i_f]), NA, NA, NA),
             r_expurem = c(p2_wcor(ix$FMO[i_f], ix$EXPUREM[i_f], w[i_f]), NA, NA, NA))
}

p2_d9_cells <- function() {
  g <- do.call(rbind, lapply(names(P2D9$cells), function(cl) expand.grid(cell = cl, model = P2D9$cells[[cl]], k = P2$pvs, stringsAsFactors = FALSE)))
  g$out <- P2D9$out; g$name <- sprintf("%s_%s_pv%d", g$model, tolower(g$out), g$k)
  g$dir <- file.path(P2$dir, sprintf("d9_%s_%s", g$cell, g$model)); g
}
p2_d9_inputs <- function(cells = p2_d9_cells(), names = p2_names(), l2 = p2_l2_missing()) {
  for (i in seq_len(nrow(cells))) {
    x <- cells[i, ]; dir.create(x$dir, showWarnings = FALSE, recursive = TRUE)
    L <- p2_input(x$model, x$out, x$k, names, l2)
    f <- p2_one(L, "^  FILE = "); L[f] <- sprintf("  FILE = \"%s/p2_d9_%s.dat\";", P2$data_rel, x$cell)
    L[1] <- sub("^TITLE: Paper 2 ", sprintf("TITLE: Paper 2 decision 9, cell %s ", x$cell), L[1])
    L <- append(L, sprintf("  ! Decision 9 cell %s: %s (in the OTL%s columns).", x$cell, P2D9$label[[x$cell]],
                           if (x$cell == "B") " and SESR" else ""), after = 1)
    if (any(nchar(L) > 90)) stop(x$name, ": a line is longer than 90 characters.")
    p <- file.path(x$dir, paste0(x$name, ".inp")); if (!file.exists(p) || !identical(readLines(p, warn = FALSE), L)) writeLines(L, p)
  }
  invisible(cells)
}

p2_d9_main <- function(run = TRUE, cores = max(1, parallel::detectCores() - 2), rerun_cells = character(0)) {
  # rerun_cells: cells whose data changed but whose inputs did not (p2_todo only sees input changes)
  ixs <- p2_d9_data()
  utils::write.csv(ixs, file.path(P2$results, "p2_d9_index.csv"), row.names = FALSE)
  cells <- p2_d9_inputs()
  if (run) { cmd <- b02_find_mplus()
    for (dd in unique(cells$dir)) { nm <- cells$name[cells$dir == dd]; m <- cells$model[cells$dir == dd][1]
      re <- cells$cell[cells$dir == dd][1] %in% rerun_cells
      todo <- p2_todo(dd, nm, rerun = re); b03_clear_retries(dd, todo, rerun = TRUE); p2_run_mplus(dd, todo, cmd, cores)
      p2_fix_runs(dd, nm, cmd, cores, attempts = P2$retries[[m]], rerun = re) } }
  x <- p2_collect(cells); bad <- x$conv$name[!x$conv$ok_final]
  if (length(bad)) stop("Decision 9: ", length(bad), " runs fail E1 after retries: ", paste(unique(x$conv$final_out[!x$conv$ok_final]), collapse = ", "))
  # estimates per directory (one cell x model each), so each row carries its cell
  est <- do.call(rbind, lapply(split(seq_len(nrow(cells)), cells$dir), function(ii) {
    e <- p2_collect(cells[ii, ])$est; e$cell <- cells$cell[ii[1]]; e }))
  pooled <- do.call(rbind, lapply(split(est, est$cell), function(e) cbind(cell = e$cell[1], p2_pool_all(e))))
  fits <- lapply(seq_len(nrow(cells)), function(i) { f <- b03_final(cells$dir[i], cells$name[i]); p2_mc_one(f$out, cells$model[i], P2D9$seed + i) })
  chk <- do.call(rbind, lapply(seq_len(nrow(cells)), function(i) cbind(cells[i, c("cell", "model", "k")], fits[[i]]$check)))
  chk$pass <- !(chk$mean_gap_se > P2MC$check_mean | abs(chk$sd_ratio - 1) > P2MC$check_sd)
  utils::write.csv(chk, file.path(P2$results, "p2_d9_mc_check.csv"), row.names = FALSE)
  # Decision 7's rule is not loosened: a cell x model with a failed check gets no Monte Carlo shares (stop and report);
  # its pm and dpm stay the delta-method ones from the pooling, marked mc = FALSE and check = "failed".
  failed <- unique(paste(chk$cell, chk$model)[!chk$pass])
  if (length(failed)) message("Decision 9: Monte Carlo check failed in ", paste(failed, collapse = ", "), " (stop and report; delta CIs kept there).")
  grid <- unique(cells[, c("cell", "model")]); grid <- grid[!(paste(grid$cell, grid$model) %in% failed), ]
  mc <- do.call(rbind, lapply(seq_len(nrow(grid)), function(g) { idx <- which(cells$cell == grid$cell[g] & cells$model == grid$model[g])
    do.call(rbind, lapply(colnames(fits[[idx[1]]]$draws), function(q) { dq <- unlist(lapply(idx, function(i) fits[[i]]$draws[, q]))
      data.frame(cell = grid$cell[g], model = grid$model[g], quantity = q, est = mean(vapply(idx, function(i) fits[[i]]$est[[q]], 0)),
                 lo95 = unname(stats::quantile(dq, .025)), hi95 = unname(stats::quantile(dq, .975)), mc = TRUE) })) }))
  fit <- do.call(rbind, lapply(seq_len(nrow(cells)), function(i) { f <- b03_final(cells$dir[i], cells$name[i])
    cbind(cells[i, c("cell", "model", "k")], t(p2_fit_one(f$out))) }))
  fitm <- stats::aggregate(fit[, names(P2FIT)], by = list(cell = fit$cell, model = fit$model), FUN = stats::median)
  br <- do.call(rbind, lapply(c("A", "B", "C"), function(cl) { e <- est[est$cell == cl & est$model == "m2b", ]
    if (!nrow(e)) return(NULL); b <- p2_bridge(e); cbind(cell = cl, b) }))
  # one table: pooled paths and effects (delta CIs) with the Monte Carlo shares replacing pm and dpm
  pq <- pooled[, c("cell", "model", "quantity", "est", "lo95", "hi95")]; pq$mc <- FALSE
  pq <- pq[!(pq$quantity %in% P2MC$share) | paste(pq$cell, pq$model) %in% failed, ]
  res <- rbind(pq, mc[, names(pq)])
  res$check <- ifelse(paste(res$cell, res$model) %in% failed, "failed", "passed")
  utils::write.csv(res, file.path(P2$results, "p2_d9.csv"), row.names = FALSE)
  utils::write.csv(fit, file.path(P2$results, "p2_d9_fit.csv"), row.names = FALSE)
  utils::write.csv(br, file.path(P2$results, "p2_d9_bridge.csv"), row.names = FALSE)
  message("Done: p2_d9.csv, p2_d9_index.csv, p2_d9_fit.csv, p2_d9_bridge.csv, p2_d9_mc_check.csv (", nrow(cells), " runs).")
  invisible(list(index = ixs, res = res, fit = fitm, bridge = br, check = chk))
}

if (sys.nframe() == 0L) p2_d9_main()

# The archived first version of decision 9 (20 runs in paper2/mplus/d9_*_sum/): the index as a sum of 0-1 parts,
# algebra/4 + geometry/4 + frequency. Those runs read the same data-file names as the current version, so to refit them:
#   p2_d9_sum_data(); <run Mplus on the .inp files in d9_*_sum/>; p2_d9_data()   # the last call restores the current files
p2_d9_index_sum <- function(sav = P2D9$sav) { ix <- p2_d9_index(sav); ix$FMO <- ix$alg / 4 + ix$geo / 4 + ix$freq; ix }
p2_d9_sum_data <- function() invisible(p2_d9_data(p2_d9_index_sum()))
