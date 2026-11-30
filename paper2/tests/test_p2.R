# Cloud tests for paper2/R/p2_01 and p2_02 (spec C), with no Mplus and no data. From the repo folder:
#   Rscript paper2/tests/test_p2.R
# Writes the 90 inputs to paper2/mplus/ (the same files p2_main() writes on the laptop).

source(file.path("paper2", "R", "p2_01_write_inputs.R"))
source(file.path("paper2", "R", "p2_02_pool.R"))
source(file.path("paper2", "R", "p2_03_r2_sensitivity.R"))

n_ok <- 0; n_fail <- 0
check <- function(label, cond) {
  if (isTRUE(cond)) { n_ok <<- n_ok + 1; cat("ok   ", label, "\n") } else { n_fail <<- n_fail + 1; cat("FAIL ", label, "\n") }
}
read_inp <- function(m, o, k) readLines(file.path(P2$dir, m, sprintf("%s_%s_pv%d.inp", m, tolower(o), k)))

# ---- 0. write the inputs -------------------------------------------------------------------------
m1f <- list.files(file.path(P2$dir, "m1"), pattern = "^m1_[a-z]+_pv[0-9]\\.inp$", full.names = TRUE)
m1_before <- if (length(m1f)) tools::md5sum(m1f) else NULL
otherf <- unlist(lapply(c("m1", "m3", "m2b", "m3b"), function(m)
  list.files(file.path(P2$dir, m), pattern = sprintf("^%s_[a-z]+_pv[0-9]\\.inp$", m), full.names = TRUE)))
other_before <- if (length(otherf) == 120) tools::md5sum(otherf) else NULL
cells <- p2_write_inputs()
check("150 inputs written (M1, M2, M3, M2B, M3B)", nrow(cells) == 150 && all(file.exists(file.path(cells$dir, paste0(cells$name, ".inp")))))
if (!is.null(m1_before)) check("M1 inputs unchanged by this version (finished M1 runs are reused)", identical(m1_before, tools::md5sum(m1f)))
check("school-level missingness from the template is PRIV", identical(p2_l2_missing(), "PRIV"))

# ---- 1. every line 90 characters or fewer --------------------------------------------------------
lens <- unlist(lapply(seq_len(nrow(cells)), function(i) nchar(readLines(file.path(cells$dir[i], paste0(cells$name[i], ".inp"))))))
check("every line <= 90 characters", max(lens) <= 90)

# ---- 2. every input has the required NEW parameters, each defined once -----------------------------
new_ok <- vapply(seq_len(nrow(cells)), function(i) {
  L <- readLines(file.path(cells$dir[i], paste0(cells$name[i], ".inp")))
  nw <- grep("^  NEW\\(", L, value = TRUE)
  p <- strsplit(sub("^  NEW\\((.*)\\);.*$", "\\1", nw), "\\s+")[[1]]
  defs <- sub("^  (\\S+) = .*$", "\\1", grep("^  \\S+ = ", L[grep("^MODEL CONSTRAINT:", L):length(L)], value = TRUE))
  length(nw) == 1 && identical(p, P2$new) && identical(sort(defs), sort(P2$new))
}, logical(1))
check("every input has NEW(ind_w ind_b tot_w tot_b pm_w pm_b dind dpm), each defined once", all(new_ok))
labels_ok <- vapply(seq_len(nrow(cells)), function(i) {
  L <- readLines(file.path(cells$dir[i], paste0(cells$name[i], ".inp")))
  all(vapply(c("aw", "bw", "cw", "ab", "bb", "cb"), function(l) sum(grepl(sprintf("\\(%s\\);", l), L)) == 1, logical(1)))
}, logical(1))
check("every input labels aw bw cw ab bb cb exactly once", all(labels_ok))

# ---- 3. data path resolves to the repo's data/derived/mplus/b_res_fiml.dat ------------------------
collapse <- function(p) { s <- strsplit(p, "/", fixed = TRUE)[[1]]; out <- character(0)
  for (x in s) if (x == "..") out <- out[-length(out)] else if (x != "." && nzchar(x)) out <- c(out, x)
  paste(out, collapse = "/") }
paths <- unique(unlist(lapply(seq_len(nrow(cells)), function(i) {
  L <- readLines(file.path(cells$dir[i], paste0(cells$name[i], ".inp")))
  f <- sub('^  FILE = "(.*)";$', "\\1", grep("^  FILE = ", L, value = TRUE))
  collapse(file.path(cells$dir[i], f)) })))
check("FILE resolves to data/derived/mplus/b_res_fiml.dat from m1, m2, m3",
      identical(paths, "data/derived/mplus/b_res_fiml.dat"))
if (file.exists(paths[1])) check("the .dat exists on this machine", TRUE) else cat("note  data not on this machine (cloud): existence not tested\n")

# ---- 4. M1-CRE-PV1 vs mplus/b4/s3r_cre_res_pv1.inp: only labels, title, FILE, MODEL CONSTRAINT -------
# Drops the title block, FILE and MODEL CONSTRAINT; outside MODEL the lines must be identical. In MODEL,
# statements are split into atoms (lhs, operator, rhs) with labels and comments removed, and the only
# allowed extra statement is the label-only "[s] (cw);" (the slope mean, free by default).
strip <- function(L) {
  L <- L[-seq_len(grep("^DATA:", L)[1] - 1)]
  L <- L[!grepl("^  FILE = ", L)]
  m <- grep("^MODEL CONSTRAINT:", L); o <- grep("^OUTPUT:", L)
  if (length(m)) L <- L[-(m:(o - 1))]
  L
}
atoms <- function(L) {
  a <- grep("^MODEL:", L); o <- grep("^OUTPUT:", L)
  body <- sub("\\s*!.*$", "", L[(a + 1):(o - 1)])
  body <- sub("^\\s*(%[A-Z]+%)\\s*$", "\\1;", body)   # a level marker is its own statement
  stmts <- trimws(strsplit(paste(body, collapse = " "), ";")[[1]]); stmts <- stmts[nzchar(stmts)]
  stmts <- gsub("\\s*\\([a-z0-9-]+\\)", "", stmts); stmts <- gsub("\\s+", " ", stmts)
  stmts <- stmts[stmts != "[s]"]
  unlist(lapply(stmts, function(s) {
    if (grepl("^%", s) || grepl("\\|", s) || !grepl(" (ON|WITH) ", s)) return(s)
    lhs <- sub(" (ON|WITH) .*$", "", s); op <- sub("^.* (ON|WITH) .*$", "\\1", s); rhs <- strsplit(sub("^.* (ON|WITH) ", "", s), " ")[[1]]
    paste(lhs, op, rhs)
  }))
}
level_atoms <- function(L) { x <- atoms(L); lev <- cumsum(grepl("^%", x)); paste(lev, x)[!grepl("^%", x)] }
m1 <- read_inp("m1", "CRE", 1); tp <- readLines(P2$template)
a1 <- strip(m1); a0 <- strip(tp)
# Decision 7 widens this check: the OUTPUT line may add TECH3 (paper2/decisions.md, procedure step 1).
check("M1-CRE-PV1 = template outside MODEL (title, FILE, constraint dropped; OUTPUT adds TECH3 only)",
      identical(a1[seq_len(grep("^MODEL:", a1) - 1)], a0[seq_len(grep("^MODEL:", a0) - 1)]) &&
      identical(sub("^OUTPUT: TECH1 TECH3;$", "OUTPUT: TECH1;", a1[grep("^OUTPUT:", a1):length(a1)]), a0[grep("^OUTPUT:", a0):length(a0)]))
check("M1-CRE-PV1 = template in MODEL, up to labels (same statements at the same level)",
      identical(sort(level_atoms(a1)), sort(level_atoms(a0))))
check("M1 has [s] (cw) and Y ON SESB (cb) on its own line",
      any(grepl("^  \\[s\\] \\(cw\\);", m1)) && any(grepl("^  Y ON SESB \\(cb\\);", m1)))
diff_lines <- setdiff(m1, tp)
check("M1-CRE-PV1 lines that differ from the template are only title, FILE, labels and constraint",
      all(grepl("^TITLE:|^  ! Generated|^  FILE = |\\((cw|cb)\\);|^  Y ON ICTR|^  (NEW|ind_|tot_|pm_|dind|dpm)|^    |^OUTPUT: TECH1 TECH3;$", diff_lines)))
# M1 for the other outcomes: only the DEFINE line and title differ from M1-CRE (same PV).
same_but <- vapply(setdiff(P2$outcomes, "CRE"), function(o) {
  d <- which(read_inp("m1", o, 1) != m1); all(grepl("^TITLE:|^  Y = ", m1[d]))
}, logical(1))
check("M1 other outcomes differ from M1-CRE only in TITLE and DEFINE", all(same_but))

# ---- 5. M2 vs M3: only the SES/OTL names, the WITHIN line, the BETWEEN line and the title differ -----
to_m3 <- function(L) {
  L <- L[L != "  SESR ON ICTR TCSH DISC COGA;"]   # decision 8: M2 only (M3's SESB is an observed x)
  w <- grep("^  %WITHIN%", L); b <- grep("^  %BETWEEN%", L); m <- grep("^MODEL CONSTRAINT:", L)
  L[w:b] <- gsub("OTLR", "OTLW", gsub("SESR", "SESW", L[w:b]))
  L[b:m] <- gsub("OTLR", "OTLB", gsub("SESR", "SESB", L[b:m]))
  L <- sub("^  PRIV ON SESB OTLB ", "  PRIV ON SESB OTLB ", L)
  L[1] <- sub("M2", "M3", sub("latent", "observed", L[1]))
  u <- grep("^  USEVARIABLES = SESR OTLR ", L); L[u] <- sub("SESR OTLR ", "SESW OTLW SESB OTLB ", L[u])
  i <- grep("^  BETWEEN = ", L)
  if (!length(i)) return(append(L, c("  WITHIN = SESW OTLW;", "  BETWEEN = SESB OTLB;"), after = grep("^  CLUSTER", L) - 1))
  L[i] <- sub("^  BETWEEN = ", "  BETWEEN = SESB OTLB ", L[i])
  append(L, "  WITHIN = SESW OTLW;", after = i - 1)
}
m23 <- vapply(seq_len(nrow(cells[cells$model == "m2", ])), function(i) {
  x <- cells[cells$model == "m2", ][i, ]
  identical(to_m3(read_inp("m2", x$out, x$k)), read_inp("m3", x$out, x$k))
}, logical(1))
check("M3 = M2 with only SESW/OTLW (within), SESB/OTLB (between), WITHIN, BETWEEN, title and the decision 8 line changed", all(m23))
m23b <- vapply(seq_len(nrow(cells[cells$model == "m2b", ])), function(i) {
  x <- cells[cells$model == "m2b", ][i, ]
  identical(to_m3(read_inp("m2b", x$out, x$k)), read_inp("m3b", x$out, x$k))
}, logical(1))
check("M3B = M2B with only the SES/OTL names, WITHIN, BETWEEN and title changed", all(m23b))
m2b <- read_inp("m2b", "CRE", 1)
check("M2B = M2 without the school covariates (no ICTR, controls, PRIV aux; no BETWEEN line)",
      !any(grepl("ICTR|PRIV|TCSH|DISC|COGA|^  BETWEEN", m2b[grep("^  USEV", m2b):length(m2b)])) &&
      identical(setdiff(read_inp("m2", "CRE", 1), m2b)[-1],
                c("  USEVARIABLES = SESR OTLR ICTR PRIV TCSH DISC COGA Y;", "  BETWEEN = ICTR PRIV TCSH DISC COGA;",
                  "  Y ON ICTR PRIV TCSH DISC COGA;", "  SESR ON ICTR TCSH DISC COGA;",
                  "  PRIV ON SESR OTLR ICTR TCSH DISC COGA;")))
# Decision 8: the M2 input regresses latent school SES on the complete covariates (not PRIV), right after
# Y ON <covariates>; no other model has such a line, and M1, M3, M2B, M3B inputs are byte-identical to
# those found before this version wrote them (snapshot in section 0).
d8 <- vapply(seq_len(nrow(cells[cells$model == "m2", ])), function(i) {
  x <- cells[cells$model == "m2", ][i, ]; L <- read_inp("m2", x$out, x$k)
  j <- which(L == "  SESR ON ICTR TCSH DISC COGA;")
  length(j) == 1 && L[j - 1] == "  Y ON ICTR PRIV TCSH DISC COGA;" && j > grep("^  %BETWEEN%", L)
}, logical(1))
check("decision 8: every M2 input has 'SESR ON ICTR TCSH DISC COGA;' once, in %BETWEEN%, after Y ON", all(d8))
check("decision 8: no SES ON <covariates> line in M1, M3, M2B, M3B",
      !any(vapply(seq_len(nrow(cells[cells$model != "m2", ])), function(i) {
        x <- cells[cells$model != "m2", ][i, ]; any(grepl("^  SES[RBW] ON ", read_inp(x$model, x$out, x$k))) }, logical(1))))
if (!is.null(other_before)) check("decision 8: M1, M3, M2B, M3B inputs byte-identical to the ones before", identical(other_before, tools::md5sum(otherf)))
check("TECH3 in every model (decision 7); STANDARDIZED in M2, M3, M2B, M3B; M1 OUTPUT: TECH1 TECH3",
      all(vapply(c("m2", "m3", "m2b", "m3b"), function(m) any(read_inp(m, "MAT", 3) == "OUTPUT: TECH1 TECH3 STANDARDIZED;"), TRUE)) &&
      any(read_inp("m1", "MAT", 3) == "OUTPUT: TECH1 TECH3;"))
m2 <- read_inp("m2", "CRE", 1)
check("M2: TYPE = TWOLEVEL, no random slope, no SBXI, PRIV aux without SBXI, SESR/OTLR on neither list",
      any(m2 == "  TYPE = TWOLEVEL;") && !any(grepl("\\|", m2)) && !any(grepl("SBXI|RANDOM|^  WITHIN", m2)) &&
      any(m2 == "  PRIV ON SESR OTLR ICTR TCSH DISC COGA;") && any(m2 == "  BETWEEN = ICTR PRIV TCSH DISC COGA;"))
check("M2: weights, MLR, MISSING, CLUSTER, DEFINE as in Phase B",
      all(c("  WEIGHT = W1; BWEIGHT = W2;", "  WTSCALE = UNSCALED; BWTSCALE = UNSCALED;", "  ESTIMATOR = MLR;",
            "  MISSING ARE ALL (-999);", "  CLUSTER = SCHID;", "  Y = CRE1 * 10;") %in% m2) &&
      identical(m2[grep("^  NAMES ARE", m2) + 0:4], tp[grep("^  NAMES ARE", tp) + 0:4]))

# ---- 6. retry inputs work for M2 (Phase B b03_retry_input, attempt 1) -------------------------------
r <- b03_retry_input(m2, 1)
check("retry 1 on M2 adds the tighter criteria and keeps MLR", any(grepl("MCONVERGENCE", r)) && any(r == "  ESTIMATOR = MLR;"))

# ---- 7. parser and pooler on the existing s3r outputs reproduce ind_w 3.68 and ind_b 53.61 ----------
fx <- file.path("paper2", "tests", "fixtures", "s3r")
fin <- lapply(1:5, function(k) b03_final(fx, sprintf("s3r_cre_res_pv%d", k)))
check("fixture: all 5 PVs pass E1 (PV2 at retry 1)", all(vapply(fin, `[[`, TRUE, "ok")) && fin[[2]]$attempt == 1)
est <- do.call(rbind, lapply(1:5, function(k) cbind(model = "m1", out = "CRE", k = k, name = sprintf("s3r_pv%d", k),
                                                     attempt = fin[[k]]$attempt, b03_parse(fin[[k]]$out))))
pb <- utils::read.csv(file.path("results", "b", "b04_pooled.csv"))
pq <- function(q) pb$est[pb$group == "s3r_cre_res" & pb$quantity == q]
pool1 <- function(p) { e <- est[est$level == "New" & est$param == p, ]; b03_pool(e$est * 10, e$se * 10, p2_dfcom("m1")) }
iw <- pool1("IND_W"); ib <- pool1("IND_B")
check(sprintf("pooled ind_w = %.3f (3.68), = b04_pooled", iw[["est"]]), round(iw[["est"]], 2) == 3.68 && abs(iw[["est"]] - pq("ind_within")) < 1e-9)
check(sprintf("pooled ind_b = %.3f (53.61), = b04_pooled", ib[["est"]]), round(ib[["est"]], 2) == 53.61 && abs(ib[["est"]] - pq("ind_between")) < 1e-9)
check("pooled SE and df also match b04_pooled",
      abs(iw[["se"]] - pb$se[pb$group == "s3r_cre_res" & pb$quantity == "ind_within"]) < 1e-9 &&
      abs(ib[["df"]] - pb$df[pb$group == "s3r_cre_res" & pb$quantity == "ind_between"]) < 1e-9)

# ---- 8. gate D logic on the fixture (S3-ref stands in for M1 CRE; M1 = S3-ref + labels) --------------
g <- p2_gate(est)
check(sprintf("gate: pooled CRE a_b = %.4f passes (0.573)", g$m1[g$check == "a_b_pooled"]), g$pass[g$check == "a_b_pooled"])
gc <- g[g$outcome == "CRE" & g$check != "a_b_pooled", ]
check("gate: CRE PV1, PV3-5 equal B2 within 0.001", all(gc$pass[gc$k != 2]))
check("gate: CRE PV2 (S3-ref needed retry 1) is flagged as retry", all(gc$retry[gc$k == 2]) && !any(gc$retry[gc$k != 2]))
cat("note  gate on fixture PV2: max |S3-ref - B2| =", max(abs(gc$diff[gc$k == 2])), "(strict tol 0.001 ->",
    if (all(gc$pass[gc$k == 2])) "passes)\n" else "fails; p2_main stops and reports)\n")
check("gate: other outcomes fail when M1 is missing (no silent pass)", !any(g$pass[g$outcome != "CRE"]))
pp <- p2_pool_all(est)
check("pool_all: CRE M1 rows for all 15 quantities exist", nrow(pp) == 15)
check("pool_all: ind_w and ind_b as above", abs(pp$est[pp$quantity == "ind_w"] - iw[["est"]]) < 1e-12 &&
      abs(pp$est[pp$quantity == "ind_b"] - ib[["est"]]) < 1e-12)

# ---- 9. step 3 (deviations 4-6): R-square parser, shares, bridge algebra, sensitivity ----------------
tf <- tempfile(fileext = ".out")
writeLines(c("STANDARDIZED MODEL RESULTS", "", "R-SQUARE", "", "Within Level", "",
             "    Observed                                        Two-Tailed",
             "    Variable        Estimate       S.E.  Est./S.E.    P-Value", "",
             "    OTLR               0.020      0.006      3.215      0.001",
             "    Y                  0.093      0.012      7.700      0.000", "", "Between Level", "",
             "    Observed                                        Two-Tailed",
             "    Variable        Estimate       S.E.  Est./S.E.    P-Value", "",
             "    OTLR               0.411      0.080      5.100      0.000",
             "    Y                  0.812      0.050     16.240      0.000", "", "", "QUALITY OF NUMERICAL RESULTS", "",
             "    Y                  9.999      9.999      9.999      9.999"), tf)
r2 <- p2_parse_r2(tf)
check("R-square parser reads both levels and stops at the next section",
      nrow(r2) == 4 && r2$est[r2$level == "Between" & r2$param == "Y"] == 0.812 && r2$est[r2$level == "Within" & r2$param == "OTLR"] == 0.02)
sh <- p2_rs_shares(0.1, 0.8, 45, 2)   # V_w = 50, V_b = 10
check("Rights & Sterba shares: f1 = 5/60, f2 = 8/60, m = 2/60, sum = 1",
      abs(sh[["f1_within"]] - 5/60) < 1e-12 && abs(sh[["f2_between"]] - 8/60) < 1e-12 &&
      abs(sh[["f1_within"]] + sh[["f2_between"]] + sh[["m_school"]] + sh[["resid_within"]] - 1) < 1e-12)
sw <- p2_sigma(.14, 2.6, 1.6, .8, 1, 50); pw <- p2_paths(sw)
check("p2_paths recovers a, b, c from the implied covariance", all(abs(pw[c("a", "b", "c")] - c(.14, 2.6, 1.6)) < 1e-12))
sb <- p2_sigma(.14, 2.6, 1.6, .2, .25, 10); pt <- p2_paths(sw + sb)
check("equal paths at both levels give the same one-level paths", all(abs(pt[c("a", "b", "c")] - c(.14, 2.6, 1.6)) < 1e-12))
sb2 <- p2_sigma(.57, 9.4, 4.1, .2, .25, 10); pt2 <- p2_paths(sw + sb2)
check("one-level a = (1 - ICC_SES) a_w + ICC_SES a_b (ICC_SES = 0.2)", abs(pt2[["a"]] - (.8 * .14 + .2 * .57)) < 1e-12)
cat(sprintf("note  bridge example: one-level pm = %.3f between within %.3f and between %.3f\n", pt2[["pm"]], pw[["pm"]], p2_paths(sb2)[["pm"]]))
sv <- p2_sens_one(4.18, 1, 783)
check(sprintf("robustness values match Cinelli & Hazlett (2020) Darfur example: RV %.3f (0.139), RV_alpha %.3f (0.076)", sv[["rv"]], sv[["rv_alpha"]]),
      abs(sv[["rv"]] - 0.139) < 0.001 && abs(sv[["rv_alpha"]] - 0.076) < 0.001)
check("ITCV and %bias are 0 for a non-significant estimate", all(p2_sens_one(1, 1, 100)[c("itcv", "pct_bias", "rv_alpha")] == 0))

# ---- decision 7: Monte Carlo (p2_04; paper2/decisions.md) ----
source(file.path("paper2", "R", "p2_04_mc.R"))
D1 <- matrix(c(.14, 2.6, 1.6, .57, 9.4, 4.1, .8, 1, 50, .2, .25, 10), 1,
             dimnames = list(NULL, c("a_w", "b_w", "c_w", "a_b", "b_b", "c_b", "vs_w", "po_w", "py_w", "vs_b", "po_b", "py_b")))
q <- p2_mc_quantities(D1, "m2b")[1, ]; sw7 <- p2_sigma(.14, 2.6, 1.6, .8, 1, 50); sb7 <- p2_sigma(.57, 9.4, 4.1, .2, .25, 10)
rs <- p2_rs_shares(q[["r2_w"]], q[["r2_b"]], 50, 10)
check("MC quantities (M2B) agree with p2_sigma / p2_paths / p2_rs_shares: pm, R2, f1, f2, ICCs",
      abs(q[["pm_w"]] - p2_paths(sw7)[["pm"]]) < 1e-12 && abs(q[["pm_b"]] - p2_paths(sb7)[["pm"]]) < 1e-12 &&
      abs(q[["r2_w"]] - p2_paths(sw7)[["r2_y"]]) < 1e-12 && abs(q[["r2_b"]] - p2_paths(sb7)[["r2_y"]]) < 1e-12 &&
      abs(q[["f1"]] - rs[["f1_within"]]) < 1e-12 && abs(q[["f2"]] - rs[["f2_between"]]) < 1e-12 &&
      abs(q[["icc_y"]] - rs[["icc_y"]]) < 1e-12 && abs(q[["icc_ses"]] - 0.2) < 1e-12 &&
      abs(q[["icc_otl"]] - sb7["O", "O"] / (sw7["O", "O"] + sb7["O", "O"])) < 1e-12 && abs(q[["dpm"]] - (q[["pm_b"]] - q[["pm_w"]])) < 1e-12)
check("MC quantities: R2, f and ICC only in M2B (decision 7, step 2)",
      identical(colnames(p2_mc_quantities(D1, "m1")), c("pm_w", "pm_b", "dpm")) && length(q) == 12)
m0 <- function(v) matrix(0, length(v), length(v), dimnames = list(v, v)); vb <- c("Y", "S", "SESB")
spec7 <- list(WITHIN = list(beta = m0(c("OTLW", "Y", "SESW")), psi = m0(c("OTLW", "Y", "SESW"))),
              BETWEEN = list(beta = m0(vb), psi = m0(vb), alpha = matrix(c(0, 7, 0), 1, dimnames = list(NULL, vb))))
spec7$WITHIN$beta["OTLW", "SESW"] <- 1; spec7$BETWEEN$beta["Y", "SESB"] <- 9; spec7$BETWEEN$psi["S", "S"] <- 8
check("TECH1 numbers by key: beta (X ON), alpha (intercepts), psi (variances); a fixed parameter stops",
      p2_mc_number(spec7, "Within", "OTLW ON", "SESW") == 1 && p2_mc_number(spec7, "Between", "Intercepts", "S") == 7 &&
      p2_mc_number(spec7, "Between", "Y ON", "SESB") == 9 && p2_mc_number(spec7, "Between", "Residual Variances", "S") == 8 &&
      inherits(try(p2_mc_number(spec7, "Between", "Y ON", "S"), silent = TRUE), "try-error"))
k1 <- p2_mc_keys("m1")
check("MC keys: M1 c'_w = the slope mean (Between, Intercepts, S); M2B adds the 6 variances",
      identical(unlist(k1[k1$quantity == "c_w", c("level", "header", "param")], use.names = FALSE), c("Between", "Intercepts", "S")) &&
      nrow(p2_mc_keys("m2b")) == 12 && nrow(k1) == 6)

cat(sprintf("\n%d passed, %d failed\n", n_ok, n_fail))
if (n_fail) quit(status = 1)
