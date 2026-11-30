# Phase B step 4: the remaining Mplus models (spec sections 4, 9, 12). Plan frozen at commit b78a414
# (no preregistration); deviations are logged in results/b/deviations.md.
#   - B2-J: digital and print reading jointly, delta = g11(digital) - g11(print). H1 was not supported
#     (results/b/b03_summary.md), so by the fixed sequence H2 is reported, not tested (spec section 7).
#   - S1 (ESCS) for all 6 outcomes x 2 ICT measures; S2-S12 for the H1 cell (digital reading, ICT resources).
#     S3 (= B3, spec 3.6 fallback a; deviation 3): ICT resources as a between-level factor of its 3 items, observed
#     school means, bridge SESB x factor via XWITH (option C); S3-ref (set s3r) is B2 with the observed composite and
#     the observed bridge SESB x ICTR, so S3 - S3-ref is the measurement-error correction. Both carry the
#     indirect effects of SES via OTL within and between schools.
#   - E4: B1 on raw weights with Mplus's own scaling, against the R-scaled B1 run of R/b_03.
#   - cc: B1 and B2 on complete cases (digital and print reading, both ICT measures), the Mplus half of
#     the Mplus-WeMix cross-check (E3); the WeMix half is R/b_05.
# In RStudio (project = the repo folder; R/b_01 run on this machine first):
#   Sys.setenv(B04_CORES = "2"); source("R/b_04_models_more.R"); b04_main()
# Options: B04_CORES, MPLUS_CMD, B04_ONLY = "inputs" | "parse", B04_RERUN = "1".
# Outputs: mplus/b4/*.inp, *.out; results/b/b04_estimates.csv, b04_convergence.csv, b04_pooled.csv, b04_summary.md

if (!exists("b02_find_mplus")) source(file.path("R", "b_02_power_mplus.R"))
if (!exists("wsd")) source(file.path("R", "b_measures.R"))
if (!exists("b03_parse")) source(file.path("R", "b_03_models_mplus.R"))

B04 <- list(dir = "mplus/b4", outcomes = names(B03$outcomes))

# One model specification -> Mplus input lines. Fields: name, file, out (outcome code), k (PV), ict ("ICTR"/"ICTU"),
# sesw/sesb, otlw/otlb ("" = no OTL), l2 (school-level covariates), slope (predictors of s), bridge, weights
# ("scaled", "raw", "school", "none"), print_cov (S10), joint (B2-J), ictf (S3: ICT as a factor of IRC1-IRC3),
# ind (S3, S3-ref: labelled paths and indirect effects), model ("b1"/"b2").
b04_input <- function(x, names, l2_missing) {
  bridge <- isTRUE(x$bridge) && x$model == "b2"
  l2 <- c(x$sesb, if (nzchar(x$otlb)) x$otlb, x$ict, x$l2, if (bridge) "SBXI")
  items <- c("IRC1", "IRC2", "IRC3")
  l2dat <- if (isTRUE(x$ictf)) c(setdiff(l2, "ICTF"), items) else l2   # data variables (ICTF is latent)
  miss <- intersect(l2_missing, l2)
  aux <- unlist(lapply(miss, function(v) { p <- setdiff(l2, c(v, miss)); if (length(p)) b02_wrap(sprintf("  %s ON", v), p) }))
  if (length(miss) > 1) aux <- c(aux, unlist(lapply(seq_along(miss)[-length(miss)], function(i) sprintf("  %s WITH %s;", miss[i], paste(miss[-(1:i)], collapse = " ")))))
  ys <- if (isTRUE(x$joint)) c("YD", "YP") else "Y"
  w_in <- c(x$sesw, if (nzchar(x$otlw)) x$otlw, if (isTRUE(x$print_cov)) "PR")
  defs <- c(if (isTRUE(x$joint)) c(sprintf("  YD = CRE%d * %d;", x$k, B03$scale), sprintf("  YP = REA%d * %d;", x$k, B03$scale))
            else sprintf("  Y = %s%d * %d;", x$out, x$k, B03$scale),
            if (bridge) sprintf("  SBXI = %s * %s;", x$sesb, x$ict),
            if (isTRUE(x$print_cov)) c(sprintf("  PR = REA%d * %d;", x$k, B03$scale), "  CENTER PR (GROUPMEAN);"))
  newv <- c(ys, if (bridge) "SBXI", if (isTRUE(x$print_cov)) "PR")
  usev <- c(setdiff(w_in, "PR"), setdiff(l2dat, "SBXI"), newv)   # DEFINE variables last
  wl <- switch(x$weights,
    scaled = c("  WEIGHT = W1; BWEIGHT = W2;", "  WTSCALE = UNSCALED; BWTSCALE = UNSCALED;"),
    raw    = c("  WEIGHT = W1RAW; BWEIGHT = W2RAW;", "  WTSCALE = CLUSTER; BWTSCALE = SAMPLE;   ! check E4"),
    school = c("  BWEIGHT = W2; BWTSCALE = UNSCALED;      ! S8: school weights only"),
    none   = "  ! S9: unweighted")
  if (x$model == "b1") {
    within <- c(b02_wrap("  Y ON", w_in), if (nzchar(x$otlw)) sprintf("  %s ON %s;", x$otlw, x$sesw))
    between <- b02_wrap("  Y ON", l2)
  } else if (isTRUE(x$joint)) {
    within <- c("  SLD | YD ON SESW;", "  SLP | YP ON SESW;", "  YD YP ON OTLW;", "  OTLW ON SESW;", "  YD WITH YP;")
    between <- c(b02_wrap("  YD YP ON", l2), sprintf("  SLD ON %s (gd);", x$ict), "  SLD ON SESB;",
                 sprintf("  SLP ON %s (gp);", x$ict), "  SLP ON SESB;", "  YD WITH YP SLD SLP;", "  YP WITH SLD SLP;", "  SLD WITH SLP;")
  } else if (isTRUE(x$ind)) {
    # S3 and S3-ref: B2 without the bridge, paths labelled for the indirect effects; OTLB ON SESB adds the between path a_b.
    within <- c(sprintf("  s | Y ON %s;", x$sesw), sprintf("  Y ON %s (bw);", x$otlw), sprintf("  %s ON %s (aw);", x$otlw, x$sesw))
    between <- c(if (isTRUE(x$ictf)) c("  ICTF BY IRC1* IRC2 IRC3 (l1-l3);   ! loadings free", "  ICTF@1;                ! z-scale",
                                       "  IRC1 IRC2 IRC3 (t1-t3);"),
                 if (isTRUE(x$xwith)) sprintf("  SXE | ICTF XWITH %s;   ! latent bridge (option C)", x$sesb),
                 b02_wrap("  Y ON", c(setdiff(l2, x$otlb), if (isTRUE(x$xwith)) "SXE")), sprintf("  Y ON %s (bb);", x$otlb), sprintf("  %s ON %s (ab);", x$otlb, x$sesb),
                 b02_wrap("  s ON", x$slope), "  Y WITH s;")
  } else {
    within <- c(sprintf("  s | Y ON %s;", x$sesw), if (length(setdiff(w_in, x$sesw))) b02_wrap("  Y ON", setdiff(w_in, x$sesw)),
                if (nzchar(x$otlw)) sprintf("  %s ON %s;", x$otlw, x$sesw))
    between <- c(b02_wrap("  Y ON", l2), b02_wrap("  s ON", x$slope), "  Y WITH s;")
  }
  between <- c(between, aux)
  c(sprintf("TITLE: Phase B %s;", x$name),
    sprintf("  ! Generated by R/b_04_models_more.R; plan frozen at %s.", B03$frozen),
    "DATA:", sprintf("  FILE = \"../../data/derived/mplus/%s.dat\";", x$file),
    "VARIABLE:", b02_wrap("  NAMES ARE", names), "  MISSING ARE ALL (-999);",
    b02_wrap("  USEVARIABLES =", usev),
    if (length(w_in)) b02_wrap("  WITHIN =", w_in), b02_wrap("  BETWEEN =", l2dat),
    "  CLUSTER = SCHID;", wl,
    "DEFINE:", defs,
    "ANALYSIS:", sprintf("  TYPE = TWOLEVEL%s;", if (x$model == "b2") " RANDOM" else ""), "  ESTIMATOR = MLR;",
    if (isTRUE(x$xwith)) "  ALGORITHM = INTEGRATION;   ! XWITH; 1 dimension (ICTF)",
    "MODEL:", "  %WITHIN%", within, "  %BETWEEN%", between,
    if (isTRUE(x$joint)) c("MODEL CONSTRAINT:", "  NEW(delta);", "  delta = gd - gp;   ! H2 (reported, not tested)"),
    if (isTRUE(x$ind)) c("MODEL CONSTRAINT:", sprintf("  NEW(ind_w ind_b%s);", if (isTRUE(x$ictf)) " omega" else ""),
                         "  ind_w = aw * bw;   ! SES -> OTL -> Y, within", "  ind_b = ab * bb;   ! between",
                         if (isTRUE(x$ictf)) c("  omega = (l1 + l2 + l3)^2 /", "    ((l1 + l2 + l3)^2 + t1 + t2 + t3);   ! reliability of ICT")),
    "OUTPUT: TECH1;")
}

b04_cells <- function() {
  base <- list(model = "b2", out = "CRE", ict = "ICTR", file = "b_res_fiml", sesw = "SESW", sesb = "SESB",
               otlw = "OTLW", otlb = "OTLB", l2 = B03$controls, slope = c("ICTR", "SESB"), bridge = TRUE, weights = "scaled")
  mk <- function(set, label, k, ...) { x <- utils::modifyList(base, list(...)); x$set <- set; x$k <- k
    x$name <- sprintf("%s_%s_pv%d", set, label, k); x }
  cells <- list()
  for (k in 1:5) {
    cells <- c(cells, list(mk("b2j", "cre_rea_res", k, joint = TRUE)))
    for (o in B04$outcomes) for (ik in c("res", "use")) {
      ict <- B03$ict[[ik]]
      cells <- c(cells, list(mk("s1", sprintf("%s_%s", tolower(o), ik), k, out = o, ict = ict, file = sprintf("b_%s_escs", ik),
                               sesw = "ESCW", sesb = "ESCB", slope = c(ict, "ESCB"))))
    }
    cells <- c(cells, list(
      mk("s2", "cre_res", k, file = "b_res_cc"),
      mk("s3", "cre_res", k, ictf = TRUE, xwith = TRUE, ind = TRUE, ict = "ICTF", slope = c("ICTF", "SESB"), bridge = FALSE),
      mk("s3r", "cre_res", k, ind = TRUE),
      mk("s4", "cre_res_optl", k, otlw = "OPTW", otlb = "OPTB"),
      mk("s4", "cre_res_exp", k, otlw = "EXPW", otlb = "EXPB"),
      mk("s4", "cre_res_exa", k, otlw = "EXAW", otlb = "EXAB"),
      mk("s5", "cre_res", k, otlw = "", otlb = ""),
      mk("s6", "cre_res", k, slope = "ICTR"),
      mk("s7", "cre_res", k, file = "b_res_cba"),
      mk("s8", "cre_res", k, weights = "school"),
      mk("s9", "cre_res", k, weights = "none"),
      mk("s10", "cre_res", k, print_cov = TRUE),
      mk("s11", "cre_res", k, slope = c("ICTR", "SESB", B03$controls)),
      mk("s12", "cre_res", k, l2 = c(B03$controls, "URBAN", "LSIZE", "STRAT", "STREL"))))
    for (o in c("CRE", "REA")) for (ik in c("res", "use")) for (m in c("b1", "b2")) {
      ict <- B03$ict[[ik]]
      cells <- c(cells, list(mk("cc", sprintf("%s_%s_%s", m, tolower(o), ik), k, model = m, out = o, ict = ict,
                               file = sprintf("b_%s_cc", ik), slope = c(ict, "SESB"))))
    }
  }
  cells <- c(cells, list(mk("e4", "b1_cre_res", 1, model = "b1", weights = "raw")))
  cells
}

b04_quantities <- function(x) {   # which parameters to pool for each set
  if (identical(x$set, "b2j")) return(rbind(c("delta", "New", "New", "DELTA"), c("gamma11_digital", "Between", "SLD ON", x$ict),
                                            c("gamma11_print", "Between", "SLP ON", x$ict)))
  if (x$model == "b1") return(rbind(c("gamma03_ICT", "Between", "Y ON", x$ict), c("gamma10_SESW", "Within", "Y ON", x$sesw)))
  q <- rbind(c("gamma11_ICTxSES", "Between", "S ON", x$ict), c("gamma10_SES", "Between", "Intercepts", "S"),
             c("tau11", "Between", "Residual Variances", "S"))
  if (isTRUE(x$ind)) q <- rbind(q, c("ind_within", "New", "New", "IND_W"), c("ind_between", "New", "New", "IND_B"))
  if (isTRUE(x$ictf)) q <- rbind(q, c("omega", "New", "New", "OMEGA"))
  if (isTRUE(x$xwith)) q <- rbind(q, c("gamma04_bridge", "Between", "Y ON", "SXE"))
  if (identical(x$set, "s3r")) q <- rbind(q, c("gamma04_bridge", "Between", "Y ON", "SBXI"))
  if (identical(x$set, "s1")) q <- rbind(q, c("gamma04_bridge", "Between", "Y ON", "SBXI"))
  q
}

b04_main <- function() {
  names <- utils::read.csv("results/b/b_01_variables.csv")$name
  only <- Sys.getenv("B04_ONLY", "")
  cells <- b04_cells()
  files <- unique(vapply(cells, `[[`, "", "file"))
  if (only != "parse") {
    dat <- file.path("data/derived/mplus", paste0(files, ".dat"))
    if (!all(file.exists(dat))) stop("Run R/b_01 on this machine first: ", paste(dat[!file.exists(dat)], collapse = ", "))
  }
  l2_missing <- lapply(stats::setNames(files, files), function(f) {
    a <- utils::read.csv(file.path("data/derived", paste0(f, ".csv"))); s <- a[!duplicated(a$SCHID), ]
    v <- intersect(c("SESB", "ESCB", "OTLB", "OPTB", "EXPB", "EXAB", "ICTR", "ICTU", B03$controls, "URBAN", "LSIZE", "STRAT", "STREL"), names(s))
    v[colSums(is.na(s[, v])) > 0] })
  dir.create(B04$dir, showWarnings = FALSE, recursive = TRUE)
  if (only != "parse") for (x in cells) {
    lines <- b04_input(x, names, l2_missing[[x$file]]); stopifnot(all(nchar(lines) <= 90))
    writeLines(lines, file.path(B04$dir, paste0(x$name, ".inp")))
  }
  tab <- data.frame(name = vapply(cells, `[[`, "", "name"))
  if (only == "inputs") { message(nrow(tab), " inputs written to ", B04$dir); return(invisible(cells)) }
  if (only != "parse") {
    cmd <- b02_find_mplus(); cores <- as.integer(Sys.getenv("B04_CORES", max(1, parallel::detectCores() - 2)))
    message("Mplus: ", cmd, ". Running ", nrow(tab), " models on ", cores, " cores ...")
    rr <- Sys.getenv("B04_RERUN") == "1"
    b03_clear_retries(B04$dir, tab$name, rerun = rr)
    b02_run(tab, dir = B04$dir, cores = cores, cmd = cmd, rerun = rr)
    b03_fix_runs(B04$dir, tab$name, cmd, cores)
  }
  fin <- stats::setNames(lapply(tab$name, function(n) b03_final(B04$dir, n)), tab$name)
  est <- do.call(rbind, lapply(cells, function(x) { p <- if (fin[[x$name]]$ok) b03_parse(fin[[x$name]]$out) else b03_parse("")
    if (nrow(p)) cbind(data.frame(set = x$set, name = x$name, k = x$k), p, row.names = NULL) else NULL }))
  if (is.null(est)) est <- cbind(data.frame(set = character(0), name = character(0), k = numeric(0)), b03_parse(""))   # every run failed
  conv <- do.call(rbind, lapply(cells, function(x) data.frame(name = x$name, t(b03_convergence(file.path(B04$dir, paste0(x$name, ".out")))),
                                                              final_attempt = fin[[x$name]]$attempt, ok_final = fin[[x$name]]$ok)))
  schools <- vapply(stats::setNames(files, files), function(f) length(unique(utils::read.csv(file.path("data/derived", paste0(f, ".csv")))$SCHID)), numeric(1))
  groups <- unique(vapply(cells, function(x) sub("_pv[0-9]+$", "", x$name), ""))
  pooled <- do.call(rbind, lapply(groups, function(g) {
    xs <- Filter(function(x) sub("_pv[0-9]+$", "", x$name) == g, cells); x <- xs[[1]]; q <- b04_quantities(x)
    ql2 <- length(c(x$sesb, x$otlb[nzchar(x$otlb)], x$ict, x$l2)) + 1
    do.call(rbind, lapply(seq_len(nrow(q)), function(j) {
      v <- vapply(xs, function(y) { e <- est[est$name == y$name & est$level == q[j, 2] & est$header == q[j, 3] & est$param == q[j, 4], ]
        if (nrow(e)) c(e$est[1], e$se[1]) else c(NA, NA) }, numeric(2))
      mult <- if (q[j, 1] == "tau11") B03$scale^2 else if (q[j, 1] == "omega") 1 else B03$scale
      r <- b03_pool(v[1, ] * mult, v[2, ] * mult, schools[[x$file]] - ql2 - 1)
      data.frame(group = g, set = x$set, quantity = q[j, 1], t(r))
    }))
  }))
  pooled$p_two <- 2 * stats::pt(-abs(pooled$est / pooled$se), pooled$df)
  utils::write.csv(est, "results/b/b04_estimates.csv", row.names = FALSE)
  utils::write.csv(conv, "results/b/b04_convergence.csv", row.names = FALSE)
  utils::write.csv(pooled, "results/b/b04_pooled.csv", row.names = FALSE)
  b04_summary(pooled, conv, est, "results/b/b04_summary.md")
  message("Done: results/b/b04_summary.md")
  invisible(pooled)
}

b04_summary <- function(pooled, conv, est, path) {
  f <- function(x, d = 2) ifelse(is.na(x), "", formatC(x, format = "f", digits = d))
  ok <- conv$ok_final
  labels <- c(s2 = "S2 complete cases", s3 = "S3/B3 ICT resources as a latent factor (bridge SESB × factor)", s3r = "S3-ref: B2 with labelled paths (observed ICT and bridge)", s4 = "S4 other OTL measure", s5 = "S5 no OTL",
              s6 = "S6 no γ12", s7 = "S7 computer-test takers only", s8 = "S8 school weights only", s9 = "S9 unweighted",
              s10 = "S10 net of print reading (within schools)", s11 = "S11 controls also moderate the slope", s12 = "S12 extra controls")
  g <- pooled[pooled$quantity == "gamma11_ICTxSES" & pooled$set %in% names(labels), ]
  s1 <- pooled[pooled$set == "s1" & pooled$quantity == "gamma11_ICTxSES", ]
  j <- pooled[pooled$set == "b2j", ]; ind <- pooled[pooled$set %in% c("s3", "s3r") & grepl("^ind_|^omega|^gamma04", pooled$quantity), ]
  e4 <- {
    a <- est[est$name == "e4_b1_cre_res_pv1", ]; b <- b03_parse("mplus/b1/b1_cre_res_pv1.out")
    m <- merge(a, b, by = c("level", "header", "param"), suffixes = c("_raw", "_r"))
    if (nrow(m)) max(abs(m$est_raw - m$est_r)) else NA }
  rep <- c("# Phase B results: B2-J, B3 and sensitivity analyses (part of Report 3)", "",
    sprintf("Built by `R/b_04_models_more.R` on %s. Plan frozen at commit `%s`; **not preregistered**. Deviations: `results/b/deviations.md`.", Sys.Date(), B03$frozen), "",
    sprintf("Mplus runs: %d. Passed check E1 (normal termination; no SE, positive-definiteness or saddle-point warning): %d at the first attempt, %d after a retry (E1/E2: tighter convergence; then τ01 fixed to 0), %d failed and are left out of pooling%s.",
            nrow(conv), sum(conv$ok_final & conv$final_attempt == 0), sum(conv$ok_final & conv$final_attempt > 0), sum(!conv$ok_final),
            if (any(!conv$ok_final)) paste0(" (", paste(conv$name[!conv$ok_final], collapse = ", "), ")") else ""),
    "Pooled rows with fewer than 5 PVs show their m in `results/b/b04_pooled.csv`. S12: Mplus notes that STRAT (student–teacher ratio) has a z-score above 10 in one school; it is a sensitivity control and is kept, untrimmed (spec: no outlier removal).", "",
    "## H2: digital vs. print reading (B2-J; reported, not tested, because H1 was not supported)", "",
    "| Quantity | Estimate (points) | SE | df | p (two-sided) |", "|---|---|---|---|---|",
    sprintf("| %s | %s | %s | %s | %s |", j$quantity, f(j$est), f(j$se), f(j$df, 0), f(j$p_two, 3)), "",
    {d <- j[j$quantity == "delta", ]
     if (nrow(d) && !is.na(d$est)) { hw <- stats::qt(.975, d$df) * d$se
       sprintf("H2 was not tested because H1 was not supported (fixed sequence, spec section 7; the authors kept the plan on 2026-11-22). Δ = %s points (95%% CI %s to %s); one-sided p = %s had it been tested.",
               f(d$est), f(d$est - hw), f(d$est + hw), f(stats::pt(d$est / d$se, d$df, lower.tail = FALSE), 2)) } else "Δ not available."}, "",
    "## Sensitivity of γ11 for the H1 cell (digital reading, ICT resources)", "",
    "| Analysis | γ11 (points) | SE | df | p (two-sided) | FMI |", "|---|---|---|---|---|---|",
    sprintf("| %s%s | %s | %s | %s | %s | %s |", labels[g$set], ifelse(g$set == "s4", paste0(" (", sub(".*_res_", "", g$group), ")"), ""),
            f(g$est), f(g$se), f(g$df, 0), f(g$p_two, 3), f(g$fmi)), "",
    "## B3 indirect effects of SES via OTL (observed school means; exploratory) and the reliability of the ICT factor", "",
    sprintf("- %s, %s: %s%s (SE %s).", labels[ind$set], ind$quantity, f(ind$est), ifelse(ind$quantity == "omega", "", " points"), f(ind$se)), "",
    "## S1: ESCS instead of the SES composite, all 12 cells", "",
    "| Cell | γ11 (points) | SE | p (two-sided) |", "|---|---|---|---|",
    sprintf("| %s | %s | %s | %s |", sub("^s1_", "", s1$group), f(s1$est), f(s1$se), f(s1$p_two, 3)), "",
    sprintf("## Check E4 (weights): largest |difference| between Mplus's own scaling and the R-scaled B1 run: %s (Mplus scale, printed precision .001)", f(e4, 3)), "",
    "The complete-case runs (`cc_*`) are the Mplus half of the Mplus–WeMix cross-check; `R/b_05` compares them with WeMix.")
  writeLines(rep, path)
}

if (sys.nframe() == 0L) b04_main()
