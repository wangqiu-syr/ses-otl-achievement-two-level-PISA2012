# Paper 2, step 1: writes the 150 Mplus inputs (M1, M2, M3, M2B, M3B x 6 outcomes x 5 PVs) to paper2/mplus/,
# runs them through MplusAutomation when Mplus is present, applies check E1 and the Phase B retry rule,
# and hands the outputs to paper2/R/p2_02_pool.R (pooling and validation gate D).
# Exploratory: chosen after Phase B's results were known; never preregistered. Plan: paper2/plan.md
# (frozen at ae693a4) with deviations 1-2 in paper2/deviations.md. Spec: handoff, "Script spec" A-F.
#
# In RStudio (project = the repo folder; R/b_01 run on this machine first), in the Console:
#   source("paper2/R/p2_01_write_inputs.R"); p2_main()
# Options: p2_main(run = FALSE) writes the inputs and reads existing outputs only;
#   p2_main(cores = 2); p2_main(rerun = TRUE) refits every model. MPLUS_CMD as in R/b_02.
#
# Reused read-only from Phase B (spec A): b03_parse, b03_convergence, b03_ok, b03_retry_input, b03_final,
# b03_clear_retries, b03_pool (R/b_03_models_mplus.R); b04_input, b04_cells (R/b_04, M1 = set s3r);
# b02_wrap, b02_find_mplus, b02_has_results (R/b_02).
# Copied and changed (recorded in the handoff): b03_fix_runs -> p2_fix_runs, because (1) runs go through
# MplusAutomation and (2) M2/M3 have no tau01, so they get retry 1 only (tighter convergence, more iterations).

if (!exists("b03_parse")) source(file.path("R", "b_03_models_mplus.R"))   # also sources R/b_02 and R/b_measures
if (!exists("b04_input")) source(file.path("R", "b_04_models_more.R"))

P2 <- list(
  models = c("m1", "m2", "m3", "m2b", "m3b"),     # m2b, m3b: bare triangle, no school covariates (deviation 4)
  outcomes = names(B03$outcomes), pvs = 1:5,
  dir = file.path("paper2", "mplus"), results = file.path("paper2", "results"),
  data_rel = "../../../data/derived/mplus",           # from paper2/mplus/m1 (m2, m3) to the repo's data/
  file = "b_res_fiml", ict = "ICTR", controls = B03$controls,
  template = file.path("mplus", "b4", "s3r_cre_res_pv1.inp"),
  new = c("ind_w", "ind_b", "tot_w", "tot_b", "pm_w", "pm_b", "dind", "dpm"),
  retries = c(m1 = 2, m2 = 1, m3 = 1, m2b = 1, m3b = 1),   # M1 keeps Phase B's E1/E2 rule; the others have no tau01
  tol_retry = 0.05,                                   # gate D tolerance in retried PVs (deviation 3)
  frozen = "ae693a4"
)

# The same MODEL CONSTRAINT in M1, M2 and M3 (spec B). Written in the labels only, so no NEW parameter
# depends on another. Scale: b, c', ind, tot, dind are in PV/10 units (x 10 = points); a, pm, dpm unscaled.
p2_constraint <- function() c(
  "MODEL CONSTRAINT:",
  "  NEW(ind_w ind_b tot_w tot_b pm_w pm_b dind dpm);",
  "  ind_w = aw * bw;                  ! SES -> OTL -> Y, within",
  "  ind_b = ab * bb;                  ! between",
  "  tot_w = aw * bw + cw;             ! total = indirect + direct",
  "  tot_b = ab * bb + cb;",
  "  pm_w = aw * bw / (aw * bw + cw);  ! share via OTL",
  "  pm_b = ab * bb / (ab * bb + cb);",
  "  dind = ab * bb - aw * bw;         ! between minus within, indirect",
  "  dpm = ab * bb / (ab * bb + cb) - aw * bw / (aw * bw + cw);   ! and share")

p2_one <- function(L, pattern) {   # index of the one line matching pattern; stops otherwise
  i <- grep(pattern, L)
  if (length(i) != 1) stop("Expected one line matching '", pattern, "', found ", length(i), ".")
  i
}

# ---- set-up ---------------------------------------------------------------------------------------
p2_names <- function() utils::read.csv(file.path("results", "b", "b_01_variables.csv"))$name

# School-level covariates with missing values (for the FIML auxiliary regressions). Computed from the data
# as in b04_main when data/derived/ is on this machine; otherwise read from the s3r template's auxiliary
# regressions (the cloud). Both must agree when both are available.
p2_l2_missing <- function() {
  L <- readLines(P2$template)
  sec <- L[(p2_one(L, "^  Y WITH s;") + 1):(p2_one(L, "^MODEL CONSTRAINT:") - 1)]
  from_template <- sub("^  (\\S+) ON .*$", "\\1", grep("^  \\S+ ON ", sec, value = TRUE))
  csv <- file.path("data", "derived", paste0(P2$file, ".csv"))
  if (!file.exists(csv)) return(from_template)
  a <- utils::read.csv(csv); s <- a[!duplicated(a$SCHID), ]
  v <- intersect(c("SESB", "OTLB", P2$ict, P2$controls), names(s)); from_data <- v[colSums(is.na(s[, v])) > 0]
  if (!setequal(from_data, from_template))
    stop("School-level missingness differs from the s3r template: data ", paste(from_data, collapse = " "),
         "; template ", paste(from_template, collapse = " "), ". Check data/derived/ (rerun R/b_01?).")
  from_data
}

# ---- inputs ---------------------------------------------------------------------------------------
# M1: the S3-ref input from b04_input's s3r branch, for any outcome, then text-edited: title, FILE,
# the labels cw ([s]) and cb (SESB on its own line), and the MODEL CONSTRAINT. Nothing else changes.
p2_m1_lines <- function(out, k, names, l2_missing) {
  x <- Filter(function(z) identical(z$set, "s3r") && z$k == k, b04_cells())
  if (length(x) != 1) stop("No unique s3r cell for PV", k, " in b04_cells().")
  x <- x[[1]]; x$out <- out; x$name <- sprintf("s3r_%s_res_pv%d", tolower(out), k)
  L <- b04_input(x, names, l2_missing)
  L[1] <- sprintf("TITLE: Paper 2 M1 %s PV%d, S3-ref with labels (observed centring);", out, k)
  L[2] <- "  ! Generated by paper2/R/p2_01_write_inputs.R from R/b_04 (set s3r); exploratory."
  i <- p2_one(L, "^  FILE = "); L[i] <- sprintf("  FILE = \"%s/%s.dat\";", P2$data_rel, P2$file)
  i <- p2_one(L, "^  Y ON SESB ")
  L <- append(L[-i], c("  Y ON SESB (cb);        ! c'_b", sub("^  Y ON SESB ", "  Y ON ", L[i])), after = i - 1)
  i <- p2_one(L, "^  %BETWEEN%")
  L <- append(L, "  [s] (cw);              ! c'_w = gamma10, the mean SES slope", after = i)
  m <- p2_one(L, "^MODEL CONSTRAINT:"); o <- p2_one(L, "^OUTPUT:")
  L[o] <- sub("^OUTPUT: TECH1;$", "OUTPUT: TECH1 TECH3;", L[o])   # TECH3: decision 7 (paper2/decisions.md)
  if (L[o] != "OUTPUT: TECH1 TECH3;") stop("M1: unexpected OUTPUT line in the s3r input: ", L[o])
  c(L[seq_len(m - 1)], p2_constraint(), L[o:length(L)])
}

# M2 (latent centring: SESR, OTLR on both levels) and M3 (observed means: SESW/OTLW within, SESB/OTLB
# between). Random intercept only: no random slope, no ICT moderation, no bridge term. The two differ only
# in the SES and OTL variable names, the WITHIN line and the title. M2B and M3B (deviation 4) are M2 and M3
# without the school covariates (the bare triangle, like-for-like with P0). All four print STANDARDIZED
# results for the R-squares (deviation 5); this does not change the estimates.
# Decision 8 (paper2/decisions.md): M2 only also regresses SESR (between) on the complete covariates, so
# their covariances with latent school SES are free, as with the observed SESB in M3 (df 4 in both).
p2_m23_lines <- function(model, out, k, names, l2_missing) {
  base <- sub("b$", "", model); bare <- grepl("b$", model)
  v <- switch(base, m2 = c(sw = "SESR", ow = "OTLR", sb = "SESR", ob = "OTLR"),
                    m3 = c(sw = "SESW", ow = "OTLW", sb = "SESB", ob = "OTLB"))
  cov <- if (bare) character(0) else c(P2$ict, P2$controls)
  l2 <- c(if (base == "m3") c(v[["sb"]], v[["ob"]]), cov)                            # BETWEEN list
  preds <- c(v[["sb"]], v[["ob"]], cov)                                              # school-level predictors
  miss <- intersect(l2_missing, preds)
  aux <- unlist(lapply(miss, function(z) { p <- setdiff(preds, c(z, miss)); if (length(p)) b02_wrap(sprintf("  %s ON", z), p) }))
  if (length(miss) > 1) aux <- c(aux, unlist(lapply(seq_along(miss)[-length(miss)], function(i)
    sprintf("  %s WITH %s;", miss[i], paste(miss[-(1:i)], collapse = " ")))))
  usev <- c(unique(unname(v)), cov, "Y")                                             # DEFINE variable last
  c(sprintf("TITLE: Paper 2 %s %s PV%d, %srandom intercept (%s centring);", toupper(model), out, k,
            if (bare) "bare " else "", if (base == "m2") "latent" else "observed"),
    "  ! Generated by paper2/R/p2_01_write_inputs.R; exploratory.",
    "DATA:", sprintf("  FILE = \"%s/%s.dat\";", P2$data_rel, P2$file),
    "VARIABLE:", b02_wrap("  NAMES ARE", names), "  MISSING ARE ALL (-999);",
    b02_wrap("  USEVARIABLES =", usev),
    if (base == "m3") b02_wrap("  WITHIN =", c(v[["sw"]], v[["ow"]])), if (length(l2)) b02_wrap("  BETWEEN =", l2),
    "  CLUSTER = SCHID;", "  WEIGHT = W1; BWEIGHT = W2;", "  WTSCALE = UNSCALED; BWTSCALE = UNSCALED;",
    "DEFINE:", sprintf("  Y = %s%d * %d;", out, k, B03$scale),
    "ANALYSIS:", "  TYPE = TWOLEVEL;", "  ESTIMATOR = MLR;",
    "MODEL:", "  %WITHIN%",
    sprintf("  %s ON %s (aw);", v[["ow"]], v[["sw"]]),
    sprintf("  Y ON %s (bw);", v[["ow"]]), sprintf("  Y ON %s (cw);", v[["sw"]]),
    "  %BETWEEN%",
    sprintf("  %s ON %s (ab);", v[["ob"]], v[["sb"]]),
    sprintf("  Y ON %s (bb);", v[["ob"]]), sprintf("  Y ON %s (cb);", v[["sb"]]),
    if (length(cov)) b02_wrap("  Y ON", cov),
    if (model == "m2") b02_wrap(sprintf("  %s ON", v[["sb"]]), setdiff(cov, l2_missing)),   # decision 8
    aux,
    p2_constraint(), "OUTPUT: TECH1 TECH3 STANDARDIZED;")   # TECH3: decision 7
}

p2_cells <- function() {
  g <- expand.grid(k = P2$pvs, out = P2$outcomes, model = P2$models, stringsAsFactors = FALSE)
  g$name <- sprintf("%s_%s_pv%d", g$model, tolower(g$out), g$k)
  g$dir <- file.path(P2$dir, g$model)
  g[, c("model", "out", "k", "name", "dir")]
}
p2_input <- function(model, out, k, names, l2_missing)
  if (model == "m1") p2_m1_lines(out, k, names, l2_missing) else p2_m23_lines(model, out, k, names, l2_missing)

# Writes an input only when its text changed, so an unchanged input keeps its date and its .out is reused.
p2_write_inputs <- function(cells = p2_cells(), names = p2_names(), l2_missing = p2_l2_missing()) {
  for (i in seq_len(nrow(cells))) {
    x <- cells[i, ]; dir.create(x$dir, showWarnings = FALSE, recursive = TRUE)
    L <- p2_input(x$model, x$out, x$k, names, l2_missing)
    if (any(nchar(L) > 90)) stop(x$name, ": a line is longer than 90 characters.")
    f <- file.path(x$dir, paste0(x$name, ".inp"))
    if (!file.exists(f) || !identical(readLines(f, warn = FALSE), L)) writeLines(L, f)
  }
  invisible(cells)
}

# ---- running (MplusAutomation; local, parallel, resume) --------------------------------------------
# A run is to do if its .out has no results or is older than its .inp (resume), or if rerun.
p2_todo <- function(dir, names, rerun = FALSE) {
  inp <- file.path(dir, paste0(names, ".inp")); out <- file.path(dir, paste0(names, ".out"))
  done <- vapply(out, b02_has_results, logical(1)) & file.exists(out) &
    (file.mtime(out) >= file.mtime(inp))
  names[rerun | !done]
}
p2_run_mplus <- function(dir, names, cmd, cores) {
  if (!length(names)) return(invisible(character(0)))
  files <- normalizePath(file.path(dir, paste0(names, ".inp")))
  one <- function(f, cmd) MplusAutomation::runModels(target = f, replaceOutfile = "always", Mplus_command = cmd,
                                                     logFile = NULL, showOutput = FALSE, quiet = TRUE)
  message("Running ", length(files), " models in ", dir, " on ", cores, " cores ...")
  if (cores > 1 && length(files) > 1) {
    cl <- parallel::makeCluster(min(cores, length(files))); on.exit(parallel::stopCluster(cl))
    parallel::parLapplyLB(cl, files, one, cmd = cmd)
  } else lapply(files, one, cmd = cmd)
  invisible(names)
}
# Copy of b03_fix_runs (R/b_03), changed in two ways only: runs go through p2_run_mplus (MplusAutomation),
# and the number of attempts is per model (M1: 2, Phase B's E1/E2 rule; M2/M3: 1, no tau01 to fix).
p2_fix_runs <- function(dir, names, cmd, cores, attempts, rerun = FALSE) {
  for (attempt in seq_len(attempts)) {
    bad <- names[!vapply(names, function(n) b03_final(dir, n)$ok, logical(1))]
    if (!length(bad)) next
    bad <- bad[!file.exists(file.path(dir, paste0(bad, "_r", attempt, ".out"))) | rerun]
    if (!length(bad)) next
    for (n in bad) writeLines(b03_retry_input(readLines(file.path(dir, paste0(n, ".inp"))), attempt),
                              file.path(dir, paste0(n, "_r", attempt, ".inp")))
    message("Retry ", attempt, " for ", length(bad), " runs in ", dir)
    p2_run_mplus(dir, paste0(bad, "_r", attempt), cmd, cores)
  }
}

# ---- main -----------------------------------------------------------------------------------------
p2_main <- function(run = TRUE, cores = max(1, parallel::detectCores() - 2), rerun = FALSE, tol_retry = P2$tol_retry) {
  if (!file.exists(file.path("R", "b_03_models_mplus.R"))) stop("Set the working directory to the repo folder.")
  if (!exists("p2_collect")) source(file.path("paper2", "R", "p2_02_pool.R"))
  cells <- p2_write_inputs()
  message(nrow(cells), " inputs in ", P2$dir, " (", paste(P2$models, collapse = ", "), ").")
  if (run) {
    dat <- file.path("data", "derived", "mplus", paste0(P2$file, ".dat"))
    if (!file.exists(dat)) stop("Run R/b_01 on this machine first: ", dat, " missing.")
    if (!requireNamespace("MplusAutomation", quietly = TRUE)) stop("Install MplusAutomation: install.packages(\"MplusAutomation\")")
    cmd <- b02_find_mplus(); message("Mplus: ", cmd)
    for (m in P2$models) {
      d <- file.path(P2$dir, m); nm <- cells$name[cells$model == m]
      todo <- p2_todo(d, nm, rerun)
      b03_clear_retries(d, todo, rerun = TRUE)   # old retries of runs about to be refitted
      p2_run_mplus(d, todo, cmd, cores)
      p2_fix_runs(d, nm, cmd, cores, attempts = P2$retries[[m]], rerun = rerun)
    }
  }
  pooled <- p2_results(cells, tol_retry = tol_retry)   # paper2/R/p2_02_pool.R: E1 stop, estimates, gate D, pooling
  if (!exists("p2_extras")) source(file.path("paper2", "R", "p2_03_r2_sensitivity.R"))
  p2_extras(pooled)                                     # R-squares, P0 bridge, sensitivity (deviations 4-6)
  invisible(pooled)
}

if (sys.nframe() == 0L) p2_main()
