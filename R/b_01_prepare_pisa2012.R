# Phase B step 1: student-level analysis files for the two-level models. No outcome model is fitted
# here, so this step may run before the plan is frozen (spec, status block). Spec: docs/spec_phase_b.md
# (sections 3, 5 and 9). Run from the project root:
#   Rscript R/b_01_prepare_pisa2012.R
# or, in RStudio (project = the repo folder), in the Console:
#   source("R/b_01_prepare_pisa2012.R"); b01_main()
#
# Input   data/raw/pisa2012/user_sav/US_PISA_2012_STSCH.sav        the authors' copy (gitignored)
# Outputs (data/ is gitignored; results/b/ holds no student records and is committed)
#   data/derived/b_student.csv, b_school.csv                   every student / school, measures and flags
#   data/derived/b_<ict>_<sample>.csv                          analysis files for R/WeMix (header row)
#   data/derived/mplus/b_<ict>_<sample>.dat, _names.inp         the same for Mplus (no header, missing = -999)
#       ict    = res (ICT resources, H1/H2) | use (ICT use, H3)
#       sample = fiml (primary) | cc (complete cases: cross-check, S2) | cba (sat the computer test: S7)
#                | escs (students with ESCS: S1)
#   results/b/b_01_checks.csv         data checks D0-D7 (spec section 9)
#   results/b/b_01_samples.csv        students and schools per analysis file
#   results/b/b_01_cluster_sizes.csv  students per school, per analysis file (input to R/b_02)
#   results/b/b_01_variables.csv      the analysis variables (Mplus names, at most 8 characters)
#   results/b/data_manifest.csv       raw-file provenance
#   results/b/b_01_data.md            Report 1a. It contains no relationship involving an outcome.

suppressMessages(library(haven))
if (!exists("b_student_measures")) source(file.path("R", "b_measures.R"))  # SES, OTL and ICT items as in Phase A

B01 <- list(
  sav       = "data/raw/pisa2012/user_sav/US_PISA_2012_STSCH.sav",
  sha256    = "b95b4160d190569961e8d98ebe8dcc8e6ee319fa7ea9532ee7d3de0138fcc818",  # Phase A manifest
  min_otl_n = 10,                                                  # spec 3.5 (Phase A rule)
  published = c(MATH = 481, READ = 498, CREA = 511),               # OECD-published US means (D2)
  phase_a   = c(use = 146, res = 139),                              # Phase A school samples (D4)
  n_stu = 4978, n_sch = 162, formid = 2572,
  domains   = c(MATH = "MAT", READ = "REA", CREA = "CRE", SCIE = "SCI", CMAT = "CMA", CPRO = "CPR"),
  controls  = c("PRIV", "TCSH", "DISC", "COGA"),                   # primary level-2 controls (spec 3.6)
  samples   = c("fiml", "cc", "cba", "escs")
)
b01_pv <- function() unlist(lapply(names(B01$domains), function(dom) paste0("PV", 1:5, dom)))
b01_required <- function() c(
  "SCHOOLID", "W_FSTUWT", "W_FSCHWT", "ST28Q01", "HISCED", "HOMEPOS", "ESCS",
  "FAMCONC", "EXPUREM", "EXAPPLM", paste0("ST7", rep(3:6, each = 2), "Q0", 1:2),
  "SC13Q01", "SC13Q02", "SC13Q03", "SC14Q07", "SC14Q08", "SC14Q09", "RATCMP15",
  "SCHLTYPE", "TCSHORT", "DISCLIMA", "COGACT", "SC03Q01", "SCHSIZE", "STRATIO", "STUDREL",
  "FORMID", b01_pv())

# ---- helpers -----------------------------------------------------------------------------------
# z-score across schools (one value per school), weighted by the school weight.
zsch <- function(x, w) { if (sum(!is.na(x)) < 2) return(rep(NA_real_, length(x))); (x - wmean(x, w)) / wsd(x, w) }
# Level-1 conditional weights scaled to sum to the number of analysed students in each school
# (Mplus WTSCALE = CLUSTER); level-2 weights scaled to sum to the number of schools (BWTSCALE = SAMPLE).
scale_w1 <- function(w1raw, school) w1raw * ave(w1raw, school, FUN = length) / ave(w1raw, school, FUN = sum)
scale_w2 <- function(w2raw, school) { first <- !duplicated(school); w2raw * sum(first) / sum(w2raw[first]) }
# Dummies from value labels when the file has them, else from the PISA 2012 codes (rule is reported).
label_dummy <- function(x, yes, no, yes_codes, no_codes) {
  v <- num(x); lab <- attr(x, "labels")
  if (!is.null(lab)) {
    y <- unname(lab[grepl(yes, names(lab), ignore.case = TRUE)])
    n <- unname(lab[grepl(no,  names(lab), ignore.case = TRUE)])
    if (length(y) && length(n)) return(list(value = ifelse(v %in% y, 1, ifelse(v %in% n, 0, NA)), rule = "value labels"))
  }
  list(value = ifelse(v %in% yes_codes, 1, ifelse(v %in% no_codes, 0, NA)),
       rule = sprintf("codes %s = 1, %s = 0 (no usable value labels)", paste(yes_codes, collapse = "/"), paste(no_codes, collapse = "/")))
}
sha256_file <- function(f) {
  if (requireNamespace("digest", quietly = TRUE)) return(digest::digest(file = f, algo = "sha256"))
  if (nzchar(Sys.which("sha256sum"))) return(strsplit(system2("sha256sum", shQuote(f), stdout = TRUE), " ")[[1]][1])
  if (nzchar(Sys.which("shasum"))) return(strsplit(system2("shasum", c("-a", "256", shQuote(f)), stdout = TRUE), " ")[[1]][1])
  NA_character_
}
# Mplus NAMES statement, lines kept under Mplus's 90-character limit.
mplus_names <- function(v) {
  out <- character(0); cur <- "  NAMES ARE"
  for (x in v) if (nchar(cur) + nchar(x) + 1 > 78) { out <- c(out, cur); cur <- paste0("    ", x) } else cur <- paste(cur, x)
  c(out, paste0(cur, ";"), "  MISSING ARE ALL (-999);")
}
fmt <- function(x, d = 2) formatC(x, format = "f", digits = d)

# The analysis variables: Mplus name (<= 8 characters), level, description.
b01_variables <- function() {
  v <- data.frame(name = character(0), level = character(0), description = character(0))
  add <- function(name, level, description) v[nrow(v) + 1, ] <<- list(name, level, description)
  add("SCHID", "id", "School identifier (CLUSTER)"); add("STID", "id", "Student row number (IDVARIABLE)")
  add("W1", "1", "Level-1 weight: W_FSTUWT / W_FSCHWT, scaled to sum to the school's analysed students")
  add("W2", "2", "Level-2 weight: W_FSCHWT, scaled to sum to the number of schools in the file")
  add("W1RAW", "1", "Unscaled conditional weight W_FSTUWT / W_FSCHWT (check E4)"); add("W2RAW", "2", "Unscaled W_FSCHWT (check E4)")
  for (p in list(c("SES", "SES composite"), c("ESC", "ESCS"), c("OTL", "OTL: FAMCONC"), c("OPT", "OTL_PT (ST73-76)"),
                 c("EXP", "EXPUREM"), c("EXA", "EXAPPLM"))) {
    add(paste0(p[1], "W"), "1", paste0(p[2], " minus its observed school mean (group-mean centred)"))
    add(paste0(p[1], "B"), "2", paste0(p[2], ": W_FSTUWT-weighted school mean, grand-mean centred across the file's schools (W_FSCHWT)"))
  }
  add("ICTR", "2", "ICT resources: mean of SC14Q07-09 reversed (all 3 required), z across the file's schools (W_FSCHWT)")
  add("ICTU", "2", "ICT use: mean of SC13Q01-03 (all 3 required), z across the file's schools (W_FSCHWT)")
  add("PRIV", "2", "Private school (SCHLTYPE private independent or government-dependent = 1, public = 0)")
  add("TCSH", "2", "Teacher shortage (TCSHORT), z across the file's schools")
  add("DISC", "2", "Disciplinary climate (DISCLIMA), school mean, z across the file's schools")
  add("COGA", "2", "Cognitive activation (COGACT), school mean, z across the file's schools")
  add("URBAN", "2", "Sensitivity (S12): city or large city (SC03Q01) = 1")
  add("LSIZE", "2", "Sensitivity (S12): log school size (SCHSIZE), z"); add("STRAT", "2", "Sensitivity (S12): student-teacher ratio (STRATIO), z")
  add("STREL", "2", "Sensitivity (S12): teacher-student relations (STUDREL), school mean, z")
  add("CBA", "1", "Sat the computer-based test (FORMID present) = 1"); add("FORM", "1", "FORMID value")
  add("SESR", "1", "SES composite, uncentred (latent centring, B3)"); add("OTLR", "1", "FAMCONC, uncentred (B3)")
  add("DISR", "1", "DISCLIMA, student value (latent aggregation, S3)"); add("COGR", "1", "COGACT, student value (S3)")
  for (dom in names(B01$domains)) for (k in 1:5) add(paste0(B01$domains[[dom]], k), "1", sprintf("PV%d%s / 100", k, dom))
  # Added 2026-11-23 for S3 (spec 3.6 fallback a; deviation 3). Last, so the earlier columns keep their positions.
  for (q in 1:3) add(paste0("IRC", q), "2", sprintf("ICT resources item SC14Q%02d reversed (5 - item; 1-4, unstandardized): indicator of the S3 factor", q + 6))
  v
}

# ---- main --------------------------------------------------------------------------------------
b01_main <- function(sav = B01$sav, derived = "data/derived", results = "results/b", expect_sha = B01$sha256) {
  stopifnot(file.exists(sav))
  for (p in c(derived, file.path(derived, "mplus"), results)) dir.create(p, showWarnings = FALSE, recursive = TRUE)
  d <- read_sav(sav)

  # D7 first: without the variables nothing else can be built.
  miss <- setdiff(b01_required(), names(d))
  if (length(miss)) {
    utils::write.csv(data.frame(check = "D7_variables_present", type = "hard", value = paste(miss, collapse = " "),
                                expected = "none missing", pass = FALSE), file.path(results, "b_01_checks.csv"), row.names = FALSE)
    stop("Variables missing from the file (check D7): ", paste(miss, collapse = ", "),
         ". Add them from the OECD PISA 2012 student or school file (spec 3.6).")
  }

  # ---- students (spec 3.2) ----
  w  <- num(d$W_FSTUWT)
  st <- b_student_measures(d, w)
  sid <- suppressWarnings(as.integer(as.character(d$SCHOOLID)))
  if (anyNA(sid)) sid <- match(as.character(d$SCHOOLID), unique(as.character(d$SCHOOLID)))
  st$SCHID <- sid; st$STID <- seq_len(nrow(d)); st$W_FSCHWT <- num(d$W_FSCHWT)
  st$DISR <- num(d$DISCLIMA); st$COGR <- num(d$COGACT); st$STREL_s <- num(d$STUDREL)
  st$FORM <- num(d$FORMID); st$CBA <- as.integer(!is.na(st$FORM))
  for (dom in names(B01$domains)) for (k in 1:5) st[[paste0(B01$domains[[dom]], k)]] <- num(d[[paste0("PV", k, dom)]]) / 100

  # ---- schools (spec 3.3, 3.6) ----
  ict <- b_ict_items(d)
  const_vars <- c("SC13Q01", "SC13Q02", "SC13Q03", "SC14Q07", "SC14Q08", "SC14Q09", "RATCMP15", "W_FSCHWT",
                  "SCHLTYPE", "TCSHORT", "SC03Q01", "SCHSIZE", "STRATIO")
  by_sch <- split(seq_len(nrow(d)), st$SCHID)
  const_ok <- all(vapply(by_sch, function(i) all(vapply(const_vars, function(v)
    length(unique(num(d[[v]][i]))) == 1, logical(1))), logical(1)))
  smean  <- function(x) vapply(by_sch, function(i) wmean(x[i], w[i]), numeric(1))
  scount <- function(x) vapply(by_sch, function(i) sum(!is.na(x[i])), numeric(1))
  sfirst <- function(x) vapply(by_sch, function(i) x[i[1]], numeric(1))
  priv <- label_dummy(d$SCHLTYPE, "private", "public", c(1, 2), 3)
  urb  <- label_dummy(d$SC03Q01, "city", "village|town", c(4, 5), c(1, 2, 3))
  sch <- data.frame(SCHID = as.integer(names(by_sch)), n_students = lengths(by_sch),
                    n_ses = scount(st$SES), n_escs = scount(st$ESCS), n_otl = scount(st$OTL),
                    n_disc = scount(st$DISR), n_coga = scount(st$COGR), n_strel = scount(st$STREL_s),
                    n_cba = scount(ifelse(st$CBA == 1, 1, NA)),
                    SES_m = smean(st$SES), ESC_m = smean(st$ESCS), OTL_m = smean(st$OTL), OPT_m = smean(st$OTL_PT),
                    EXP_m = smean(st$EXPUREM), EXA_m = smean(st$EXAPPLM),
                    DISC_m = smean(st$DISR), COGA_m = smean(st$COGR), STREL_m = smean(st$STREL_s),
                    W_FSCHWT = sfirst(st$W_FSCHWT), RATCMP15 = sfirst(num(d$RATCMP15)),
                    PRIV = sfirst(priv$value), URBAN = sfirst(urb$value), TCSHORT = sfirst(num(d$TCSHORT)),
                    SCHSIZE = sfirst(num(d$SCHSIZE)), STRATIO = sfirst(num(d$STRATIO)))
  use_items <- sapply(c("ICTUSE_LESSON", "ICTUSE_HOMEWK", "ICTUSE_ASSIGN"), function(v) sfirst(ict[[v]]))
  res_items <- sapply(c("ICTRES_COMP", "ICTRES_NET", "ICTRES_SOFT"), function(v) sfirst(ict[[v]]))
  sch$ICTU_raw <- ifelse(stats::complete.cases(use_items), rowMeans(use_items), NA)
  sch$ICTR_raw <- ifelse(stats::complete.cases(res_items), rowMeans(res_items), NA)
  sch$IRC1 <- res_items[, 1]; sch$IRC2 <- res_items[, 2]; sch$IRC3 <- res_items[, 3]   # S3 factor indicators
  for (dom in names(B01$domains)[1]) for (k in 1:5) sch[[paste0("MATH", k)]] <- smean(num(d[[paste0("PV", k, dom)]]))

  # Inclusion (spec 3.5): Phase A's rule, exactly as R/a2_01 applied it. A school needs >= 10 students
  # with FAMCONC; school means of SES, OTL, ESCS and the math PVs; and complete ICT items. For ICT
  # resources Phase A also required RATCMP15 (its Model 2 file held it), which gives its 139 schools.
  core_ok <- stats::complete.cases(sch[, c("SES_m", "OTL_m", "ESC_m", paste0("MATH", 1:5))])
  sch$enough_otl <- sch$n_otl >= B01$min_otl_n
  sch$in_use <- sch$enough_otl & core_ok & !is.na(sch$ICTU_raw)
  sch$in_res <- sch$enough_otl & core_ok & !is.na(sch$ICTR_raw) & !is.na(sch$RATCMP15)
  sch$in_res_without_ratcmp15 <- sch$enough_otl & core_ok & !is.na(sch$ICTR_raw)   # reported only (D6)
  utils::write.csv(sch, file.path(derived, "b_school.csv"), row.names = FALSE)
  utils::write.csv(st,  file.path(derived, "b_student.csv"), row.names = FALSE)

  # ---- analysis files (spec 3.4, 3.5, 3.6, 5) ----
  vars <- b01_variables(); stopifnot(all(nchar(vars$name) <= 8))
  build <- function(ict_kind, smp) {
    S <- sch[if (ict_kind == "use") sch$in_use else sch$in_res, ]
    if (smp == "cc") S <- S[stats::complete.cases(S[, c("PRIV", "TCSHORT", "DISC_m", "COGA_m")]), ]
    ws <- S$W_FSCHWT
    L2 <- data.frame(SCHID = S$SCHID,
      SESB = S$SES_m - wmean(S$SES_m, ws), ESCB = S$ESC_m - wmean(S$ESC_m, ws), OTLB = S$OTL_m - wmean(S$OTL_m, ws),
      OPTB = S$OPT_m - wmean(S$OPT_m, ws), EXPB = S$EXP_m - wmean(S$EXP_m, ws), EXAB = S$EXA_m - wmean(S$EXA_m, ws),
      ICTR = zsch(S$ICTR_raw, ws), ICTU = zsch(S$ICTU_raw, ws),
      PRIV = S$PRIV, TCSH = zsch(S$TCSHORT, ws), DISC = zsch(S$DISC_m, ws), COGA = zsch(S$COGA_m, ws),
      URBAN = S$URBAN, LSIZE = zsch(log(pmax(S$SCHSIZE, 1)), ws), STRAT = zsch(S$STRATIO, ws), STREL = zsch(S$STREL_m, ws),
      IRC1 = S$IRC1, IRC2 = S$IRC2, IRC3 = S$IRC3)
    keep <- st$SCHID %in% S$SCHID & switch(smp,
      fiml = !is.na(st$SES), cc = !is.na(st$SES) & !is.na(st$OTL),
      cba  = !is.na(st$SES) & st$CBA == 1, escs = !is.na(st$ESCS))
    A <- st[keep, ]; m <- match(A$SCHID, sch$SCHID)
    A$SESW <- A$SES - sch$SES_m[m];      A$ESCW <- A$ESCS - sch$ESC_m[m]; A$OTLW <- A$OTL - sch$OTL_m[m]
    A$OPTW <- A$OTL_PT - sch$OPT_m[m];   A$EXPW <- A$EXPUREM - sch$EXP_m[m]; A$EXAW <- A$EXAPPLM - sch$EXA_m[m]
    A$SESR <- A$SES; A$OTLR <- A$OTL
    A$W1RAW <- A$W_FSTUWT / A$W_FSCHWT; A$W2RAW <- A$W_FSCHWT
    A$W1 <- scale_w1(A$W1RAW, A$SCHID);  A$W2 <- scale_w2(A$W2RAW, A$SCHID)
    A <- cbind(A, L2[match(A$SCHID, L2$SCHID), setdiff(names(L2), "SCHID")])
    A <- A[order(A$SCHID, A$STID), vars$name]
    base <- sprintf("b_%s_%s", ict_kind, smp)
    utils::write.csv(A, file.path(derived, paste0(base, ".csv")), row.names = FALSE)
    num_cols <- vapply(A, is.double, logical(1)); A2 <- A; A2[num_cols] <- lapply(A2[num_cols], round, 6)
    utils::write.table(A2, file.path(derived, "mplus", paste0(base, ".dat")), sep = " ", na = "-999",
                       row.names = FALSE, col.names = FALSE, quote = FALSE)
    writeLines(mplus_names(names(A)), file.path(derived, "mplus", paste0(base, "_names.inp")))
    nj <- as.vector(table(A$SCHID))
    list(summary = data.frame(file = base, ict = ict_kind, sample = smp, schools = length(nj), students = nrow(A),
                              min_per_school = min(nj), median_per_school = stats::median(nj), max_per_school = max(nj),
                              students_with_otl = sum(!is.na(A$OTLW)), private_schools = sum(L2$PRIV == 1, na.rm = TRUE)),
         sizes = as.data.frame(table(size = nj), responseName = "schools"), L2 = L2, S = S)
  }
  runs <- list(); for (ik in c("res", "use")) for (smp in B01$samples) runs[[paste(ik, smp)]] <- build(ik, smp)
  samples <- do.call(rbind, lapply(runs, `[[`, "summary")); rownames(samples) <- NULL
  sizes <- do.call(rbind, lapply(names(runs), function(k) cbind(file = runs[[k]]$summary$file, runs[[k]]$sizes)))
  utils::write.csv(samples, file.path(results, "b_01_samples.csv"), row.names = FALSE)
  utils::write.csv(sizes, file.path(results, "b_01_cluster_sizes.csv"), row.names = FALSE)
  utils::write.csv(vars, file.path(results, "b_01_variables.csv"), row.names = FALSE)

  # ---- checks (spec 9) ----
  pvmean <- function(dom) mean(vapply(1:5, function(k) wmean(num(d[[paste0("PV", k, dom)]]), w), numeric(1)))
  means <- vapply(names(B01$published), pvmean, numeric(1))
  sha <- sha256_file(sav)
  r_ses_escs <- stats::cor(sch$SES_m, sch$ESC_m, use = "complete.obs")
  n_form <- sum(st$CBA == 1)
  pv_form <- vapply(c("CRE", "CMA", "CPR"), function(p) c(present = sum(!is.na(st[[paste0(p, 1)]][st$CBA == 1])),
                                                          missing = sum(!is.na(st[[paste0(p, 1)]][st$CBA == 0]))), numeric(2))
  res_fiml <- runs[["res fiml"]]
  ctl_miss <- vapply(c("PRIV", "TCSHORT", "DISC_m", "COGA_m", "URBAN", "SCHSIZE", "STRATIO", "STREL_m"),
                     function(v) sum(is.na(res_fiml$S[[v]])), numeric(1))
  otl_share <- res_fiml$S$n_otl / res_fiml$S$n_students
  chk <- function(check, type, value, expected, pass) data.frame(check, type, value = as.character(value), expected, pass = unname(pass))
  checks <- rbind(
    chk("D0_sha256", "hard", sha, expect_sha, identical(sha, expect_sha)),
    chk("D1_n_students", "hard", nrow(d), B01$n_stu, nrow(d) == B01$n_stu),
    chk("D1_n_schools", "hard", length(by_sch), B01$n_sch, length(by_sch) == B01$n_sch),
    chk("D2_weighted_math_mean", "hard", fmt(means["MATH"]), "481 +/- 1", abs(means["MATH"] - 481) <= 1),
    chk("D2_weighted_read_mean", "hard", fmt(means["READ"]), "498 +/- 1", abs(means["READ"] - 498) <= 1),
    chk("D2_weighted_crea_mean", "hard", fmt(means["CREA"]), "511 +/- 1", abs(means["CREA"] - 511) <= 1),
    chk("D3_school_vars_constant", "hard", const_ok, "TRUE", const_ok),
    chk("D4_schools_ict_use", "hard", sum(sch$in_use), B01$phase_a[["use"]], sum(sch$in_use) == B01$phase_a[["use"]]),
    chk("D4_schools_ict_resources", "hard", sum(sch$in_res), B01$phase_a[["res"]], sum(sch$in_res) == B01$phase_a[["res"]]),
    chk("D5_r_SES_ESCS_school", "hard", fmt(r_ses_escs, 3), ">= 0.90", r_ses_escs >= 0.90),
    chk("D7_variables_present", "hard", "all", "none missing", TRUE),
    chk("D6_formid_present", "report", n_form, paste(B01$formid, "(Phase A brief)"), NA),
    chk("D6_crea_pv_without_formid", "report", pv_form["missing", "CRE"], "> 0 means imputed (C1)", NA),
    chk("D6_cmat_pv_without_formid", "report", pv_form["missing", "CMA"], "", NA),
    chk("D6_cpro_pv_without_formid", "report", pv_form["missing", "CPR"], "", NA),
    chk("D6_schools_resources_without_ratcmp15_rule", "report", sum(sch$in_res_without_ratcmp15), "", NA),
    chk("D6_private_schools_resources_fiml", "report", res_fiml$summary$private_schools, "", NA),
    chk("D6_otl_share_per_school_min_median_max", "report",
        paste(fmt(min(otl_share)), fmt(stats::median(otl_share)), fmt(max(otl_share))), "", NA),
    chk("D6_private_coding_rule", "report", priv$rule, "", NA),
    chk("D6_urban_coding_rule", "report", urb$rule, "", NA))
  checks <- rbind(checks, do.call(rbind, lapply(names(ctl_miss), function(v)
    chk(paste0("D6_missing_schools_resources_fiml_", v), "report", ctl_miss[[v]], "", NA))))
  rownames(checks) <- NULL
  utils::write.csv(checks, file.path(results, "b_01_checks.csv"), row.names = FALSE)
  utils::write.csv(data.frame(file = sav, bytes = file.size(sav), sha256 = sha, source = "authors' copy",
                              read = as.character(Sys.Date())), file.path(results, "data_manifest.csv"), row.names = FALSE)

  # ---- Report 1a ----
  hard <- checks$type == "hard"
  per_mean <- function(n) paste(min(n), stats::median(n), max(n), sep = " / ")
  S <- res_fiml$S; wsS <- S$W_FSCHWT
  desc <- function(x) c(fmt(wmean(x, wsS)), fmt(wsd(x, wsS)), sum(!is.na(x)))
  l2_rows <- list(c("ICT resources (mean of 3 reversed SC14 items, 1-4)", desc(S$ICTR_raw)),
                  c("ICT use (mean of 3 SC13 items, 1-5)", desc(S$ICTU_raw)),
                  c("School-mean SES composite", desc(S$SES_m)), c("School-mean OTL (FAMCONC)", desc(S$OTL_m)),
                  c("Private (share)", desc(S$PRIV)), c("Teacher shortage (TCSHORT)", desc(S$TCSHORT)),
                  c("School-mean disciplinary climate (DISCLIMA)", desc(S$DISC_m)),
                  c("School-mean cognitive activation (COGACT)", desc(S$COGA_m)),
                  c("City or large city (share)", desc(S$URBAN)), c("School size (SCHSIZE)", desc(S$SCHSIZE)),
                  c("Student-teacher ratio (STRATIO)", desc(S$STRATIO)), c("School-mean teacher-student relations (STUDREL)", desc(S$STREL_m)))
  rep <- c(
    "# Report 1a: Phase B data preparation (US PISA 2012)", "",
    sprintf("Built by `R/b_01_prepare_pisa2012.R` from `%s` on %s. Spec: `docs/spec_phase_b.md` (sections 3, 5, 9).", basename(sav), Sys.Date()), "",
    "**No outcome model and no relationship involving an outcome is computed in this step**, so it can run before the plan is frozen. The only outcome statistics are the weighted national means of check D2.", "",
    "## Checks (spec section 9)", "", sprintf("Hard checks passed: %d of %d.", sum(checks$pass[hard]), sum(hard)), "",
    "| Check | Type | Value | Expected | Pass |", "|---|---|---|---|---|",
    paste0("| ", checks$check, " | ", checks$type, " | ", checks$value, " | ", checks$expected, " | ", ifelse(is.na(checks$pass), "", checks$pass), " |"), "",
    "## Analysis files (spec 3.5)", "",
    "`fiml` = primary (all students with SES in included schools; OTL may be missing). `cc` = complete cases (OTL present; schools with all four primary controls), for the Mplus–WeMix cross-check and S2. `cba` = students who sat the computer-based test (FORMID present), for S7. `escs` = students with ESCS, for S1.", "",
    "| File | Schools | Students | Students per school (min / median / max) | Students with OTL | Private schools |", "|---|---|---|---|---|---|",
    paste0("| ", samples$file, " | ", samples$schools, " | ", samples$students, " | ", samples$min_per_school, " / ", samples$median_per_school, " / ",
           samples$max_per_school, " | ", samples$students_with_otl, " | ", samples$private_schools, " |"), "",
    "## Computer-based test and plausible values (check C1)", "",
    sprintf("- FORMID is present for %d students (expected %d from Phase A's brief).", n_form, B01$formid),
    "", "| Domain (PV1) | PVs among students with FORMID | PVs among students without FORMID |", "|---|---|---|",
    sprintf("| %s | %d | %d |", c("Digital reading", "Computer-based math", "Problem solving"), pv_form["present", ], pv_form["missing", ]), "",
    "PVs among students without FORMID can only come from PISA's conditioning model (spec 3.1, `docs/check_c1_cba.md`).", "",
    "## Level-2 variables, ICT resources sample (`res_fiml`, raw scale, W_FSCHWT-weighted across schools)", "",
    "| Variable | Mean | SD | Schools with data |", "|---|---|---|---|",
    vapply(l2_rows, function(r) paste0("| ", paste(r, collapse = " | "), " |"), ""), "",
    sprintf("- Coding: private from SCHLTYPE by %s; city from SC03Q01 by %s.", priv$rule, urb$rule),
    sprintf("- Students per school behind each school mean (min / median / max): SES %s; OTL %s; DISCLIMA %s; COGACT %s; STUDREL %s.",
            per_mean(S$n_ses), per_mean(S$n_otl), per_mean(S$n_disc), per_mean(S$n_coga), per_mean(S$n_strel)),
    sprintf("- Schools that would enter the ICT resources sample without Phase A's RATCMP15 requirement: %d (the spec keeps Phase A's %d; spec 3.5).",
            sum(sch$in_res_without_ratcmp15), B01$phase_a[["res"]]), "",
    "## Files", "",
    "- Analysis files: `data/derived/b_<ict>_<sample>.csv` (R, WeMix) and `data/derived/mplus/b_<ict>_<sample>.dat` with `_names.inp` (Mplus). Gitignored.",
    "- Variables: `results/b/b_01_variables.csv`. Students per school: `results/b/b_01_cluster_sizes.csv` (input to `R/b_02`).")
  writeLines(rep, file.path(results, "b_01_data.md"))
  invisible(list(checks = checks, samples = samples))
}

if (sys.nframe() == 0L) {
  out <- b01_main()
  hard <- out$checks$type == "hard"
  cat(sprintf("Hard checks passed: %d of %d\n", sum(out$checks$pass[hard]), sum(hard)))
  print(out$checks[hard, ], row.names = FALSE)
  print(out$samples, row.names = FALSE)
}
