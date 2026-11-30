# Phase B measure construction: SES, OTL and ICT exactly as in Phase A.
# Copied from wangqiu-syr/ses-olt-achievement-TIMSS2011vsPISA2012, R/a2_01_prepare_pisa2012.R
# (main at f30a883), sections "helpers", "student level" and the ICT indicators of "school level".
# The formulas are unchanged; only the code is wrapped in functions. Spec: docs/spec_phase_b.md section 3.
# Sourced by R/b_01; not run on its own.

num   <- function(x) as.numeric(haven::zap_labels(x))
wmean <- function(x, w) { ok <- !is.na(x) & !is.na(w); if (!any(ok)) NA_real_ else sum(x[ok] * w[ok]) / sum(w[ok]) }
wsd   <- function(x, w) { ok <- !is.na(x); m <- wmean(x, w); sqrt(sum(w[ok] * (x[ok] - m)^2) / sum(w[ok])) }
wz    <- function(x, w) (x - wmean(x, w)) / wsd(x, w)

# Student-level measures. d: the merged student-school file; w: W_FSTUWT.
b_student_measures <- function(d, w = num(d$W_FSTUWT)) {
  # SES: mirrors the TIMSS composite (books, parent education, home possessions).
  # Weighted z-scores (US 15-year-old population); mean of available parts if >= 2 of 3; re-standardized.
  zz <- cbind(wz(num(d$ST28Q01), w), wz(num(d$HISCED), w), wz(num(d$HOMEPOS), w))
  ses_raw <- ifelse(rowSums(!is.na(zz)) >= 2, rowMeans(zz, na.rm = TRUE), NA_real_)
  out <- data.frame(
    SCHOOLID = as.character(d$SCHOOLID),
    W_FSTUWT = w,
    SES      = wz(ses_raw, w),
    ESCS     = num(d$ESCS),
    OTL      = num(d$FAMCONC)   # OTL, primary: familiarity with math concepts (ST62)
  )
  # OTL_PT: ST73-76, how often students meet 4 problem types in lessons (Q01) and tests (Q02);
  # 1 = frequently ... 4 = never, reversed so higher = more often; mean of >= 6 of the 8 items.
  pt_items <- paste0("ST7", rep(3:6, each = 2), "Q0", 1:2)
  pt <- sapply(pt_items, function(v) 5 - num(d[[v]]))
  out$OTL_PT  <- ifelse(rowSums(!is.na(pt)) >= 6, rowMeans(pt, na.rm = TRUE), NA_real_)
  out$EXPUREM <- num(d$EXPUREM)   # experience with pure-math tasks at school (ST61)
  out$EXAPPLM <- num(d$EXAPPLM)   # experience with applied-math tasks at school (ST61)
  out
}

# School ICT items, one value per student row (constant within school; Phase A check D3).
# ICT use: share of schoolwork needing the internet, SC13Q01-03 (1 = <10% ... 5 = >75%).
# ICT resources: SC14Q07-09 reversed, higher = fewer shortages. RATCMP15 is not used
# (dropped in Phase A's Model 2: it correlated .12 with the shortage items).
b_ict_items <- function(d) {
  data.frame(
    ICTUSE_LESSON = num(d$SC13Q01),
    ICTUSE_HOMEWK = num(d$SC13Q02),
    ICTUSE_ASSIGN = num(d$SC13Q03),
    ICTRES_COMP   = 5 - num(d$SC14Q07),
    ICTRES_NET    = 5 - num(d$SC14Q08),
    ICTRES_SOFT   = 5 - num(d$SC14Q09),
    W_FSCHWT      = num(d$W_FSCHWT)
  )
}
