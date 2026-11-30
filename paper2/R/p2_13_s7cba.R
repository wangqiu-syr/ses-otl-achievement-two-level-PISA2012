# Paper 2, decision 10: PM1 refitted to the 2,270 computer-test takers in computer-based mathematics and problem solving.
# Pools the 10 accepted runs in paper2/mplus/s7cba/ (problem solving PV5: its second retry, _r2) next to the full-sample PM1.
# The runs' inputs are committed; Mplus is called only to refit them. Output: paper2/results/p2_s7_cba.csv (Supplement S5, Table S5b).
# In R (repo root):  source("paper2/R/p2_13_s7cba.R"); p2_s7cba()

p2_s7cba <- function(path = "paper2/results/p2_s7_cba.csv") {
  suppressMessages(library(MplusAutomation))
  d <- "paper2/mplus/s7cba"
  files <- list(CMA = sprintf("s7_cma_res_pv%d.out", 1:5), CPR = c(sprintf("s7_cpr_res_pv%d.out", 1:4), "s7_cpr_res_pv5_r2.out"))
  pool <- function(est, se){ m <- length(est); b <- var(est); t <- mean(se^2) + (1 + 1/m) * b; c(est = mean(est), se = sqrt(t)) }
  fs <- read.csv("paper2/results/p2_sensitivity.csv"); fs <- fs[fs$model == "m1", ]
  out <- list()
  for (y in names(files)) {
    p <- lapply(files[[y]], function(f) readModels(file.path(d, f), what = "parameters", quiet = TRUE)$parameters$unstandardized)
    get <- function(h, v, lv) sapply(p, function(x) { r <- x[x$paramHeader == h & x$param == v & x$BetweenWithin == lv, ]; c(r$est, r$se) })
    aw <- get("OTLW.ON", "SESW", "Within"); bw <- get("Y.ON", "OTLW", "Within"); cw <- get("Intercepts", "S", "Between")
    bb <- get("Y.ON", "OTLB", "Between"); cb <- get("Y.ON", "SESB", "Between")
    ab <- fs$est[fs$outcome == y & fs$quantity == "a_b"]
    iew <- aw[1,] * bw[1,] * 10; pmw <- iew / (iew + cw[1,] * 10); ieb <- ab * bb[1,] * 10; pmb <- ieb / (ieb + cb[1,] * 10)
    F <- function(q) fs$est[fs$outcome == y & fs$quantity == q]
    out[[y]] <- data.frame(outcome = y, sample = c("full (PM1)", "2,270 test-takers"),
      a_w = c(F("a_w"), pool(aw[1,], aw[2,])[1]), a_w_se = c(fs$se[fs$outcome==y & fs$quantity=="a_w"], pool(aw[1,], aw[2,])[2]),
      b_w = c(F("b_w"), pool(bw[1,]*10, bw[2,]*10)[1]), b_w_se = c(fs$se[fs$outcome==y & fs$quantity=="b_w"], pool(bw[1,]*10, bw[2,]*10)[2]),
      c_w = c(F("c_w"), pool(cw[1,]*10, cw[2,]*10)[1]), c_w_se = c(fs$se[fs$outcome==y & fs$quantity=="c_w"], pool(cw[1,]*10, cw[2,]*10)[2]),
      ie_w = c(F("a_w")*F("b_w"), mean(iew)), pm_w = c(F("a_w")*F("b_w")/(F("a_w")*F("b_w")+F("c_w")), mean(pmw)),
      a_b = ab, b_b = c(F("b_b"), pool(bb[1,]*10, bb[2,]*10)[1]), b_b_se = c(fs$se[fs$outcome==y & fs$quantity=="b_b"], pool(bb[1,]*10, bb[2,]*10)[2]),
      c_b = c(F("c_b"), pool(cb[1,]*10, cb[2,]*10)[1]), c_b_se = c(fs$se[fs$outcome==y & fs$quantity=="c_b"], pool(cb[1,]*10, cb[2,]*10)[2]),
      ie_b = c(ab*F("b_b"), mean(ieb)), pm_b = c(ab*F("b_b")/(ab*F("b_b")+F("c_b")), mean(pmb)))
  }
  res <- do.call(rbind, out); num <- sapply(res, is.numeric); res[num] <- lapply(res[num], round, 3)
  write.csv(res, path, row.names = FALSE); invisible(res)
}
