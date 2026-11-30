# Paper 2, step 7: model diagrams and the analysis flow, written as Graphviz .dot and rendered from R
# (DiagrammeR::grViz -> DiagrammeRsvg::export_svg -> rsvg::rsvg_png; no system Graphviz needed).
#   paper2/figures/p2_model_<m>.dot/.svg/.png      M1, M3, M3B, M2, M2B: path labels a, b, c' per level
#   paper2/figures/p2_model_<m>_est.dot/.svg/.png  the same with pooled estimates (mathematics)
#   paper2/figures/p2_models_in_flow.dot/...       the analysis flow with the model ladder
#   re-renders p2_flowchart.dot and p2_fig1_triangle_m1.dot
# One style: between panel gold (left), within panel blue (right); squares = observed, circles = latent.
# Every model diagram has the same nodes and edges; what a model does not have is drawn invisible, so the
# node positions are the same in all five and the figures differ only where the models differ.
# Exploratory; never preregistered.
#
# In R (repo root), once:  install.packages(c("DiagrammeR", "DiagrammeRsvg", "rsvg"))
# then:                    source("paper2/R/p2_07_figures.R"); p2_figures()

if (!exists("P2D")) source(file.path("paper2", "R", "p2_05_displays.R"))

P2F <- list(gold = "#c9a227", gold_fill = "#fbf6e6", gold_node = "#fff9e8", grey = "#52514e", iron = "#2a78d6",
            iron_fill = "#eef4fc", cov = "#a9a8a3", d8 = "#b5651d", bg = "#fcfcfb",
            title = c(m1 = "PM1: two-level path model, observed school means, random SES slope, school covariates (the reported model)",
                      m3 = "PM2: two-level path model, observed school means, random intercept, school covariates",
                      m3b = "PM3: two-level path model, observed school means, no school covariates",
                      m2 = "SEM2: two-level SEM, latent school means, school covariates",
                      m2b = "SEM3: two-level SEM, latent school means, no school covariates"))

# Standardized (STDYX) a, b, c' per level: mean over the 5 PVs' final outputs (Mplus prints none for M1).
p2_std <- function(model, out) {
  if (model == "m1") return(NULL)
  v <- if (grepl("^m2", model)) c(s = "SESR", o = "OTLR", sb = "SESR", ob = "OTLR") else c(s = "SESW", o = "OTLW", sb = "SESB", ob = "OTLB")
  per <- vapply(P2$pvs, function(k) {
    f <- b03_final(file.path(P2$dir, model), sprintf("%s_%s_pv%d", model, tolower(out), k))
    p <- MplusAutomation::readModels(f$out, what = "parameters", quiet = TRUE)$parameters$stdyx.standardized
    if (is.null(p)) return(rep(NA_real_, 6))
    g <- function(lev, hdr, par) { z <- p$est[p$BetweenWithin == lev & p$paramHeader == hdr & p$param == par]; if (length(z) == 1) z else NA_real_ }
    c(a_w = g("Within", paste0(v[["o"]], ".ON"), v[["s"]]), b_w = g("Within", "Y.ON", v[["o"]]), c_w = g("Within", "Y.ON", v[["s"]]),
      a_b = g("Between", paste0(v[["ob"]], ".ON"), v[["sb"]]), b_b = g("Between", "Y.ON", v[["ob"]]), c_b = g("Between", "Y.ON", v[["sb"]]))
  }, numeric(6))
  rowMeans(per)
}

# Standardized paths (STDYX, mean over the five PVs) of PM2, PM3, SEM2 and SEM3, six outcomes: Table 7 and Table S4c.
# Same numbers as the earlier paper2/py/std.py (std.json), now in R: paper2/results/p2_std.csv.
p2_std_table <- function(path = file.path(P2$results, "p2_std.csv")) {
  g <- expand.grid(out = names(B03$outcomes), model = c("m3", "m3b", "m2", "m2b"), stringsAsFactors = FALSE)
  s <- do.call(rbind, lapply(seq_len(nrow(g)), function(i) as.data.frame(t(p2_std(g$model[i], g$out[i])))))
  d <- cbind(g[, c("model", "out")], round(s, 4)); utils::write.csv(d, path, row.names = FALSE); invisible(d)
}

# The labels of the six paths: symbols only, or pooled estimates (points) with standardized values in brackets.
p2_path_labels <- function(model, est = FALSE, out = "MAT", d = NULL) {
  sym <- c(a_w = "a<SUB>w</SUB>", b_w = "b<SUB>w</SUB>", c_w = "c′<SUB>w</SUB>", a_b = "a<SUB>b</SUB>", b_b = "b<SUB>b</SUB>", c_b = "c′<SUB>b</SUB>")
  if (!est) return(sym)
  st <- p2_std(model, out)
  vapply(names(sym), function(q) {
    z <- p2_q(d, model, out, q, FALSE); dd <- if (startsWith(q, "a_")) 3 else 1
    s <- if (!is.null(st) && !is.na(st[[q]])) sprintf(" [%s]", p2_f(st[[q]], 2)) else ""
    sprintf("%s = %s%s", sym[[q]], p2_f(z$est, dd), s)
  }, "")
}

p2_model_dot <- function(model, est = FALSE, d = NULL, out = "MAT", title = P2F$title[[model]], show_note = TRUE) {
  latent <- grepl("^m2", model); bare <- grepl("b$", model); m1 <- model == "m1"
  L <- p2_path_labels(model, est, out, d)
  inv <- function(show) if (show) "" else ", style=invis"
  # invisible spacers, one per row (as tall as the tallest node any model has in that row), in both panels:
  # the rows, and so the two panels, have the same height in every model, so the panels are level
  spacers <- function(p) sprintf(
    '    h%s1 [shape=box, width=0.01, height=1.05, fixedsize=true, style=invis, label=""]; h%s2 [shape=box, width=0.01, height=1.05, fixedsize=true, style=invis, label=""]; h%s3 [shape=box, width=0.01, height=0.6, fixedsize=true, style=invis, label=""]; h%s1 -> h%s2 -> h%s3 [style=invis];',
    p, p, p, p, p, p)
  # nodes: between part of SES and OTL: latent circles (M2, M2B) or observed school means (squares)
  bnode <- function(id, name, show_lat) if (show_lat)
    sprintf('    %s [shape=circle, width=1.05, fixedsize=true, label=<<B>%s</B><BR/><FONT POINT-SIZE="8">latent<BR/>school mean</FONT>>, color="%s", fillcolor="%s"];', id, name, P2F$gold, P2F$gold_node) else
    sprintf('    %s [shape=box, width=1.3, label=<<B>%sB</B><BR/><FONT POINT-SIZE="8">observed<BR/>school mean</FONT>>, color="%s", fillcolor="%s"];', id, name, P2F$gold, P2F$gold_node)
  wname <- if (latent) c("SESR", "OTLR") else c("SESW", "OTLW")
  wsub <- if (latent) c("student SES (uncentred;<BR/>split by Mplus)", "student OTL (uncentred;<BR/>FIML: 1/3 missing)") else
    c("student SES, centred<BR/>at the school mean", "student OTL, centred<BR/>(FIML: 1/3 missing)")
  covlab <- paste0("ICT resources · PRIV · TCSH · DISC · COGA", if (m1) "<BR/>SBXI (SESB × ICT)" else "")
  note <- c(
    if (est) sprintf("<B>Estimates:</B> %s, 5 PVs pooled; b, c′ in PISA points; a in OTL units per SD of SES%s", p2_lab(out),
                     if (m1) "" else "; [standardized, STDYX, mean over PVs]"),
    if (m1) "<B>Random SES slope</B> (dot on c′<SUB>w</SUB>): s ON ICT SESB; c′<SUB>w</SUB> = mean slope γ<SUB>10</SUB>",
    if (latent) "<B>Dashed gold lines:</B> one variable; its school part is a latent mean (Lüdtke et al., 2008)",
    if (model == "m2") "<B>Decision 8:</B> latent school SES regressed on ICT, TCSH, DISC, COGA (frees their covariances, as in PM2)",
    if (bare) "<B>No school covariates</B> (decision 4); saturated, df = 0",
    "MLR · TWOLEVEL · weights W1/W2 · FIML · same MODEL CONSTRAINT in every model")
  c(sprintf("// Paper 2, model diagram %s%s. Generated by paper2/R/p2_07_figures.R (p2_figures()); do not edit by hand.", toupper(model), if (est) " with estimates" else ""),
    sprintf("digraph %s {", model),
    sprintf('  graph [rankdir=TB, fontname="Helvetica", fontsize=11, bgcolor="%s", nodesep=0.55, ranksep=0.6, pad=0.35, newrank=true, labelloc=t, labeljust=l,', P2F$bg),
    sprintf('         label=<<B>%s</B><BR/><FONT COLOR="%s" POINT-SIZE="9">squares = observed · circles = latent · gold = between schools · blue = within schools</FONT><BR/> >];', title, P2F$grey),
    sprintf('  node [fontname="Helvetica", fontsize=10, style="filled", color="%s", fillcolor="%s", penwidth=1.1, margin="0.12,0.06"];', P2F$iron, P2F$iron_fill),
    sprintf('  edge [color="%s", arrowsize=0.7, penwidth=1.2, fontname="Helvetica", fontsize=9, fontcolor="%s"];', P2F$grey, P2F$grey),
    "",
    "  subgraph cluster_w {   // defined first: dot puts the first cluster on the right",
    sprintf('    label=<<B>Within schools</B>  <FONT COLOR="%s">(Mplus %%WITHIN%%)</FONT>>; style="rounded,filled"; color="%s"; fillcolor="#ffffff"; margin=26; penwidth=1.4; labelloc=b;', P2F$grey, P2F$grey),
    sprintf('    sesw [shape=box, width=1.5, label=<<B>%s</B><BR/><FONT POINT-SIZE="8">%s</FONT>>];', wname[1], wsub[1]),
    sprintf('    otlw [shape=box, width=1.5, label=<<B>%s</B><BR/><FONT POINT-SIZE="8">%s</FONT>>];', wname[2], wsub[2]),
    '    yw   [shape=box, width=1.3, label=<<B>Y</B><BR/><FONT POINT-SIZE="8">achievement<BR/>(PV / 10)</FONT>>];',
    spacers("w"),
    "    {rank=same; sesw; hw1} {rank=same; otlw; hw2}",
    sprintf("    sesw -> otlw [label=<  %s  >];", L[["a_w"]]),
    sprintf("    otlw -> yw   [label=<  %s  >];", L[["b_w"]]),
    # c'_w through the slope dot in M1; one edge (no dot) in the models without a random slope
    if (m1) c(sprintf('    sdot [shape=point, width=0.11, color="%s", fillcolor="%s"];', P2F$gold, P2F$gold),
              "    {rank=same; sesw; sdot; yw}", "    sesw -> sdot [arrowhead=none];", sprintf("    sdot -> yw   [label=<%s>];", L[["c_w"]])) else
      c("    {rank=same; sesw; yw}", sprintf("    sesw -> yw   [label=<%s>];", L[["c_w"]])),
    "  }",
    "",
    "  subgraph cluster_b {",
    sprintf('    label=<<B>Between schools</B>  <FONT COLOR="%s">(Mplus %%BETWEEN%%)</FONT>>; style="rounded,filled"; color="%s"; fillcolor="%s"; margin=26; penwidth=1.4; labelloc=b;', P2F$grey, P2F$gold, P2F$gold_fill),
    bnode("sesb", "SES", latent), bnode("otlb", "OTL", latent),
    sprintf('    yb   [shape=circle, width=1.05, fixedsize=true, label=<<B>Y</B><BR/><FONT POINT-SIZE="8">random<BR/>intercept</FONT>>, color="%s", fillcolor="%s"];', P2F$gold, P2F$gold_node),
    sprintf('    slope [shape=circle, width=0.8, fixedsize=true, label=<<B>s</B><BR/><FONT POINT-SIZE="8">random<BR/>SES slope</FONT>>, color="%s", fillcolor="%s"%s];', P2F$gold, P2F$gold_node, inv(m1)),
    sprintf('    cov  [shape=box, label=<<FONT POINT-SIZE="8">%s</FONT>>, style="filled,dashed", color="%s", fillcolor="#ffffff"%s];', covlab, P2F$cov, if (bare) ", style=invis" else ""),
    spacers("b"),
    "    {rank=same; sesb; yb}",
    "    {rank=same; sesb; hb1} {rank=same; otlb; hb2} {rank=same; cov; hb3}",
    "    otlb -> cov [style=invis];   // the covariate box on its own row below OTL, so the OTL join can run straight across",
    sprintf("    sesb -> otlb [label=<  %s  >];", L[["a_b"]]),
    sprintf("    otlb -> yb   [label=<  %s  >];", L[["b_b"]]),
    sprintf("    sesb -> yb   [label=<%s>];", L[["c_b"]]),
    sprintf('    yb -> cov [dir=back, style=dashed, color="%s"%s];   // drawn cov -> Y; ranks the box below Y', P2F$cov, if (bare) ", style=invis" else ""),
    sprintf('    sesb -> slope [color="%s"%s];', P2F$grey, inv(m1)),
    sprintf('    cov:w -> slope:s [color="%s", constraint=false%s];   // from the box on the row below, clear of a_b', P2F$grey, inv(m1)),
    sprintf('    sesb -> cov [dir=back, style=dashed, color="%s", fontcolor="%s", penwidth=1.6, constraint=false, label=<<B>decision 8</B>>%s];', P2F$d8, P2F$d8, inv(model == "m2")),
    "  }",
    "",
    "  // panels side by side: between left, within right",
    sprintf("  {rank=same; sesb; yb; sesw; %syw} {rank=same; hb1; hw1} {rank=same; hb2; hw2} {rank=same; hb3; hw3}", if (m1) "sdot; " else ""),
    "  yb -> sesw [style=invis, weight=10];",
    if (m1) sprintf('  slope -> sdot [style=dashed, color="%s", constraint=false];   // s is the slope of c\'_w', P2F$gold),
    "  // one variable at two levels: latent school part joined to its within part (Y always; SES and OTL in M2, M2B)",
    # SES and Y joins arc above the panels (top ports); the OTL join runs across its row (panel titles at the bottom)
    sprintf('  sesb:n -> sesw:n [style=dashed, color="%s", arrowhead=none, constraint=false%s];', P2F$gold, inv(latent)),
    sprintf('  otlb:e -> otlw:w [style=dashed, color="%s", arrowhead=none, constraint=false%s];', P2F$gold, inv(latent)),
    sprintf('  yb:n -> yw:n [style=dashed, color="%s", arrowhead=none, constraint=false];', P2F$gold),
    "",
    if (show_note) c(sprintf('  note [shape=note, style="filled", color="#d9d8d3", fillcolor="#ffffff", fontsize=9, label=<%s<BR ALIGN="LEFT"/>>];',
            paste(note, collapse = '<BR ALIGN="LEFT"/>')),
    "  cov -> note [style=invis, weight=5]; otlw -> note [style=invis, weight=5];"),
    "}")
}

# The analysis flow with the five models as a ladder at the "Mplus runs" step.
p2_flow_dot <- function() {
  sp <- function(id, lab) sprintf('  %s [label=<%s>];', id, lab)
  c("// Paper 2: the analysis flow with the model ladder. Generated by paper2/R/p2_07_figures.R; do not edit by hand.",
    "digraph flow {",
    sprintf('  graph [rankdir=TB, fontname="Helvetica", fontsize=11, bgcolor="%s", nodesep=0.35, ranksep=0.4, pad=0.35, newrank=true, compound=true];', P2F$bg),   # no title in the image (the caption carries it)
    sprintf('  node [shape=box, style="rounded,filled", fontname="Helvetica", fontsize=12, color="%s", fillcolor="%s", penwidth=1.1, margin="0.14,0.07"];', P2F$iron, P2F$iron_fill),
    sprintf('  edge [color="%s", arrowsize=0.7, penwidth=1.0, fontname="Helvetica", fontsize=12, fontcolor="%s"];', P2F$grey, P2F$grey),
    sp("f1", "<B>Data and why they are complex</B><BR/>two-stage sample: weights at both levels · 5 PVs × 6 outcomes · OTL missing for 1/3 (FIML)"),
    sp("f2", "<B>R writes the inputs</B>: 5 models × 6 outcomes × 5 PVs = 150"),
    sp("f3", "<B>Mplus runs</B> (MplusAutomation, local): convergence check per run, retries · PM1 reproduces the earlier two-level analysis"),
    sp("f4", "<B>Pooling</B> over PVs: Rubin's rules, Barnard–Rubin df"),
    sp("f5", "<B>Monte Carlo CIs</B> (10,000 draws per PV): proportions mediated, R², shares of the total variance, ICCs"),
    sp("f6", "<B>Fit</B> (decision 8): χ², CFI, TLI, RMSEA, SRMR, LL, AIC, BIC for all 150 runs"),
    sp("f7", "<B>Contrasts</B>: ΔIE, ΔPM (between − within) · SEM2 − PM2 (latent vs observed means) · Δf (between − within share)"),
    sp("f8", "<B>Displays</B>: model table, tables of effects, fit and R², comparison with the earlier estimates, model diagrams"),
    "  f1 -> f2 -> f3 -> f4 -> f5 -> f6 -> f7 -> f8;",
    "",
    "  subgraph cluster_ladder {",
    sprintf('    label=<<B>The model ladder</B> <FONT POINT-SIZE="9" COLOR="%s">(each arrow names the one thing that changes)</FONT>>; style="rounded,filled"; color="%s"; fillcolor="%s"; margin=18;', P2F$grey, P2F$gold, P2F$gold_fill),
    sprintf('    node [shape=box, style="filled", color="%s", fillcolor="#ffffff", fontsize=11];', P2F$gold),
    '    b2  [label=<<B>Earlier model</B><BR/>observed means, random slope>];',
    '    m1  [label=<<B>PM1</B> = the earlier model with effect labels<BR/>path model, the primary model>];',
    '    m3  [label=<<B>PM2</B><BR/>path model, random intercept>];',
    '    m2  [label=<<B>SEM2</B><BR/>two-level SEM, latent means>];',
    '    m3b [label=<<B>PM3</B><BR/>path model, no covariates>];',
    '    m2b [label=<<B>SEM3</B><BR/>two-level SEM, no covariates>];',
    '    b2 -> m1 [label="  + effect labels"];',
    '    m1 -> m3 [label="  − random slope"];',
    '    m3 -> m2 [label="  path model → two-level SEM"];',
    '    m3 -> m3b [label="  − covariates"];',
    '    m2 -> m2b [label="  − covariates"];',
    '    {rank=same; m3; m2} {rank=same; m3b; m2b}',
    "  }",
    sprintf('  node [shape=note, style="filled", color="%s", fillcolor="#fff6d9", fontsize=11];', P2F$gold),
    '  q12 [label=<<B>RQ1–RQ2</B>: within- and between-school layers,<BR/>ΔIE, ΔPM (PM1)>];',
    '  q3  [label=<<B>RQ3</B>: observed vs latent school means<BR/>PM2 vs SEM2 · PM3 vs SEM3>];',
    '  q4  [label=<<B>RQ4</B>: R² split, and the one-level triangle<BR/>total covariance = within + between (SEM3)>];',
    sprintf('  edge [style=dashed, color="%s"];', P2F$gold),
    "  f3 -> b2 [lhead=cluster_ladder, arrowhead=none];",
    "  m1 -> q12; m3b -> q3; m2b -> q3; m2b -> q4;   // RQ3 below the ladder, between M3B and M2B (its label names both pairs)",
    "}")
}

# Figure 2 of the paper: the analysis procedure in plain language (the paper's terms; no file names, commits or
# internal codes). Main steps down the middle; yellow "Decision" boxes on the right: choices that changed a step (Supplement S2);
# red octagons on the left: stop rules. The supplement keeps the detailed flowchart (p2_flowchart.dot).
p2_procedure_dot <- function() {
  st <- function(id, lab) sprintf('  %s [label=<%s>];', id, lab)
  c("// Paper 2, Figure 2: the analysis procedure. Generated by paper2/R/p2_07_figures.R; do not edit by hand.",
    "digraph procedure {",
    sprintf('  graph [rankdir=TB, fontname="Helvetica", fontsize=11, bgcolor="%s", nodesep=0.4, ranksep=0.32, pad=0.35, newrank=true];', P2F$bg),   # no title in the image: the caption carries it (APA)
    sprintf('  node [shape=box, style="rounded,filled", fontname="Helvetica", fontsize=13, color="%s", fillcolor="%s", penwidth=1.1, margin="0.16,0.08", width=5.8];', P2F$iron, P2F$iron_fill),   # fontsize 13: legible at page width
    sprintf('  edge [color="%s", arrowsize=0.7, penwidth=1.0, fontname="Helvetica", fontsize=12, fontcolor="%s"];', P2F$grey, P2F$grey),
    st("s1", "<B>1  Data</B><BR/>PISA 2012, United States: 4,460 students in 139 schools<BR/>SES composite · OTL: familiarity with mathematics concepts (FAMCONC)<BR/>six domains × five plausible values · weights at both levels"),
    st("s2", "<B>2  Models</B><BR/>two-level path models PM1–PM3 (observed school means)<BR/>two-level SEM, SEM2–SEM3 (latent school means)<BR/>same paths and effects in all: IE, TE, PM, ΔIE, ΔPM"),
    st("s3", "<B>3  Runs</B><BR/>150 runs = 5 models × 6 domains × 5 plausible values<BR/>Mplus 9.1, MLR, two-level, weights at both levels, FIML for missing OTL"),
    st("s4", "<B>4  Convergence check</B><BR/>for every run: no standard-error, non-positive-definite or saddle-point warning<BR/>otherwise rerun with tighter convergence criteria; a PM1 run that still fails:<BR/>rerun with the intercept–slope covariance fixed at 0 · 150 of 150 accepted"),
    sprintf('  s5 [shape=diamond, style="filled", width=3.6, margin="0.04,0.04", label=<<B>5  Reproduction check</B><BR/>does PM1 reproduce the earlier analysis?<BR/>126 of 126 checks agree>];'),
    st("s6", "<B>6  Pooling</B><BR/>over the five plausible values (Rubin's rules) · delta-method 95% CIs for paths, IE, TE and ΔIE"),
    st("s7", "<B>7  Monte Carlo 95% CIs</B><BR/>10,000 draws per plausible value, for PM, ΔPM, the shares of explained variance and the ICCs"),
    st("s8", "<B>8  Model fit and explained variance</B><BR/>fit indices for every run · R² at each level and shares of the total variance"),
    st("s9", "<B>9  Sensitivity</B><BR/>omitted confounders (robustness value, impact threshold)<BR/>other measures: earlier runs (digital reading); another OTL index (mathematics)"),
    st("s10", "<B>10  Decision rule</B><BR/>per outcome and model: larger in points and proportion: ΔIE and ΔPM above 0<BR/>larger in points only: ΔIE above 0, CI of ΔPM includes 0 · not larger: CI of ΔIE includes 0"),
    "  s1 -> s2 -> s3 -> s4 -> s5;",
    '  s5 -> s6 [label="  yes"]; s6 -> s7 -> s8 -> s9 -> s10;',
    "",
    sprintf('  node [shape=box, style="filled", color="%s", fillcolor="#fdf0c4", penwidth=1.4, width=0, margin="0.12,0.06", fontsize=12];', P2F$gold),
    '  n2 [label=<<B>Decision</B><BR/>PM2, PM3, SEM2, SEM3 and the two contrasts<BR/>added after the earlier analysis, before these runs>];',
    '  n5 [label=<<B>Decision</B><BR/>a looser tolerance in runs<BR/>that needed a retry>];',
    '  n7 [label=<<B>Decision</B><BR/>Monte Carlo instead of the delta method<BR/>for proportions (a delta interval passed 1)>];',
    '  n8 [label=<<B>Decision</B><BR/>fit read for every model; SEM2 corrected so that<BR/>school SES is regressed on the school covariates>];',
    '  n9 [label=<<B>Decision</B><BR/>a second OTL index for mathematics<BR/>(Schmidt et al.\'s formal-mathematics index)>];',
    "  {rank=same; s2; n2} {rank=same; s5; n5} {rank=same; s7; n7} {rank=same; s8; n8} {rank=same; s9; n9}",
    sprintf('  edge [style=dashed, color="%s", arrowhead=none];', P2F$gold),
    "  s2 -> n2; s5 -> n5; s7 -> n7; s8 -> n8; s9 -> n9;",
    "",
    '  node [shape=octagon, style="filled", color="#c0392b", fillcolor="#fbeaea", fontsize=12];',
    '  x4 [label=<<B>stop and report</B><BR/>a run still fails>];',
    '  x5 [label=<<B>stop and report</B><BR/>no result is used>];',
    "  {rank=same; x4; s4} {rank=same; x5; s5}",
    '  edge [style=solid, color="#c0392b", arrowhead=normal];',
    '  x4 -> s4 [dir=back, label="  fails  "]; x5 -> s5 [dir=back, label="  no  "];',
    "}")
}

# Render one .dot to .svg and .png (no system Graphviz: viz.js inside DiagrammeR).
p2_render <- function(dot, width = 2000) {
  svg <- p2_svg(dot); base <- sub("\\.dot$", "", dot)
  writeLines(enc2utf8(svg), paste0(base, ".svg"), useBytes = TRUE)
  rsvg::rsvg_png(charToRaw(enc2utf8(svg)), paste0(base, ".png"), width = width)
  invisible(base)
}

# Figure 2 of the paper: PM1 with pooled estimates, one panel per focus domain, stacked. Each panel is a
# model diagram (same layout as p2_model_m1_est); the three SVGs are nested in one SVG and rendered once.
p2_fig_pm1_focus <- function(d = p2_disp_data(), outs = c(MAT = "Mathematics", SCI = "Science", REA = "Print reading"),
                             path = file.path(P2D$fig, "p2_fig_pm1_focus"), width = 2000) {
  svgs <- lapply(seq_along(outs), function(i) {
    o <- names(outs)[i]; f <- sprintf("%s_%s.dot", path, tolower(o))
    ttl <- sprintf("%s%s", if (i == 1) "PM1 (two-level path model) with pooled estimates. " else "", outs[[i]])
    D <- p2_model_dot("m1", TRUE, d, o, title = ttl, show_note = i == length(outs))
    D <- sub(sprintf("</B> %s, 5 PVs pooled", p2_lab(o)), "</B> mathematics, science, print reading (one panel each), 5 PVs pooled", D, fixed = TRUE)   # the one note covers all panels
    writeLines(enc2utf8(D), f, useBytes = TRUE)
    s <- p2_svg(f); s <- sub("^[\\s\\S]*?(<svg )", "\\1", s, perl = TRUE)
    w <- as.numeric(sub('^<svg width="([0-9.]+)pt".*$', "\\1", strsplit(s, "\n")[[1]][1]))
    h <- as.numeric(sub('^.*height="([0-9.]+)pt".*$', "\\1", strsplit(s, "\n")[[1]][1]))
    list(s = s, w = w, h = h)
  })
  W <- max(vapply(svgs, `[[`, 0, "w")); y <- c(0, cumsum(vapply(svgs, `[[`, 0, "h")))
  # nested panels sized in user units (the outer viewBox is in pt numbers): drop "pt", or each panel is scaled by 4/3
  body <- vapply(seq_along(svgs), function(i) {
    s <- sub('^<svg width="([0-9.]+)pt" height="([0-9.]+)pt"', '<svg width="\\1" height="\\2"', svgs[[i]]$s)
    sub("^<svg ", sprintf('<svg x="0" y="%.2f" ', y[i]), s) }, "")
  svg <- c(sprintf('<svg width="%.2fpt" height="%.2fpt" viewBox="0 0 %.2f %.2f" xmlns="http://www.w3.org/2000/svg" xmlns:xlink="http://www.w3.org/1999/xlink">',
                   W, y[length(y)], W, y[length(y)]),
           sprintf('<rect width="100%%" height="100%%" fill="%s"/>', P2F$bg), body, "</svg>")
  svg <- paste(svg, collapse = "\n")
  writeLines(enc2utf8(svg), paste0(path, ".svg"), useBytes = TRUE)
  rsvg::rsvg_png(charToRaw(enc2utf8(svg)), paste0(path, ".png"), width = width)
  invisible(path)
}

# The SVG of one .dot, with the viz.js adaptations below.
p2_svg <- function(dot) {
  for (p in c("DiagrammeR", "DiagrammeRsvg", "rsvg")) if (!requireNamespace(p, quietly = TRUE))
    stop("Install the renderers once: install.packages(c(\"DiagrammeR\", \"DiagrammeRsvg\", \"rsvg\"))")
  L <- readLines(dot, encoding = "UTF-8")
  # viz.js (inside DiagrammeR) differs from system Graphviz in three ways, fixed here, not in the .dot:
  # (1) it puts the first-defined cluster on the LEFT (dot: on the right), so the between cluster goes first;
  L <- L[!grepl("^\\s*//", L)]
  cb <- grep("^  subgraph cluster_b \\{", L); cw <- grep("^  subgraph cluster_w \\{", L)
  if (length(cb) == 1 && length(cw) == 1 && cw < cb) {
    endb <- cb - 1 + which(L[cb:length(L)] == "  }")[1]; endw <- cw - 1 + which(L[cw:length(L)] == "  }")[1]
    L <- c(L[seq_len(cw - 1)], L[cb:endb], L[(endw + 1):(cb - 1)], L[cw:endw], L[(endb + 1):length(L)])
  }
  txt <- paste(L, collapse = "\n")
  # (2) DiagrammeR turns ' into "; (3) rsvg falls back to a wider font than viz.js measures and drops the
  # subscript baseline shift, and it mis-measures lines that switch font: use Arial, write subscripts as _x,
  # and keep bold only where it fills a whole line (names, titles), not where text follows on the line.
  txt <- gsub("'", "&#39;", txt, fixed = TRUE)
  txt <- gsub('fontname="(Inter|Helvetica)"', 'fontname="Arial"', txt)
  txt <- gsub("<SUB>([^<]*)</SUB>", "_\\1", txt)
  txt <- gsub("<B>([^<]*)</B>(?!<BR| ?>)", "\\1", txt, perl = TRUE)
  svg <- DiagrammeRsvg::export_svg(DiagrammeR::grViz(txt))
  # (4) viz.js draws a flat edge between distant nodes of one rank twice (two <path>s in one edge group,
  # no arrowhead): keep the first path only
  gsub("(<path fill=\"none\"[^>]*/>)\n<path fill=\"none\"[^>]*/>\n(?=</g>)", "\\1\n", svg, perl = TRUE)
}

p2_figures <- function(render = TRUE) {
  p2_std_table()
  d <- p2_disp_data(); files <- character(0)
  for (m in c("m1", "m3", "m3b", "m2", "m2b")) for (est in c(FALSE, TRUE)) {
    f <- file.path(P2D$fig, sprintf("p2_model_%s%s.dot", m, if (est) "_est" else ""))
    writeLines(enc2utf8(p2_model_dot(m, est, d)), f, useBytes = TRUE); files <- c(files, f)
  }
  f <- file.path(P2D$fig, "p2_models_in_flow.dot"); writeLines(enc2utf8(p2_flow_dot()), f, useBytes = TRUE); files <- c(files, f)
  f <- file.path(P2D$fig, "p2_fig2_procedure.dot"); writeLines(enc2utf8(p2_procedure_dot()), f, useBytes = TRUE); files <- c(files, f)
  files <- c(files, file.path(P2D$fig, c("p2_flowchart.dot", "p2_fig1_triangle_m1.dot")))
  if (render) { for (f in files) p2_render(f); p2_fig_pm1_focus(d); files <- c(files, file.path(P2D$fig, "p2_fig_pm1_focus.svg")) }
  message("Done: ", length(files), " figures", if (render) " (.dot, .svg, .png)" else " (.dot only)", " in ", P2D$fig)
  invisible(files)
}

if (sys.nframe() == 0L) p2_figures()
