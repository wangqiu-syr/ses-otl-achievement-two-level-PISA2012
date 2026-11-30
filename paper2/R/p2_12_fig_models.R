# Paper 2, Figures 1-3: the path diagrams of PM1, PM2 and SEM2, one file each.
# An R port (grid graphics) of the earlier paper2/figures/p2_fig1_paper.py, same coordinates (inches),
# so the paper's figures are made by code, not cropped from a composite.
# In R (repo root):  source("paper2/R/p2_12_fig_models.R"); p2_fig_models()
# Output: paper2/figures/p2_fig1a_pm1.png, p2_fig1b_pm2.png, p2_fig1c_sem2.png (300 dpi, 6.5 in wide).

P2FM <- list(dir = file.path("paper2", "figures"), family = "Arial", W = 6.5,
             PH = c(PM1 = 4.1, PM2 = 3.6, SEM2 = 3.6, PM3 = 3.6, SEM3 = 3.6),
             file = c(PM1 = "p2_fig1a_pm1.png", PM2 = "p2_fig1b_pm2.png", SEM2 = "p2_fig1c_sem2.png",
                      PM3 = "p2_figS4_pm3.png", SEM3 = "p2_figS4_sem3.png"),
             GOLD = "#c9a227", GOLDFILL = "#fff9e8", GOLDBG = "#fbf6e6", BLUE = "#2a78d6", BLUEFILL = "#eef4fc",
             GREY = "#52514e", LGREY = "#a9a8a3", SLOPE = "#8a6d0b",
             NODE_FS = 10, SUB_FS = 9, PATH_FS = 10, PANEL_FS = 10.5)

p2fm_lwd <- function(pt) pt * 96 / 72                  # matplotlib points -> R lwd (1/96 in)
p2fm_arrow <- function() grid::arrow(angle = 26.6, length = grid::unit(6 / 72, "inches"), type = "closed")

# a node: box or ellipse, with a bold title and an optional subtitle
p2fm_node <- function(x, y, title, sub, kind, level, w = 1.2, h = 0.6) {
  g <- P2FM; col <- if (level == "B") g$GOLD else g$BLUE; fill <- if (level == "B") g$GOLDFILL else g$BLUEFILL
  if (kind == "box") {
    grid::grid.rect(x, y, w, h, default.units = "native", gp = grid::gpar(col = col, fill = fill, lwd = p2fm_lwd(1)))
  } else {
    t <- seq(0, 2 * pi, length.out = 200)
    grid::grid.polygon(x + w / 2 * cos(t), y + h / 2 * sin(t), default.units = "native",
                       gp = grid::gpar(col = col, fill = fill, lwd = p2fm_lwd(1)))
  }
  if (!is.null(sub)) {
    two <- grepl("\n", sub)
    grid::grid.text(title, x, y + if (two) 0.13 else 0.08, default.units = "native",
                    gp = grid::gpar(fontsize = g$NODE_FS, fontface = "bold"))
    grid::grid.text(sub, x, y - if (two) 0.08 else 0.1, default.units = "native",
                    gp = grid::gpar(fontsize = g$SUB_FS, lineheight = 0.9))
  } else {
    grid::grid.text(title, x, y, default.units = "native", gp = grid::gpar(fontsize = g$NODE_FS, fontface = "bold"))
  }
  list(x = x, y = y, w = w, h = h, kind = kind)
}

# where a line from the node's centre in direction (dx, dy) leaves its outline
p2fm_edge <- function(n, dx, dy) {
  r <- sqrt(dx^2 + dy^2); ux <- dx / r; uy <- dy / r
  t <- if (n$kind == "box") min(if (ux != 0) (n$w / 2) / abs(ux) else Inf, if (uy != 0) (n$h / 2) / abs(uy) else Inf)
       else 1 / sqrt((ux / (n$w / 2))^2 + (uy / (n$h / 2))^2)
  c(n$x + ux * t, n$y + uy * t)
}

# a straight or arced (matplotlib arc3) line, with or without an arrowhead
p2fm_line <- function(p, q, col = P2FM$GREY, lty = "solid", head = TRUE, rad = 0, lw = 1.1) {
  if (rad == 0) { xs <- c(p[1], q[1]); ys <- c(p[2], q[2]) } else {
    cx <- (p[1] + q[1]) / 2 + rad * (q[2] - p[2]); cy <- (p[2] + q[2]) / 2 - rad * (q[1] - p[1])
    s <- seq(0, 1, length.out = 60)
    xs <- (1 - s)^2 * p[1] + 2 * (1 - s) * s * cx + s^2 * q[1]
    ys <- (1 - s)^2 * p[2] + 2 * (1 - s) * s * cy + s^2 * q[2]
  }
  grid::grid.lines(xs, ys, default.units = "native", arrow = if (head) p2fm_arrow() else NULL,
                   gp = grid::gpar(col = col, fill = col, lty = lty, lwd = p2fm_lwd(lw), linejoin = "mitre"))
}
p2fm_link <- function(a, b, ...) p2fm_line(p2fm_edge(a, b$x - a$x, b$y - a$y), p2fm_edge(b, a$x - b$x, a$y - b$y), ...)
p2fm_label <- function(x, y, s, col = P2FM$GREY, fs = P2FM$PATH_FS, hjust = 0.5)
  grid::grid.text(s, x, y, hjust = hjust, default.units = "native", gp = grid::gpar(col = col, fontsize = fs, lineheight = 0.9))

p2fm_panel <- function(model) {
  g <- P2FM; PH <- g$PH[[model]]; pm1 <- model == "PM1"; latent <- model %in% c("SEM2", "SEM3")
  nocov <- model %in% c("PM3", "SEM3")
  DASH <- "42"; CDASH <- "32"; y0 <- 0
  bx0 <- 0.05; bx1 <- 3.40; wx0 <- 3.55; wx1 <- 6.45; ytop <- y0 + PH - 0.35
  for (b in list(list(bx0, bx1, g$GOLD, g$GOLDBG, "Between schools"), list(wx0, wx1, g$GREY, "#ffffff", "Within schools"))) {
    grid::grid.roundrect((b[[1]] + b[[2]]) / 2, (y0 + 0.05 + ytop) / 2, b[[2]] - b[[1]], ytop - y0 - 0.05,
                         default.units = "native", r = grid::unit(0.12, "inches"),
                         gp = grid::gpar(col = b[[3]], fill = b[[4]], lwd = p2fm_lwd(1.2)))
    grid::grid.text(b[[5]], (b[[1]] + b[[2]]) / 2, y0 + 0.2, default.units = "native",
                    gp = grid::gpar(fontsize = g$PANEL_FS, fontface = "bold"))
  }
  yr1 <- ytop - 0.55; yr2 <- ytop - if (pm1) 2.0 else 1.7
  kind_b <- if (latent) "latent" else "observed"; shape_b <- if (latent) "ellipse" else "box"
  wb <- if (latent) 1.35 else 1.2; hb <- if (latent) 0.72 else 0.62
  sesb <- p2fm_node(0.8, yr1, "SES", sprintf("(%s\nschool mean)", kind_b), shape_b, "B", wb, hb)
  otlb <- p2fm_node(0.8, yr2, "OTL", sprintf("(%s\nschool mean)", kind_b), shape_b, "B", wb, hb)
  yb <- p2fm_node(2.55, yr1, "Achievement", "(school mean)", "ellipse", "B", 1.45, 0.62)
  wsub <- if (latent) "(within-school\npart)" else "(centered at\nschool mean)"   # latent school means: the within-school part
  sesw <- p2fm_node(4.25, yr1, "SES", wsub, "box", "W", 1.2, 0.62)
  otlw <- p2fm_node(4.25, yr2, "OTL", wsub, "box", "W", 1.2, 0.62)
  yw <- p2fm_node(5.8, yr1, "Achievement", NULL, "box", "W", 1.1, 0.5)
  ymid <- (yr1 + yr2) / 2
  p2fm_link(sesb, otlb); p2fm_label(0.66, ymid, quote(a[italic(B)]))
  p2fm_link(otlb, yb); p2fm_label(1.93, ymid + 0.05, quote(b[italic(B)]))
  p2fm_link(sesb, yb); p2fm_label(1.65, yr1 + 0.13, quote("c′"[italic(B)]))
  p2fm_link(sesw, otlw); p2fm_label(4.11, ymid, quote(a[italic(W)]))
  p2fm_link(otlw, yw); p2fm_label(5.35, ymid + 0.05, quote(b[italic(W)]))
  sx <- 5.03
  if (pm1) {
    p2fm_line(p2fm_edge(sesw, 1, 0), c(sx, yr1), head = FALSE)
    p2fm_line(c(sx, yr1), p2fm_edge(yw, -1, 0))
    grid::grid.circle(sx, yr1, r = grid::unit(2.5 / 72, "inches"), default.units = "native",
                      gp = grid::gpar(col = g$GOLD, fill = g$GOLD))
    p2fm_label(5.04, yr1 + 0.15, quote("c′"[italic(W)]))
  } else {
    p2fm_link(sesw, yw); p2fm_label(5.04, yr1 + 0.13, quote("c′"[italic(W)]))
  }
  # covariates (they predict school-mean achievement only; none in PM3 and SEM3)
  if (!nocov) {
  covs <- c("private school", "teacher shortage", "disciplinary climate", "cognitive activation", "ICT resources")
  if (pm1) covs <- c(covs, "SES × ICT resources")
  ch <- 0.145 * length(covs) + 0.1; cx <- if (pm1) 1.8 else 2.55; cy <- y0 + 0.38 + ch / 2
  grid::grid.rect(cx, cy, 1.4, ch, default.units = "native", gp = grid::gpar(col = g$LGREY, fill = "white", lty = CDASH, lwd = p2fm_lwd(0.9)))
  grid::grid.text(paste(covs, collapse = "\n"), cx, cy, default.units = "native", gp = grid::gpar(fontsize = g$SUB_FS, lineheight = 0.95))
  ctop <- cy + ch / 2
  if (pm1) p2fm_line(c(2.1, ctop), p2fm_edge(yb, -0.1, -1), col = g$LGREY, lty = CDASH)
  else p2fm_line(c(cx, ctop), p2fm_edge(yb, 0, -1), col = g$LGREY, lty = CDASH)
  }
  # one variable at two levels (dashed gold): achievement always; SES and OTL with latent school means
  p2fm_line(c(yb$x + 0.25, yb$y + yb$h / 2 - 0.02), c(yw$x, yw$y + yw$h / 2), col = g$GOLD, lty = DASH, head = FALSE, rad = -0.2)
  if (latent) {
    p2fm_line(c(sesb$x, sesb$y + sesb$h / 2), c(sesw$x, sesw$y + sesw$h / 2), col = g$GOLD, lty = DASH, head = FALSE, rad = -0.16)
    p2fm_line(p2fm_edge(otlb, 1, 0), p2fm_edge(otlw, -1, 0), col = g$GOLD, lty = DASH, head = FALSE)
  }
  if (pm1) {
    s <- p2fm_node(3.0, yr1 - 0.88, "s", "random\nSES slope", "ellipse", "B", 0.76, 0.76)
    p2fm_link(sesb, s)
    p2fm_label(1.45, yr1 - 0.44, "school SES", fs = g$SUB_FS)
    p2fm_line(c(cx + 0.7, cy + 0.25), p2fm_edge(s, -0.3, -1))
    p2fm_label(3.08, yr1 - 1.62, "ICT\nresources", fs = g$SUB_FS)
    # dashed gold: s is the random slope of c'_W (out of s, under the within-school SES box, up to the dot)
    yl <- yr1 - 0.47; p0 <- p2fm_edge(s, 1, 0.6)
    grid::grid.lines(c(p0[1], 3.75, sx), c(p0[2], yl, yl), default.units = "native", gp = grid::gpar(col = g$GOLD, lty = DASH, lwd = p2fm_lwd(1.4)))
    p2fm_line(c(sx, yl), c(sx, yr1 - 0.07), col = g$GOLD, lty = DASH, lw = 1.4)
    p2fm_label(4.33, yl - 0.11, "random slope", col = g$SLOPE, fs = g$SUB_FS, hjust = 0)
    p2fm_label(4.33, yl - 0.29, quote(of ~ "c′"[italic(W)]), col = g$SLOPE, fs = g$SUB_FS, hjust = 0)
  }
}

p2_fig_models <- function(models = names(P2FM$PH), dpi = 300) {
  files <- character(0)
  for (m in models) {
    f <- file.path(P2FM$dir, P2FM$file[[m]]); PH <- P2FM$PH[[m]]
    H <- if (m == "PM1") P2FM$H_PM1 else PH - 0.22   # PM1: the authors' layout; others: trim the band above the arcs
    grDevices::png(f, width = P2FM$W, height = H, units = "in", res = dpi, type = "cairo", family = P2FM$family, bg = "white")
    grid::grid.newpage()
    grid::pushViewport(grid::viewport(xscale = c(0, P2FM$W), yscale = c(0, H)))
    if (m == "PM1") p2fm_panel_pm1() else p2fm_panel(m)
    grDevices::dev.off(); files <- c(files, f)
  }
  message("Figures 1-3: ", paste(files, collapse = ", "))
  invisible(files)
}

# PM1 in the authors' layout (their redraw of 2026-11-28, fewer crossing lines): s beside school SES,
# school-mean achievement level with school OTL, the within-school triangle lower. Coordinates in inches.
P2FM$H_PM1 <- 3.92
p2fm_panel_pm1 <- function() {
  g <- P2FM; H <- g$H_PM1; DASH <- "42"; CDASH <- "32"
  Y <- function(px) H - px * 0.00739; X <- function(px) px * 0.00739
  for (b in list(list(X(8), X(458), g$GOLD, g$GOLDBG, "Between schools"), list(X(476), X(868), g$GREY, "#ffffff", "Within schools"))) {
    grid::grid.roundrect((b[[1]] + b[[2]]) / 2, (Y(12) + Y(518)) / 2, b[[2]] - b[[1]], Y(12) - Y(518),
                         default.units = "native", r = grid::unit(0.12, "inches"), gp = grid::gpar(col = b[[3]], fill = b[[4]], lwd = p2fm_lwd(1.2)))
    grid::grid.text(b[[5]], (b[[1]] + b[[2]]) / 2, Y(495), default.units = "native", gp = grid::gpar(fontsize = g$PANEL_FS, fontface = "bold"))
  }
  sesb <- p2fm_node(X(102), Y(90), "SES", "(observed\nschool mean)", "box", "B", 1.12, 0.59)
  otlb <- p2fm_node(X(102), Y(285), "OTL", "(observed\nschool mean)", "box", "B", 1.12, 0.59)
  s    <- p2fm_node(X(380), Y(85), "s", "random\nSES slope", "ellipse", "B", 0.74, 0.74)
  yb   <- p2fm_node(X(330), Y(288), "Achievement", "(school mean)", "ellipse", "B", 1.29, 0.52)
  sesw <- p2fm_node(X(570), Y(238), "SES", "(centered at\nschool mean)", "box", "W", 1.18, 0.56)
  yw   <- p2fm_node(X(781), Y(243), "Achievement", NULL, "box", "W", 1.09, 0.46)
  otlw <- p2fm_node(X(570), Y(425), "OTL", "(centered at\nschool mean)", "box", "W", 1.18, 0.56)
  p2fm_link(sesb, s);    p2fm_label(X(265), Y(76), "school SES", fs = g$SUB_FS)
  p2fm_link(sesb, otlb); p2fm_label(X(86), Y(190), quote(a[italic(B)]))
  p2fm_link(sesb, yb);   p2fm_label(X(238), Y(180), quote("c\u2032"[italic(B)]))
  p2fm_link(otlb, yb);   p2fm_label(X(212), Y(305), quote(b[italic(B)]))
  # covariates -> school-mean achievement (dashed grey); ICT resources -> s
  covs <- c("private school", "teacher shortage", "disciplinary climate", "cognitive activation", "ICT resources", "SES \u00d7 ICT resources")
  cx <- X(330); cy <- Y(405); ch <- 0.145 * length(covs) + 0.1
  grid::grid.rect(cx, cy, 1.29, ch, default.units = "native", gp = grid::gpar(col = g$LGREY, fill = "white", lty = CDASH, lwd = p2fm_lwd(0.9)))
  grid::grid.text(paste(covs, collapse = "\n"), cx, cy, default.units = "native", gp = grid::gpar(fontsize = g$SUB_FS, lineheight = 0.95))
  p2fm_line(c(cx, cy + ch / 2), p2fm_edge(yb, 0, -1), col = g$LGREY, lty = CDASH)
  # ICT resources -> s: up the right of the achievement ellipse, then to the bottom of s
  sb <- p2fm_edge(s, X(436) - s$x, Y(300) - s$y)
  grid::grid.lines(c(cx + 1.29 / 2, X(436), sb[1]), c(cy + 0.1, Y(300), sb[2]), default.units = "native", arrow = p2fm_arrow(),
                   gp = grid::gpar(col = g$GREY, fill = g$GREY, lwd = p2fm_lwd(1.1), linejoin = "mitre"))
  p2fm_label(2.93, 2.56, "ICT\nresources", fs = g$SUB_FS, hjust = 1)
  # within schools
  dot <- c(X(678), yw$y)
  p2fm_line(p2fm_edge(sesw, 1, 0), dot, head = FALSE)
  p2fm_line(dot, p2fm_edge(yw, -1, 0))
  grid::grid.circle(dot[1], dot[2], r = grid::unit(2.5 / 72, "inches"), default.units = "native", gp = grid::gpar(col = g$GOLD, fill = g$GOLD))
  p2fm_label(4.91, yw$y - 0.17, quote("c\u2032"[italic(W)]))
  p2fm_link(sesw, otlw); p2fm_label(X(553), Y(330), quote(a[italic(W)]))
  p2fm_link(otlw, yw);   p2fm_label(X(722), Y(330), quote(b[italic(W)]))
  # dashed gold: from s along the top and down to the dot (the random slope of c'_W)
  p0 <- p2fm_edge(s, 1, 0.45); ytop <- Y(38)
  grid::grid.lines(c(p0[1], X(500), X(678)), c(p0[2], ytop, ytop), default.units = "native", gp = grid::gpar(col = g$GOLD, lty = DASH, lwd = p2fm_lwd(1.4)))
  p2fm_line(c(X(678), ytop), c(X(678), dot[2] + 0.06), col = g$GOLD, lty = DASH, lw = 1.4)
  # dashed gold: achievement at both levels (school-mean ellipse to within-school box), as in Figures 2-3
  p2fm_line(p2fm_edge(yb, 0.5, 1), c(yw$x - 0.3, yw$y + yw$h / 2), col = g$GOLD, lty = DASH, head = FALSE, rad = -0.25)
  p2fm_label(X(585), Y(314), "random slope", col = g$SLOPE, fs = g$SUB_FS, hjust = 0)
  p2fm_label(X(585), Y(336), quote(of ~ "c\u2032"[italic(W)]), col = g$SLOPE, fs = g$SUB_FS, hjust = 0)
}