# Colours, figures and figure captions (ggplot2). Used by plot.lbi() and by the web app.

INK <- "#1d2b33"; TEAL <- "#0b6e75"; RED <- "#b3382c"
STATUS <- c(`Below reference` = RED, `At or above reference` = TEAL)
ZONE <- c(Immature = "#e3a857", `Mature, below optimum` = "#a9cfd0", `Optimum length` = "#3d8f94", `Mega-spawner` = "#123f55")

## ---- Figures ----
no_border <- function() if (utils::packageVersion("ggplot2") >= "4.0.0") list(linewidth = 0) else list(label.size = 0)   # argument was renamed
theme_j <- function(s = 11) theme_classic(base_size = s, base_family = "sans") + theme(axis.text = element_text(colour = "black", size = s * .9),
  axis.line = element_line(linewidth = .4), axis.ticks = element_line(colour = "black", linewidth = .4), legend.position = "bottom", legend.title = element_blank(),
  legend.key.size = unit(.9, "lines"), legend.text = element_text(size = s * .85), plot.margin = margin(6, 10, 4, 6))

fig_main <- function(r, s = 11) {
  l <- r$lh; e <- r$est; t <- r$tab; x <- r$data$length; lo <- .9 * l$lopt; hi <- 1.1 * l$lopt; eps <- 1e-9
  z <- ifelse(x > hi + eps, 4, ifelse(x < l$lm - eps, 1, ifelse(x < lo - eps, 2, 3)))
  h <- aggregate(list(n = r$data$count), list(mid = r$prep$mids[r$prep$bin], zone = factor(names(ZONE)[z], names(ZONE))), sum)
  top <- max(tapply(h$n, h$mid, sum)); right <- max(l$linf, x) ; left <- min(h$mid) - r$width / 2; span <- right - left
  sz <- s / 2.85 * .92; lab <- function(k, nm) { q <- t[t$key == k, ]; sprintf("italic(P)[%s]*' = %s (%s)'", nm, pc(q$value), rng(100 * q$lo, 100 * q$hi, function(v) paste0(round(v), ""))) }
  br <- data.frame(a = c(l$lm, lo, hi), b = c(right, hi, right), y = top * c(1.46, 1.29, 1.12), lab = c(lab("Pmat", "mat"), lab("Popt", "opt"), lab("Pmega", "mega")))
  br$m <- pmin((br$a + br$b) / 2, right - span * .13)
  v <- data.frame(x = c(l$lm, l$lopt, l$linf), lab = c("italic(L)[m]", "italic(L)[opt]", "italic(L)[infinity]"), y = top * 1.68)
  close <- abs(diff(v$x[1:2])) < span * .07; if (close) v$y[2] <- top * 1.78
  ggplot() +
    geom_col(data = h, aes(mid, n, fill = zone), width = r$width * .94, colour = "black", linewidth = .25, position = position_stack(reverse = TRUE)) +
    geom_segment(data = v, aes(x = x, xend = x, y = 0, yend = y - top * .05), linetype = c("dashed", "solid", "dotted"), linewidth = .55) +
    geom_text(data = v, aes(x, y, label = lab), parse = TRUE, size = sz * 1.15) +
    geom_segment(data = br, aes(x = a, xend = b, y = y, yend = y), linewidth = .5) +
    geom_segment(data = data.frame(x = c(br$a, br$b), y = br$y), aes(x = x, xend = x, y = y - top * .02, yend = y + top * .02), linewidth = .5) +
    do.call(geom_label, c(list(data = br, mapping = aes(m, y + top * .075, label = lab), parse = TRUE, size = sz, fill = "white", label.padding = unit(.08, "lines")), no_border())) +
    scale_fill_manual(values = ZONE, drop = FALSE) + scale_x_continuous(breaks = scales::breaks_extended(8), expand = expansion(c(.02, .04))) +
    scale_y_continuous(breaks = function(q) { b <- pretty(c(0, top), 5); b[b <= top * 1.05] }, expand = expansion(c(0, .02)), limits = c(0, top * if (close) 1.86 else 1.76)) +
    labs(x = sprintf("Length (%s)", r$p$unit), y = "Frequency (number)") + theme_j(s) + guides(fill = guide_legend(nrow = if (s < 10) 2 else 1))
}
PM <- c(Pmat = "italic(P)[mat]", Popt = "italic(P)[opt]", Pmega = "italic(P)[mega]", Lc_Lm = "italic(L)[c]/italic(L)[m]", L25_Lm = "italic(L)['25%']/italic(L)[m]",
  Lmax5_Linf = "italic(L)['max5%']/italic(L)[infinity]", L95_Linf = "italic(L)['95%']/italic(L)[infinity]", Lmean_Lopt = "italic(L)[mean]/italic(L)[opt]",
  Lmaxy_Lopt = "italic(L)[maxy]/italic(L)[opt]", Lmean_LFM = "italic(L)[mean]/italic(L)['F=M']")
fig_ref <- function(r, s = 11) {
  t <- r$tab; t$key <- factor(t$key, rev(t$key)); t$status <- factor(names(STATUS)[t$reached + 1], names(STATUS))
  ggplot(t, aes(y = key, colour = status, shape = status)) + geom_vline(xintercept = 1, linetype = "dashed", linewidth = .5) +
    geom_segment(aes(x = lo / ref, xend = hi / ref, yend = key), linewidth = .6, show.legend = FALSE) +
    geom_point(aes(x = lo / ref), shape = "|", size = 3, show.legend = FALSE) + geom_point(aes(x = hi / ref), shape = "|", size = 3, show.legend = FALSE) + geom_point(aes(x = value / ref), size = 2.8) +
    scale_y_discrete(labels = function(k) parse(text = PM[k])) + scale_x_continuous(expand = expansion(c(.02, .05)), limits = c(0, NA)) +
    scale_colour_manual(values = STATUS, drop = FALSE) + scale_shape_manual(values = c(`Below reference` = 15, `At or above reference` = 16), drop = FALSE) +
    labs(x = "Estimate / reference level", y = NULL) + theme_j(s) + theme(axis.text.y = element_text(size = s))
}
cap_main <- function(r) { u <- r$p$unit; sprintf("Length-frequency distribution (n = %s; %s %s classes) with length at first maturity (Lm = %s %s), optimum length (Lopt = %s %s) and asymptotic length (L\u221e = %s %s). Brackets show the share of mature fish (Pmat), fish within 10%% of Lopt (Popt) and mega-spawners above 1.1 Lopt (Pmega), with 95%% bootstrap confidence intervals.",
  format(round(r$n), big.mark = ","), format(r$width), u, f_len(r$lh$lm, u), u, f_len(r$lh$lopt, u), u, f_len(r$lh$linf, u), u) }
cap_ref <- "Length-based indicators relative to their reference levels, with 95% bootstrap confidence intervals. Values to the right of the dashed line meet the reference level (0.9 for Lmean/Lopt and Lmaxy/Lopt)."
save_fig <- function(g, f, ext, h) { w <- 7.09                       # 180 mm, double column
  if (ext == "pdf") ggsave(f, g, width = w, height = h, device = cairo_pdf) else if (ext == "tiff") ggsave(f, g, width = w, height = h, dpi = 600, device = "tiff", compression = "lzw", bg = "white") else
    ggsave(f, g, width = w, height = h, dpi = 600, device = "png", bg = "white") }

