# FishLBI 2.3: length-based indicators for fish and shrimp. Run with shiny::runApp()
library(shiny); library(bslib); library(ggplot2)
source("R/lbi.R", encoding = "UTF-8")

## ---- Citation (edit here) ----
APP <- list(author = "Ragavan, N.", year = "2026", version = "2.3",
  title = "FishLBI: Length-based indicators for data-limited fish and shrimp stocks",
  place = "Department of Fisheries, University of Jaffna, Sri Lanka",
  url = "https://oj3chj-ragavan-nadarajah.shinyapps.io/FishLBI/")   # used when the app runs on your own computer
cite_text <- function(url = APP$url) sprintf("%s (%s). %s (Version %s) [Web application]. %s. %s", APP$author, APP$year, APP$title, APP$version, APP$place, url)

INK <- "#1d2b33"; TEAL <- "#0b6e75"; RED <- "#b3382c"
STATUS <- c(`Below reference` = RED, `At or above reference` = TEAL)
ZONE <- c(Immature = "#e3a857", `Mature, below optimum` = "#a9cfd0", `Optimum length` = "#3d8f94", `Mega-spawner` = "#123f55")

## ---- Figures ----
NO_BORDER <- if (packageVersion("ggplot2") >= "4.0.0") list(linewidth = 0) else list(label.size = 0)   # argument was renamed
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
    do.call(geom_label, c(list(data = br, mapping = aes(m, y + top * .075, label = lab), parse = TRUE, size = sz, fill = "white", label.padding = unit(.08, "lines")), NO_BORDER)) +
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

## ---- Tables ----
i_ <- function(a, b) HTML(sprintf("<i>%s</i><sub>%s</sub>", a, b)); sl <- function(a, b) HTML(paste0(a, "/", b))
NM <- list(Pmat = i_("P", "mat"), Popt = i_("P", "opt"), Pmega = i_("P", "mega"), Lc = i_("L", "c"), L25 = i_("L", "25%"), Lmax5 = i_("L", "max5%"), L95 = i_("L", "95%"),
  Lmean = i_("L", "mean"), Lmaxy = i_("L", "maxy"), Lm = i_("L", "m"), Lopt = i_("L", "opt"), Linf = i_("L", "\u221e"), LFM = i_("L", "F=M"))
RN <- list(Pmat = NM$Pmat, Lc_Lm = sl(NM$Lc, NM$Lm), L25_Lm = sl(NM$L25, NM$Lm), Popt = NM$Popt, Lmean_Lopt = sl(NM$Lmean, NM$Lopt), Lmaxy_Lopt = sl(NM$Lmaxy, NM$Lopt),
  Pmega = NM$Pmega, Lmax5_Linf = sl(NM$Lmax5, NM$Linf), L95_Linf = sl(NM$L95, NM$Linf), Lmean_LFM = sl(NM$Lmean, NM$LFM))
# italic L and P with subscripts, from plain text such as "Lmean/LF=M"
sym <- function(s) { for (k in c("LF=M", "Lmax5%", "L25%", "L95%", "Lmaxy", "Lmean", "Lmax", "Lopt", "L\u221e", "Lc", "Lm")) s <- gsub(paste0("(?<![A-Za-z>])", k, "(?![A-Za-z0-9])"), sprintf("<i>L</i><sub>%s</sub>", substring(k, 2)), s, perl = TRUE)
  for (k in c("Pmat", "Popt", "Pmega")) s <- gsub(k, sprintf("<i>P</i><sub>%s</sub>", substring(k, 2)), s); HTML(s) }
INFO <- list(   # description, equation, ratio
  Pmat = c("Share of the catch that is mature", "N(L \u2265 Lm) \u00f7 N \u00d7 100", ""),
  Lc_Lm = c("Length at first capture: where fishing starts", "Lc = first class with n \u2265 0.5 \u00d7 n of the tallest class", "Lc/Lm"),
  L25_Lm = c("Length below which 25% of the catch falls", "L25% = 25th percentile of length", "L25%/Lm"),
  Popt = c("Share of the catch at optimum length", "N(0.9 Lopt \u2264 L \u2264 1.1 Lopt) \u00f7 N \u00d7 100", ""),
  Lmean_Lopt = c("Average length of the fully caught fish, for best yield", "Lmean = mean of L \u2265 Lc", "Lmean/Lopt"),
  Lmaxy_Lopt = c("Length class that gives the most catch weight", "Lmaxy = class with the highest n \u00d7 L\u00b3", "Lmaxy/Lopt"),
  Pmega = c("Share of mega-spawners: large, old fish", "N(L > 1.1 Lopt) \u00f7 N \u00d7 100", ""),
  Lmax5_Linf = c("Average length of the largest 5% of fish", "Lmax5% = mean of the largest 5%", "Lmax5%/L\u221e"),
  L95_Linf = c("Length below which 95% of the catch falls", "L95% = 95th percentile of length", "L95%/L\u221e"),
  Lmean_LFM = c("Average length of the fully caught fish, for sustainable fishing", "LF=M = 0.75 Lc + 0.25 L\u221e (when M/K = 1.5)", "Lmean/LF=M"))
tbl <- function(head, rows, class = "") div(class = "table-responsive", tags$table(class = paste("table align-middle", class), tags$thead(tags$tr(lapply(head, tags$th))), tags$tbody(rows)))
ci_txt <- function(t) if (is_prop(t$key)) sprintf("%s (%s)", pc(t$value), rng(100 * t$lo, 100 * t$hi, function(v) round(v))) else sprintf("%s (%s)", fmt(t$value), rng(t$lo, t$hi))
LCOL <- c(RED, RED, INK, TEAL, TEAL)
tab1 <- function(r) tbl(c("Indicator", "Description", "Equation", "Indicator ratio", "Estimate", "95% CI", "Reference level"), lapply(1:10, function(i) { t <- r$tab[i, ]; pr <- is_prop(t$key); u <- r$p$unit; n <- INFO[[t$key]]
  tags$tr(tags$th(scope = "row", NM[[t$est]]), tags$td(n[1]), tags$td(sym(n[2])), tags$td(if (nzchar(n[3])) sym(n[3]) else "\u2013"), tags$td(class = "nw", if (pr) pc(t$value) else paste(f_len(t$len, u), u)),
    tags$td(class = "nw", if (pr) paste0(rng(100 * t$lo, 100 * t$hi, function(v) round(v)), "%") else rng(t$len_lo, t$len_hi, function(v) f_len(v, u))), tags$td(sym(ref_level(r, i)))) }))
tab2 <- function(r) { m <- meaning(r); tbl(c("Comparison", "Estimate (95% CI)", "Reference", "Probability below", "Probability at or above", "What this means"),
  c(lapply(1:10, function(i) { t <- r$tab[i, ]; k <- strsplit(m[i], ": ", fixed = TRUE)[[1]]
    tags$tr(tags$th(scope = "row", RN[[t$key]]), tags$td(class = "nw", ci_txt(t)), tags$td(class = "nw", REF_RATIO[[t$key]]), tags$td(prob(t$p_below)), tags$td(prob(t$p_above)),
      tags$td(tags$b(style = paste0("color:", LCOL[level(t$p_below)]), paste0(k[1], ". ")), sym(paste(k[-1], collapse = ": ")))) }),
    list(tags$tr(class = "overall", tags$th(scope = "row", "Overall"), tags$td(colspan = 5, overall2(r)))))) }
life_tbl <- function(p) { l <- life_history(p); s <- life_source(p); f <- function(x) paste(f_len(x, p$unit), p$unit)
  tbl(c("Value", "Used", "Source"), Map(function(a, b, c) tags$tr(tags$th(scope = "row", a), tags$td(b), tags$td(sym(c))), list(NM$Linf, NM$Lm, NM$Lopt, "M/K"), list(f(l$linf), f(l$lm), f(l$lopt), fmt(l$mk)), as.list(s))) }
note1 <- "N: number of fish measured. n: number of fish in a length class. L: length."
note2 <- sprintf("How to read the probabilities: the app repeats the analysis %s times, each time with a new draw of your fish and slightly different life-history values. A probability below of 75%% means that 75%% of the repeats fell below the reference. The closer it is to 100%% or 0%%, the surer the result. Near 50%%, the estimate is about equal to the reference.", format(RUNS, big.mark = ","))
caution_html <- function(z) if (length(z)) div(class = "caution", tags$h3("About your data"), tags$ul(lapply(z, function(x) tags$li(sym(x)))))
cite_html <- function(url) div(class = "cite", tags$b("Please cite this app: "), cite_text(url))

## ---- Learn ----
ref_ <- function(txt, url) tags$a(href = url, target = "_blank", txt, .noWS = "outside")
C <- list(froese = ref_("Froese 2004", "https://doi.org/10.1111/j.1467-2979.2004.00144.x"), ices = ref_("ICES 2015", "https://archimer.ifremer.fr/doc/00586/69843/67738.pdf"),
  fb = ref_("Froese and Binohlan 2000", "https://doi.org/10.1111/j.1095-8649.2000.tb00870.x"), bh = ref_("Beverton and Holt 1957", "https://doi.org/10.1007/978-94-011-2106-4"),
  jar = ref_("Jardim et al. 2015", "https://doi.org/10.1016/j.fishres.2014.11.013"), ef = ref_("Efron 1979", "https://doi.org/10.1214/aos/1176344552"), kell = ref_("Kell et al. 2022", "https://doi.org/10.1093/icesjms/fsac043"))
P_ <- function(...) p(..., .noWS = "inside")
refs <- tags$ul(lapply(list(
  list("Beverton RJH, Holt SJ (1957). On the Dynamics of Exploited Fish Populations. Reprinted 1993, Springer. ", "https://doi.org/10.1007/978-94-011-2106-4"),
  list("Efron B (1979). Bootstrap methods: another look at the jackknife. The Annals of Statistics 7:1\u201326. ", "https://doi.org/10.1214/aos/1176344552"),
  list("Froese R (2004). Keep it simple: three indicators to deal with overfishing. Fish and Fisheries 5:86\u201391. ", "https://doi.org/10.1111/j.1467-2979.2004.00144.x"),
  list("Froese R, Binohlan C (2000). Empirical relationships to estimate asymptotic length, length at first maturity and length at maximum yield per recruit in fishes, with a simple method to evaluate length frequency data. Journal of Fish Biology 56:758\u2013773. ", "https://doi.org/10.1111/j.1095-8649.2000.tb00870.x"),
  list("ICES (2015). Report of WKLIFE V. ICES CM 2015/ACOM:56. ", "https://archimer.ifremer.fr/doc/00586/69843/67738.pdf"),
  list("Jardim E, Azevedo M, Brites NM (2015). Harvest control rules for data limited stocks using length-based reference points and survey biomass indices. Fisheries Research 171:12\u201319. ", "https://doi.org/10.1016/j.fishres.2014.11.013"),
  list("Kell LT, Minto C, Gerritsen HD (2022). Evaluation of the skill of length-based indicators to identify stock status and trends. ICES Journal of Marine Science 79:1202\u20131216. ", "https://doi.org/10.1093/icesjms/fsac043")),
  function(z) tags$li(z[[1]], tags$a(href = z[[2]], target = "_blank", "Link"))))
learn <- div(class = "learn",
  h2("The theory"),
  P_("A stock that is fished hard has few old, large fish, so its mean length falls as mortality rises (", C$bh, "). The lengths in the catch therefore carry information about fishing pressure."),
  P_(sym("Three lengths of the species give the scale. Fish mature at Lm. An unfished year class reaches its greatest weight at Lopt. Growth stops near L\u221e. Sustainable fishing lets fish spawn, lets them grow, and keeps the large spawners ("), C$froese, ")."),
  h2("How Table 1 is estimated"),
  P_(sym("The app counts the fish in each length class and applies the equations below. Pmat, Popt and Pmega follow "), C$froese, ". The other indicators follow ", C$ices, "."),
  tbl(c("Indicator", "Equation", "Indicator ratio", "Reference level", "Source"), lapply(LBI$key, function(k) { n <- INFO[[k]]; tags$tr(tags$th(scope = "row", NM[[LBI$est[LBI$key == k]]]), tags$td(sym(n[2])), tags$td(if (nzchar(n[3])) sym(n[3]) else "\u2013"), tags$td(REF_RATIO[[k]]),
    tags$td(if (k %in% c("Pmat", "Popt")) C$froese else if (k == "Pmega") tagList(C$froese, "; ", C$ices) else if (k == "Lmean_LFM") tagList(C$ices, "; ", C$jar) else C$ices)) })),
  P_(tags$b("Missing life-history values. "), "The app estimates them with these equations. Logs are base 10 and lengths are in cm; mm are converted for you. The first two equations were fitted to fishes, so for shrimp enter measured values."),
  tbl(c("Value", "Equation", "Uncertainty in each run", "Source"), list(
    tags$tr(tags$th(NM$Linf), tags$td(sym("log L\u221e = 0.044 + 0.9841 log Lmax")), tags$td("s.e. 0.074 (log scale)"), tags$td(C$fb)),
    tags$tr(tags$th(NM$Lm), tags$td(sym("log Lm = 0.8979 log L\u221e \u2212 0.0782, or your ratio \u00d7 L\u221e")), tags$td("s.e. 0.127 (log scale); ratio CV 10%"), tags$td(C$fb)),
    tags$tr(tags$th(NM$Lopt), tags$td(sym("Lopt = L\u221e \u00d7 3 \u00f7 (3 + M/K)")), tags$td(sym("Follows L\u221e and M/K")), tags$td(C$froese)),
    tags$tr(tags$th("M/K"), tags$td("1.5 when not known"), tags$td("CV 10%"), tags$td(C$kell)), tags$tr(tags$th("Values you enter"), tags$td("Used as given"), tags$td("CV 5%"), tags$td("App setting")))),
  P_(tags$b("95% CI. "), sprintf("The app redraws your fish with replacement, varies the life-history values, and recalculates every indicator. It repeats this %s times. The middle 95%% of the results is the 95%% CI. This is the bootstrap (", format(RUNS, big.mark = ",")), C$ef, "). The CV values are settings of this app."),
  h2("How Table 2 is estimated"),
  P_("Each estimate is divided by its reference length to give the indicator ratio. The ratio is then compared with the reference level from ", C$ices, " or ", C$froese, "."),
  tags$ul(tags$li(tags$b("Probability below: "), "the share of bootstrap runs in which the indicator is below its reference."), tags$li(tags$b("Probability at or above: "), "the share of runs that reach it. The two add up to 100%."),
    tags$li(tags$b("Wording: "), "\"Below\" or \"Above\" means a probability of 90% or more. \"Probably\" means 65% to 90%. \"At the reference\" means that the two sides are nearly equal (35% to 65%). These limits are settings of this app.")),
  P_(tags$b("The MSY reference. "), sym("Mean length and mortality are linked by Z/K = (L\u221e \u2212 Lmean) \u00f7 (Lmean \u2212 Lc) ("), C$bh, sym("). Fishing at F = M is used as a proxy for MSY. Putting Z = 2M into the equation gives the mean length expected at that level (LF=M):")),
  p(class = "eq", sym("LF=M = (L\u221e \u00d7 K/M + 2 Lc) \u00f7 (K/M + 2)")), P_(sym("With M/K = 1.5 this becomes 0.75 Lc + 0.25 L\u221e ("), C$jar, "; ", C$ices, sym("). A mean length below LF=M points to F above the MSY proxy.")),
  h2("Limits"), P_("The methods assume a stable stock, a sample that represents the catch, and gear that can catch large fish. The 95% CI treats fish as independent, so it can be too narrow when many fish come from the same catch. Analyse males and females separately if they grow differently. Trends over several years are more reliable than one comparison with a reference level (", C$kell, ")."),
  h2("References"), refs)

css <- "
body{color:#1d2b33} h2{font-size:1.25rem;font-weight:650;margin:1.7rem 0 .6rem} h3{font-size:1.02rem;font-weight:650}
.bslib-page-title{font-size:1.1rem!important;padding:.45rem 1.2rem!important;margin:0} .bslib-page-fill .navbar{padding:0}
.bslib-sidebar-layout>.sidebar>.sidebar-content{padding:.7rem 1.1rem 0!important;gap:0!important}
.sidebar .step{font-weight:650;margin:0 0 .3rem;font-size:1rem} .sidebar .note{font-size:.83rem;margin:0 0 .35rem;line-height:1.35} .sidebar .shiny-input-container{margin-bottom:0!important}
.sidebar .form-control,.sidebar .btn-file{padding:.22rem .5rem;font-size:.9rem;min-height:0} .sidebar .input-group{margin-bottom:.15rem} .sidebar .progress{height:4px;margin:0;font-size:0} .sidebar .shiny-file-input-progress{margin:0 0 .2rem}
.sidebar label.control-label{font-size:.87rem;margin:0} .two{display:grid;grid-template-columns:1fr 1fr;gap:1rem;align-items:start;margin:.15rem 0 .25rem} .two .shiny-options-group{display:flex;gap:.8rem;padding-top:.15rem} .two .radio-inline,.two .form-check{margin:0}
.lrow{display:grid;grid-template-columns:1fr 118px;align-items:center;min-height:33px;border-bottom:1px solid #edf1f2;font-size:.9rem} .lrow .checkbox,.lrow .form-check{margin:0;min-height:0} .lrow .checkbox label{margin:0} .est{color:#53636b;font-size:.84rem;text-align:right;display:block}
.gobox{position:sticky;bottom:0;background:var(--bslib-sidebar-bg,#fff);padding:.55rem 0 .7rem;margin-top:.3rem;z-index:2} .gobox .btn{font-weight:600}
.err{color:#b3382c;font-weight:600;font-size:.87rem;margin:0 0 .35rem;line-height:1.3} hr{margin:.5rem 0!important}
.table{font-size:.93rem} .table td,.table th{font-variant-numeric:tabular-nums} .nw{white-space:nowrap} .table thead th{font-weight:600;color:#53636b;vertical-align:bottom} .table tbody th{font-weight:650;white-space:nowrap} .overall td,.overall th{background:#eaf3f3!important}
.caution{background:#fdf4e3;border-radius:6px;padding:1rem 1.2rem;margin:1.4rem 0;max-width:85ch} .caution ul{margin:0;padding-left:1.1rem} .caution li{margin-bottom:.35rem}
.cite{border-top:1px solid #d5dde0;margin-top:2rem;padding-top:.9rem;color:#42525a;font-size:.92rem;max-width:95ch;overflow-wrap:anywhere}
.how{max-width:80ch;padding-left:1.3rem} .how li{margin-bottom:.6rem} .key{max-width:80ch} .main .note,.cap{color:#53636b;max-width:85ch} .cap{font-size:.93rem;margin-top:.4rem} .eq{font-size:1.1rem;padding:.2rem 0 .2rem 1.5rem}
.learn p,.learn ul{max-width:80ch} .stale{background:#fdf4e3;border-radius:6px;padding:.6rem 1rem;margin-bottom:1rem}
@media(min-width:768px){.bslib-sidebar-layout>.sidebar{position:sticky;top:0;align-self:start;height:auto;max-height:100vh;overflow-y:auto}}
@media(max-width:767px){body.bslib-page-fill,body{height:auto!important;min-height:100vh;overflow:visible!important} .bslib-sidebar-layout.bslib-sidebar-layout.bslib-sidebar-layout>.main{overflow:visible!important;height:auto!important;max-height:none!important} .bslib-sidebar-layout.bslib-sidebar-layout.bslib-sidebar-layout{height:auto!important;flex:none!important;overflow:visible!important} .bslib-sidebar-layout.bslib-sidebar-layout.bslib-sidebar-layout.bslib-sidebar-layout{display:grid!important;grid-template-columns:minmax(0,1fr)!important;grid-template-rows:auto auto!important} .bslib-sidebar-layout>.sidebar{grid-row:1!important;grid-column:1!important;max-height:none!important;overflow:visible!important;border-bottom:1px solid #d5dde0!important} .bslib-sidebar-layout>.main{grid-row:2!important;grid-column:1!important} .gobox{position:static} .main .table{min-width:760px}}"

lrow <- function(id, label) div(class = "lrow", checkboxInput(paste0("h_", id), HTML(label), FALSE, width = "100%"),
  div(conditionalPanel(sprintf("input.h_%s", id), numericInput(id, NULL, NA, min = 0, width = "100%")), conditionalPanel(sprintf("!input.h_%s", id), span(class = "est", textOutput(paste0("e_", id), inline = TRUE)))))
ui <- page_sidebar(title = "FishLBI 2.3", window_title = "FishLBI 2.3", fillable = FALSE, theme = bs_theme(version = 5, primary = TEAL), tags$head(tags$style(HTML(css))),
  sidebar = sidebar(width = 370, open = "always",
    p(class = "step", "1. Length data"), fileInput("file", NULL, accept = c(".xlsx", ".xls", ".csv"), width = "100%", placeholder = "Excel or CSV"),
    p(class = "note", "Templates: ", tags$a(href = "template_raw_lengths.xlsx", download = NA, "raw lengths", .noWS = "outside"), ", ", tags$a(href = "template_length_and_count.xlsx", download = NA, "length and count", .noWS = "outside"), ". Or ", tags$a(id = "ex", href = "#", class = "action-button", "try the example", .noWS = "outside"), "."),
    uiOutput("datainfo"), div(class = "two", radioButtons("unit", "Unit", c("cm", "mm"), inline = TRUE), uiOutput("binui")), uiOutput("classinfo"), hr(),
    p(class = "step", "2. Life history"), p(class = "note", "Tick each value you have and type it. The rest is estimated."),
    lrow("linf", "Asymptotic length, <i>L</i><sub>\u221e</sub>"), lrow("lm", "Length at maturity, <i>L</i><sub>m</sub>"), lrow("lopt", "Optimum length, <i>L</i><sub>opt</sub>"), lrow("mk", "M/K ratio"),
    lrow("lmax", "Largest known, <i>L</i><sub>max</sub>"), lrow("ratio", "<i>L</i><sub>m</sub>/<i>L</i><sub>\u221e</sub>, related species"),
    div(class = "gobox", uiOutput("problem"), actionButton("go", "Start analysis", class = "btn-primary w-100"))),
  uiOutput("stale"),
  navset_underline(id = "tab",
    nav_panel("How it works", h2("Life-history values matter most"),
      p(class = "key", sym("Every indicator is compared with a length of your species: Lm, Lopt or L\u221e. If you enter values measured for your own stock, the results are more reliable and the 95% CI is narrower. If you leave a value out, the app estimates it from a general equation, and the uncertainty grows.")),
      h2("Steps"), tags$ol(class = "how",
        tags$li(tags$b("Upload lengths. "), "Use one column of raw lengths, or two columns with ", tags$b("length", .noWS = "outside"), " (class midpoint) and ", tags$b("count", .noWS = "outside"), ". Choose cm or mm."),
        tags$li(tags$b("Set the length interval. "), sprintf("The app asks for this only when you upload raw lengths. Use at least %d length classes, and preferably about %d. If the graph shows many small peaks, use a wider interval.", MIN_CLASSES, AIM_CLASSES)),
        tags$li(tags$b("Enter life history. "), "Tick the values you have."),
        tags$li(tags$b("Start analysis. "), "Table 1 gives the indicators. Table 2 compares them with their reference levels and explains what each result means."))),
    nav_panel("Results", uiOutput("results")), nav_panel("Graphs", uiOutput("graphs")), nav_panel("Learn", learn)),
  uiOutput("cite"))

KEYS <- c(linf = "L\u221e", lm = "Lm", lopt = "Lopt", mk = "M/K", lmax = "Lmax", ratio = "Lm/L\u221e")
server <- function(input, output, session) {
  num <- function(x) if (is.null(x) || length(x) != 1) NA_real_ else x
  url <- reactive({ h <- session$clientData$url_hostname; if (is.null(h) || grepl("^(127\\.|localhost|0\\.0)", h)) APP$url else paste0(session$clientData$url_protocol, "//", h, session$clientData$url_pathname) })
  output$cite <- renderUI(cite_html(url()))
  src <- reactiveVal("none"); observeEvent(input$file, src("file"))
  observeEvent(input$ex, { src("ex"); updateRadioButtons(session, "unit", selected = "cm")
    for (k in names(KEYS)) updateCheckboxInput(session, paste0("h_", k), value = k %in% c("linf", "lm", "mk"))
    for (k in c("linf", "lm", "mk")) updateNumericInput(session, k, value = c(linf = 40, lm = 20, mk = 1.5)[[k]]) })
  dat <- reactive({ if (src() == "none") return(list(msg = "Upload your length data first.", wait = TRUE)); if (src() == "ex") return(list(ok = clean_data(example_raw())))
    f <- input$file$datapath
    tryCatch({ d <- if (grepl("xlsx?$", input$file$name, TRUE)) as.data.frame(suppressMessages(readxl::read_excel(f, .name_repair = "minimal"))) else read_text(paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n"))
      list(ok = clean_data(d)) }, error = function(e) list(msg = conditionMessage(e))) })
  output$datainfo <- renderUI({ d <- dat(); if (!is.null(d$ok)) { x <- d$ok$data
      p(class = "note", tags$b(sprintf("%s%s fish, %s to %s. %s", if (src() == "ex") "Example (invented): " else "", format(round(sum(x$count)), big.mark = ","), format(min(x$length)), format(max(x$length)), if (d$ok$grouped) "Length and count." else "Raw lengths."))) } else if (is.null(d$wait)) p(class = "err", d$msg) })
  output$binui <- renderUI({ d <- dat()$ok; if (!is.null(d) && !d$grouped) numericInput("width", "Length interval", suggest_width(d$data$length), min = 0, width = "100%") })
  raw <- reactive({ d <- dat()$ok; !is.null(d) && !d$grouped })
  output$classinfo <- renderUI({ d <- dat()$ok; if (is.null(d)) return(NULL); if (d$grouped) return(p(class = "note", sprintf("Your file has %d classes of %s %s.", round(diff(range(d$data$length)) / d$width) + 1, format(d$width), input$unit)))
    w <- num(input$width); if (has(w) && w > 0) p(class = "note", sprintf("This gives %d classes. Use at least %d, preferably about %d.", n_classes(d$data$length, w), MIN_CLASSES, AIM_CLASSES)) })

  par <- reactive({ g <- function(k) if (isTRUE(input[[paste0("h_", k)]])) num(input[[k]]) else NA_real_
    d <- dat()$ok; lx <- g("lmax"); smp <- !has(lx); list(unit = input$unit, linf = g("linf"), lmax = if (!smp) lx else if (is.null(d)) NA_real_ else max(d$data$length), lm = g("lm"), ratio = g("ratio"), lopt = g("lopt"), mk = g("mk"), lmax_sample = smp) })
  blank <- reactive({ z <- names(KEYS)[sapply(names(KEYS), function(i) isTRUE(input[[paste0("h_", i)]]) && !has(num(input[[i]])))]; if (length(z)) paste("Type a value for", paste(KEYS[z], collapse = ", "), "or untick it.") })
  life <- reactive({ p <- par(); if (!(has(p$linf) || has(p$lmax)) || !is.null(check_life(p))) NULL else life_history(p) })
  est <- function(k) renderText({ l <- life(); if (is.null(l)) "to be estimated" else paste0("\u2248 ", if (k == "mk") fmt(l$mk, 1) else paste(f_len(l[[k]], input$unit), input$unit)) })
  for (k in c("linf", "lm", "lopt", "mk")) local({ kk <- k; output[[paste0("e_", kk)]] <- est(kk) })
  output$e_lmax <- renderText("optional"); output$e_ratio <- renderText("optional")

  problem <- reactive({ d <- dat(); if (is.null(d$ok)) return(d$msg); if (!is.null(b <- blank())) return(b); if (!is.null(m <- check_life(par()))) return(m)
    if (raw()) { w <- num(input$width); if (!has(w) || w <= 0) return("Type the length interval."); k <- n_classes(d$ok$data$length, w)
      if (k < MIN_CLASSES) return(sprintf("Only %d length classes. Use a smaller interval to get at least %d.", k, MIN_CLASSES)); if (k > 200) return("More than 200 length classes. Use a larger interval.") }; NULL })
  output$problem <- renderUI(if (!is.null(problem()) && is.null(dat()$wait) && !is.null(dat()$ok)) p(class = "err", problem()))
  snap <- reactive(list(d = dat()$ok, p = par(), w = if (raw()) num(input$width)))

  used <- reactiveVal(NULL); res <- reactiveVal(NULL)
  observeEvent(input$go, { if (!is.null(problem())) return(showNotification(problem(), type = "error"))
    s <- snap(); withProgress(message = "Analysing", value = .5, { r <- tryCatch(analyse(s$d, s$p, s$w), error = function(e) NULL) })
    if (is.null(r)) return(showNotification("The analysis failed. Check that the lengths and life-history values use the same unit.", type = "error"))
    r$caut <- cautions(r); used(s); res(r); if (input$tab != "Graphs") nav_select("tab", "Results") })
  output$stale <- renderUI(if (!is.null(used()) && !identical(used(), snap())) div(class = "stale", "Inputs have changed. Press Start analysis to update the results."))
  empty <- p(class = "note", style = "margin-top:1.5rem", "Complete steps 1 and 2 and press Start analysis.")

  output$results <- renderUI({ r <- res(); if (is.null(r)) return(empty)
    tagList(h2("Table 1. Length-based indicators"), tab1(r), p(class = "note", note1), h2("Table 2. Estimates compared with reference levels"), p(class = "note", note2), tab2(r), caution_html(r$caut),
      p(downloadButton("rep", "Full report (HTML)", class = "btn-primary"), downloadButton("xls", "Tables (Excel)", class = "btn-outline-primary"))) })
  output$graphs <- renderUI({ r <- res(); if (is.null(r)) return(empty)
    tagList(h2("Figure 1. Length structure and life-history reference points"), plotOutput("f1", height = 480), p(class = "cap", sym(cap_main(r))),
      h2("Figure 2. Indicators against reference levels"), plotOutput("f2", height = 430), p(class = "cap", sym(cap_ref)),
      h2("Download for a journal"), radioButtons("fmt", NULL, c("TIFF, 600 dpi" = "tiff", "PNG, 600 dpi" = "png", "PDF, vector" = "pdf"), inline = TRUE),
      p(downloadButton("d1", "Figure 1", class = "btn-primary"), downloadButton("d2", "Figure 2", class = "btn-primary")), p(class = "note", "Figures are 180 mm wide, the usual double-column size.")) })
  output$f1 <- renderPlot(fig_main(req(res()), if (isTRUE(session$clientData$output_f1_width < 520)) 9 else 14), res = 96, alt = "Length-frequency figure with Lm, Lopt, L-infinity, Pmat, Popt and Pmega")
  output$f2 <- renderPlot(fig_ref(req(res()), if (isTRUE(session$clientData$output_f2_width < 520)) 9 else 14), res = 96, alt = "Indicators relative to reference levels with 95% CI")
  output$d1 <- downloadHandler(function() paste0("FishLBI_Figure1.", input$fmt), function(f) save_fig(fig_main(res(), 10), f, input$fmt, 4.6))
  output$d2 <- downloadHandler(function() paste0("FishLBI_Figure2.", input$fmt), function(f) save_fig(fig_ref(res(), 10), f, input$fmt, 4.1))
  output$xls <- downloadHandler("FishLBI_tables.xlsx", function(f) { r <- res(); t <- r$tab; u <- r$p$unit; pr <- is_prop(t$key); m <- ifelse(pr, 100, 1); n <- function(j) unname(sapply(t$key, function(k) INFO[[k]][j]))
    writexl::write_xlsx(list(Table1_Indicators = data.frame(Indicator = t$est, Description = n(1), Equation = n(2), Indicator_ratio = n(3), Unit = ifelse(pr, "%", u), Estimate = round(t$len * m, 2), CI_low = round(t$len_lo * m, 2), CI_high = round(t$len_hi * m, 2), Reference_level = sapply(1:10, ref_level, r = r)),
      Table2_Comparison = rbind(data.frame(Comparison = sub("LFM", "LF=M", sub("_", "/", t$key)), Estimate = round(t$value, 3), CI_low = round(t$lo, 3), CI_high = round(t$hi, 3), Reference = unname(REF_RATIO[t$key]), Probability_below = t$p_below, Probability_at_or_above = t$p_above, What_this_means = meaning(r)),
        data.frame(Comparison = "Overall", Estimate = NA, CI_low = NA, CI_high = NA, Reference = NA, Probability_below = NA, Probability_at_or_above = NA, What_this_means = overall2(r))),
      Life_history = data.frame(Value = c("Linf", "Lm", "Lopt", "M/K"), Used = round(unlist(r$lh[c("linf", "lm", "lopt", "mk")]), 3), Source = unname(life_source(r$p))),
      Cite = data.frame(Please_cite = cite_text(url()))), f) })
  output$rep <- downloadHandler("FishLBI_report.html", function(f) { r <- res()
    img <- function(g, h, alt) { t <- tempfile(fileext = ".png"); on.exit(unlink(t)); ggsave(t, g, width = 7.09, height = h, dpi = 220, bg = "white", device = "png"); tags$img(src = base64enc::dataURI(file = t, mime = "image/png"), alt = alt, style = "width:100%") }
    body <- tagList(h1("Length-based indicator report"), p(sprintf("FishLBI %s, %s. %s fish in %d length classes of %s %s.", APP$version, format(Sys.Date(), "%d %B %Y"), format(round(r$n), big.mark = ","), r$classes, format(r$width), r$p$unit)), cite_html(url()),
      h2("Life-history values"), life_tbl(r$p), h2("Table 1. Length-based indicators"), tab1(r), p(class = "cap", note1), h2("Table 2. Estimates compared with reference levels"), p(class = "cap", note2), tab2(r), caution_html(r$caut),
      h2("Figure 1"), img(fig_main(r, 10), 4.6, "Figure 1"), p(class = "cap", sym(cap_main(r))), h2("Figure 2"), img(fig_ref(r, 10), 4.1, "Figure 2"), p(class = "cap", sym(cap_ref)), h2("References"), refs)
    extra <- "body{font-family:system-ui,sans-serif;max-width:1000px;margin:2rem auto;padding:0 1rem;line-height:1.5}table{border-collapse:collapse;width:100%}td,th{text-align:left;padding:.4rem .6rem;border-bottom:1px solid #d5dde0;vertical-align:top}*{print-color-adjust:exact;-webkit-print-color-adjust:exact}img{break-inside:avoid}"
    con <- file(f, "wb"); on.exit(close(con)); writeLines(enc2utf8(paste0("<!DOCTYPE html><html lang='en'><head><meta charset='utf-8'><title>FishLBI report</title><style>", css, extra, "</style></head><body>", as.character(body), "</body></html>")), con, useBytes = TRUE) })
}
shinyApp(ui, server)
