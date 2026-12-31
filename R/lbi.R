# FishLBI 2.3 calculation functions (internal). No Shiny code here, so they can be tested or
# used directly from R through the exported wrappers in api.R. Lengths may be cm or mm; `u` converts to cm for the
# empirical equations, which were fitted in cm with log10.

# ---- Fixed uncertainty settings (change here only) ----
RUNS <- 1000; LEVEL <- 0.95
CV_KNOWN <- 0.05        # a value the user enters (Linf, Lm, Lopt)
CV_RATIO <- 0.10        # an Lm/Linf ratio borrowed from a related species
CV_MK <- 0.10           # M/K
# Froese & Binohlan (2000): residual s.e. on the log10 scale
SE_LINF <- 0.074; SE_LM <- 0.127

u_cm <- function(unit) if (identical(unit, "mm")) 10 else 1
linf_from_lmax <- function(lmax, u = 1) u * 10^(0.044 + 0.9841 * log10(lmax / u))
lm_from_linf   <- function(linf, u = 1) u * 10^(0.8979 * log10(linf / u) - 0.0782)
lopt_formula   <- function(linf, mk) linf * 3 / (3 + mk)

## ---- Data ---------------------------------------------------------------
read_text <- function(txt) {
  txt <- trimws(gsub("\r", "", txt))
  if (!nzchar(txt)) stop("Please enter some data.", call. = FALSE)
  lines <- strsplit(txt, "\n")[[1]]
  lines <- lines[nzchar(trimws(lines))]
  sep <- if (any(grepl("\t", lines))) "\t" else if (any(grepl(";", lines))) ";" else
    if (any(grepl(",", lines))) "," else ""
  has_head <- grepl("[A-Za-z]", lines[1])
  d <- tryCatch(utils::read.table(text = lines, sep = sep, header = has_head,
         stringsAsFactors = FALSE, strip.white = TRUE, fill = FALSE,
         comment.char = "", quote = "\""),
    error = function(e) stop("The rows do not all have the same number of columns.", call. = FALSE))
  # one line of plain numbers: treat as a list of lengths
  if (!has_head && nrow(d) == 1 && ncol(d) > 2) d <- data.frame(length = as.numeric(unlist(d)))
  d
}

# A sheet without a header: its first row was read as column names. Put it back.
fix_header <- function(d) {
  nm <- suppressWarnings(as.numeric(names(d)))
  if (ncol(d) && all(!is.na(nm))) { d <- rbind(stats::setNames(as.data.frame(as.list(nm)), paste0("V", seq_along(nm))), stats::setNames(d, paste0("V", seq_along(nm)))) }
  d
}
# One column = raw lengths. A second 'count' column = length-frequency data.
clean_data <- function(d) {
  d <- fix_header(as.data.frame(d)); d <- d[, !vapply(d, function(x) all(is.na(x)), TRUE), drop = FALSE]
  if (!ncol(d)) stop("The file has no data on its first sheet.", call. = FALSE)
  nm <- tolower(gsub("[^A-Za-z]", "", names(d)))
  pick <- function(p) { i <- which(grepl(p, nm)); if (length(i)) i[1] else NA }
  if (ncol(d) == 1) { il <- 1; ic <- NA } else if (all(grepl("^v[0-9]*$", tolower(names(d))))) { il <- 1; ic <- 2 } else {
    il <- pick("^(length|len|midlength|midpoint|lengthclass|class|tl|fl|sl|cl)(cm|mm)?$")
    ic <- pick("^(count|counts|n|freq|frequency|number|catch)$")
    if (is.na(il)) stop("I could not find a column called 'length'.", call. = FALSE)
  }
  num <- function(i) suppressWarnings(as.numeric(d[[i]]))
  out <- data.frame(length = num(il), count = if (is.na(ic)) 1 else num(ic))
  bad <- !is.finite(out$length) | out$length <= 0 | !is.finite(out$count) | out$count < 0
  n_bad <- sum(bad); out <- out[!bad & out$count > 0, , drop = FALSE]
  if (!nrow(out)) stop("No usable rows: lengths and counts must be numbers above zero.", call. = FALSE)
  if (diff(range(out$length)) == 0) stop("All lengths are the same, so there is nothing to analyse.", call. = FALSE)
  grouped <- !is.na(ic); w <- NA
  if (grouped) { x <- sort(unique(out$length)); if (length(x) < 3) stop("Please give at least 3 length classes.", call. = FALSE); w <- min(diff(x)) }
  list(data = out, grouped = grouped, width = w, n_bad = n_bad)
}

MIN_CLASSES <- 10; AIM_CLASSES <- 20
n_classes <- function(x, w) floor(max(x) / w + 1e-9) - floor(min(x) / w + 1e-9) + 1
suggest_width <- function(x) {                     # tidy width giving about 20 classes
  p <- as.vector(outer(c(1, 1.5, 2, 2.5, 5), 10^(-2:2))); k <- vapply(p, function(w) n_classes(x, w), 1)
  ok <- k >= MIN_CLASSES; if (!any(ok)) return(diff(range(x)) / AIM_CLASSES)
  p[ok][which.min(abs(log(k[ok] / AIM_CLASSES)))]
}

## ---- Life history -------------------------------------------------------
# p: unit, linf, lmax, lm, ratio, lopt, mk. NA means "not available"; the value
# is then estimated. lmax must always be given (the app falls back to the sample).
has <- function(x) length(x) == 1 && !is.na(x)
life_history <- function(p, draw = FALSE) {
  u <- u_cm(p$unit)
  ln <- function(cv) if (draw && cv > 0) exp(stats::rnorm(1, 0, sqrt(log(1 + cv^2)))) else 1
  e10 <- function(se) if (draw) 10^stats::rnorm(1, 0, se) else 1
  linf <- if (has(p$linf)) p$linf * ln(CV_KNOWN) else linf_from_lmax(p$lmax, u) * e10(SE_LINF)
  mk <- (if (has(p$mk)) p$mk else 1.5) * ln(CV_MK)
  lm <- if (has(p$lm)) p$lm * ln(CV_KNOWN) else if (has(p$ratio)) linf * p$ratio * ln(CV_RATIO) else
    lm_from_linf(linf, u) * e10(SE_LM)
  lopt <- if (has(p$lopt)) p$lopt * ln(CV_KNOWN) else lopt_formula(linf, mk)
  if (draw) { lm <- min(lm, 0.95 * linf); lopt <- min(lopt, 0.95 * linf) }
  list(linf = linf, lm = lm, lopt = lopt, mk = mk)
}
life_source <- function(p) c(
  linf = if (has(p$linf)) "Yours" else if (isTRUE(p$lmax_sample)) "Estimated from the largest fish in the sample" else "Estimated from Lmax",
  lm = if (has(p$lm)) "Yours" else if (has(p$ratio)) "L\u221e \u00d7 your ratio" else "Estimated from L\u221e",
  lopt = if (has(p$lopt)) "Yours" else "Estimated from L\u221e and M/K",
  mk = if (has(p$mk)) "Yours" else "Usual default")

check_life <- function(p) {
  for (k in c("linf", "lmax", "lm", "lopt", "mk")) if (has(p[[k]]) && !(is.finite(p[[k]]) && p[[k]] > 0))
    return("Life-history values must be above zero.")
  if (has(p$ratio) && !(p$ratio > 0 && p$ratio < 1)) return("Lm/L\u221e must be between 0 and 1.")
  l <- life_history(p)
  if (l$lm >= l$linf) return("Lm must be smaller than L\u221e. Check the values and the unit.")
  if (l$lopt >= l$linf) return("Lopt must be smaller than L\u221e. Check the values and the unit.")
  NULL
}

## ---- Indicators ---------------------------------------------------------
wquant <- function(x, w, q) x[which(cumsum(w) >= q * sum(w) - 1e-9)[1]]   # x sorted
top_mean <- function(x, w, f = 0.05) {                                    # mean of largest 5%
  need <- f * sum(w); x <- rev(x); w <- rev(w)
  take <- pmax(0, pmin(w, need - c(0, cumsum(w)[-length(w)]))); sum(x * take) / sum(take)
}

# prep() does the work that does not change between bootstrap replicates
prep <- function(len, width, grouped) {
  id <- if (grouped) match(len, sort(unique(len))) else floor(len / width + 1e-9)
  mids <- if (grouped) sort(unique(len)) else (min(id):max(id) + 0.5) * width
  list(len = len, bin = if (grouped) id else id - min(id) + 1, mids = mids, width = width)
}

indicators <- function(pr, w, lh, b = 3) {
  x <- pr$len; N <- sum(w); mids <- pr$mids; eps <- 1e-9
  h <- numeric(length(mids)); s <- rowsum(w, pr$bin); h[as.integer(rownames(s))] <- s
  lc <- mids[which(h >= 0.5 * max(h) - eps)[1]]
  k <- x >= lc - pr$width / 2 - eps
  lmean <- sum(x[k] * w[k]) / sum(w[k])
  th <- 1 / lh$mk                                           # K/M in Jardim et al. (2015), F = M
  lfm <- (th * lh$linf + 2 * lc) / (th + 2)
  lo <- 0.9 * lh$lopt; hi <- 1.1 * lh$lopt
  pmat <- sum(w[x >= lh$lm - eps]) / N
  popt <- sum(w[x >= lo - eps & x <= hi + eps]) / N
  pmega <- sum(w[x > hi + eps]) / N
  l25 <- wquant(x, w, .25); l95 <- wquant(x, w, .95); l5 <- top_mean(x, w)
  lmaxy <- mids[which.max(h * mids^b)]
  c(Pmat = pmat, Popt = popt, Pmega = pmega, Pobj = pmat + popt + pmega,
    Lc = lc, L25 = l25, L95 = l95, Lmax5 = l5, Lmean = lmean, Lmaxy = lmaxy, LFM = lfm,
    Lc_Lm = lc / lh$lm, L25_Lm = l25 / lh$lm, Lmax5_Linf = l5 / lh$linf, L95_Linf = l95 / lh$linf,
    Lmean_Lopt = lmean / lh$lopt, Lmaxy_Lopt = lmaxy / lh$lopt, Lmean_LFM = lmean / lfm)
}

# Every indicator: ratio to its reference, and the rule for reaching it
LBI <- data.frame(
  key = c("Pmat", "Lc_Lm", "L25_Lm", "Popt", "Lmean_Lopt", "Lmaxy_Lopt", "Pmega", "Lmax5_Linf", "L95_Linf", "Lmean_LFM"),
  est = c("Pmat", "Lc", "L25", "Popt", "Lmean", "Lmaxy", "Pmega", "Lmax5", "L95", "Lmean"),
  ref = c(1, 1, 1, 1, .9, .9, .3, .8, .8, 1),
  strict = c(FALSE, TRUE, TRUE, FALSE, TRUE, TRUE, TRUE, TRUE, TRUE, FALSE),
  aim = c("spawn", "spawn", "spawn", "grow", "grow", "grow", "large", "large", "large", "msy"), stringsAsFactors = FALSE)
passes <- function(v, i) if (LBI$strict[i]) v > LBI$ref[i] else v >= LBI$ref[i] - 1e-9

## ---- Bootstrap ----------------------------------------------------------
# Each run redraws the fish with replacement and also varies Linf, Lm, Lopt and M/K.
boot_lbi <- function(d, pr, p, B = RUNS, b = 3, seed = 2026) {
  if (exists(".Random.seed", globalenv())) { old <- get(".Random.seed", globalenv()); on.exit(assign(".Random.seed", old, globalenv())) }
  set.seed(seed); N <- max(1, round(sum(d$count))); M <- NULL
  for (i in seq_len(B)) {
    r <- indicators(pr, as.numeric(stats::rmultinom(1, N, d$count)), life_history(p, draw = TRUE), b)
    if (is.null(M)) M <- matrix(NA_real_, B, length(r), dimnames = list(NULL, names(r)))
    M[i, ] <- r
  }
  M
}
ci <- function(m) apply(m, 2, stats::quantile, probs = c((1 - LEVEL) / 2, 1 - (1 - LEVEL) / 2), names = FALSE)

analyse <- function(cl, p, width = NULL, B = RUNS, b = 3, seed = 2026) {
  d <- cl$data[order(cl$data$length), ]; lh <- life_history(p)
  width <- if (cl$grouped) cl$width else if (is.null(width)) suggest_width(d$length) else width
  pr <- prep(d$length, width, cl$grouped); est <- indicators(pr, d$count, lh, b)
  M <- boot_lbi(d, pr, p, B, b, seed); q <- ci(M)
  t <- LBI; t$value <- est[t$key]; t$lo <- q[1, t$key]; t$hi <- q[2, t$key]       # ratio (or proportion)
  t$len <- est[t$est]; t$len_lo <- q[1, t$est]; t$len_hi <- q[2, t$est]           # length (or proportion)
  t$p_above <- sapply(seq_len(nrow(t)), function(i) mean(passes(M[, t$key[i]], i))); t$p_below <- 1 - t$p_above
  t$reached <- sapply(seq_len(nrow(t)), function(i) unname(passes(t$value[i], i)))
  t$spans <- t$lo < t$ref & t$hi > t$ref                                          # CI includes the reference
  structure(list(data = d, prep = pr, lh = lh, p = p, est = est, tab = t, width = width, n = sum(d$count), boot = M, B = B,
       classes = if (cl$grouped) round(diff(range(d$length)) / width) + 1 else n_classes(d$length, width), grouped = cl$grouped, n_bad = cl$n_bad), class = "lbi")
}

## ---- Wording ------------------------------------------------------------
fmt <- function(x, d = 2) formatC(x, digits = d, format = "f")
pc <- function(x) ifelse(x > .995 & x < 1, ">99%", paste0(round(100 * x), "%"))
prob <- function(x) ifelse(x < .01, "<1%", ifelse(x > .99, ">99%", paste0(round(100 * x), "%")))
rng <- function(lo, hi, f = fmt) paste0(f(lo), "\u2013", f(hi))
f_len <- function(x, unit) fmt(x, if (unit == "mm") 0 else 1)
is_prop <- function(k) k %in% c("Pmat", "Popt", "Pmega")

ref_level <- function(r, i) {          # reference in the unit of the data
  l <- r$lh; f <- function(x) paste(f_len(x, r$p$unit), r$p$unit)
  switch(LBI$key[i], Pmat = , Popt = "100%", Pmega = "> 30%",
    Lc_Lm = , L25_Lm = paste("> Lm =", f(l$lm)), Lmax5_Linf = , L95_Linf = paste("> 0.8 L\u221e =", f(.8 * l$linf)),
    Lmean_Lopt = , Lmaxy_Lopt = paste("\u2248 Lopt =", f(l$lopt)), Lmean_LFM = paste("\u2265 LF=M =", f(r$est[["LFM"]])))
}
REF_RATIO <- c(Pmat = "100%", Lc_Lm = "> 1", L25_Lm = "> 1", Popt = "100%", Lmean_Lopt = "\u2248 1 (> 0.9)", Lmaxy_Lopt = "\u2248 1 (> 0.9)",
  Pmega = "> 30%", Lmax5_Linf = "> 0.8", L95_Linf = "> 0.8", Lmean_LFM = "\u2265 1")

# Description, equation and ratio of each indicator (Table 1)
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

# ---- From probability to words. These five levels are used in Table 2.
# q = probability of being below the reference
level <- function(q) if (q >= .9) 1 else if (q >= .65) 2 else if (q > .35) 3 else if (q > .1) 4 else 5
SIDE <- c("Below", "Probably below", "At the reference", "Probably above", "Above")

# Table 2: what each side of the reference means
MEANS <- list(
  Pmat = c("%s of the catch was taken before first maturity", "the whole catch had reached maturity"),
  Lc_Lm = c("fishing starts before fish reach Lm", "fishing starts after fish reach Lm"),
  L25_Lm = c("more than a quarter of the catch is immature", "less than a quarter of the catch is immature"),
  Popt = c("%s of the catch was taken outside the optimum length range", "the whole catch was taken at optimum length"),
  Lmean_Lopt = c("the average fish is caught before it reaches the length of best yield", "the average fish is caught near or above the length of best yield"),
  Lmaxy_Lopt = c("most of the catch weight comes from fish shorter than Lopt", "most of the catch weight comes from fish near or above Lopt"),
  Pmega = c("large spawners are fewer than in a healthy stock", "large spawners are as common as in a healthy stock"),
  Lmax5_Linf = c("the largest fish are shorter than expected for this species", "the largest fish reach the size expected for this species"),
  L95_Linf = c("very few fish grow close to L\u221e", "some fish still grow close to L\u221e"),
  Lmean_LFM = c("fishing pressure is higher than the MSY level", "fishing pressure is at or below the MSY level"))
cap1 <- function(x) paste0(toupper(substring(x, 1, 1)), substring(x, 2))
meaning <- function(r) sapply(seq_len(nrow(r$tab)), function(i) { t <- r$tab[i, ]; k <- level(t$p_below)
  m <- MEANS[[t$key]]; m[1] <- sub("%s", pc(1 - t$value), m[1], fixed = TRUE)
  paste0(SIDE[k], ": ", if (t$key %in% c("Pmat", "Popt")) paste0(cap1(m[if (t$reached) 2 else 1]), ". The target is 100%.") else switch(k,
    sprintf("It is very likely (%s) that %s.", prob(t$p_below), m[1]),
    sprintf("The chance that %s is %s. The chance that %s is %s.", m[1], prob(t$p_below), m[2], prob(t$p_above)),
    sprintf("The result is too close to call. The chance that %s is %s. The chance that %s is %s.", m[1], prob(t$p_below), m[2], prob(t$p_above)),
    sprintf("The chance that %s is %s. The chance that %s is %s.", m[2], prob(t$p_above), m[1], prob(t$p_below)),
    sprintf("It is very likely (%s) that %s.", prob(t$p_above), m[2]))) })
overall2 <- function(r) { k <- table(factor(sapply(r$tab$p_below, level), 1:5)); w <- c("below", "probably below", "at", "probably above", "above")
  paste0("Of the 10 indicators, ", join(sprintf("%d %s %s", k[k > 0], ifelse(k[k > 0] == 1, "is", "are"), w[k > 0])), " the reference.") }

join <- function(x) if (length(x) < 2) x else paste(paste(x[-length(x)], collapse = ", "), "and", x[length(x)])

cautions <- function(r) {
  p <- r$p; z <- character()
  if (r$n < 100) z <- c(z, sprintf("Only %s fish were measured. Treat the results as provisional.", format(round(r$n))))
  if (r$classes < MIN_CLASSES) z <- c(z, sprintf("Your file has only %d length classes. Use at least %d, and preferably about %d.", r$classes, MIN_CLASSES, AIM_CLASSES))
  if (any(r$data$count %% 1 != 0) || r$n > 50000) z <- c(z, "Counts look raised to the total catch. Enter the numbers actually measured, or the 95% CI will be far too narrow.")
  if (!has(p$lm) && !has(p$ratio)) z <- c(z, "Lm was estimated from L\u221e with an equation for fishes. For one stock the true value can be 0.56 to 1.77 times the estimate. For shrimp, enter a measured Lm or a ratio.")
  if (!has(p$linf) && isTRUE(p$lmax_sample)) z <- c(z, "L\u221e came from the largest fish in this sample. In a heavily fished stock this makes the stock look healthier than it is.")
  if (max(r$data$length) > r$lh$linf) z <- c(z, "Some fish are longer than L\u221e. A few is normal; many means L\u221e is too small or the unit is wrong.")
  if (wquant(r$data$length, r$data$count, .5) < .1 * r$lh$linf) z <- c(z, "Most fish are under 10% of L\u221e. Check that lengths and L\u221e use the same unit.")
  if (r$n_bad > 0) z <- c(z, sprintf("%d row(s) had missing or invalid values and were left out.", r$n_bad))
  z
}

## ---- Example data (invented): 600 raw lengths ---------------------------
example_raw <- function() { set.seed(20); x <- seq(14, 36, .1)
  data.frame(length = sample(x, 600, TRUE, (1 - x / 40)^2.15 * stats::plogis((x - 18.5) / 1.1))) }
example_simple <- function() data.frame(length = seq(15, 33, 2), count = c(10, 20, 36, 44, 34, 24, 14, 10, 5, 3))
