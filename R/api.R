# Exported functions: the part of the package that users call.

#' Read length data
#'
#' Prepares length data for [lbi_analyse()]. The data can be raw lengths (one number per
#' fish) or a length-frequency table (a length class and a count).
#'
#' @param x One of: a numeric vector of lengths; a data frame with a length column and,
#'   for length-frequency data, a count column; or the path to an Excel (`.xlsx`, `.xls`)
#'   or text (`.csv`, `.txt`) file. A file is read from its first sheet. The length column
#'   can be called `length`, `len`, `TL`, `FL`, `SL`, `midpoint` or similar; the count
#'   column `count`, `n`, `freq` or `frequency`. A single unnamed column is taken as raw lengths.
#' @param count Optional numeric vector of counts, the same length as `x`. Use it with a
#'   vector of length-class midpoints.
#' @param unit Unit of the lengths, `"cm"` or `"mm"`. Life-history values you give to
#'   [lbi_analyse()] must use the same unit.
#' @return An object of class `lbi_data`, a list with the cleaned data
#'   (`data`, columns `length` and `count`), `grouped` (`TRUE` for length-frequency
#'   data), `width` (class width for grouped data), `n_bad` (rows dropped) and `unit`.
#' @examples
#' # raw lengths
#' d <- lbi_data(lbi_example("raw")$length, unit = "cm")
#' d
#' # length classes and counts
#' lbi_data(lbi_example("counts"))
#' # an Excel file that ships with the package
#' f <- system.file("extdata", "dummy_fish_20_bins.xlsx", package = "FishLBI")
#' lbi_data(f)
#' @export
lbi_data <- function(x, count = NULL, unit = c("cm", "mm")) {
  unit <- match.arg(unit)
  if (inherits(x, "lbi_data")) return(x)
  if (is.character(x) && length(x) == 1) {
    if (!file.exists(x)) stop("File not found: ", x, call. = FALSE)
    x <- if (grepl("\\.xlsx?$", x, ignore.case = TRUE)) as.data.frame(readxl::read_excel(x, sheet = 1)) else
      read_text(paste(readLines(x, warn = FALSE), collapse = "\n"))
  } else if (is.numeric(x) && is.null(count)) {
    x <- data.frame(length = x)
  } else if (is.numeric(x)) {
    if (length(count) != length(x)) stop("`count` must be the same length as `x`.", call. = FALSE)
    x <- data.frame(length = x, count = count)
  }
  cl <- clean_data(x); cl$unit <- unit
  structure(cl, class = c("lbi_data", "list"))
}

#' @export
print.lbi_data <- function(x, ...) {
  d <- x$data
  cat("<lbi_data> ", if (x$grouped) "length-frequency data" else "raw lengths", " (", x$unit, ")\n", sep = "")
  cat("  Fish: ", format(round(sum(d$count)), big.mark = ","), "   Range: ", format(min(d$length)), " to ", format(max(d$length)), " ", x$unit, "\n", sep = "")
  if (x$grouped) cat("  Length classes: ", nrow(d), " (width ", format(x$width), " ", x$unit, ")\n", sep = "")
  else cat("  Suggested class width: ", format(suggest_width(d$length)), " ", x$unit, " (about ", n_classes(d$length, suggest_width(d$length)), " classes)\n", sep = "")
  if (x$n_bad > 0) cat("  Rows left out (missing or invalid): ", x$n_bad, "\n", sep = "")
  invisible(x)
}

#' Analyse length data with length-based indicators
#'
#' Calculates the ten indicators of Froese (2004) and ICES (2015), compares each with its
#' reference level, and gives 95% bootstrap confidence intervals. Life-history values you
#' leave out are estimated from the others, and the extra uncertainty is carried into the
#' confidence intervals.
#'
#' @details
#' Each bootstrap run redraws the fish with replacement and also varies \eqn{L_\infty},
#' \eqn{L_m}, \eqn{L_{opt}} and M/K: a value you give varies by a coefficient of variation
#' of 5% (10% for M/K and for a borrowed \eqn{L_m/L_\infty} ratio); an estimated value varies by the
#' residual error of the equation of Froese and Binohlan (2000). The percentile interval of
#' the runs is the 95% confidence interval. The share of runs below the reference is the
#' probability used in the comparison table.
#'
#' If you give neither `linf` nor `lmax`, the largest fish in the sample stands in for
#' `lmax`. In a heavily fished stock this makes the stock look healthier than it is; the
#' result carries a caution.
#'
#' @param data An `lbi_data` object from [lbi_data()], or anything [lbi_data()] accepts.
#' @param linf Asymptotic length \eqn{L_\infty}. `NA` to estimate it from `lmax`.
#' @param lm Length at first maturity \eqn{L_m}. `NA` to estimate it.
#' @param lopt Optimum length \eqn{L_{opt}}. `NA` to estimate it from `linf` and `mk`.
#' @param mk The ratio M/K (natural mortality over the growth coefficient). `NA` uses 1.5.
#' @param lmax Largest known length of the species, used to estimate `linf`.
#' @param lm_linf A ratio \eqn{L_m/L_\infty} from a related species. Used for \eqn{L_m}
#'   when `lm` is `NA`; more suitable than the fish equation for shrimps and other invertebrates.
#' @param width Class width for raw lengths. `NULL` picks a tidy width that gives about 20
#'   classes. Ignored for length-frequency data.
#' @param B Number of bootstrap runs.
#' @param seed Random seed, so that results can be reproduced.
#' @param b Exponent of the length-weight relationship used for \eqn{L_{maxy}}; 3 if unknown.
#' @param unit Unit of the lengths and life-history values. Only used when `data` is not
#'   already an `lbi_data` object.
#' @return An object of class `lbi`. Use [lbi_table()] for the tables, [plot.lbi()] for the
#'   figures and [lbi_cautions()] for warnings about the data.
#' @references
#' Froese R (2004) Keep it simple: three indicators to deal with overfishing. *Fish and Fisheries* 5:86-91.
#' \doi{10.1111/j.1467-2979.2004.00144.x}
#'
#' Froese R, Binohlan C (2000) Empirical relationships to estimate asymptotic length, length at first
#' maturity and length at maximum yield per recruit in fishes. *Journal of Fish Biology* 56:758-773.
#' \doi{10.1111/j.1095-8649.2000.tb00870.x}
#'
#' ICES (2015) Report of the Fifth Workshop on the Development of Quantitative Assessment
#' Methodologies based on LIFE-history traits, exploitation characteristics, and other relevant
#' parameters for data-limited stocks (WKLIFE V). ICES CM 2015/ACOM:56.
#'
#' Jardim E, Azevedo M, Brites NM (2015) Harvest control rules for data limited stocks using
#' length-based reference points and survey biomass indices. *Fisheries Research* 171:12-19.
#' \doi{10.1016/j.fishres.2014.11.013}
#' @examples
#' d <- lbi_data(lbi_example("counts"))
#' # all life-history values known
#' r <- lbi_analyse(d, linf = 40, lm = 20, lopt = 27, mk = 1.5, B = 200)
#' r
#' # only the largest known length: L-infinity, Lm and Lopt are estimated
#' r2 <- lbi_analyse(d, lmax = 38, B = 200)
#' lbi_table(r2, "life")
#' @export
lbi_analyse <- function(data, linf = NA, lm = NA, lopt = NA, mk = NA, lmax = NA, lm_linf = NA,
                        width = NULL, B = 1000, seed = 2026, b = 3, unit = "cm") {
  if (!inherits(data, "lbi_data")) data <- lbi_data(data, unit = unit)
  num <- function(v, nm) { if (length(v) != 1 || (!is.na(v) && !is.numeric(v))) stop("`", nm, "` must be a single number or NA.", call. = FALSE); as.numeric(v) }
  sample_max <- !has(num(lmax, "lmax"))
  p <- list(unit = data$unit, linf = num(linf, "linf"), lmax = if (sample_max) max(data$data$length) else lmax,
            lm = num(lm, "lm"), ratio = num(lm_linf, "lm_linf"), lopt = num(lopt, "lopt"), mk = num(mk, "mk"),
            lmax_sample = sample_max)
  msg <- check_life(p); if (!is.null(msg)) stop(msg, call. = FALSE)
  if (!is.null(width) && !data$grouped && !(is.numeric(width) && width > 0)) stop("`width` must be a positive number.", call. = FALSE)
  analyse(data, p, width = width, B = B, b = b, seed = seed)
}

#' @export
print.lbi <- function(x, digits = 2, ...) {
  u <- x$p$unit; l <- x$lh
  cat("FishLBI ", "2.3", ": length-based indicators\n", sep = "")
  cat(format(round(x$n), big.mark = ","), " fish, ", x$classes, " length classes of ", format(x$width), " ", u, ", ", x$B, " bootstrap runs\n\n", sep = "")
  cat("Life history used:  Linf = ", f_len(l$linf, u), " ", u, "   Lm = ", f_len(l$lm, u), " ", u, "   Lopt = ", f_len(l$lopt, u), " ", u, "   M/K = ", fmt(l$mk, 1), "\n\n", sep = "")
  t1 <- lbi_table(x, "indicators"); t1$indicator <- ifelse(t1$ratio == "-", t1$indicator, t1$ratio)
  names(t1)[names(t1) == "ci"] <- "95% CI"
  print(t1[, c("indicator", "estimate", "95% CI", "reference")], row.names = FALSE, right = FALSE)
  cat("\n", overall2(x), "\n", sep = "")
  z <- cautions(x); if (length(z)) cat("\nAbout your data:\n", paste0("  - ", z, collapse = "\n"), "\n", sep = "")
  invisible(x)
}

#' Tables of results
#'
#' @param x An `lbi` object from [lbi_analyse()].
#' @param which Which table. `"indicators"` is Table 1: each indicator with its description,
#'   equation, ratio, estimate, 95% confidence interval and reference level. `"comparison"` is
#'   Table 2: each indicator ratio compared with its reference, the probabilities of being below
#'   and at or above it, and what that means; the last row is a summary. `"life"` gives the
#'   life-history values used and where each came from.
#' @return A data frame. Proportions (Pmat, Popt, Pmega) are in per cent; lengths are in the unit of the data.
#' @examples
#' r <- lbi_analyse(lbi_data(lbi_example("counts")), linf = 40, lm = 20, B = 200)
#' lbi_table(r)
#' lbi_table(r, "comparison")
#' @export
lbi_table <- function(x, which = c("indicators", "comparison", "life")) {
  stopifnot(inherits(x, "lbi")); which <- match.arg(which); t <- x$tab; u <- x$p$unit
  pr <- is_prop(t$key)
  if (which == "indicators") {
    est <- ifelse(pr, paste0(round(100 * t$value), "%"), paste(f_len(t$len, u), u))
    ci <- ifelse(pr, paste0(round(100 * t$lo), "\u2013", round(100 * t$hi), "%"), mapply(function(a, b) rng(a, b, function(v) f_len(v, u)), t$len_lo, t$len_hi))
    info <- do.call(rbind, INFO[t$key])
    out <- data.frame(indicator = t$est, description = info[, 1], equation = info[, 2], ratio = ifelse(nzchar(info[, 3]), info[, 3], "-"),
      estimate = est, ci = unname(ci), reference = vapply(seq_len(nrow(t)), ref_level, "", r = x),
      value = ifelse(pr, 100 * t$value, t$len), lower = ifelse(pr, 100 * t$lo, t$len_lo), upper = ifelse(pr, 100 * t$hi, t$len_hi), stringsAsFactors = FALSE)
    rownames(out) <- NULL; return(out)
  }
  if (which == "comparison") {
    m <- meaning(x); k <- strsplit(m, ": ", fixed = TRUE)
    out <- data.frame(comparison = vapply(t$key, function(z) gsub("_", "/", z), ""),
      estimate = ifelse(pr, paste0(round(100 * t$value), "% (", round(100 * t$lo), "\u2013", round(100 * t$hi), ")"), mapply(function(v, a, b) sprintf("%s (%s)", fmt(v), rng(a, b)), t$value, t$lo, t$hi)),
      reference = unname(REF_RATIO[t$key]), p_below = prob(t$p_below), p_at_or_above = prob(t$p_above),
      result = vapply(k, `[`, "", 1), meaning = vapply(k, function(z) paste(z[-1], collapse = ": "), ""), stringsAsFactors = FALSE)
    out <- rbind(out, data.frame(comparison = "Overall", estimate = "", reference = "", p_below = "", p_at_or_above = "", result = "", meaning = overall2(x)))
    rownames(out) <- NULL; return(out)
  }
  l <- x$lh; s <- life_source(x$p)
  data.frame(value = c("Linf", "Lm", "Lopt", "M/K"), used = c(paste(f_len(l$linf, u), u), paste(f_len(l$lm, u), u), paste(f_len(l$lopt, u), u), fmt(l$mk)),
    source = unname(s), stringsAsFactors = FALSE)
}

#' Warnings about the data
#'
#' Checks for problems that make the results less reliable: few fish, few length classes, counts
#' that look raised to the total catch, a value of Lm that was estimated, and so on.
#' @param x An `lbi` object.
#' @return A character vector, empty if there is nothing to report.
#' @examples
#' r <- lbi_analyse(lbi_data(lbi_example("counts")), lmax = 38, B = 100)
#' lbi_cautions(r)
#' @export
lbi_cautions <- function(x) { stopifnot(inherits(x, "lbi")); cautions(x) }

#' Figures
#'
#' @param x An `lbi` object from [lbi_analyse()].
#' @param which `"lengths"` (Figure 1) is the length-frequency distribution with \eqn{L_m},
#'   \eqn{L_{opt}} and \eqn{L_\infty} marked and the proportions Pmat, Popt and Pmega with
#'   their confidence intervals. `"reference"` (Figure 2) shows every indicator relative to its
#'   reference level.
#' @param size Base font size in points.
#' @param ... Not used.
#' @return A `ggplot` object. Use [lbi_save_plot()] to save it at journal size.
#' @examples
#' r <- lbi_analyse(lbi_data(lbi_example("raw")$length), linf = 40, lm = 20, B = 100)
#' plot(r)
#' plot(r, "reference")
#' @export
plot.lbi <- function(x, which = c("lengths", "reference"), size = 11, ...) {
  which <- match.arg(which)
  if (which == "lengths") fig_main(x, size) else fig_ref(x, size)
}

#' Save a figure for a journal
#'
#' Saves a plot from [plot.lbi()] at 180 mm (double-column) width. TIFF and PNG are saved at
#' 600 dpi; PDF is vector.
#' @param plot A plot from [plot.lbi()].
#' @param file File name ending in `.tiff`, `.png` or `.pdf`.
#' @param height Height in inches (width is 7.09 inches).
#' @return The file name, invisibly.
#' @examples
#' \donttest{
#' r <- lbi_analyse(lbi_data(lbi_example("raw")$length), linf = 40, lm = 20, B = 100)
#' lbi_save_plot(plot(r), file.path(tempdir(), "figure1.png"), height = 4.5)
#' }
#' @export
lbi_save_plot <- function(plot, file, height = 4.5) {
  ext <- tolower(tools::file_ext(file))
  if (!ext %in% c("tiff", "tif", "png", "pdf")) stop("`file` must end in .tiff, .png or .pdf.", call. = FALSE)
  save_fig(plot, file, if (ext == "tif") "tiff" else ext, height); invisible(file)
}

#' Example length data
#'
#' Invented data for trying the package.
#' @param type `"raw"`: 600 raw lengths (cm). `"counts"`: ten length classes with counts.
#' @return A data frame.
#' @examples
#' head(lbi_example("raw"))
#' lbi_example("counts")
#' @export
lbi_example <- function(type = c("raw", "counts")) if (match.arg(type) == "raw") example_raw() else example_simple()

#' Estimate life-history values from other values
#'
#' Equations of Froese and Binohlan (2000), fitted to fishes, and the optimum length of
#' Froese (2004). They are the equations that [lbi_analyse()] uses when a value is left out.
#' For one stock the true value can differ from the estimate by a factor of about 0.6 to 1.8
#' (95% range) for \eqn{L_m}, so measured values are better.
#'
#' @param lmax Largest known length.
#' @param linf Asymptotic length.
#' @param mk The ratio M/K.
#' @param unit `"cm"` or `"mm"`.
#' @return A number, in the same unit.
#' @references
#' Froese R, Binohlan C (2000) *Journal of Fish Biology* 56:758-773. \doi{10.1111/j.1095-8649.2000.tb00870.x}
#' @examples
#' estimate_linf(lmax = 38)      # log10 Linf = 0.044 + 0.9841 log10 Lmax
#' estimate_lm(linf = 40)        # log10 Lm = 0.8979 log10 Linf - 0.0782
#' estimate_lopt(linf = 40)      # Lopt = 3 Linf / (3 + M/K), with M/K = 1.5
#' @name estimate_life
NULL

#' @rdname estimate_life
#' @export
estimate_linf <- function(lmax, unit = "cm") linf_from_lmax(lmax, u_cm(unit))

#' @rdname estimate_life
#' @export
estimate_lm <- function(linf, unit = "cm") lm_from_linf(linf, u_cm(unit))

#' @rdname estimate_life
#' @export
estimate_lopt <- function(linf, mk = 1.5) lopt_formula(linf, mk)

#' Open the FishLBI web app
#'
#' Starts the same app that runs online: enter data, choose the life-history values you have,
#' and get the tables, the figures and a report. It needs the suggested packages `shiny`,
#' `bslib`, `writexl` and `base64enc`.
#' @param ... Passed to [shiny::runApp()], for example `launch.browser = TRUE`.
#' @return Does not return while the app is running.
#' @examples
#' if (interactive()) run_app()
#' @export
run_app <- function(...) {
  need <- c("shiny", "bslib", "writexl", "base64enc")
  miss <- need[!vapply(need, requireNamespace, TRUE, quietly = TRUE)]
  if (length(miss)) stop("The app needs these packages: ", paste(miss, collapse = ", "), ". Install them with install.packages().", call. = FALSE)
  shiny::runApp(system.file("app", package = "FishLBI"), ...)
}
