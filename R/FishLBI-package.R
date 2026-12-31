#' FishLBI: Length-Based Indicators for Data-Limited Fish and Shrimp Stocks
#'
#' Calculates the length-based indicators of Froese (2004) and ICES (2015) from length data,
#' compares them with their reference levels, and gives 95% bootstrap confidence intervals.
#' Missing life-history values (asymptotic length, length at maturity, optimum length) are
#' estimated from the others and the extra uncertainty is carried into the intervals.
#' A web app with the same calculations is started with [run_app()].
#'
#' @section Main functions:
#' [lbi_data()] reads the lengths, [lbi_analyse()] does the analysis, [lbi_table()] and
#' [plot.lbi()] give the tables and figures, [run_app()] opens the web app.
#'
#' @section Learn more:
#' `vignette("tutorial", package = "FishLBI")`, or the website at
#' <https://ragav89.github.io/FishLBI/>.
#' @keywords internal
#' @import ggplot2
#' @importFrom stats aggregate quantile rnorm rmultinom
#' @importFrom grDevices cairo_pdf
#' @importFrom utils packageVersion
"_PACKAGE"
