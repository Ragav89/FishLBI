# Figures

Figures

## Usage

``` r
# S3 method for class 'lbi'
plot(x, which = c("lengths", "reference"), size = 11, ...)
```

## Arguments

- x:

  An \`lbi\` object from \[lbi_analyse()\].

- which:

  \`"lengths"\` (Figure 1) is the length-frequency distribution with
  \\L_m\\, \\L\_{opt}\\ and \\L\_\infty\\ marked and the proportions
  Pmat, Popt and Pmega with their confidence intervals. \`"reference"\`
  (Figure 2) shows every indicator relative to its reference level.

- size:

  Base font size in points.

- ...:

  Not used.

## Value

A \`ggplot\` object. Use \[lbi_save_plot()\] to save it at journal size.

## Examples

``` r
r <- lbi_analyse(lbi_data(lbi_example("raw")$length), linf = 40, lm = 20, B = 100)
plot(r)

plot(r, "reference")
```
