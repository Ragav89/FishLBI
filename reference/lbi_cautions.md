# Warnings about the data

Checks for problems that make the results less reliable: few fish, few
length classes, counts that look raised to the total catch, a value of
Lm that was estimated, and so on.

## Usage

``` r
lbi_cautions(x)
```

## Arguments

- x:

  An \`lbi\` object.

## Value

A character vector, empty if there is nothing to report.

## Examples

``` r
r <- lbi_analyse(lbi_data(lbi_example("counts")), lmax = 38, B = 100)
lbi_cautions(r)
#> [1] "Lm was estimated from L∞ with an equation for fishes. For one stock the true value can be 0.56 to 1.77 times the estimate. For shrimp, enter a measured Lm or a ratio."
```
