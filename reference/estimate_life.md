# Estimate life-history values from other values

Equations of Froese and Binohlan (2000), fitted to fishes, and the
optimum length of Froese (2004). They are the equations that
\[lbi_analyse()\] uses when a value is left out. For one stock the true
value can differ from the estimate by a factor of about 0.6 to 1.8 (95

## Usage

``` r
estimate_linf(lmax, unit = "cm")

estimate_lm(linf, unit = "cm")

estimate_lopt(linf, mk = 1.5)
```

## Arguments

- lmax:

  Largest known length.

- unit:

  \`"cm"\` or \`"mm"\`.

- linf:

  Asymptotic length.

- mk:

  The ratio M/K.

## Value

A number, in the same unit.

## References

Froese R, Binohlan C (2000) \*Journal of Fish Biology\* 56:758-773.
[doi:10.1111/j.1095-8649.2000.tb00870.x](https://doi.org/10.1111/j.1095-8649.2000.tb00870.x)

## Examples

``` r
estimate_linf(lmax = 38)      # log10 Linf = 0.044 + 0.9841 log10 Lmax
#> [1] 39.68853
estimate_lm(linf = 40)        # log10 Lm = 0.8979 log10 Linf - 0.0782
#> [1] 22.92396
estimate_lopt(linf = 40)      # Lopt = 3 Linf / (3 + M/K), with M/K = 1.5
#> [1] 26.66667
```
