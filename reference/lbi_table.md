# Tables of results

Tables of results

## Usage

``` r
lbi_table(x, which = c("indicators", "comparison", "life"))
```

## Arguments

- x:

  An \`lbi\` object from \[lbi_analyse()\].

- which:

  Which table. \`"indicators"\` is Table 1: each indicator with its
  description, equation, ratio, estimate, 95 Table 2: each indicator
  ratio compared with its reference, the probabilities of being below
  and at or above it, and what that means; the last row is a summary.
  \`"life"\` gives the life-history values used and where each came
  from.

## Value

A data frame. Proportions (Pmat, Popt, Pmega) are in per cent; lengths
are in the unit of the data.

## Examples

``` r
r <- lbi_analyse(lbi_data(lbi_example("counts")), linf = 40, lm = 20, B = 200)
lbi_table(r)
#>    indicator                                                      description
#> 1       Pmat                                Share of the catch that is mature
#> 2         Lc                    Length at first capture: where fishing starts
#> 3        L25                        Length below which 25% of the catch falls
#> 4       Popt                             Share of the catch at optimum length
#> 5      Lmean          Average length of the fully caught fish, for best yield
#> 6      Lmaxy                    Length class that gives the most catch weight
#> 7      Pmega                          Share of mega-spawners: large, old fish
#> 8      Lmax5                         Average length of the largest 5% of fish
#> 9        L95                        Length below which 95% of the catch falls
#> 10     Lmean Average length of the fully caught fish, for sustainable fishing
#>                                                  equation      ratio estimate
#> 1                                     N(L ≥ Lm) ÷ N × 100          -      67%
#> 2  Lc = first class with n ≥ 0.5 × n of the tallest class      Lc/Lm  19.0 cm
#> 3                        L25% = 25th percentile of length    L25%/Lm  19.0 cm
#> 4                    N(0.9 Lopt ≤ L ≤ 1.1 Lopt) ÷ N × 100          -      24%
#> 5                                  Lmean = mean of L ≥ Lc Lmean/Lopt  23.0 cm
#> 6                   Lmaxy = class with the highest n × L³ Lmaxy/Lopt  23.0 cm
#> 7                               N(L > 1.1 Lopt) ÷ N × 100          -       4%
#> 8                         Lmax5% = mean of the largest 5%  Lmax5%/L∞  31.2 cm
#> 9                        L95% = 95th percentile of length    L95%/L∞  29.0 cm
#> 10              LF=M = 0.75 Lc + 0.25 L∞ (when M/K = 1.5) Lmean/LF=M  23.0 cm
#>           ci          reference    value    lower    upper
#> 1     42–87%               100% 67.00000 42.50000 87.00000
#> 2  17.0–19.0     > Lm = 20.0 cm 19.00000 17.00000 19.00000
#> 3  19.0–19.0     > Lm = 20.0 cm 19.00000 19.00000 19.00000
#> 4      9–40%               100% 24.00000  9.00000 40.00000
#> 5  22.0–23.5   ≈ Lopt = 26.7 cm 23.01176 21.98351 23.45755
#> 6  21.0–27.0   ≈ Lopt = 26.7 cm 23.00000 21.00000 27.00000
#> 7      0–17%              > 30%  4.00000  0.00000 17.03750
#> 8  29.8–32.4 > 0.8 L∞ = 32.0 cm 31.20000 29.80000 32.40000
#> 9  29.0–31.0 > 0.8 L∞ = 32.0 cm 29.00000 29.00000 31.00000
#> 10 22.0–23.5   ≥ LF=M = 24.2 cm 23.01176 21.98351 23.45755
lbi_table(r, "comparison")
#>    comparison         estimate   reference p_below p_at_or_above
#> 1        Pmat      67% (42–87)        100%    >99%           <1%
#> 2       Lc/Lm 0.95 (0.78–1.04)         > 1     90%           10%
#> 3      L25/Lm 0.95 (0.86–1.04)         > 1     86%           14%
#> 4        Popt       24% (9–40)        100%    >99%           <1%
#> 5  Lmean/Lopt 0.86 (0.76–0.97) ≈ 1 (> 0.9)     76%           24%
#> 6  Lmaxy/Lopt 0.86 (0.72–1.01) ≈ 1 (> 0.9)     70%           30%
#> 7       Pmega        4% (0–17)       > 30%    >99%           <1%
#> 8  Lmax5/Linf 0.78 (0.70–0.86)       > 0.8     63%           37%
#> 9    L95/Linf 0.72 (0.66–0.83)       > 0.8     91%            9%
#> 10  Lmean/LFM 0.95 (0.90–1.02)         ≥ 1     90%           10%
#> 11    Overall                                                   
#>              result
#> 1             Below
#> 2    Probably below
#> 3    Probably below
#> 4             Below
#> 5    Probably below
#> 6    Probably below
#> 7             Below
#> 8  At the reference
#> 9             Below
#> 10            Below
#> 11                 
#>                                                                                                                                                                                                   meaning
#> 1                                                                                                                                   33% of the catch was taken before first maturity. The target is 100%.
#> 2                                                                                  The chance that fishing starts before fish reach Lm is 90%. The chance that fishing starts after fish reach Lm is 10%.
#> 3                                                               The chance that more than a quarter of the catch is immature is 86%. The chance that less than a quarter of the catch is immature is 14%.
#> 4                                                                                                                        76% of the catch was taken outside the optimum length range. The target is 100%.
#> 5                 The chance that the average fish is caught before it reaches the length of best yield is 76%. The chance that the average fish is caught near or above the length of best yield is 24%.
#> 6                                  The chance that most of the catch weight comes from fish shorter than Lopt is 70%. The chance that most of the catch weight comes from fish near or above Lopt is 30%.
#> 7                                                                                                                         It is very likely (>99%) that large spawners are fewer than in a healthy stock.
#> 8  The result is too close to call. The chance that the largest fish are shorter than expected for this species is 63%. The chance that the largest fish reach the size expected for this species is 37%.
#> 9                                                                                                                                            It is very likely (91%) that very few fish grow close to L∞.
#> 10                                                                                                                            It is very likely (90%) that fishing pressure is higher than the MSY level.
#> 11                                                                                                                     Of the 10 indicators, 5 are below, 4 are probably below and 1 is at the reference.
```
