# FishLBI: a step-by-step tutorial

## 1. Introduction

When a stock has no catch series, no survey and no age data, a sample of
fish lengths can still say a good deal about how it is fished. Fishing
removes the large fish first, so a heavily fished stock has a short mean
length, few mature fish in the catch and few large spawners.
**Length-based indicators (LBIs)** turn these ideas into numbers, and
each number has a reference level against which it can be judged.

**FishLBI** calculates ten indicators from two sources:

- **Froese (2004)**: the proportion of mature fish *P*_(mat), the
  proportion of fish within 10% of the optimum length *P*_(opt) and the
  proportion of large “mega-spawners” *P*_(mega).
- **ICES (2015)**, the WKLIFE V workshop: *L*_(c)/*L*_(m),
  *L*_(25%)/*L*_(m), *L*_(max5%)/*L*_(∞), *L*_(95%)/*L*_(∞),
  *L*_(mean)/*L*_(opt), *L*_(maxy)/*L*_(opt) and *L*_(mean)/*L*_(F=M).

What this package adds is that every indicator comes with a **95%
confidence interval** and a **probability** of being below its reference
level, and that **missing life-history values are estimated** (and the
extra uncertainty is carried into the intervals) instead of stopping the
analysis.

This tutorial follows the order of the web app (see
[`run_app()`](https://ragav89.github.io/FishLBI/reference/run_app.md)):
data, life history, analysis, tables, figures. You can run every chunk
yourself.

## 2. Installation

``` r

install.packages("remotes")
remotes::install_github("Ragav89/FishLBI")
library(FishLBI)
```

To open the web app, which needs no R code, run

``` r

run_app()
```

## 3. The data

FishLBI works with two kinds of length data.

- **Raw lengths**: one number per fish.
- **Length-frequency data**: a length class (its midpoint) and the
  number of fish in it.

[`lbi_data()`](https://ragav89.github.io/FishLBI/reference/lbi_data.md)
accepts a vector, a data frame, or the path of an Excel or CSV file. The
package contains invented example data so that you can try every step.

### 3.1 Raw lengths

``` r

x <- lbi_example("raw")$length     # 600 invented lengths, in cm
head(x)
#> [1] 23.6 24.6 20.6 23.7 22.4 20.4
d <- lbi_data(x, unit = "cm")
d
#> <lbi_data> raw lengths (cm)
#>   Fish: 600   Range: 14.3 to 36 cm
#>   Suggested class width: 1 cm (about 23 classes)
```

Raw lengths have to be grouped into classes.
[`lbi_data()`](https://ragav89.github.io/FishLBI/reference/lbi_data.md)
suggests a tidy class width that gives about 20 classes. Use **at least
10 classes, and preferably about 20**. Too few classes hide the shape of
the distribution; too many leave single classes with a handful of fish
and make the indicators jump.

### 3.2 Length-frequency data

If you already have counts per length class, give the midpoints and the
counts.

``` r

lbi_example("counts")
#>    length count
#> 1      15    10
#> 2      17    20
#> 3      19    36
#> 4      21    44
#> 5      23    34
#> 6      25    24
#> 7      27    14
#> 8      29    10
#> 9      31     5
#> 10     33     3
lbi_data(lbi_example("counts"))
#> <lbi_data> length-frequency data (cm)
#>   Fish: 200   Range: 15 to 33 cm
#>   Length classes: 10 (width 2 cm)
```

### 3.3 Reading an Excel file

The package ships with Excel files in the format that students use. The
first sheet is read. A file with one column is read as raw lengths; a
file with a length column and a count column as length-frequency data.

``` r

list.files(system.file("extdata", package = "FishLBI"))
#> [1] "dummy_fish_20_bins.xlsx"        "dummy_fish_heavy_fishing.xlsx" 
#> [3] "dummy_fish_light_fishing.xlsx"  "dummy_shrimp_length_count.xlsx"
#> [5] "template_length_and_count.xlsx" "template_raw_lengths.xlsx"
f <- system.file("extdata", "dummy_fish_20_bins.xlsx", package = "FishLBI")
bins <- lbi_data(f)
bins
#> <lbi_data> length-frequency data (cm)
#>   Fish: 600   Range: 15.5 to 34.5 cm
#>   Length classes: 20 (width 1 cm)
```

### 3.4 Units

Lengths can be in **cm or mm**. Say so in
[`lbi_data()`](https://ragav89.github.io/FishLBI/reference/lbi_data.md)
and give every life-history value in the same unit. The equations that
need centimetres convert for you.

``` r

lbi_data(x * 10, unit = "mm")
#> <lbi_data> raw lengths (mm)
#>   Fish: 600   Range: 143 to 360 mm
#>   Suggested class width: 10 mm (about 23 classes)
```

## 4. Life-history values

Every indicator is compared with a length of your species: the length at
first maturity *L*_(m), the optimum length *L*_(opt) (where a cohort
reaches its greatest weight) or the asymptotic length *L*_(∞). **Values
measured on your own stock give the most reliable results and the
narrowest confidence intervals.** When a value is missing, FishLBI
estimates it:

| Value | Estimated from | Equation | Source |
|:---|:---|:---|:---|
| *L*_(∞) | *L*_(max), the largest known length | log *L*_(∞) = 0.044 + 0.9841 log *L*_(max) | Froese and Binohlan (2000) |
| *L*_(m) | *L*_(∞) | log *L*_(m) = 0.8979 log *L*_(∞) − 0.0782 | Froese and Binohlan (2000) |
| *L*_(opt) | *L*_(∞) and M/K | *L*_(opt) = 3 *L*_(∞) / (3 + M/K) | Froese (2004) |
| M/K | nothing | 1.5 | a common default |

(Logarithms are base 10 and lengths in cm.) The three estimators are
available as functions:

``` r

estimate_linf(lmax = 38)
#> [1] 39.68853
estimate_lm(linf = 40)
#> [1] 22.92396
estimate_lopt(linf = 40, mk = 1.5)
#> [1] 26.66667
```

You may know **a ratio instead of a value**: for example,
*L*_(m)/*L*_(∞) from a related species. The ratio is used with
`lm_linf`, and for shrimps and other invertebrates it is a better choice
than the fish equation for *L*_(m).

How much do the estimates matter? For one stock, *L*_(m) can lie roughly
0.56 to 1.77 times the value that the equation gives (a 95% range, from
the residual error of the equation). This uncertainty is carried into
the analysis, so an estimated *L*_(m) gives wider intervals than a
measured one. Section 8 shows this.

## 5. Running the analysis

[`lbi_analyse()`](https://ragav89.github.io/FishLBI/reference/lbi_analyse.md)
takes the data and whatever life-history values you have. Leave the rest
as `NA`.

``` r

r <- lbi_analyse(d, linf = 40, lm = 20, mk = 1.5, B = 1000, seed = 2026)
r
#> FishLBI 2.3: length-based indicators
#> 600 fish, 23 length classes of 1 cm, 1000 bootstrap runs
#> 
#> Life history used:  Linf = 40.0 cm   Lm = 20.0 cm   Lopt = 26.7 cm   M/K = 1.5
#> 
#>  indicator  estimate 95% CI    reference         
#>  Pmat       80%      58–92%    100%              
#>  Lc/Lm      19.5 cm  17.5–19.5 > Lm = 20.0 cm    
#>  L25%/Lm    20.5 cm  20.1–20.8 > Lm = 20.0 cm    
#>  Popt       32%      18–40%    100%              
#>  Lmean/Lopt 24.4 cm  23.8–24.8 ≈ Lopt = 26.7 cm  
#>  Lmaxy/Lopt 25.5 cm  22.5–27.5 ≈ Lopt = 26.7 cm  
#>  Pmega      11%      3–28%     > 30%             
#>  Lmax5%/L∞  33.5 cm  32.7–34.2 > 0.8 L∞ = 32.0 cm
#>  L95%/L∞    31.9 cm  30.8–32.8 > 0.8 L∞ = 32.0 cm
#>  Lmean/LF=M 24.4 cm  23.8–24.8 ≥ LF=M = 24.6 cm  
#> 
#> Of the 10 indicators, 3 are below, 1 is probably below, 3 are at and 3 are probably above the reference.
```

The printout shows the life-history values used and the ten indicators.
Each bootstrap run redraws the fish with replacement **and** varies the
life-history values, so the intervals include both the sampling error
and the uncertainty of *L*_(∞), *L*_(m) and *L*_(opt). A value that you
give varies by a coefficient of variation of 5% (10% for M/K and for a
borrowed ratio); an estimated value varies by the residual error of its
equation. `B` is the number of runs, and `seed` makes the result
reproducible.

## 6. Table 1: the indicators

[`lbi_table()`](https://ragav89.github.io/FishLBI/reference/lbi_table.md)
gives the tables as data frames, which you can edit, write to a file, or
paste into a manuscript.

``` r

t1 <- lbi_table(r, "indicators")
t1[, c("indicator", "estimate", "ci", "reference")]
#>    indicator estimate        ci          reference
#> 1       Pmat      80%    58–92%               100%
#> 2         Lc  19.5 cm 17.5–19.5     > Lm = 20.0 cm
#> 3        L25  20.5 cm 20.1–20.8     > Lm = 20.0 cm
#> 4       Popt      32%    18–40%               100%
#> 5      Lmean  24.4 cm 23.8–24.8   ≈ Lopt = 26.7 cm
#> 6      Lmaxy  25.5 cm 22.5–27.5   ≈ Lopt = 26.7 cm
#> 7      Pmega      11%     3–28%              > 30%
#> 8      Lmax5  33.5 cm 32.7–34.2 > 0.8 L∞ = 32.0 cm
#> 9        L95  31.9 cm 30.8–32.8 > 0.8 L∞ = 32.0 cm
#> 10     Lmean  24.4 cm 23.8–24.8   ≥ LF=M = 24.6 cm
```

The same table also holds the **description**, the **equation** and the
**indicator ratio** of each indicator, and the numbers (`value`,
`lower`, `upper`) for plotting:

``` r

t1[, c("indicator", "description", "equation", "ratio")]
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
#>                                                  equation      ratio
#> 1                                     N(L ≥ Lm) ÷ N × 100          -
#> 2  Lc = first class with n ≥ 0.5 × n of the tallest class      Lc/Lm
#> 3                        L25% = 25th percentile of length    L25%/Lm
#> 4                    N(0.9 Lopt ≤ L ≤ 1.1 Lopt) ÷ N × 100          -
#> 5                                  Lmean = mean of L ≥ Lc Lmean/Lopt
#> 6                   Lmaxy = class with the highest n × L³ Lmaxy/Lopt
#> 7                               N(L > 1.1 Lopt) ÷ N × 100          -
#> 8                         Lmax5% = mean of the largest 5%  Lmax5%/L∞
#> 9                        L95% = 95th percentile of length    L95%/L∞
#> 10              LF=M = 0.75 Lc + 0.25 L∞ (when M/K = 1.5) Lmean/LF=M
```

Proportions (*P*_(mat), *P*_(opt), *P*_(mega)) are given in per cent,
and lengths in the unit of your data.

## 7. Table 2: comparison with the reference levels

The ratio of each estimate to its reference length is compared with the
reference level. Because the bootstrap gives a whole distribution for
each ratio, we can say *how likely* it is that the indicator is below
the reference.

``` r

t2 <- lbi_table(r, "comparison")
t2[, c("comparison", "estimate", "reference", "p_below", "p_at_or_above", "result")]
#>    comparison         estimate   reference p_below p_at_or_above
#> 1        Pmat      80% (58–92)        100%    >99%           <1%
#> 2       Lc/Lm 0.97 (0.85–1.08)         > 1     75%           25%
#> 3      L25/Lm 1.02 (0.92–1.14)         > 1     31%           69%
#> 4        Popt      32% (18–40)        100%    >99%           <1%
#> 5  Lmean/Lopt 0.92 (0.82–1.04) ≈ 1 (> 0.9)     38%           62%
#> 6  Lmaxy/Lopt 0.96 (0.82–1.12) ≈ 1 (> 0.9)     16%           84%
#> 7       Pmega       11% (3–28)       > 30%     98%            2%
#> 8  Lmax5/Linf 0.84 (0.76–0.93)       > 0.8     17%           83%
#> 9    L95/Linf 0.80 (0.72–0.89)       > 0.8     55%           45%
#> 10  Lmean/LFM 0.99 (0.94–1.06)         ≥ 1     52%           48%
#> 11    Overall                                                   
#>              result
#> 1             Below
#> 2    Probably below
#> 3    Probably above
#> 4             Below
#> 5  At the reference
#> 6    Probably above
#> 7             Below
#> 8    Probably above
#> 9  At the reference
#> 10 At the reference
#> 11
```

How to read it:

- **`p_below`** is the share of bootstrap runs in which the indicator
  was below its reference level, and **`p_at_or_above`** is the share in
  which it reached the reference.
- The wording follows the probability: **“Below”** or **“Above”** means
  90% or more; **“Probably below/above”** means 65% to 90%; and **“At
  the reference”** means that the two sides are nearly equal (35% to
  65%), so the data cannot tell.
- The `meaning` column says in words what each result implies for the
  fishery, for example that fishing starts before the fish reach
  maturity.

``` r

t2$meaning[c(1, 5, 11)]
#> [1] "20% of the catch was taken before first maturity. The target is 100%."                                                                                                                                                   
#> [2] "The result is too close to call. The chance that the average fish is caught before it reaches the length of best yield is 38%. The chance that the average fish is caught near or above the length of best yield is 62%."
#> [3] "Of the 10 indicators, 3 are below, 1 is probably below, 3 are at and 3 are probably above the reference."
```

The reference levels are those of the sources: *P*_(mat) and *P*_(opt)
100%, *P*_(mega) above 30%, *L*_(c)/*L*_(m) and *L*_(25%)/*L*_(m) above
1, *L*_(mean)/*L*_(opt) and *L*_(maxy)/*L*_(opt) about 1 (above 0.9),
*L*_(max5%)/*L*_(∞) and *L*_(95%)/*L*_(∞) above 0.8, and
*L*_(mean)/*L*_(F=M) at least 1. *L*_(F=M) is the mean length expected
when F = M (a proxy for fishing at MSY); it is
`(L∞ × K/M + 2 Lc) / (K/M + 2)` (Jardim et al. 2015), which equals 0.75
*L*_(c) + 0.25 *L*_(∞) when M/K = 1.5.

A result is a statement about *one indicator*. The overall row counts
how many of the ten are on each side. Read the indicators together, and
do not treat a single one as a verdict on the stock.

## 8. Missing life-history values: what it costs

Suppose we know the stock’s *L*_(max) but nothing else. FishLBI then
estimates *L*_(∞), *L*_(m) and *L*_(opt).

``` r

r_est <- lbi_analyse(d, lmax = 36, B = 1000)
lbi_table(r_est, "life")
#>   value    used                    source
#> 1  Linf 37.6 cm       Estimated from Lmax
#> 2    Lm 21.7 cm         Estimated from L∞
#> 3  Lopt 25.1 cm Estimated from L∞ and M/K
#> 4   M/K    1.50             Usual default
```

The `source` column says where each value came from. Compare the
intervals of *P*_(mat) with a measured *L*_(m) and with an estimated
one:

``` r

ci_width <- function(res, key) { t <- lbi_table(res)[lbi_table(res)$indicator == key, ]; t$upper - t$lower }
data.frame(
  `Lm` = c("measured (20 cm)", "estimated"),
  `Pmat` = c(lbi_table(r)$estimate[1], lbi_table(r_est)$estimate[1]),
  `95% CI` = c(lbi_table(r)$ci[1], lbi_table(r_est)$ci[1]),
  `width (points)` = round(c(ci_width(r, "Pmat"), ci_width(r_est, "Pmat")), 0),
  check.names = FALSE)
#>                 Lm Pmat 95% CI width (points)
#> 1 measured (20 cm)  80% 58–92%             34
#> 2        estimated  61% 0–100%            100
```

The estimated version has a wider interval, and often a different
estimate. This is the reason for the advice to **enter measured values
whenever you have them**. FishLBI also warns you:

``` r

lbi_cautions(r_est)
#> [1] "Lm was estimated from L∞ with an equation for fishes. For one stock the true value can be 0.56 to 1.77 times the estimate. For shrimp, enter a measured Lm or a ratio."
```

If you give neither `linf` nor `lmax`, the largest fish in the sample
stands in for *L*_(max). In a heavily fished stock the large fish are
already gone, so this makes the stock look healthier than it is, and the
package says so in the cautions.

## 9. Figures

### 9.1 Figure 1: the length distribution with *L*_(m), *L*_(opt) and *L*_(∞)

``` r

plot(r)
```

![](tutorial_files/figure-html/fig1-1.png)

The bars are the length classes, coloured by the zone they fall in:
immature (below *L*_(m)), mature but below the optimum, optimum length
(within 10% of *L*_(opt)) and mega-spawners (above 1.1 *L*_(opt)). The
brackets give *P*_(mat), *P*_(opt) and *P*_(mega) with their 95%
confidence intervals.

### 9.2 Figure 2: all indicators against their reference levels

``` r

plot(r, "reference")
```

![](tutorial_files/figure-html/fig2-1.png)

Each point is the estimate divided by its reference level, with its 95%
confidence interval. Points to the right of the dashed line meet the
reference. An interval that crosses the line is a result that the data
cannot settle.

### 9.3 Saving figures for a journal

Both figures are drawn as `ggplot` objects, so you can add to them as
usual.
[`lbi_save_plot()`](https://ragav89.github.io/FishLBI/reference/lbi_save_plot.md)
saves them at 180 mm width (double column); TIFF and PNG are 600 dpi and
PDF is vector.

``` r

lbi_save_plot(plot(r), "Figure1.tiff", height = 4.5)
lbi_save_plot(plot(r, "reference"), "Figure2.pdf", height = 4)
```

## 10. Choosing the class width

For raw lengths the class width changes the indicators that depend on
classes (*L*_(c), *L*_(mean), *L*_(maxy)). The default picks a tidy
width that gives about 20 classes. Here is the effect of other widths on
the same fish:

``` r

w <- c(0.5, 1, 2, 4)
res <- lapply(w, function(wi) lbi_analyse(d, linf = 40, lm = 20, width = wi, B = 300))
data.frame(width_cm = w, classes = sapply(res, `[[`, "classes"),
           Pmat = sapply(res, function(z) round(100 * z$est[["Pmat"]])),
           Lc = sapply(res, function(z) z$est[["Lc"]]),
           Lmean = sapply(res, function(z) round(z$est[["Lmean"]], 1)))
#>   width_cm classes Pmat    Lc Lmean
#> 1      0.5      45   80 19.75  24.6
#> 2      1.0      23   80 19.50  24.4
#> 3      2.0      12   80 19.00  24.1
#> 4      4.0       7   80 18.00  23.7
```

*P*_(mat) and the proportions hardly change, but *L*_(c) moves with the
width, because it is the lower edge of a class. With 7 classes the
picture is too coarse; with 45 the classes are noisy. About 20 is a good
compromise. If your data are already in classes, the width is fixed by
the data.

## 11. A worked example: heavy and light fishing

The package contains two invented samples from stocks that differ in
fishing pressure. Both use the same procedure; only the life-history
values differ because the stocks differ in size.

``` r

f1 <- system.file("extdata", "dummy_fish_heavy_fishing.xlsx", package = "FishLBI")
f2 <- system.file("extdata", "dummy_fish_light_fishing.xlsx", package = "FishLBI")
heavy <- lbi_analyse(lbi_data(f1), linf = 40, lm = 20, B = 1000)
light <- lbi_analyse(lbi_data(f2), linf = 46, lm = 23, B = 1000)
heavy
#> FishLBI 2.3: length-based indicators
#> 568 fish, 19 length classes of 1.5 cm, 1000 bootstrap runs
#> 
#> Life history used:  Linf = 40.0 cm   Lm = 20.0 cm   Lopt = 26.7 cm   M/K = 1.5
#> 
#>  indicator  estimate 95% CI    reference         
#>  Pmat       36%      19–56%    100%              
#>  Lc/Lm      15.8 cm  14.2–15.8 > Lm = 20.0 cm    
#>  L25%/Lm    16.4 cm  16.0–16.7 > Lm = 20.0 cm    
#>  Popt       11%      3–20%     100%              
#>  Lmean/Lopt 19.8 cm  19.1–20.0 ≈ Lopt = 26.7 cm  
#>  Lmaxy/Lopt 20.2 cm  17.2–21.8 ≈ Lopt = 26.7 cm  
#>  Pmega      1%       0–5%      > 30%             
#>  Lmax5%/L∞  28.0 cm  27.0–29.0 > 0.8 L∞ = 32.0 cm
#>  L95%/L∞    26.2 cm  25.2–27.0 > 0.8 L∞ = 32.0 cm
#>  Lmean/LF=M 19.8 cm  19.1–20.0 ≥ LF=M = 21.8 cm  
#> 
#> Of the 10 indicators, 10 are below the reference.
```

In the heavily fished sample, all ten indicators are below their
references: the fish are caught before they mature, the mean length is
far below the optimum and large spawners are almost absent. Now the
lightly fished sample:

``` r

light
#> FishLBI 2.3: length-based indicators
#> 607 fish, 17 length classes of 1.5 cm, 1000 bootstrap runs
#> 
#> Life history used:  Linf = 46.0 cm   Lm = 23.0 cm   Lopt = 30.7 cm   M/K = 1.5
#> 
#>  indicator  estimate 95% CI    reference         
#>  Pmat       98%      89–100%   100%              
#>  Lc/Lm      26.2 cm  24.8–26.2 > Lm = 23.0 cm    
#>  L25%/Lm    26.8 cm  26.5–27.2 > Lm = 23.0 cm    
#>  Popt       49%      33–56%    100%              
#>  Lmean/Lopt 30.7 cm  30.0–31.0 ≈ Lopt = 30.7 cm  
#>  Lmaxy/Lopt 32.2 cm  29.2–35.2 ≈ Lopt = 30.7 cm  
#>  Pmega      19%      4–44%     > 30%             
#>  Lmax5%/L∞  39.5 cm  38.6–40.3 > 0.8 L∞ = 36.8 cm
#>  L95%/L∞    37.6 cm  36.5–38.2 > 0.8 L∞ = 36.8 cm
#>  Lmean/LF=M 30.7 cm  30.0–31.0 ≥ LF=M = 31.2 cm  
#> 
#> Of the 10 indicators, 2 are below, 1 is probably below, 2 are at and 5 are above the reference.
```

Here five of the ten indicators are above their references, and two more
are at the reference. The ones still below are *P*_(mat) and *P*_(opt),
whose targets of 100% are strict, and, probably, *P*_(mega). Plot the
two samples to see the difference:

``` r

plot(heavy, "reference") + ggplot2::ggtitle("Heavily fished")
```

![](tutorial_files/figure-html/side-1.png)

``` r

plot(light, "reference") + ggplot2::ggtitle("Lightly fished")
```

![](tutorial_files/figure-html/side-2.png)

## 12. Shrimps

Shrimps and other invertebrates do not follow the fish equations for
*L*_(m). Give a measured *L*_(m), or the ratio *L*_(m)/*L*_(∞) from a
related species. This example is a length-frequency table in **mm**.

``` r

f3 <- system.file("extdata", "dummy_shrimp_length_count.xlsx", package = "FishLBI")
sh <- lbi_data(f3, unit = "mm")
sh
#> <lbi_data> length-frequency data (mm)
#>   Fish: 687   Range: 55 to 175 mm
#>   Length classes: 88 (width 10 mm)
rs <- lbi_analyse(sh, linf = 190, lm_linf = 0.5, B = 1000)
lbi_table(rs, "life")
#>   value   used                    source
#> 1  Linf 190 mm                     Yours
#> 2    Lm  95 mm           L∞ × your ratio
#> 3  Lopt 127 mm Estimated from L∞ and M/K
#> 4   M/K   1.50             Usual default
```

## 13. Good practice and limits

- **Enter the fish you measured, not the raised catch.** The confidence
  intervals assume that each row is a fish. Counts raised to the total
  catch make the intervals far too narrow, and the package warns about
  them.
- **Use a representative sample** from gear that can catch the large
  fish. The indicators assume a stable stock and a sample of the catch.
- **Do at least 10 classes, preferably about 20**, and a few hundred
  fish if you can. With fewer than 100 fish, treat results as
  provisional.
- **The confidence interval does not cover everything.** It covers
  sampling error and the uncertainty of the life-history values, but not
  bias in the sample, gear selection, or a wrong reference level.
- **Use the indicators over time and together.** Kell et al. (2022)
  evaluated the skill of length-based indicators for identifying stock
  status and found it limited; trends over several years are more
  reliable than a single value.
- **Your own life-history values come first.** The estimating equations
  are a fallback.

## 14. The web app

Everything above is also available without code:
[`run_app()`](https://ragav89.github.io/FishLBI/reference/run_app.md)
opens the same calculations as a web page, where students upload an
Excel file, tick the life-history values they have, press **Start
analysis**, and get the tables, the figures and a report. The app is
also online at <https://oj3chj-ragavan-nadarajah.shinyapps.io/FishLBI/>.

## 15. Citing FishLBI

``` r

citation("FishLBI")
#> To cite package 'FishLBI' in publications use:
#> 
#>   Ragavan, N. (2026). FishLBI: Length-based indicators for data-limited
#>   fish and shrimp stocks (Version 2.3) [R package and web application].
#>   Department of Fisheries, University of Jaffna, Sri Lanka.
#>   https://doi.org/10.5281/zenodo.25827775
#> 
#> A BibTeX entry for LaTeX users is
#> 
#>   @Manual{,
#>     title = {FishLBI: Length-Based Indicators for Data-Limited Fish and Shrimp Stocks},
#>     author = {N. Ragavan},
#>     year = {2026},
#>     note = {R package version 2.3.0. Department of Fisheries, University of Jaffna, Sri Lanka},
#>     doi = {10.5281/zenodo.25827775},
#>     url = {https://github.com/Ragav89/FishLBI},
#>   }
```

## References

- Beverton RJH, Holt SJ (1957) *On the Dynamics of Exploited Fish
  Populations.* Reprinted 1993, Springer.
  <https://doi.org/10.1007/978-94-011-2106-4>
- Efron B (1979) Bootstrap methods: another look at the jackknife. *The
  Annals of Statistics* 7:1–26. <https://doi.org/10.1214/aos/1176344552>
- Froese R (2004) Keep it simple: three indicators to deal with
  overfishing. *Fish and Fisheries* 5:86–91.
  <https://doi.org/10.1111/j.1467-2979.2004.00144.x>
- Froese R, Binohlan C (2000) Empirical relationships to estimate
  asymptotic length, length at first maturity and length at maximum
  yield per recruit in fishes, with a simple method to evaluate length
  frequency data. *Journal of Fish Biology* 56:758–773.
  <https://doi.org/10.1111/j.1095-8649.2000.tb00870.x>
- ICES (2015) Report of the Fifth Workshop on the Development of
  Quantitative Assessment Methodologies based on LIFE-history traits,
  exploitation characteristics, and other relevant parameters for
  data-limited stocks (WKLIFE V). ICES CM 2015/ACOM:56.
  <https://archimer.ifremer.fr/doc/00586/69843/67738.pdf>
- Jardim E, Azevedo M, Brites NM (2015) Harvest control rules for data
  limited stocks using length-based reference points and survey biomass
  indices. *Fisheries Research* 171:12–19.
  <https://doi.org/10.1016/j.fishres.2014.11.013>
- Kell LT, Minto C, Gerritsen HD (2022) Evaluation of the skill of
  length-based indicators to identify stock status and trends. *ICES
  Journal of Marine Science* 79:1202–1216.
  <https://doi.org/10.1093/icesjms/fsac043>
