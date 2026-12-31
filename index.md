# FishLBI

**Length-based indicators for data-limited fish and shrimp stocks**

FishLBI is an R package and a web app that assess a stock from length
data. It calculates the length-based indicators of Froese (2004) and
ICES (2015), compares each with its reference level, and gives 95%
bootstrap confidence intervals. Life-history values that you do not have
(asymptotic length, length at maturity, optimum length) are estimated,
and the extra uncertainty is carried into the intervals.

- **Tutorial and help pages:** <https://ragav89.github.io/FishLBI/>
- **Web app (no R code needed):**
  <https://oj3chj-ragavan-nadarajah.shinyapps.io/FishLBI/>

![FishLBI results page, with invented example
data](reference/figures/results.png)

FishLBI results page, with invented example data

## Install

``` r

install.packages("remotes")
remotes::install_github("Ragav89/FishLBI")
```

## Quick start

``` r

library(FishLBI)

d <- lbi_data(lbi_example("raw")$length, unit = "cm")      # or lbi_data("my_file.xlsx")
r <- lbi_analyse(d, linf = 40, lm = 20, mk = 1.5)           # leave out what you do not know
r

lbi_table(r, "indicators")     # Table 1: indicators, 95% CI, reference levels
lbi_table(r, "comparison")     # Table 2: probability below the reference, and what it means
plot(r)                        # Figure 1: length distribution with Lm, Lopt, Linf, Pmat, Popt, Pmega
plot(r, "reference")           # Figure 2: every indicator against its reference
lbi_save_plot(plot(r), "Figure1.tiff")   # 180 mm wide, 600 dpi

run_app()                      # the web app, on your computer
```

Read the full tutorial with
[`vignette("tutorial", package = "FishLBI")`](https://ragav89.github.io/FishLBI/articles/tutorial.md).

![FishLBI graphs page, with invented example
data](reference/figures/graphs.png)

FishLBI graphs page, with invented example data

## What it does

- Reads raw lengths, or length classes and counts, from a vector, a data
  frame, Excel or CSV
- Calculates ten indicators: *P*mat, *P*opt, *P*mega (Froese 2004);
  *L*c/*L*m, *L*25%/*L*m, *L*max5%/*L*∞, *L*95%/*L*∞, *L*mean/*L*opt,
  *L*maxy/*L*opt, *L*mean/*L*F=M (ICES 2015)
- Estimates missing *L*∞, *L*m and *L*opt (Froese and Binohlan 2000;
  Froese 2004)
- Gives a 95% confidence interval for every indicator from 1,000
  bootstrap runs that also vary the life-history values
- Compares each indicator with its reference level and says in words
  what the result means
- Draws journal-ready figures (TIFF, PNG, PDF)

## Limits

- The methods assume a stable stock, a representative sample, and gear
  that can catch large fish.
- The confidence interval treats fish as independent, so it can be too
  narrow when many fish come from the same catch.
- The equations for missing *L*∞ and *L*m were fitted to fishes. For
  shrimp, enter measured values or a ratio.
- The uncertainty given to life-history values (CV 5% for entered
  values, 10% for M/K) and the probability wording (90%, 65%, 35%) are
  settings of this package, set in `R/lbi.R`.
- Length-based indicators are better at showing trends than at
  classifying stock status in a single year (Kell et al. 2022). Read the
  indicators together.

## Deploying the web app

`deploy/deploy_shinyapps.R` builds a small folder from `inst/app` and
the package code and deploys it to shinyapps.io.

## How to cite

Ragavan, N. (2026). FishLBI: Length-based indicators for data-limited
fish and shrimp stocks (Version 2.3) \[R package and web application\].
Department of Fisheries, University of Jaffna, Sri Lanka.
<https://doi.org/10.5281/zenodo.25827775>

In R: `citation("FishLBI")`.

## References

- Froese R (2004). Keep it simple: three indicators to deal with
  overfishing. *Fish and Fisheries* 5:86–91.
  <https://doi.org/10.1111/j.1467-2979.2004.00144.x>
- Froese R, Binohlan C (2000). Empirical relationships to estimate
  asymptotic length, length at first maturity and length at maximum
  yield per recruit in fishes, with a simple method to evaluate length
  frequency data. *Journal of Fish Biology* 56:758–773.
  <https://doi.org/10.1111/j.1095-8649.2000.tb00870.x>
- ICES (2015). Report of the Fifth Workshop on the Development of
  Quantitative Assessment Methodologies based on LIFE-history traits,
  exploitation characteristics, and other relevant parameters for
  data-limited stocks (WKLIFE V). ICES CM 2015/ACOM:56.
- Jardim E, Azevedo M, Brites NM (2015). Harvest control rules for data
  limited stocks using length-based reference points and survey biomass
  indices. *Fisheries Research* 171:12–19.
  <https://doi.org/10.1016/j.fishres.2014.11.013>
- Kell LT, Minto C, Gerritsen HD (2022). Evaluation of the skill of
  length-based indicators to identify stock status and trends. *ICES
  Journal of Marine Science* 79:1202–1216.
  <https://doi.org/10.1093/icesjms/fsac043>

## Licence

GPL-3.0 (see `LICENSE`).
