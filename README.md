# FishLBI

**Length-based indicators for data-limited fish and shrimp stocks**

FishLBI is a Shiny web app that assesses a stock from length data. No R coding is needed.

**Live app:** https://oj3chj-ragavan-nadarajah.shinyapps.io/FishLBI/

![FishLBI results page, with invented example data](docs/results.png)

## Features

- Reads raw lengths, or length and count, from Excel or CSV
- Calculates ten length-based indicators (Froese 2004; ICES 2015)
- Estimates missing life-history values (Froese and Binohlan 2000)
- Gives a 95% confidence interval for every indicator, from 1,000 bootstrap runs
- Compares each indicator with its reference level and explains the result
- Exports figures (TIFF, PNG, PDF), Excel tables and an HTML report

![FishLBI graphs page, with invented example data](docs/graphs.png)

## Run it on your computer

```r
install.packages(c("shiny", "bslib", "ggplot2", "readxl", "writexl", "base64enc"))
shiny::runGitHub("FishLBI", "Ragav89")
```

## Data format

The first sheet of the file is read. Use one of these layouts:

| Layout | Columns |
|---|---|
| Raw lengths | One column, one fish per row |
| Length frequency | `length` (class midpoint) and `count` |

Use one unit (cm or mm) for all lengths. Use at least 10 length classes, preferably about 20. Excel templates are in `www/`.

## Limits

- The methods assume a stable stock, a representative sample, and gear that can catch large fish.
- The confidence interval treats fish as independent, so it can be too narrow when many fish come from the same catch.
- The equations for missing L∞ and Lm were fitted to fishes. For shrimp, enter measured values.
- The uncertainty given to life-history values (CV 5% for entered values, 10% for M/K) and the probability wording (90%, 65%, 35%) are settings of this app. They can be changed in `R/lbi.R`.

## Files

| Path | Content |
|---|---|
| `app.R` | Screens, tables and figures |
| `R/lbi.R` | All calculations |
| `tests/test_lbi.R` | Checks of the calculations (run from inside `tests/`; needs `testthat`) |
| `www/` | Excel templates |

## How to cite

Ragavan, N. (2026). FishLBI: Length-based indicators for data-limited fish and shrimp stocks (Version 2.3) [Web application]. Department of Fisheries, University of Jaffna, Sri Lanka. [https://oj3chj-ragavan-nadarajah.shinyapps.io/FishLBI/](https://doi.org/10.5281/zenodo.25827775 (app: https://oj3chj-ragavan-nadarajah.shinyapps.io/FishLBI/))

## References

- Froese R (2004). Keep it simple: three indicators to deal with overfishing. *Fish and Fisheries* 5:86–91. https://doi.org/10.1111/j.1467-2979.2004.00144.x
- Froese R, Binohlan C (2000). Empirical relationships to estimate asymptotic length, length at first maturity and length at maximum yield per recruit in fishes, with a simple method to evaluate length frequency data. *Journal of Fish Biology* 56:758–773. https://doi.org/10.1111/j.1095-8649.2000.tb00870.x
- ICES (2015). Report of WKLIFE V. ICES CM 2015/ACOM:56. https://archimer.ifremer.fr/doc/00586/69843/67738.pdf
- Jardim E, Azevedo M, Brites NM (2015). Harvest control rules for data limited stocks using length-based reference points and survey biomass indices. *Fisheries Research* 171:12–19. https://doi.org/10.1016/j.fishres.2014.11.013

## Licence

GPL-3.0. See `LICENSE`.
