# Analyse length data with length-based indicators

Calculates the ten indicators of Froese (2004) and ICES (2015), compares
each with its reference level, and gives 95 leave out are estimated from
the others, and the extra uncertainty is carried into the confidence
intervals.

## Usage

``` r
lbi_analyse(
  data,
  linf = NA,
  lm = NA,
  lopt = NA,
  mk = NA,
  lmax = NA,
  lm_linf = NA,
  width = NULL,
  B = 1000,
  seed = 2026,
  b = 3,
  unit = "cm"
)
```

## Arguments

- data:

  An \`lbi_data\` object from \[lbi_data()\], or anything \[lbi_data()\]
  accepts.

- linf:

  Asymptotic length \\L\_\infty\\. \`NA\` to estimate it from \`lmax\`.

- lm:

  Length at first maturity \\L_m\\. \`NA\` to estimate it.

- lopt:

  Optimum length \\L\_{opt}\\. \`NA\` to estimate it from \`linf\` and
  \`mk\`.

- mk:

  The ratio M/K (natural mortality over the growth coefficient). \`NA\`
  uses 1.5.

- lmax:

  Largest known length of the species, used to estimate \`linf\`.

- lm_linf:

  A ratio \\L_m/L\_\infty\\ from a related species. Used for \\L_m\\
  when \`lm\` is \`NA\`; more suitable than the fish equation for
  shrimps and other invertebrates.

- width:

  Class width for raw lengths. \`NULL\` picks a tidy width that gives
  about 20 classes. Ignored for length-frequency data.

- B:

  Number of bootstrap runs.

- seed:

  Random seed, so that results can be reproduced.

- b:

  Exponent of the length-weight relationship used for \\L\_{maxy}\\; 3
  if unknown.

- unit:

  Unit of the lengths and life-history values. Only used when \`data\`
  is not already an \`lbi_data\` object.

## Value

An object of class \`lbi\`. Use \[lbi_table()\] for the tables,
\[plot.lbi()\] for the figures and \[lbi_cautions()\] for warnings about
the data.

## Details

Each bootstrap run redraws the fish with replacement and also varies
\\L\_\infty\\, \\L_m\\, \\L\_{opt}\\ and M/K: a value you give varies by
a coefficient of variation of 5 residual error of the equation of Froese
and Binohlan (2000). The percentile interval of the runs is the 95
probability used in the comparison table.

If you give neither \`linf\` nor \`lmax\`, the largest fish in the
sample stands in for \`lmax\`. In a heavily fished stock this makes the
stock look healthier than it is; the result carries a caution.

## References

Froese R (2004) Keep it simple: three indicators to deal with
overfishing. \*Fish and Fisheries\* 5:86-91.
[doi:10.1111/j.1467-2979.2004.00144.x](https://doi.org/10.1111/j.1467-2979.2004.00144.x)

Froese R, Binohlan C (2000) Empirical relationships to estimate
asymptotic length, length at first maturity and length at maximum yield
per recruit in fishes. \*Journal of Fish Biology\* 56:758-773.
[doi:10.1111/j.1095-8649.2000.tb00870.x](https://doi.org/10.1111/j.1095-8649.2000.tb00870.x)

ICES (2015) Report of the Fifth Workshop on the Development of
Quantitative Assessment Methodologies based on LIFE-history traits,
exploitation characteristics, and other relevant parameters for
data-limited stocks (WKLIFE V). ICES CM 2015/ACOM:56.

Jardim E, Azevedo M, Brites NM (2015) Harvest control rules for data
limited stocks using length-based reference points and survey biomass
indices. \*Fisheries Research\* 171:12-19.
[doi:10.1016/j.fishres.2014.11.013](https://doi.org/10.1016/j.fishres.2014.11.013)

## Examples

``` r
d <- lbi_data(lbi_example("counts"))
# all life-history values known
r <- lbi_analyse(d, linf = 40, lm = 20, lopt = 27, mk = 1.5, B = 200)
r
#> FishLBI 2.3: length-based indicators
#> 200 fish, 10 length classes of 2 cm, 200 bootstrap runs
#> 
#> Life history used:  Linf = 40.0 cm   Lm = 20.0 cm   Lopt = 27.0 cm   M/K = 1.5
#> 
#>  indicator  estimate 95% CI    reference         
#>  Pmat       67%      42–88%    100%              
#>  Lc/Lm      19.0 cm  17.0–19.0 > Lm = 20.0 cm    
#>  L25%/Lm    19.0 cm  19.0–19.0 > Lm = 20.0 cm    
#>  Popt       24%      10–37%    100%              
#>  Lmean/Lopt 23.0 cm  22.0–23.6 ≈ Lopt = 27.0 cm  
#>  Lmaxy/Lopt 23.0 cm  21.0–27.0 ≈ Lopt = 27.0 cm  
#>  Pmega      4%       0–13%     > 30%             
#>  Lmax5%/L∞  31.2 cm  30.0–32.4 > 0.8 L∞ = 32.0 cm
#>  L95%/L∞    29.0 cm  29.0–31.0 > 0.8 L∞ = 32.0 cm
#>  Lmean/LF=M 23.0 cm  22.0–23.6 ≥ LF=M = 24.2 cm  
#> 
#> Of the 10 indicators, 4 are below, 5 are probably below and 1 is at the reference.
# only the largest known length: L-infinity, Lm and Lopt are estimated
r2 <- lbi_analyse(d, lmax = 38, B = 200)
lbi_table(r2, "life")
#>   value    used                    source
#> 1  Linf 39.7 cm       Estimated from Lmax
#> 2    Lm 22.8 cm         Estimated from L∞
#> 3  Lopt 26.5 cm Estimated from L∞ and M/K
#> 4   M/K    1.50             Usual default
```
