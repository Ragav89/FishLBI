# Read length data

Prepares length data for \[lbi_analyse()\]. The data can be raw lengths
(one number per fish) or a length-frequency table (a length class and a
count).

## Usage

``` r
lbi_data(x, count = NULL, unit = c("cm", "mm"))
```

## Arguments

- x:

  One of: a numeric vector of lengths; a data frame with a length column
  and, for length-frequency data, a count column; or the path to an
  Excel (\`.xlsx\`, \`.xls\`) or text (\`.csv\`, \`.txt\`) file. A file
  is read from its first sheet. The length column can be called
  \`length\`, \`len\`, \`TL\`, \`FL\`, \`SL\`, \`midpoint\` or similar;
  the count column \`count\`, \`n\`, \`freq\` or \`frequency\`. A single
  unnamed column is taken as raw lengths.

- count:

  Optional numeric vector of counts, the same length as \`x\`. Use it
  with a vector of length-class midpoints.

- unit:

  Unit of the lengths, \`"cm"\` or \`"mm"\`. Life-history values you
  give to \[lbi_analyse()\] must use the same unit.

## Value

An object of class \`lbi_data\`, a list with the cleaned data (\`data\`,
columns \`length\` and \`count\`), \`grouped\` (\`TRUE\` for
length-frequency data), \`width\` (class width for grouped data),
\`n_bad\` (rows dropped) and \`unit\`.

## Examples

``` r
# raw lengths
d <- lbi_data(lbi_example("raw")$length, unit = "cm")
d
#> <lbi_data> raw lengths (cm)
#>   Fish: 600   Range: 14.3 to 36 cm
#>   Suggested class width: 1 cm (about 23 classes)
# length classes and counts
lbi_data(lbi_example("counts"))
#> <lbi_data> length-frequency data (cm)
#>   Fish: 200   Range: 15 to 33 cm
#>   Length classes: 10 (width 2 cm)
# an Excel file that ships with the package
f <- system.file("extdata", "dummy_fish_20_bins.xlsx", package = "FishLBI")
lbi_data(f)
#> <lbi_data> length-frequency data (cm)
#>   Fish: 600   Range: 15.5 to 34.5 cm
#>   Length classes: 20 (width 1 cm)
```
