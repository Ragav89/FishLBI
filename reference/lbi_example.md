# Example length data

Invented data for trying the package.

## Usage

``` r
lbi_example(type = c("raw", "counts"))
```

## Arguments

- type:

  \`"raw"\`: 600 raw lengths (cm). \`"counts"\`: ten length classes with
  counts.

## Value

A data frame.

## Examples

``` r
head(lbi_example("raw"))
#>   length
#> 1   23.6
#> 2   24.6
#> 3   20.6
#> 4   23.7
#> 5   22.4
#> 6   20.4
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
```
