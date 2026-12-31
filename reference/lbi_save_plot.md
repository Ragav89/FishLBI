# Save a figure for a journal

Saves a plot from \[plot.lbi()\] at 180 mm (double-column) width. TIFF
and PNG are saved at 600 dpi; PDF is vector.

## Usage

``` r
lbi_save_plot(plot, file, height = 4.5)
```

## Arguments

- plot:

  A plot from \[plot.lbi()\].

- file:

  File name ending in \`.tiff\`, \`.png\` or \`.pdf\`.

- height:

  Height in inches (width is 7.09 inches).

## Value

The file name, invisibly.

## Examples

``` r
# \donttest{
r <- lbi_analyse(lbi_data(lbi_example("raw")$length), linf = 40, lm = 20, B = 100)
lbi_save_plot(plot(r), file.path(tempdir(), "figure1.png"), height = 4.5)
# }
```
