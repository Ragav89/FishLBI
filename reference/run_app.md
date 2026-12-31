# Open the FishLBI web app

Starts the same app that runs online: enter data, choose the
life-history values you have, and get the tables, the figures and a
report. It needs the suggested packages \`shiny\`, \`bslib\`,
\`writexl\` and \`base64enc\`.

## Usage

``` r
run_app(...)
```

## Arguments

- ...:

  Passed to \[shiny::runApp()\], for example \`launch.browser = TRUE\`.

## Value

Does not return while the app is running.

## Examples

``` r
if (interactive()) run_app()
```
