# Build a survey without running it

Renders `survey.qmd`, parses its pages and questions, and saves the
result in the `_survey` folder, which the app runs from. You don't need
this function when you run your survey on your own computer, since
[`sd_ui()`](https://pkg.surveydown.org/reference/sd_ui.md) builds it
whenever it has changed. Use it in scripts that deploy or test a survey,
where [`sd_ui()`](https://pkg.surveydown.org/reference/sd_ui.md) runs as
it does on a server and never renders (see
[`sd_ui()`](https://pkg.surveydown.org/reference/sd_ui.md) for when that
is).

## Usage

``` r
sd_build()
```

## Value

Called for its side effect; returns `NULL` invisibly.

## Details

Run it from the folder that holds `survey.qmd` and `app.R`. It always
renders, even if nothing changed. Quarto must be installed.

## See also

[`sd_ui()`](https://pkg.surveydown.org/reference/sd_ui.md)

## Examples

``` r
if (interactive()) {
  # In the survey's folder, before deploying it from a script:
  surveydown::sd_build()
}
```
