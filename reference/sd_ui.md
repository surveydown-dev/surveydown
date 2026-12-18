# Create the UI for a surveydown survey

This function creates the user interface for a surveydown survey,
including necessary CSS and JavaScript files, and applies custom
styling. It retrieves theme and progress bar settings from the
survey.qmd file.

## Usage

``` r
sd_ui()
```

## Value

A 'shiny' UI object

## Details

The function reads the following settings from the survey.qmd YAML
header:

- `theme`: The theme to be applied to the survey.

- `barcolor`: The color of the progress bar (accepts hex colors like
  \#FF0000 or \#F00, or CSS color names like red, blue, green).

- `barposition`: The position of the progress bar (`'top'`, `'bottom'`,
  or `'none'`).

If `barcolor` is not specified or is `NULL`, the default theme color
will be used. If `barposition` is not specified, it defaults to 'top'.

## When the survey is rebuilt

The survey is rendered once, and the app then runs from the `_survey`
folder. On your own computer, it is rendered again when the contents of
any file in the project folder change. Hidden files, `app.R`, response
data (`preview_data.csv`, `local_data.csv` and SQLite databases), log
files, and folders such as `renv` and `rsconnect` don't count. To leave
out more files, list them in a file named `.surveyignore` in the project
folder, one per line:


    # Lines starting with # are comments
    notes.docx
    *.xlsx
    drafts/
    data/raw_*.csv

`*` stands for any characters in a name and `?` for one. A name without
a slash matches in every folder; one with a slash inside it is a path
from the project folder. Use this for files that your app writes while
it runs, or the survey is rebuilt each time they change.

## On a server

A deployed survey is never rendered on the server, so Quarto isn't
needed there. Run the survey on your own computer after your last edit,
then deploy the `_survey` folder with the other files. If that folder is
missing or incomplete, or if `survey.qmd` was edited after the last
build, the survey doesn't start: its page, and the app's log, say why
and how to fix it. If other files differ, or the server has another
version of surveydown, the app runs from the existing build and says so
in the log.

R counts as running on your own computer when it is interactive, was
started from a terminal, or runs inside RStudio or Positron. Anything
else counts as a server, including scripts run by a scheduler, a CI
service, or an AI agent. Build the survey there with
[`sd_build()`](https://pkg.surveydown.org/reference/sd_build.md).

## See also

[`sd_server()`](https://pkg.surveydown.org/reference/sd_server.md) for
creating the server-side logic of the survey, and
[`sd_build()`](https://pkg.surveydown.org/reference/sd_build.md) for
rendering a survey without running it

## Examples

``` r
if (interactive()) {
  library(surveydown)

  # Basic sd_ui() usage in app.R:
  # library(surveydown)
  #
  # ui <- sd_ui()
  #
  # server <- function(input, output, session) {
  #   sd_server()
  # }
  #
  # shiny::shinyApp(ui = ui, server = server)

  # Find a working directory and start from a template:
  sd_create_survey(template = "default")
  # This creates survey.qmd and app.R - launch the survey using app.R
}
```
