# Tests for how surveydown decides to rebuild and re-parse a survey: by
# content fingerprints in '_survey/', never by timestamps

start_dir <- getwd()

# Moves into a new temporary survey project with a finished build and parse,
# made without running Quarto. The end of this file moves back out.
local_survey <- function() {
  dir <- tempfile("survey-")
  dir.create(dir)
  setwd(dir)

  writeLines(c("---", "title: x", "---", "Hello"), "survey.qmd")
  writeLines("library(surveydown)", "app.R")
  writeLines("a: 1", "_quarto.yml")
  paths <- get_paths()
  dir.create(paths$target_fonts)
  writeLines("<html></html>", paths$target_html)
  saveRDS("", paths$target_head)
  writeLines("theme-settings:\n  barposition: top", paths$target_settings)
  write_fingerprint(survey_fingerprint(paths), paths$target_build)
  save_test_parse(paths)
  paths
}

save_test_parse <- function(paths) {
  suppressMessages(save_parsed_survey(paths, list(list(id = "p")), list()))
}

set_version <- function(path, version) {
  fingerprint <- read_fingerprint(path)
  fingerprint$surveydown <- version
  write_fingerprint(fingerprint, path)
}

test_that("a finished build is current, whatever the timestamps say", {
  paths <- local_survey()
  expect_null(find_build_problem(paths))
  expect_false(survey_files_need_updating(paths))

  Sys.setFileTime("_survey/pages.rds", "2001-01-01")
  Sys.setFileTime("_survey/survey.html", "2001-01-01")
  Sys.setFileTime("survey.qmd", "2030-01-01")
  Sys.setFileTime("app.R", "2030-01-01")
  expect_null(find_build_problem(paths))
  expect_false(survey_files_need_updating(paths))
})

test_that("changed, added and removed source files need a rebuild", {
  paths <- local_survey()
  write("More", "survey.qmd", append = TRUE)
  expect_match(find_build_problem(paths), "survey.qmd", fixed = TRUE)

  paths <- local_survey()
  dir.create("data")
  writeLines("b: 2", "data/labels.yaml")
  expect_match(find_build_problem(paths), "data/labels.yaml", fixed = TRUE)

  paths <- local_survey()
  unlink("_quarto.yml")
  expect_match(find_build_problem(paths), "_quarto.yml", fixed = TRUE)
})

test_that("a missing build file needs a rebuild", {
  for (file in c("survey.html", "head.rds", "settings.yml", "fonts")) {
    paths <- local_survey()
    unlink(file.path("_survey", file), recursive = TRUE)
    expect_match(find_build_problem(paths), "No complete build", info = file)
  }
})

test_that("YAML files in package libraries and deployment folders are ignored", {
  paths <- local_survey()
  for (folder in c("renv/library/pkg", "packrat/lib", "rsconnect")) {
    dir.create(folder, recursive = TRUE)
    writeLines("a: 1", file.path(folder, "x.yml"))
  }
  expect_null(find_build_problem(paths))
})

test_that("fingerprints don't depend on file order or line endings", {
  local_survey()
  writeLines("a: 1", "Labels.yml")
  files <- c("survey.qmd", "_quarto.yml", "Labels.yml")
  expect_identical(fingerprint_files(files), fingerprint_files(rev(files)))
  expect_named(
    fingerprint_files(files)$files,
    c("Labels.yml", "_quarto.yml", "survey.qmd")
  )

  writeBin(charToRaw("a\nb\n"), "lf.yml")
  unix <- fingerprint_files("lf.yml")
  writeBin(charToRaw("a\r\nb\r\n"), "lf.yml")
  expect_identical(fingerprint_files("lf.yml"), unix)
})

test_that("a build from an older surveydown is reported", {
  paths <- local_survey()
  unlink(paths$target_build)
  expect_match(find_build_problem(paths), "older than 1.5.0", fixed = TRUE)

  skip_if(interactive())
  paths <- local_survey()
  set_version(paths$target_build, "0.0.1")
  expect_message(problem <- find_build_problem(paths), "surveydown 0.0.1")
  expect_null(problem) # a hosted app keeps its build
})

test_that("a changed app.R, build or settings needs a new parse only", {
  for (file in c("app.R", "_survey/build.yml", "_survey/settings.yml")) {
    paths <- local_survey()
    write("# edited", file, append = TRUE)
    expect_true(survey_files_need_updating(paths), info = file)
    expect_null(find_build_problem(paths), info = file)
    save_test_parse(paths)
    expect_false(survey_files_need_updating(paths), info = file)
  }
})

test_that("a parse that can't be saved doesn't stop the survey", {
  paths <- local_survey()
  paths$target_pages <- file.path("no-such-folder", "pages.rds")
  expect_message(
    save_parsed_survey(paths, list(), list()),
    "Could not save the parsed survey"
  )
})

test_that("a build calls quarto inspect once and keeps mid-render edits", {
  paths <- local_survey()
  inspected <- 0
  local_mocked_bindings(
    quarto_inspect = function(...) {
      inspected <<- inspected + 1
      list(formats = list(html = list(metadata = list())))
    },
    render_survey_qmd = function(paths, ...) {
      writeLines("<html><head></head><body></body></html>", paths$root_html)
      write("Edited while rendering", paths$qmd, append = TRUE)
    }
  )
  suppressMessages(build_survey(paths))
  expect_equal(inspected, 1)
  expect_false(file.exists(paths$target_pages)) # parsed again next session
  expect_match(find_build_problem(paths), "survey.qmd", fixed = TRUE)
})

test_that("a build that fails is not taken for a finished one", {
  paths <- local_survey()
  local_mocked_bindings(
    quarto_inspect = function(...) stop("bad YAML")
  )
  expect_error(suppressMessages(build_survey(paths)), "bad YAML")
  expect_false(is.null(find_build_problem(paths)))
})

test_that("settings.yml stays readable when text holds apostrophes", {
  texts <- c(
    "won't",
    "<a href=\"https://x.com\">Don't: click</a>",
    strrep("it's: a long footer ", 12)
  )
  for (text in texts) {
    yaml <- create_sectioned_yaml(
      list(`footer-left` = text), NULL, "footer-left", NULL
    )
    expect_identical(
      yaml::yaml.load(yaml)$`theme-settings`$`footer-left`,
      text
    )
  }
})

setwd(start_dir)
