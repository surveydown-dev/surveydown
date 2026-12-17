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
  dir.create("data")
  writeLines("yes,no", "data/options.csv")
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

test_that("an edit to any project file needs a rebuild", {
  for (file in c("survey.qmd", "_quarto.yml", "data/options.csv")) {
    paths <- local_survey()
    write("edited", file, append = TRUE)
    expect_match(find_build_problem(paths), file, fixed = TRUE)
  }
})

test_that("added and removed files count, except on a server", {
  paths <- local_survey()
  built <- survey_fingerprint(paths)$files
  writeLines("x", "data/new.csv")
  writeLines("en: {}", "messages.yml")
  unlink("data/options.csv")
  current <- survey_fingerprint(paths)$files

  expect_setequal(
    find_changed_files(built, current, paths, hosted = FALSE),
    c("data/new.csv", "data/options.csv", "messages.yml")
  )
  expect_equal(
    find_changed_files(built, current, paths, hosted = TRUE),
    "messages.yml"
  )
})

test_that("a missing build file needs a rebuild", {
  for (file in c("survey.html", "head.rds", "settings.yml", "fonts")) {
    paths <- local_survey()
    unlink(file.path("_survey", file), recursive = TRUE)
    expect_match(find_build_problem(paths), "No complete build", info = file)
  }
})

test_that("files that aren't part of the survey are ignored", {
  paths <- local_survey()
  before <- find_survey_files()
  files <- c(
    "renv/library/pkg/x.yml", "packrat/lib/x.yml", "rsconnect/x.dcf",
    "_survey/x.txt", "preview_data.csv", "local_data.csv",
    "data/survey.sqlite", "data/survey.sqlite-wal", "logs/app.log",
    "x.Rproj", ".Renviron", "survey.html"
  )
  for (file in files) {
    dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
    writeLines("x", file)
  }
  expect_setequal(find_survey_files(), before)
  expect_true("data/options.csv" %in% before)
  expect_false("app.R" %in% before)
})

test_that(".surveyignore leaves out files, folders and paths", {
  paths <- local_survey()
  files <- c(
    "a.xlsx", "data/b.xlsx", "drafts/c.csv", "data/raw_1.csv",
    "raw_2.csv", "data/notes (1).txt", "a_xlsx"
  )
  dir.create("drafts")
  for (file in files) {
    writeLines("x", file)
  }
  write_fingerprint(survey_fingerprint(paths), paths$target_build)
  writeLines(
    c("# comment", "", "*.xlsx", "drafts/", "data/raw_*.csv", "notes (?).txt"),
    ".surveyignore"
  )
  expect_setequal(
    setdiff(find_survey_files(), c("survey.qmd", "_quarto.yml", "data/options.csv")),
    c("raw_2.csv", "a_xlsx")
  )

  # Files ignored after the build don't count as changes
  write("edited", "data/b.xlsx", append = TRUE)
  write("edited", "drafts/c.csv", append = TRUE)
  expect_null(find_build_problem(paths))

  # survey.qmd can't be ignored
  writeLines("*", ".surveyignore")
  write("edited", "survey.qmd", append = TRUE)
  expect_match(find_build_problem(paths), "survey.qmd", fixed = TRUE)
})

test_that("unusual file names survive being saved", {
  paths <- local_survey()
  for (file in c("a: b.csv", "it's #1.csv", paste0(strrep("long", 40), ".csv"))) {
    writeLines("x", file)
  }
  write_fingerprint(survey_fingerprint(paths), paths$target_build)
  expect_identical(read_fingerprint(paths$target_build), survey_fingerprint(paths))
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
  expect_match(find_build_problem(paths), "older than 1.6.0", fixed = TRUE)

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
      writeLines("written by a chunk", "data/design.csv")
    }
  )
  suppressMessages(build_survey(paths))
  expect_equal(inspected, 1)
  expect_false(file.exists(paths$target_pages)) # parsed again next session
  # Only the edit to survey.qmd counts, not the file the render wrote
  expect_equal(
    find_build_problem(paths),
    "Changed since the last build: survey.qmd."
  )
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

test_that("without Quarto or a build, the error says how to get one", {
  local_mocked_bindings(find_quarto = function() "")
  expect_error(run_quarto("inspect"), "Quarto is needed", fixed = TRUE)
  expect_error(stop_no_quarto(), ".gitignore", fixed = TRUE)
})

setwd(start_dir)
