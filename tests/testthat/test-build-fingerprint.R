# Tests for how surveydown decides to rebuild and re-parse a survey: by
# content fingerprints in '_survey/', never by timestamps, and never on a
# server

start_dir <- getwd()

# Moves into a new temporary survey project with a finished build and parse,
# made without running Quarto. The end of this file moves back out.
local_survey <- function() {
  dir <- tempfile("survey-")
  dir.create(dir)
  setwd(dir)

  writeLines(c("---", "title: x", "---", "Hello"), "survey.qmd")
  writeLines(
    c("server <- function(input, output, session) {", "  sd_server()", "}"),
    "app.R"
  )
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

# Why the survey needs a rebuild, or NULL
build_problem <- function(paths, local = TRUE) {
  find_build_problem(paths, local)$reason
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
  expect_null(build_problem(paths))
  expect_false(survey_files_need_updating(paths))

  Sys.setFileTime("_survey/pages.rds", "2001-01-01")
  Sys.setFileTime("_survey/survey.html", "2001-01-01")
  Sys.setFileTime("survey.qmd", "2030-01-01")
  Sys.setFileTime("app.R", "2030-01-01")
  expect_null(build_problem(paths))
  expect_false(survey_files_need_updating(paths))
})

test_that("an edit to any project file needs a rebuild", {
  for (file in c("survey.qmd", "_quarto.yml", "data/options.csv")) {
    paths <- local_survey()
    write("edited", file, append = TRUE)
    expect_match(build_problem(paths), file, fixed = TRUE)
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
    find_changed_files(built, current, paths, local = TRUE),
    c("data/new.csv", "data/options.csv", "messages.yml")
  )
  expect_length(find_changed_files(built, current, paths, local = FALSE), 0)
})

test_that("a missing build file needs a rebuild", {
  for (file in c("survey.html", "head.rds", "settings.yml", "fonts")) {
    paths <- local_survey()
    unlink(file.path("_survey", file), recursive = TRUE)
    problem <- find_build_problem(paths, local = TRUE)
    expect_false(is.null(problem), info = file)
    expect_equal(problem$can_run, file == "fonts", info = file)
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
  expect_null(build_problem(paths))

  # survey.qmd can't be ignored
  writeLines("*", ".surveyignore")
  write("edited", "survey.qmd", append = TRUE)
  expect_match(build_problem(paths), "survey.qmd", fixed = TRUE)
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

test_that("a build from another surveydown version is reported", {
  paths <- local_survey()
  unlink(paths$target_build)
  expect_match(build_problem(paths), "older than 1.6.0", fixed = TRUE)

  paths <- local_survey()
  set_version(paths$target_build, "0.0.1")
  expect_match(build_problem(paths), "surveydown 0.0.1", fixed = TRUE)
})

# What sd_ui() does with a build that isn't current. Returns "built" if it
# built the survey, "ran" if it used the existing build, the text of the page
# that says why the survey can't start, or the error.
run_outdated <- function(change, local, quarto) {
  paths <- local_survey()
  change(paths)
  result <- "ran"
  local_mocked_bindings(
    is_local_session = function() local,
    quarto_available = function() quarto,
    build_survey = function(paths) {
      result <<- "built"
      writeLines("theme-settings:\n  barposition: top", paths$target_settings)
      saveRDS("", paths$target_head)
    }
  )
  tryCatch(
    {
      ui <- suppressMessages(sd_ui())
      if (not_built$active) gsub("\\s+", " ", as.character(ui)) else result
    },
    error = function(e) gsub("\\s+", " ", conditionMessage(e))
  )
}

blocking <- list(
  "no build" = function(paths) {
    unlink("_survey", recursive = TRUE)
    dir.create("_survey")
  },
  "no settings" = function(paths) unlink(paths$target_settings),
  "survey.qmd edited" = function(paths) write("x", paths$qmd, append = TRUE)
)
harmless <- list(
  "app wrote to a file" = function(paths) write("x", "data/options.csv", append = TRUE),
  "older build" = function(paths) unlink(paths$target_build),
  "other version" = function(paths) set_version(paths$target_build, "0.0.1"),
  "no fonts" = function(paths) unlink(paths$target_fonts, recursive = TRUE)
)

test_that("a server never builds, whether or not it has Quarto", {
  for (quarto in c(TRUE, FALSE)) {
    for (case in names(blocking)) {
      result <- run_outdated(blocking[[case]], local = FALSE, quarto)
      expect_match(result, "has to be built before it is deployed", info = case)
      expect_match(result, ".gitignore", fixed = TRUE, info = case)
      expect_match(result, "sd_build()", fixed = TRUE, info = case)
    }
    for (case in names(harmless)) {
      result <- run_outdated(harmless[[case]], local = FALSE, quarto)
      expect_equal(result, "ran", info = case)
    }
  }
})

test_that("a server without a build logs why and shows it on the page", {
  paths <- local_survey()
  write("x", paths$qmd, append = TRUE)
  local_mocked_bindings(is_local_session = function() FALSE)
  expect_message(ui <- sd_ui(), "Changed since the last build: survey.qmd")
  expect_true(not_built$active)
  page <- as.character(ui)
  expect_match(page, "<h1>This survey has to be built", fixed = TRUE)
  expect_match(page, "<p>Changed since the last build: survey.qmd.</p>", fixed = TRUE)

  # sd_server() leaves the page up instead of reading the missing build
  input <- output <- session <- NULL
  expect_null(sd_server())

  # A later sd_ui() that can run the survey clears it
  local_survey()
  suppressMessages(sd_ui())
  expect_false(not_built$active)
})

test_that("the author's computer builds, if it has Quarto", {
  for (case in names(blocking)) {
    expect_equal(run_outdated(blocking[[case]], TRUE, TRUE), "built", info = case)
    expect_match(
      run_outdated(blocking[[case]], TRUE, FALSE),
      "Quarto is needed",
      info = case
    )
  }
  for (case in names(harmless)) {
    expect_equal(run_outdated(harmless[[case]], TRUE, TRUE), "built", info = case)
    expect_equal(run_outdated(harmless[[case]], TRUE, FALSE), "ran", info = case)
  }
})

test_that("RStudio and Positron count as the author's computer", {
  skip_if(interactive() || isatty(stdin()) || has_terminal())
  old <- Sys.getenv(c("RSTUDIO", "POSITRON"), names = TRUE)
  on.exit(do.call(Sys.setenv, as.list(old)))
  Sys.unsetenv(c("RSTUDIO", "POSITRON"))
  expect_false(is_local_session())
  Sys.setenv(RSTUDIO = "1")
  expect_true(is_local_session())
  Sys.unsetenv("RSTUDIO")
  Sys.setenv(POSITRON = "1")
  expect_true(is_local_session())
})

test_that("sd_build() always builds, and keeps the last build without Quarto", {
  paths <- local_survey()
  built <- 0
  local_mocked_bindings(
    is_local_session = function() FALSE,
    quarto_available = function() TRUE,
    build_survey = function(paths) built <<- built + 1
  )
  suppressMessages(sd_build())
  expect_equal(built, 1)

  local_mocked_bindings(quarto_available = function() FALSE)
  expect_error(sd_build(), "Quarto is needed", fixed = TRUE)
  expect_null(find_build_problem(paths, local = TRUE))
})

test_that("a changed build or settings needs a new parse only", {
  for (file in c("_survey/build.yml", "_survey/settings.yml")) {
    paths <- local_survey()
    write("# edited", file, append = TRUE)
    expect_true(survey_files_need_updating(paths), info = file)
    expect_null(build_problem(paths), info = file)
    save_test_parse(paths)
    expect_false(survey_files_need_updating(paths), info = file)
  }
})

test_that("a changed app.R needs neither a build nor a parse", {
  paths <- local_survey()
  write("# edited", "app.R", append = TRUE)
  expect_false(survey_files_need_updating(paths))
  expect_null(build_problem(paths))
})

test_that("sd_show_if() targets start hidden, in that session only", {
  page <- function(id, questions) {
    containers <- sprintf(
      '<div class="question-container" data-question-id="%s" style="margin: 0;"></div>',
      questions
    )
    list(
      id = id,
      questions = questions,
      content = sprintf(
        '<div class="sd-page" id="%s">%s</div>',
        id,
        paste(containers, collapse = "")
      )
    )
  }
  pages <- list(page("a", c("q1", "q2")), page("b", "q3"))

  expect_identical(hide_show_if_targets(pages, NULL), pages)
  hidden <- hide_show_if_targets(pages, list(targets = c("q2", "page_x")))
  expect_identical(hidden[[2]], pages[[2]])
  html <- xml2::read_html(hidden[[1]]$content)
  style <- function(id) {
    xml2::xml_attr(
      rvest::html_element(html, sprintf("[data-question-id='%s']", id)),
      "style"
    )
  }
  expect_equal(style("q1"), "margin: 0;")
  expect_equal(style("q2"), "margin: 0; display: none;")
  # The page itself, without what read_html() wraps around it
  expect_match(hidden[[1]]$content, '^<div class="sd-page" id="a">')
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
      writeLines(
        '<html><head></head><body><div class="sd-page" id="p"></div></body></html>',
        paths$root_html
      )
      write("Edited while rendering", paths$qmd, append = TRUE)
      writeLines("written by a chunk", "data/design.csv")
    }
  )
  suppressMessages(build_survey(paths))
  expect_equal(inspected, 1)
  # The build parsed the survey too, so a deployed copy starts without it
  expect_false(survey_files_need_updating(paths))
  expect_equal(readRDS(paths$target_pages)[[1]]$id, "p")
  # Only the edit to survey.qmd counts, not the file the render wrote
  expect_equal(
    build_problem(paths),
    "Changed since the last build: survey.qmd."
  )
})

test_that("a build that fails is not taken for a finished one", {
  paths <- local_survey()
  local_mocked_bindings(
    quarto_inspect = function(...) stop("bad YAML")
  )
  expect_error(suppressMessages(build_survey(paths)), "bad YAML")
  expect_false(find_build_problem(paths, local = TRUE)$can_run)
})

test_that("a bad ID stops the build, and the survey can't run from it", {
  bad <- list(
    c(page = "page.1", question = "q1"),
    c(page = "p", question = "q-1"),
    c(page = "p", question = "1q"),
    c(page = "p", question = strrep("q", 57)),
    c(page = "Q1", question = "q1")
  )
  for (ids in bad) {
    paths <- local_survey()
    local_mocked_bindings(
      quarto_inspect = function(...) {
        list(formats = list(html = list(metadata = list())))
      },
      render_survey_qmd = function(paths, ...) {
        writeLines(
          sprintf(
            paste0(
              '<html><head></head><body><div class="sd-page" id="%s">',
              '<div class="question-container" data-question-id="%s"></div>',
              '</div></body></html>'
            ),
            ids[["page"]],
            ids[["question"]]
          ),
          paths$root_html
        )
      }
    )
    expect_error(
      suppressMessages(build_survey(paths)),
      "Invalid ID|too long|start with a number|Duplicate IDs",
      info = ids
    )
    expect_false(find_build_problem(paths, local = TRUE)$can_run, info = ids)
  }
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

test_that("without Quarto, the error says how to get it", {
  local_mocked_bindings(find_quarto = function() "")
  expect_error(run_quarto("inspect"), "Quarto is needed", fixed = TRUE)
})

setwd(start_dir)
