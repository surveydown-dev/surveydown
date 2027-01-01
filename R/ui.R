#' Create the UI for a surveydown survey
#'
#' This function creates the user interface for a surveydown survey,
#' including necessary CSS and JavaScript files, and applies custom styling.
#' It retrieves theme and progress bar settings from the survey.qmd file.
#'
#' @return A 'shiny' UI object
#'
#' @details
#' The function reads the following settings from the survey.qmd YAML header:
#' \itemize{
#'   \item `theme`: The theme to be applied to the survey.
#'   \item `barcolor`: The color of the progress bar (accepts hex colors like #FF0000 or #F00, or CSS color names like red, blue, green).
#'   \item `barposition`: The position of the progress bar (`'top'`, `'bottom'`, or `'none'`).
#' }
#'
#' If `barcolor` is not specified or is `NULL`, the default theme color will be
#' used. If `barposition` is not specified, it defaults to 'top'.
#'
#' @section When the survey is rebuilt:
#' The survey is rendered once, and the app then runs from the `_survey`
#' folder. On your own computer, it is rendered again when the contents of any
#' file in the project folder change. Hidden files, `app.R`, response data (`preview_data.csv`,
#' `local_data.csv` and SQLite databases), log files, and folders such as
#' `renv` and `rsconnect` don't count. To leave out more files, list them in a
#' file named `.surveyignore` in the project folder, one per line:
#'
#' \preformatted{
#' # Lines starting with # are comments
#' notes.docx
#' *.xlsx
#' drafts/
#' data/raw_*.csv
#' }
#'
#' `*` stands for any characters in a name and `?` for one. A name without a
#' slash matches in every folder; one with a slash inside it is a path from the
#' project folder. Use this for files that your app writes while it runs, or
#' the survey is rebuilt each time they change.
#'
#' @section On a server:
#' A deployed survey is never rendered on the server, so Quarto isn't needed
#' there. Run the survey on your own computer after your last edit, then deploy
#' the `_survey` folder with the other files. If that folder is missing or
#' incomplete, or if `survey.qmd` was edited after the last build, the survey
#' doesn't start: its page, and the app's log, say why and how to fix it. If
#' other files differ, or the server has another version of
#' surveydown, the app runs from the existing build and says so in the log.
#'
#' R counts as running on your own computer when it is interactive, was started
#' from a terminal, or runs inside RStudio or Positron. Anything else counts as
#' a server, including scripts run by a scheduler, a CI service, or an AI agent.
#' Build the survey there with [sd_build()].
#'
#' @examples
#' if (interactive()) {
#'   library(surveydown)
#'
#'   # Basic sd_ui() usage in app.R:
#'   # library(surveydown)
#'   #
#'   # ui <- sd_ui()
#'   #
#'   # server <- function(input, output, session) {
#'   #   sd_server()
#'   # }
#'   #
#'   # shiny::shinyApp(ui = ui, server = server)
#'
#'   # Find a working directory and start from a template:
#'   sd_create_survey(template = "default")
#'   # This creates survey.qmd and app.R - launch the survey using app.R
#' }
#'
#' @seealso `sd_server()` for creating the server-side logic of the survey, and
#' `sd_build()` for rendering a survey without running it
#'
#' @export
sd_ui <- function() {
  # Throw error if 'survey.qmd' or 'app.R' files are missing
  check_files_missing()

  # Get paths to files and create '_survey' folder if necessary
  paths <- get_paths()

  # Surveys are built where they are written, never on a server: there the app
  # runs from the build in '_survey/', or shows why that build can't be used
  not_built$active <- FALSE
  local <- is_local_session()
  problem <- find_build_problem(paths, local)
  if (!is.null(problem)) {
    if (local && quarto_available()) {
      message(problem$reason)
      build_survey(paths)
    } else if (problem$can_run) {
      message(
        problem$reason,
        "\nThe survey runs from the existing build. ",
        if (local) {
          "To update it, install Quarto and run the survey again."
        } else {
          "To update it, run the survey on your own computer and redeploy."
        }
      )
    } else if (local) {
      stop_no_quarto(problem$reason)
    } else {
      return(not_built_page(problem$reason))
    }
  }

  # The head's fonts are files in '_survey/fonts', served at FONTS_PREFIX
  # (see move_fonts_out())
  if (fs::dir_exists(paths$target_fonts)) {
    shiny::addResourcePath(FONTS_PREFIX, paths$target_fonts)
  }

  head_content <- readRDS(paths$target_head)
  theme_settings <- read_cached_theme_settings(paths)
  barcolor <- theme_settings$barcolor
  barposition <- theme_settings$barposition
  footer <- theme_settings$footer

  # Create the UI
  shiny::tagList(
    # Head content
    shiny::tags$head(
      # Survey head content (filtered)
      shiny::HTML(head_content)
    ),
    # Body content
    shiny::fluidPage(
      shinyjs::useShinyjs(),
      shiny::tags$script("var surveydownConfig = {};"),
      if (!is.null(barcolor)) {
        shiny::tags$style(htmltools::HTML(sprintf(
          "
            :root {
                --progress-color: %s;
            }
          ",
          barcolor
        )))
      },
      if (barposition != "none") {
        shiny::tags$div(
          id = "progressbar",
          # A bottom bar sits above the footer
          class = paste(barposition, if (nchar(footer) > 0) "sd-over-footer"),
          shiny::tags$div(id = "progress")
        )
      },
      shiny::tags$div(
        class = "content",
        shiny::uiOutput("main")
      ),
      if (nchar(footer) > 0) {
        shiny::tags$div(
          class = "footer",
          shiny::HTML(footer)
        )
      }
    ) # fluidPage
  ) # shiny::tagList()
}

get_theme <- function(metadata) {
  theme <- get_yaml_value(metadata, "theme")
  if (is.null(theme)) {
    return("default")
  }
  return(theme)
}

get_barcolor <- function(metadata) {
  barcolor <- get_yaml_value(metadata, "barcolor")
  if (!is.null(barcolor)) {
    # Accept hex colors (#RGB or #RRGGBB) or CSS color names (alphabetic)
    is_hex <- grepl("^#([0-9A-Fa-f]{3}){1,2}$", barcolor)
    is_color_name <- grepl("^[a-zA-Z]+$", barcolor)
    if (!is_hex && !is_color_name) {
      stop(
        "Invalid barcolor in YAML. Use a valid hex color (e.g., #FF0000 or #F00) or CSS color name (e.g., red, blue)."
      )
    }
  }
  return(barcolor)
}

get_barposition <- function(metadata) {
  barposition <- get_yaml_value(metadata, "barposition")
  if (is.null(barposition)) {
    return("top")
  }
  return(barposition)
}

get_footer_left <- function(metadata) {
  footer_left <- get_yaml_value(metadata, "footer-left")
  if (is.null(footer_left)) {
    return("")
  }
  return(footer_left)
}

get_footer_center <- function(metadata) {
  # Get the metadata safely
  meta <- metadata$formats$html$metadata
  if (is.null(meta)) {
    return("")
  }

  footer_center <- get_yaml_value(metadata, "footer-center")
  plain_footer <- meta$footer

  # If footer-center doesn't exist but plain footer does, use plain footer
  if (is.null(footer_center) && !is.null(plain_footer)) {
    footer_center <- plain_footer
  }

  if (is.null(footer_center)) {
    return("")
  }
  return(footer_center)
}

get_footer_right <- function(metadata) {
  footer_right <- get_yaml_value(metadata, "footer-right")
  if (is.null(footer_right)) {
    return("")
  }
  return(footer_right)
}

process_links <- function(text) {
  if (is.null(text)) {
    return("")
  }

  # Convert markdown links to HTML first
  text <- gsub("\\[([^]]+)\\]\\(([^)]+)\\)", '<a href="\\2">\\1</a>', text)

  # Then add target="_blank" to any HTML links that don't have it
  pattern <- '<a [^>]*?href="[^"]*?"[^>]*?>'
  matches <- gregexpr(pattern, text, perl = TRUE)
  if (length(matches[[1]]) > 0 && matches[[1]][1] != -1) {
    links <- regmatches(text, matches)[[1]]
    for (link in links) {
      if (!grepl('target=', link)) {
        new_link <- sub('>', ' target="_blank">', link)
        text <- sub(link, new_link, text, fixed = TRUE)
      }
    }
  }

  return(text)
}

# Build the footer HTML from the three footer text sections. Returns ""
# when all sections are empty or NULL.
build_footer_html <- function(footer_left, footer_center, footer_right) {
  footer_html <- c()

  if (!is.null(footer_left) && nchar(footer_left) > 0) {
    footer_html <- c(
      footer_html,
      sprintf('<div class="footer-left">%s</div>', process_links(footer_left))
    )
  }

  if (!is.null(footer_center) && nchar(footer_center) > 0) {
    footer_html <- c(
      footer_html,
      sprintf(
        '<div class="footer-center">%s</div>',
        process_links(footer_center)
      )
    )
  }

  if (!is.null(footer_right) && nchar(footer_right) > 0) {
    footer_html <- c(
      footer_html,
      sprintf('<div class="footer-right">%s</div>', process_links(footer_right))
    )
  }

  if (length(footer_html) == 0) {
    return("")
  }

  # Return the final HTML
  return(paste0(
    '<div class="footer-content">',
    paste(footer_html, collapse = ""),
    '</div>'
  ))
}

# Read the display settings sd_ui() needs from '_survey/settings.yml'
# (written by create_settings_yaml() at the last build). Returns NULL if the
# file is missing, unreadable, or lacks the theme-settings section, in which
# case the survey has to be rebuilt.
read_cached_theme_settings <- function(paths) {
  if (!fs::file_exists(paths$target_settings)) {
    return(NULL)
  }

  settings <- tryCatch(
    yaml::read_yaml(paths$target_settings),
    error = function(e) NULL
  )
  theme_settings <- settings$`theme-settings`
  if (is.null(theme_settings)) {
    return(NULL)
  }

  barposition <- theme_settings$barposition
  if (is.null(barposition)) {
    barposition <- "top"
  }

  list(
    barcolor = theme_settings$barcolor,
    barposition = barposition,
    footer = build_footer_html(
      theme_settings$`footer-left`,
      theme_settings$`footer-center`,
      theme_settings$`footer-right`
    )
  )
}

# Helper function to get YAML values (kebab-case only)
# Supports hierarchical structure with theme-settings and survey-settings
get_yaml_value <- function(metadata, key) {
  # Safety check: ensure metadata structure exists
  if (
    is.null(metadata) ||
      is.null(metadata$formats) ||
      is.null(metadata$formats$html) ||
      is.null(metadata$formats$html$metadata)
  ) {
    return(NULL)
  }

  yaml_data <- metadata$formats$html$metadata

  # Define parameter categories (kebab-case only)
  theme_params <- c(
    "theme",
    "barposition",
    "barcolor",
    "footer-left",
    "footer-center",
    "footer-right"
  )
  survey_params <- c(
    "mode",
    "show-previous",
    "use-cookies",
    "auto-scroll",
    "rate-survey",
    "all-required",
    "start-page",
    "system-language",
    "highlight-unanswered",
    "highlight-color",
    "capture-metadata",
    "required",
    "shuffled",
    "all-shuffled"
  )

  # Determine which category this key belongs to
  category <- NULL
  if (key %in% theme_params) {
    category <- "theme-settings"
  } else if (key %in% survey_params) {
    category <- "survey-settings"
  }

  # Try hierarchical structure first (if category is known)
  if (!is.null(category)) {
    if (
      !is.null(yaml_data[[category]]) && !is.null(yaml_data[[category]][[key]])
    ) {
      return(yaml_data[[category]][[key]])
    }
  }

  # Fall back to flat structure (also supports top-level keys like system-messages)
  if (!is.null(yaml_data[[key]])) {
    return(yaml_data[[key]])
  }

  return(NULL)
}

# Helper function to parse boolean values (case-insensitive)
# Accepts: TRUE/True/true/T/Yes/yes/NO/no/FALSE/False/false/F (any case)
parse_yaml_boolean <- function(value) {
  if (is.null(value)) {
    return(NULL)
  }
  if (is.logical(value)) {
    return(value)
  }
  if (is.character(value)) {
    # Convert to uppercase for case-insensitive comparison
    upper_val <- toupper(value)
    if (upper_val %in% c("TRUE", "T", "YES")) {
      return(TRUE)
    } else if (upper_val %in% c("FALSE", "F", "NO")) {
      return(FALSE)
    }
  }
  # Default: try to convert to logical
  return(as.logical(value))
}

get_use_cookies <- function(metadata) {
  use_cookies <- get_yaml_value(metadata, "use-cookies")
  return(parse_yaml_boolean(use_cookies))
}

get_auto_scroll <- function(metadata) {
  auto_scroll <- get_yaml_value(metadata, "auto-scroll")
  return(parse_yaml_boolean(auto_scroll))
}

get_rate_survey <- function(metadata) {
  rate_survey <- get_yaml_value(metadata, "rate-survey")
  return(parse_yaml_boolean(rate_survey))
}

get_all_required <- function(metadata) {
  all_required <- get_yaml_value(metadata, "all-required")
  return(parse_yaml_boolean(all_required))
}

get_start_page <- function(metadata) {
  start_page <- get_yaml_value(metadata, "start-page")
  if (is.null(start_page)) {
    return(NULL)
  }
  return(as.character(start_page))
}

get_mode <- function(metadata) {
  mode <- get_yaml_value(metadata, "mode")
  if (is.null(mode)) {
    return(NULL)
  }
  return(as.character(mode))
}

get_system_language <- function(metadata) {
  system_language <- get_yaml_value(metadata, "system-language")
  if (is.null(system_language)) {
    return(NULL)
  }
  return(as.character(system_language))
}

get_language <- function(metadata) {
  language <- metadata$formats$html$metadata$language
  if (is.null(language)) {
    return(NULL)
  }
  return(as.character(language))
}

get_highlight_unanswered <- function(metadata) {
  highlight_unanswered <- get_yaml_value(metadata, "highlight-unanswered")
  return(parse_yaml_boolean(highlight_unanswered))
}

get_highlight_color <- function(metadata) {
  highlight_color <- get_yaml_value(metadata, "highlight-color")
  if (is.null(highlight_color)) {
    return(NULL)
  }
  return(as.character(highlight_color))
}

get_capture_metadata <- function(metadata) {
  capture_metadata <- get_yaml_value(metadata, "capture-metadata")
  return(parse_yaml_boolean(capture_metadata))
}

get_required_questions <- function(metadata) {
  required_questions <- get_yaml_value(metadata, "required")
  if (is.null(required_questions)) {
    return(NULL)
  }
  # Handle both single string and list/vector of strings
  if (is.character(required_questions)) {
    return(required_questions)
  } else if (is.list(required_questions)) {
    # Convert list to character vector
    return(unlist(required_questions))
  } else {
    return(as.character(required_questions))
  }
}

get_shuffled <- function(metadata) {
  shuffled <- get_yaml_value(metadata, "shuffled")
  if (is.null(shuffled)) {
    return(NULL)
  }

  # quarto_inspect() converts a YAML list of single-key maps into a

  # data.frame when ALL items are key-value pairs (e.g., all questions have
  # index specifications). Convert it back to the expected list-of-named-lists.
  if (is.data.frame(shuffled)) {
    result <- list()
    for (col_name in names(shuffled)) {
      col_values <- shuffled[[col_name]]
      # Find the non-NULL value (data.frame pads other positions with NULL)
      value <- NULL
      for (v in col_values) {
        if (!is.null(v) && !all(is.na(v))) {
          value <- v
          break
        }
      }
      result <- c(result, list(stats::setNames(list(value), col_name)))
    }
    return(result)
  }

  # Return the raw structure - will be parsed by parse_shuffled_yaml() in config.R
  # This preserves index specifications like "1-5" or [1, 2, 4]
  return(shuffled)
}

get_all_shuffled <- function(metadata) {
  all_shuffled <- get_yaml_value(metadata, "all-shuffled")
  return(parse_yaml_boolean(all_shuffled))
}

get_show_previous <- function(metadata) {
  show_previous <- get_yaml_value(metadata, "show-previous")
  return(parse_yaml_boolean(show_previous))
}

# Files whose changes never call for a rebuild, written as in '.surveyignore'
NON_SURVEY_FILES <- c(
  # What a build writes
  "_survey/", "survey_files/", "survey_cache/", "/survey.html",
  "/surveydown.lua",
  # Not part of the build: the app reads it at each start
  "/app.R",
  # What a running survey writes
  "preview_data.csv", "local_data.csv", "*.log",
  "*.sqlite", "*.sqlite3", "*.db", "*-wal", "*-shm", "*-journal",
  # Package libraries, deployment records and editor files
  "renv/", "packrat/", "node_modules/", "venv/", "rsconnect/",
  "manifest.json", "*.Rproj", "~$*"
)

# Every file in the project that a rebuild may depend on: all of them, except
# hidden files, NON_SURVEY_FILES, and what the user's '.surveyignore' lists.
# Files are left out by name rather than picked by name: a file tracked for
# nothing costs a rebuild, but a file missed means the survey silently keeps
# running an old build.
find_survey_files <- function(dir = NULL, patterns = ignore_patterns()) {
  entries <- list.files(if (is.null(dir)) "." else dir)
  if (!is.null(dir)) {
    entries <- file.path(dir, entries)
  }
  is_dir <- dir.exists(entries)
  entries <- entries[!is_ignored(entries, patterns, is_dir)]
  is_dir <- dir.exists(entries)
  # Ignored folders are never opened: a package library holds many files
  nested <- lapply(entries[is_dir], find_survey_files, patterns = patterns)
  c(entries[!is_dir], unlist(nested))
}

ignore_patterns <- function() {
  user <- character(0)
  if (file.exists(".surveyignore")) {
    user <- trimws(readLines(".surveyignore", warn = FALSE))
    user <- user[nzchar(user) & !startsWith(user, "#")]
  }
  c(NON_SURVEY_FILES, user)
}

# TRUE for each path that a pattern matches. A pattern that ends in a slash
# matches only folders. One with a slash elsewhere is a path from the project
# folder; any other matches a name in every folder.
is_ignored <- function(paths, patterns, is_dir = FALSE) {
  ignored <- rep(FALSE, length(paths))
  for (pattern in patterns) {
    folders_only <- endsWith(pattern, "/")
    pattern <- sub("/+$", "", pattern)
    anchored <- grepl("/", pattern, fixed = TRUE)
    pattern <- sub("^\\.?/+", "", pattern)
    regex <- gsub("([][{}()+^$|\\\\.])", "\\\\\\1", pattern)
    regex <- gsub("?", "[^/]", gsub("*", "[^/]*", regex, fixed = TRUE), fixed = TRUE)
    target <- if (anchored) paths else basename(paths)
    ignored <- ignored |
      (grepl(paste0("^", regex, "$"), target) & (is_dir | !folders_only))
  }
  ignored
}

# TRUE for each file that is ignored itself or sits in an ignored folder
is_ignored_file <- function(files, patterns = ignore_patterns()) {
  vapply(
    files,
    function(file) {
      parts <- strsplit(file, "/", fixed = TRUE)[[1]]
      levels <- Reduce(file.path, parts, accumulate = TRUE)
      any(is_ignored(levels, patterns, seq_along(levels) < length(levels)))
    },
    logical(1),
    USE.NAMES = FALSE
  )
}

#' Build a survey without running it
#'
#' Renders `survey.qmd`, parses its pages and questions, and saves the result
#' in the `_survey` folder, which the app runs from. You don't need this function when you run your survey on your
#' own computer, since [sd_ui()] builds it whenever it has changed. Use it in
#' scripts that deploy or test a survey, where `sd_ui()` runs as it does on a
#' server and never renders (see [sd_ui()] for when that is).
#'
#' Run it from the folder that holds `survey.qmd` and `app.R`. It always
#' renders, even if nothing changed. Quarto must be installed.
#'
#' @return Called for its side effect; returns `NULL` invisibly.
#'
#' @examples
#' if (interactive()) {
#'   # In the survey's folder, before deploying it from a script:
#'   surveydown::sd_build()
#' }
#'
#' @seealso [sd_ui()]
#'
#' @export
sd_build <- function() {
  check_files_missing()
  # Checked first, since building starts by removing the last build
  if (!quarto_available()) {
    stop_no_quarto()
  }
  build_survey(get_paths())
  message("The survey is built. Deploy the '_survey' folder with the other files.")
  invisible(NULL)
}

# TRUE if a person seems to be running R at this computer, so a survey may be
# built: R is interactive, was started from a terminal (as Positron's Run
# button does) or from an R session in one, or runs inside RStudio or Positron
# (e.g., as a background job). Hosts start R in none of these ways.
is_local_session <- function() {
  interactive() ||
    isatty(stdin()) ||
    has_terminal() ||
    Sys.getenv("RSTUDIO") == "1" ||
    Sys.getenv("POSITRON") == "1"
}

# TRUE if the process belongs to a terminal, even one its input doesn't come
# from. Never on Windows, which has no /dev/tty. `raw` is needed: file() would
# otherwise look for compressed content, and fail or wait for input.
has_terminal <- function() {
  tryCatch(
    {
      con <- file("/dev/tty", "r", raw = TRUE)
      close(con)
      TRUE
    },
    error = function(e) FALSE,
    warning = function(w) FALSE
  )
}

# Build the survey: read survey.qmd's YAML, render it, parse its pages and
# questions, and save everything the app runs from in '_survey/'. This is the
# only place Quarto is called.
build_survey <- function(paths) {
  message("Building the survey...rendering survey files...")

  # Taken before rendering, so an edit made to survey.qmd while it renders is
  # still seen as a change at the next start
  qmd_hash <- hash_file(paths$qmd)

  # Drop the last build first, so a build that fails halfway is not taken for
  # a finished one
  unlink(c(
    paths$target_html,
    paths$target_head,
    paths$target_build,
    paths$target_parsed,
    paths$target_pages,
    paths$target_questions
  ))

  metadata <- quarto_inspect(paths$qmd)
  theme <- get_theme(metadata)
  get_barcolor(metadata) # Stops if the color is invalid

  # Create settings YAML file from survey.qmd YAML metadata BEFORE rendering
  # This ensures custom messages are available when sd_nav() is called during rendering
  create_settings_yaml(paths, metadata)

  render_survey_qmd(paths, "default" %in% theme, theme)

  # Move rendered file
  fs::file_move(paths$root_html, paths$target_html)

  # Extract head content and save
  html_content <- rvest::read_html(paths$target_html)
  check_survey_ids(html_content) # Stops the build if an ID can't be used
  head_content <- extract_head_content(html_content, paths$target_fonts)
  saveRDS(head_content, paths$target_head)

  # Last, record what this build was made from (see find_build_problem()).
  # The other files are read now: the survey's code may write some of them
  # while it renders, which would otherwise call for a rebuild at every start.
  fingerprint <- survey_fingerprint(paths)
  fingerprint$files[[paths$qmd]] <- qmd_hash
  write_fingerprint(fingerprint, paths$target_build)

  # After build.yml, which the parse's fingerprint covers
  parse_survey(paths)
}

# TRUE if '_survey/' holds everything sd_ui() and run_config() need to run
# the survey without Quarto: the rendered HTML, the extracted head, and the
# settings (with the theme settings sd_ui() reads).
survey_cache_complete <- function(paths) {
  targets <- c(paths$target_html, paths$target_head)
  all(fs::file_exists(targets)) && !is.null(read_cached_theme_settings(paths))
}

# Find out whether the build in '_survey/' is current. Returns NULL if it is;
# otherwise a list with the `reason` it isn't and `can_run`, whether a server
# may run the survey from it all the same. Compares a fingerprint of the
# survey's source files (content hashes, not timestamps) with the one saved in
# '_survey/build.yml' at the last build. A deployed copy of a survey has the
# same file contents as the machine it was built on, however the host
# handles file timestamps.
find_build_problem <- function(paths, local = is_local_session()) {
  problem <- function(can_run, ...) {
    list(reason = paste0(...), can_run = can_run)
  }

  if (!survey_cache_complete(paths)) {
    return(problem(
      FALSE,
      "No complete build of this survey was found in '_survey/'."
    ))
  }
  if (!fs::dir_exists(paths$target_fonts)) {
    return(problem(
      TRUE,
      "The build in '_survey/' has no 'fonts' folder, so fonts and some ",
      "icons are missing."
    ))
  }

  built <- read_fingerprint(paths$target_build)
  if (is.null(built)) {
    return(problem(
      TRUE,
      "The build in '_survey/' was made with a surveydown version older ",
      "than 1.6.0."
    ))
  }

  # The survey's files changed. Only the running app could have changed them
  # on a server, and it has no reason to write to survey.qmd: if that differs,
  # it was edited but not built before it was deployed.
  current <- survey_fingerprint(paths)
  changed <- find_changed_files(built$files, current$files, paths, local)
  if (length(changed) > 0) {
    shown <- utils::head(changed, 10)
    more <- length(changed) - length(shown)
    return(problem(
      !(paths$qmd %in% changed),
      "Changed since the last build: ",
      paste(shown, collapse = ", "),
      if (more > 0) paste0(" and ", more, " more"),
      "."
    ))
  }

  # A different surveydown version: its JS/CSS are embedded in the build
  if (!identical(built$surveydown, current$surveydown)) {
    return(problem(
      TRUE,
      "The build in '_survey/' was made with surveydown ", built$surveydown,
      ", but surveydown ", current$surveydown, " is installed."
    ))
  }

  NULL
}

# Files that differ between the last build and now. A server often lacks files
# that weren't deployed, or has some of its own, so there a file that was only
# added or removed doesn't count.
find_changed_files <- function(built, current, paths, local) {
  # Files ignored since the last build no longer count
  built <- built[names(built) == paths$qmd | !is_ignored_file(names(built))]
  both <- intersect(names(built), names(current))
  edited <- both[!mapply(identical, built[both], current[both])]
  if (!local) {
    return(edited)
  }
  c(edited, setdiff(union(names(built), names(current)), both))
}

# What a build depends on: survey.qmd and the project's other files
survey_fingerprint <- function(paths) {
  fingerprint_files(c(paths$qmd, find_survey_files()))
}

# What the parsed pages and questions depend on: the build and its settings
parsed_fingerprint <- function(paths) {
  fingerprint_files(c(paths$target_build, paths$target_settings))
}

# The surveydown version and a hash of each file. The files are sorted the
# same way in every locale.
fingerprint_files <- function(files) {
  files <- sort(unique(files[file.exists(files)]), method = "radix")
  list(
    surveydown = as.character(utils::packageVersion("surveydown")),
    files = stats::setNames(lapply(files, hash_file), files)
  )
}

# Line endings are left out of the hash, since git may change them between
# machines. Large files are hashed as they are, without reading them into
# memory.
hash_file <- function(file) {
  size <- file.size(file)
  if (is.na(size) || size > 10e6) {
    return(unname(tools::md5sum(file)))
  }
  bytes <- tryCatch(
    suppressWarnings(readBin(file, "raw", size)),
    error = function(e) NULL
  )
  if (is.null(bytes)) {
    return("unreadable")
  }
  cli::hash_raw_md5(bytes[bytes != as.raw(13)])
}

write_fingerprint <- function(fingerprint, path) {
  yaml::write_yaml(fingerprint, path)
}

# Returns NULL if the file is missing or isn't a fingerprint
read_fingerprint <- function(path) {
  if (!file.exists(path)) {
    return(NULL)
  }
  fingerprint <- tryCatch(yaml::read_yaml(path), error = function(e) NULL)
  if (
    !is.list(fingerprint) ||
      is.null(fingerprint$surveydown) ||
      is.null(fingerprint$files)
  ) {
    return(NULL)
  }
  list(
    surveydown = as.character(fingerprint$surveydown),
    files = lapply(fingerprint$files, as.character)
  )
}

render_survey_qmd <- function(paths, default_theme = TRUE, theme = NULL) {
  # Copy lua filter to local folder
  lua_file <- 'surveydown.lua'
  fs::file_copy(
    system.file("lua/include-resources.lua", package = "surveydown"),
    lua_file,
    overwrite = TRUE
  )

  # Read YAML front matter to check for existing execute options
  yaml_meta <- rmarkdown::yaml_front_matter(paths$qmd)

  # Set implicit defaults for echo and warning if not explicitly set by user
  render_metadata <- list(default_theme = default_theme)

  # Add theme to render_metadata if provided
  # This allows themes defined under theme-settings to be applied by Quarto
  if (!is.null(theme) && !all(theme == "default")) {
    render_metadata$theme <- theme
  }

  # Check if execute options need to be set
  if (
    is.null(yaml_meta$echo) &&
      (is.null(yaml_meta$execute) || is.null(yaml_meta$execute$echo))
  ) {
    if (is.null(render_metadata$execute)) {
      render_metadata$execute <- list()
    }
    render_metadata$execute$echo <- FALSE
  }

  if (
    is.null(yaml_meta$warning) &&
      (is.null(yaml_meta$execute) || is.null(yaml_meta$execute$warning))
  ) {
    if (is.null(render_metadata$execute)) {
      render_metadata$execute <- list()
    }
    render_metadata$execute$warning <- FALSE
  }

  # Render the survey.qmd file
  quarto_render(
    input = paths$qmd,
    metadata = render_metadata,
    pandoc_args = c(
      "--embed-resources",
      "--lua-filter=surveydown.lua"
    ),
    # Turn off quiet mode to capture output
    quiet = FALSE
  )

  # Delete lua file from root folder
  if (file.exists(lua_file)) {
    fs::file_delete(lua_file)
  }
}

extract_head_content <- function(html_content, fonts_dir) {
  # Head content from the rendered 'survey.html' file
  head_content <- html_content |>
    rvest::html_element("head") |>
    rvest::html_children() |>
    sapply(as.character) |>
    paste(collapse = "\n")
  move_fonts_out(head_content, fonts_dir)
}

# Where the browser finds the files move_fonts_out() writes
FONTS_PREFIX <- "sd-fonts"

# The render embeds every font the page names (the theme's typeface, Quarto's
# and Font Awesome's icon fonts), and the head went out with every page load:
# megabytes, most of it never drawn. Each embedded font is written to a file
# in `dir` instead, and the head points to it, so a browser fetches a font
# only when the page draws with it, and keeps it. A file is named by its
# content: a font embedded several times is one file.
move_fonts_out <- function(head, dir) {
  if (fs::dir_exists(dir)) {
    fs::dir_delete(dir)
  }
  fs::dir_create(dir)
  uri <- "url\\(([\"']?)data:[^;,)]*(?:;[^;,)]*)*;base64,([A-Za-z0-9+/=]+)\\1\\)"
  to_file <- function(u) {
    bytes <- jsonlite::base64_dec(sub(uri, "\\2", u, perl = TRUE))
    tmp <- file.path(dir, "font.tmp")
    writeBin(bytes, tmp)
    name <- paste0(substr(unname(tools::md5sum(tmp)), 1, 16), ".", font_extension(bytes))
    if (fs::file_exists(file.path(dir, name))) {
      fs::file_delete(tmp)
    } else {
      fs::file_move(tmp, file.path(dir, name))
    }
    sprintf('url("%s/%s")', FONTS_PREFIX, name)
  }
  # Only the sources of @font-face rules; a block holds no braces
  faces <- gregexpr("@font-face\\s*\\{[^}]*\\}", head, perl = TRUE)
  regmatches(head, faces) <- list(vapply(
    regmatches(head, faces)[[1]],
    function(face) {
      found <- gregexpr(uri, face, perl = TRUE)
      regmatches(face, found) <- list(vapply(
        regmatches(face, found)[[1]],
        to_file,
        character(1)
      ))
      face
    },
    character(1)
  ))
  head
}

# A font file's kind, from its first bytes
font_extension <- function(bytes) {
  magic <- rawToChar(bytes[1:4][bytes[1:4] != as.raw(0)])
  switch(
    magic,
    wOF2 = "woff2",
    wOFF = "woff",
    OTTO = "otf",
    "ttf"
  )
}

#' Create a survey question
#'
#' This function creates various types of survey questions for use in a Surveydown survey.
#'
#' @param id A unique identifier for the question, which will be used as the
#' variable name in the resulting survey data. It can contain only letters,
#' numbers, and underscores, can't start with a number, and can have at most 56
#' characters. For a matrix question, the limit applies to the question's ID and
#' each row's ID together (`id_row`).
#' @param type Specifies the type of question. Possible values are `"select"`,
#' `"mc"`, `"mc_multiple"`, `"mc_buttons"`, `"mc_multiple_buttons"`,
#' `"mc_image"`, `"mc_multiple_image"`, `"text"`, `"textarea"`, `"numeric"`,
#' `"slider"`, `"slider_numeric"`, `"date"`, `"daterange"`, `"matrix"`, and
#' `"matrix_multiple"`. Defaults to `NULL`.
#' @param label Character string. The label for the UI element, which can be
#' formatted with markdown. Defaults to `NULL`, in which case the label is read
#' from the `yml` file if it has an entry for this question, and otherwise the
#' question has no label. If you set `yml` yourself, the file must exist and
#' have an entry for this question.
#' @param cols Integer. Number of columns for the `"textarea"` question type.
#' Defaults to `80`.
#' @param direction Character string. The direction for button groups
#' (`"horizontal"` or `"vertical"`). Defaults to `"horizontal"`.
#' @param status Character string. The status for button groups.
#' Defaults to `"default"`.
#' @param width Character string. The width of the UI element.
#' Defaults to `"100%"`.
#' @param height Character string. The height of the input for the
#' `"textarea"` question type. Defaults to `"100px"`.
#' @param selected Value. The selected value(s) for certain input elements.
#' @param label_select Character string. The label for the select input.
#' Defaults to `"Choose an option..."`.
#' @param grid Logical. Whether to show tick marks and labels under each
#' position of a `"slider"` question. Defaults to `TRUE`. Only the major
#' (labeled) tick marks are shown; the small minor tick marks between
#' positions are hidden by surveydown's styling.
#' @param individual Logical. Whether buttons in a group should be individually
#'  styled. Defaults to `TRUE`.
#' @param justified Logical. Whether buttons in a group should fill the width
#' of the parent div. Defaults to `FALSE`.
#' @param force_edges Logical. Whether to force edges for slider input.
#' Defaults to `TRUE`.
#' @param option Named vector for the `"select"`, `"radio"`, `"checkbox"`,
#' and `"slider"` question types, or numeric vector for `"slider_numeric"`
#' question type. Can be provided in multiple formats:
#' \itemize{
#'   \item Named vector: `c("Display A" = "value_a", "Display B" = "value_b")` -
#'     Names are shown in UI, values are stored in database
#'   \item Unnamed character vector: `c("Option 1", "Option 2")` - Values are used as both
#'     display labels and stored values (e.g., "Option 1" is shown and stored as "Option 1")
#'   \item Unnamed numeric vector: `c(1, 2, 3)` - For non-slider questions, converted to
#'     `c("1" = "1", "2" = "2", "3" = "3")`. For `slider_numeric`, kept as numeric.
#' }
#' @param options Alias for `option`. Either `option` or `options` can be used.
#' If both are provided, `option` takes precedence. Supports the same formats
#' as `option`.
#' @param option_attr Character vector. Optional HTML attributes to apply to
#' individual options for `"mc"` and `"mc_multiple"` question types. Each
#' element corresponds to an option in the same position. Defaults to `NULL`.
#' @param placeholder Character string. Placeholder text for `"text"` and
#' `"textarea"` question types.
#' @param resize Character string. Resize option for textarea input.
#' Defaults to `NULL`.
#' @param row List. Used for `"matrix"` and `"matrix_multiple"` type
#' questions. Contains the row labels and their corresponding IDs.
#' @param image Character vector. Required for `"mc_image"` and
#' `"mc_multiple_image"` question types: image paths or URLs, one per
#' option, in the same order as `option`. Paths are used as-is in the
#' image `src`, so they should resolve against the survey's `images` or
#' `www` folder (e.g. `"images/cat.png"`) or be full URLs.
#'
#' For image-choice questions, the `option` names control captions:
#' \itemize{
#'   \item Named options (e.g. `c("Cat" = "cat", "Dog" = "dog")`) show the
#'     names as text captions beneath each image.
#'   \item An unnamed option vector (e.g. `c("cat", "dog")`) shows the
#'     images only, with no captions. The values are still stored in the
#'     data as usual.
#' }
#' This differs from the other multiple-choice types, where an unnamed
#' option vector uses the values as both the displayed labels and the
#' stored values.
#' @param default Numeric, length 1 (for a single sided slider), or 2 for a
#' two sided (range based) slider. Values to be used as the starting default
#' for the slider. Defaults to the median of values.
#' @param yml Character string. The name of the YAML file to load question configurations from.
#' Defaults to `"questions.yml"`. Custom YAML files can be specified, either in
#' the root directory or subdirectories (e.g., `"folder/custom.yml"`).
#' @param matrix_question_width The width of the matrix question column. Accepts
#' numeric (e.g., `40`), character without percent (e.g., `"40"`), or character
#' with percent (e.g., `"40%"`) - all are treated equivalently as percentages.
#' Defaults to `NULL`, which auto-calculates the width based on the longest row
#' label (using a heuristic of 20% base + 0.5% per character, bounded between
#' 30% and 80%). The remaining width is automatically distributed equally
#' among the option columns.
#' @param ... Additional arguments, often specific to different input types.
#' Examples include `pre`, `sep`, `step`, and `animate` for `"slider"` and
#' `"slider_numeric"` question types, etc.
#' @details
#' The function supports various question types:
#' - `"select"`: A dropdown selection
#' - `"mc"`: Multiple choice (single selection)
#' - `"mc_multiple"`: Multiple choice (multiple selections allowed)
#' - `"mc_buttons"`: Multiple choice with button-style options (single selection)
#' - `"mc_multiple_buttons"`: Multiple choice with button-style options (multiple selections allowed)
#' - `"mc_image"`: Multiple choice where each option is an image card (single selection)
#' - `"mc_multiple_image"`: Multiple choice where each option is an image card (multiple selections allowed)
#' - `"text"`: Single-line text question
#' - `"textarea"`: Multi-line text question
#' - `"numeric"`: Numeric question
#' - `"slider"`: Slider question
#' - `"slider_numeric"`: Extended numeric slider question
#' - `"date"`: Date question
#' - `"daterange"`: Date range question
#' - `"matrix"`: Matrix-style question with rows and columns (single
#'   selection per row, radio buttons)
#' - `"matrix_multiple"`: Matrix-style question where each row allows
#'   multiple selections (checkboxes)
#'
#' For `"matrix"` and `"matrix_multiple"` type questions, use the `row`
#' parameter to define the rows of the matrix. Each element in the `row`
#' list should have a name (used as the row ID) and a value (used as the
#' row label). Each row becomes its own sub-question with the ID
#' `<question_id>_<row_id>`, stored as a separate column in the data.
#'
#' @return A 'shiny' UI element wrapped in a div with a data attribute for
#' question ID.
#'
#' @examples
#' if (interactive()) {
#'   library(surveydown)
#'
#'   # Use sd_question() to create questions in R chunks of survey.qmd:
#'   # sd_question(
#'   #   id    = "favorite_penguin_static",
#'   #   type  = "mc",
#'   #   label = "Which type of penguin do you like the best?",
#'   #   option = c(
#'   #     "Adélie"    = "adelie",
#'   #     "Chinstrap" = "chinstrap",
#'   #     "Gentoo"    = "gentoo"
#'   #   )
#'   #  )
#'
#'   # Use sd_question() to create reactive questions in app.R under server:
#'   # server <- function(input, output, session) {
#'   #   sd_question(
#'   #     id    = "favorite_penguin_reactive",
#'   #     type  = "mc",
#'   #     label = "Which type of penguin do you like the best?",
#'   #     option = c(
#'   #       "Adélie"    = "adelie",
#'   #       "Chinstrap" = "chinstrap",
#'   #       "Gentoo"    = "gentoo"
#'   #     )
#'   #    )
#'   #   sd_server()
#'   # }
#'
#'   # Find a working directory and start from a template:
#'   sd_create_survey(template = "default")
#'   # This creates survey.qmd and app.R - launch the survey using app.R
#' }
#'
#' @export
sd_question <- function(
  id,
  type = NULL,
  label = NULL,
  option = NULL,
  options = NULL,
  option_attr = NULL,
  cols = "80",
  direction = "horizontal",
  status = "default",
  width = "100%",
  height = NULL,
  selected = NULL,
  label_select = "Choose an option...",
  grid = TRUE,
  individual = TRUE,
  justified = FALSE,
  force_edges = TRUE,
  placeholder = NULL,
  resize = NULL,
  row = NULL,
  default = NULL,
  image = NULL,
  yml = "questions.yml",
  matrix_question_width = NULL,
  ...
) {
  validate_single_id(id, kind = "question ID")

  # Handle option/options alias
  if (!is.null(options) && !is.null(option)) {
    warning("Both 'option' and 'options' provided. Using 'option'.")
  } else if (is.null(option) && !is.null(options)) {
    option <- options
  }

  # Define types that need numeric options (don't convert to character)
  numeric_option_types <- c("slider_numeric")

  # Image-choice types treat the option NAMES as optional captions, so an
  # unnamed (or blank-named) option vector means "images only, no caption".
  # Skip the auto-naming below for them so that intent is preserved.
  image_types <- c("mc_image", "mc_multiple_image")

  # Auto-generate names/values for unnamed options
  if (
    !is.null(option) &&
      (is.null(names(option)) || all(names(option) == "")) &&
      !(!is.null(type) && type %in% image_types)
  ) {
    if (is.character(option)) {
      # For character vectors: use original values as both names and values
      # e.g., c("Option 1", "Option 2") becomes c("Option 1" = "Option 1", ...)
      names(option) <- option
    } else if (
      is.numeric(option) && !is.null(type) && !(type %in% numeric_option_types)
    ) {
      # For numeric vectors (except slider_numeric): convert to character with same name and value
      # e.g., c(1, 2, 3) becomes c("1" = "1", "2" = "2", "3" = "3")
      option_char <- as.character(option)
      names(option_char) <- option_char
      option <- option_char
    }
  }

  # Valid question types and those requiring options, derived from the
  # question type registry (see R/question_types.R)
  valid_types <- names(question_type_registry)
  types_requiring_options <- valid_types[
    vapply(question_type_registry, `[[`, logical(1), "requires_option")
  ]

  # First check for missing arguments and try to load from local yml file
  missing_option <- is.null(option) &&
    !is.null(type) &&
    (type %in% types_requiring_options)
  # `type` and `option` are required, so a yml entry is mandatory when either is
  # missing. `label` is optional: it is read from the yml file when the file has
  # an entry for this question, but a question without a label is valid. If the
  # caller names a yml file, the label is expected there, so a wrong path or ID
  # is an error.
  yml_required <- is.null(type) ||
    missing_option ||
    (is.null(label) && !missing(yml))
  if (yml_required || (is.null(label) && file.exists(yml))) {
    # Check if the yml file exists first
    if (!file.exists(yml)) {
      # Throw error if the yml file doesn't exist, regardless of whether it's the default or custom
      stop("Specified yml file '", yml, "' not found for question ", id)
    }
    # Attempt to load existing yml file
    tryCatch(
      {
        root_questions <- yaml::read_yaml(yml)
        if (is.null(root_questions[[id]])) {
          if (yml_required) {
            stop("Question '", id, "' not found in yml file ", yml)
          }
        } else {
          q_data <- root_questions[[id]]

          # Only override parameters that weren't provided
          if (is.null(type)) {
            type <- q_data$type
          }

          if (is.null(label)) {
            label <- q_data$label
          }

          # Handle different option formats based on question type
          if (is.null(option) && !is.null(q_data$options)) {
            if (is.list(q_data$options)) {
              # Convert list to named vector for option parameter
              option_names <- names(q_data$options)
              option_values <- unlist(q_data$options)
              option <- option_values
              names(option) <- option_names
            } else {
              option <- q_data$options
            }
          }

          # Load default value for numeric sliders
          if (
            is.null(default) &&
              type == "slider_numeric" &&
              !is.null(q_data$default)
          ) {
            default <- q_data$default
          }

          # Handle range slider flag
          if (
            type == "slider_numeric" &&
              !is.null(q_data$is_range) &&
              q_data$is_range
          ) {
            # If it's a range slider and we don't have a default value yet,
            # create a default range using min/max from options
            if (is.null(default) && !is.null(option)) {
              options_numeric <- as.numeric(option)
              min_val <- min(options_numeric)
              max_val <- max(options_numeric)
              # Default to 1/3 and 2/3 of the range
              range_width <- max_val - min_val
              default <- c(min_val + range_width / 3, max_val - range_width / 3)
            }
          }

          # Handle row for matrix questions
          if (is.null(row) && !is.null(q_data$row) && is.list(q_data$row)) {
            row_names <- names(q_data$row)
            row_values <- unlist(q_data$row)
            row <- row_values
            names(row) <- row_names
          }
        }
      },
      error = function(e) {
        stop("Error reading yml file '", yml, "': ", e$message)
      }
    )
  }

  # Check if provided type is valid
  if (is.null(type)) {
    stop(
      "Question type is required but missing. Please provide a type or ensure it exists in the questions.yml file."
    )
  }

  if (!type %in% valid_types) {
    stop(
      sprintf(
        "Invalid question type: '%s'. Valid types are: %s",
        type,
        paste(sort(valid_types), collapse = "', '")
      )
    )
  }

  # Image-choice types require an 'image' vector matching the options
  if (type %in% c("mc_image", "mc_multiple_image")) {
    if (is.null(image)) {
      stop(
        "Question '", id, "' (type '", type, "') requires an 'image' ",
        "argument: a vector of image paths or URLs, one per option."
      )
    }
    if (length(image) != length(option)) {
      stop(
        "Question '", id, "': 'image' has ", length(image), " element(s) ",
        "but 'option' has ", length(option), ". They must match in length."
      )
    }
  }

  # Load messages for selected label and date language option
  messages <- get_messages()
  language <- messages$language
  messages <- messages$messages

  # Create label with hidden asterisk
  label <- markdown_to_html(label)

  # Dispatch to the question type's renderer (see R/question_types.R)
  args <- list(
    type = type,
    id = id,
    label = label,
    option = option,
    option_attr = option_attr,
    messages = messages,
    language = language,
    cols = cols,
    direction = direction,
    status = status,
    height = height,
    selected = selected,
    label_select = label_select,
    grid = grid,
    individual = individual,
    justified = justified,
    force_edges = force_edges,
    placeholder = placeholder,
    resize = resize,
    row = row,
    default = default,
    image = image,
    matrix_question_width = matrix_question_width
  )
  output <- question_type_registry[[type]]$render(args, ...)

  # Create wrapper div
  # Disable auto-interaction for types with default values to prevent false triggers
  # These types always have values even when not interacted, so we track manually
  auto_interaction <- !(type %in%
    c("slider", "slider_numeric", "date", "daterange"))
  output_div <- make_question_container(id, output, width, auto_interaction)

  if (!is.null(shiny::getDefaultReactiveDomain())) {
    # In a reactive context, directly add to output with renderUI
    # Use "_question" suffix to avoid input/output ID conflicts
    shiny::isolate({
      session <- shiny::getDefaultReactiveDomain()

      # Store metadata for reactive questions to enable restoration on Previous button
      if (is.null(session$userData$reactive_question_metadata)) {
        session$userData$reactive_question_metadata <- list()
      }

      # Store the question type and parameters needed for input restoration
      metadata <- list(
        type = type,
        label = label
      )

      # Store option for choice-based questions
      if (!is.null(option)) {
        metadata$option <- option
      }

      # Store row for matrix questions
      if (!is.null(row)) {
        metadata$row <- row
        metadata$is_matrix <- TRUE
      } else {
        metadata$is_matrix <- FALSE
      }

      # Store range info for sliders
      if (type %in% c("slider_numeric", "slider")) {
        if (is.numeric(default) && length(default) > 1) {
          metadata$is_range <- TRUE
        } else {
          metadata$is_range <- FALSE
        }
      }

      session$userData$reactive_question_metadata[[id]] <- metadata

      output_div <- shiny::tags$div(output)
      output <- shiny::getDefaultReactiveDomain()$output
      output[[paste0(id, "_question")]] <- shiny::renderUI({
        output_div
      })
    })
  } else {
    # If not in a reactive context, just return the element
    return(output_div)
  }
}

#' Create a Custom Question with a Shiny Widget
#'
#' @description
#' This function creates a custom survey question that incorporates any Shiny widget
#' and captures its interaction value. It allows for the integration of interactive
#' visualizations (e.g., maps, plots) or other custom Shiny outputs into a survey,
#' storing the result of user interaction as survey data.
#'
#' @param id Character string. A unique identifier for the question. The same
#'   rules apply as in [sd_question()].
#' @param label Character string. The label text for the question, which can
#'   include HTML formatting.
#' @param output Shiny UI element. The output of a Shiny widget (e.g.,
#'   `leafletOutput()`, `plotlyOutput()`).
#' @param value Reactive expression that returns the value to be stored in the
#'   survey data when the user interacts with the widget.
#' @param height Character string. The height of the widget output. Defaults to
#'   "400px".
#'
#' @return None (called for side effects)
#'
#' @details
#' The function creates a custom question container that includes:
#' - A visible widget output that users can interact with
#' - A hidden text input that stores the value from the interaction
#' - Automatic tracking of user interaction for progress monitoring
#'
#' The value to be stored is controlled by the reactive expression provided to
#' the `value` parameter, which should update whenever the user interacts with
#' the widget in the desired way.
#'
#' @examples
#' if (interactive()) {
#'   library(surveydown)
#'   library(leaflet)
#'
#'   server <- function(input, output, session) {
#'     # Create map output
#'     output$usa_map <- renderLeaflet({
#'       leaflet() |>
#'         addTiles() |>
#'         setView(lng = -98.5795, lat = 39.8283, zoom = 4)
#'     })
#'
#'     # Reactive value for selected location
#'     selected_location <- reactiveVal(NULL)
#'
#'     # Click observer
#'     observeEvent(input$usa_map_click, {
#'       click <- input$usa_map_click
#'       if (!is.null(click)) {
#'         selected_location(
#'           sprintf("Lat: %0.2f, Lng: %0.2f", click$lat, click$lng)
#'         )
#'       }
#'     })
#'
#'     # Create the custom question
#'     sd_question_custom(
#'       id = "location",
#'       label = "Click on your location:",
#'       output = leafletOutput("usa_map", height = "400px"),
#'       value = selected_location
#'     )
#'
#'     sd_server()
#'   }
#'
#'   shinyApp(ui = sd_ui(), server = server)
#' }
#'
#' @seealso
#' [sd_question()] for standard question types
#'
#' @export
sd_question_custom <- function(
  id,
  label,
  output, # The UI component (e.g., leafletOutput, plotlyOutput)
  value, # Reactive expression that returns the value to store in the data
  height = "400px"
) {
  validate_single_id(id, kind = "question ID")

  # Get the current shiny session
  session <- shiny::getDefaultReactiveDomain()
  if (is.null(session)) {
    stop(
      "sd_question_widget must be called from within a Shiny reactive context"
    )
  }

  # Create the container div
  output_contents <- shiny::tagList(
    shiny::tags$label(class = "control-label", shiny::HTML(label)),
    shiny::div(
      style = "display: none;",
      shiny::textInput(id, label = NULL, value = "", width = "0px")
    ),
    output
  )
  output_div <- make_question_container(id, output_contents, "100%")

  # In a reactive context, directly add to output with renderUI
  # Use "_question" suffix to avoid input/output ID conflicts
  shiny::isolate({
    output_div <- shiny::tags$div(output_div)
    output <- shiny::getDefaultReactiveDomain()$output
    output[[paste0(id, "_question")]] <- shiny::renderUI({
      output_div
    })
  })

  # Observer to update the stored value when value changes
  shiny::observe({
    temp_value <- value()
    if (!is.null(temp_value)) {
      shiny::updateTextInput(session, id, value = as.character(temp_value))
    }
  })
}

# date_interaction function removed - now using unified auto-save helper

make_question_container <- function(
  id,
  object,
  width,
  auto_interaction = TRUE
) {
  # Build the div arguments
  div_args <- list(
    id = paste0("container-", id),
    `data-question-id` = id,
    class = "question-container",
    style = sprintf("width: %s;", width),
    object,
    shiny::tags$span(class = "hidden-asterisk", "*")
  )

  # Only add oninput/onclick handlers if auto_interaction is TRUE
  # Some question types (like slider_numeric) handle interaction tracking manually
  # to avoid false triggers during initialization

  if (auto_interaction) {
    js_interaction <- sprintf(
      "Shiny.setInputValue('%s_interacted', true, {priority: 'event'});",
      id
    )
    div_args$oninput <- js_interaction
    div_args$onclick <- js_interaction
  }

  return(do.call(shiny::tags$div, div_args))
}

#' Create a 'Next' Button for Page Navigation
#'
#' This function creates a 'Next' button for navigating to the specified next page in a Surveydown survey.
#' The button can be activated by clicking or by pressing the Enter key when visible.
#'
#' @param next_page Character string. The ID of the next page to navigate to. This parameter is required.
#' @param label Character string. The label of the 'Next' button. Defaults to
#'   `NULL`, in which case the word `"Next"` will be used.
#'
#' @details The function generates a 'shiny' action button that, when clicked
#' or when the Enter key is pressed, sets the input value to the specified next
#' page ID, facilitating page navigation within the Shiny application. The
#' button is styled to appear centered on the page and includes a class for
#' Enter key functionality.
#'
#' @return A 'shiny' tagList containing the 'Next' button UI element.
#'
#' @examples
#' if (interactive()) {
#'   library(surveydown)
#'
#'   # Use sd_next() in survey.qmd to create navigation:
#'   # --- welcome
#'   #
#'   # Welcome to the survey!
#'   #
#'   # `r sd_next(next_page = "page2", label = "Continue")`
#'
#'   # Find a working directory and start from a template:
#'   sd_create_survey(template = "default")
#'   # This creates survey.qmd and app.R - launch the survey using app.R
#' }
#'
#' @export
sd_next <- function(next_page = NULL, label = NULL) {
  # Deprecation warning
  .Deprecated(
    new = "sd_nav",
    msg = "sd_next() is deprecated and will be removed in a future version. Please use sd_nav() instead, which supports both previous and next navigation."
  )

  # Get messages
  messages <- get_messages()$messages

  # If no label provided, use default
  if (is.null(label)) {
    label <- messages[['next']]
  }

  button_id <- "page_id_next" # Placeholder ID
  shiny::tagList(
    shiny::div(
      `data-next-page` = if (!is.null(next_page)) next_page else "",
      style = "margin-top: 1rem; margin-bottom: 0.5rem;",
      shiny::actionButton(
        inputId = button_id,
        label = label,
        class = "sd-enter-button",
        style = "display: block; margin: auto;",
        onclick = "Shiny.setInputValue('next_page', this.parentElement.getAttribute('data-next-page'));"
      )
    )
  )
}

# Generate Next Button ID
make_next_button_id <- function(page_id) {
  return(paste0(page_id, "_next"))
}

# Generate Previous Button ID
make_prev_button_id <- function(page_id) {
  return(paste0(page_id, "_prev"))
}

#' Create Navigation Buttons for Survey Pages
#'
#' This function creates both 'Previous' and 'Next' buttons for navigating between
#' pages in a surveydown survey. The buttons are positioned on the left (Previous)
#' and right (Next) of the page. The Previous button allows users to return to
#' previously visited pages, while the Next button maintains the standard forward
#' navigation behavior.
#'
#' @param page_next Character string. The ID of the next page to navigate to when
#'   the Next button is clicked. If `NULL`, the survey will navigate to the default
#'   next page in sequence.
#' @param label_previous Character string. The label for the 'Previous' button. Defaults
#'   to `NULL`, which uses "← Previous" (or the translated equivalent).
#' @param label_next Character string. The label for the 'Next' button. Defaults
#'   to `NULL`, which uses "Next →" (or the translated equivalent).
#' @param show_previous Logical. Whether to show the Previous button. Set to `FALSE`
#'   for the first page where there is no previous page to navigate to. If `NULL`
#'   (default), uses the `show-previous` setting from YAML or `sd_server()`.
#' @param show_next Logical. Whether to show the Next button. Set to `FALSE`
#'   to hide the Next button. Defaults to `TRUE`.
#'
#' @details The function generates two 'shiny' action buttons:
#' \itemize{
#'   \item \strong{Previous button:} Positioned on the left, navigates to the last
#'     visited page. Uses page history tracking to determine the previous page.
#'   \item \strong{Next button:} Positioned on the right, navigates forward. Can be
#'     activated by clicking or pressing the Enter key when visible.
#' }
#'
#' The buttons are styled to appear on opposite sides of the page using flexbox
#' layout, and include arrow symbols to indicate direction.
#'
#' @return A 'shiny' tagList containing the navigation buttons UI elements.
#'
#' @examples
#' if (interactive()) {
#'   library(surveydown)
#'
#'   # Basic usage with both buttons
#'   sd_nav()
#'
#'   # First page - hide Previous button
#'   sd_nav(show_previous = FALSE)
#'
#'   # Last page - hide Next button
#'   sd_nav(show_next = FALSE)
#'
#'   # Hide both navigation buttons
#'   sd_nav(show_previous = FALSE, show_next = FALSE)
#'
#'   # Custom labels
#'   sd_nav(
#'     label_previous = "Go Back",
#'     label_next = "Continue"
#'   )
#'
#'   # Specify next page explicitly
#'   sd_nav(page_next = "demographics")
#' }
#'
#' @seealso
#' \code{\link{sd_next}} for the legacy single-button navigation (deprecated)
#'
#' @export
sd_nav <- function(
  page_next = NULL,
  label_previous = NULL,
  label_next = NULL,
  show_previous = NULL,
  show_next = TRUE
) {
  # Get messages
  messages <- get_messages()$messages

  # Get show-previous setting from settings.yml (kebab-case)
  # If show_previous is explicitly provided, use it; otherwise use the setting
  if (is.null(show_previous)) {
    settings <- read_settings_yaml()
    show_previous <- ifelse(
      !is.null(settings$`show-previous`),
      settings$`show-previous`,
      FALSE
    )
  }

  # Always add a hidden marker so auto-navigation knows that navigation was explicitly handled
  # This prevents auto-nav from adding buttons when user explicitly set show_next = FALSE
  nav_marker <- shiny::tags$div(id = "sd-nav-marker", style = "display: none;")

  # If both buttons are hidden, return only the marker
  if (!show_previous && !show_next) {
    return(shiny::tagList(nav_marker))
  }

  # Default labels with arrows
  if (is.null(label_previous)) {
    label_previous <- paste0("\u2190 ", messages[['previous']]) # ← Previous
  }
  if (is.null(label_next)) {
    label_next <- paste0(messages[['next']], " \u2192") # Next →
  }

  # Determine button layout style
  # Case 1: Both buttons shown → Previous left, Next right
  # Case 2: Only next shown → Next centered
  # Case 3: Only previous shown → Previous left

  # Create navigation container with marker
  shiny::tagList(
    nav_marker, # Always include marker to prevent auto-navigation
    shiny::div(
      `data-next-page` = if (!is.null(page_next)) page_next else "",
      style = "margin-top: 1rem; margin-bottom: 0.5rem;",
      class = "sd-nav-container",

      # Previous button (only if show_previous is TRUE)
      if (show_previous) {
        shiny::actionButton(
          inputId = "page_id_prev",
          label = label_previous,
          class = "sd-nav-button sd-nav-prev",
          style = "float: left;",
          onclick = "Shiny.setInputValue('prev_page', true, {priority: 'event'});"
        )
      },

      # Next button (only if show_next is TRUE)
      if (show_next) {
        # Centered if no previous button, otherwise float right
        button_style <- if (show_previous) {
          "float: right;"
        } else {
          "display: block; margin-left: auto; margin-right: auto;"
        }

        shiny::actionButton(
          inputId = "page_id_next",
          label = label_next,
          class = "sd-enter-button sd-nav-button sd-nav-next",
          style = button_style,
          onclick = "Shiny.setInputValue('next_page', this.parentElement.getAttribute('data-next-page'));"
        )
      },

      # Clearfix
      shiny::tags$div(style = "clear: both;")
    )
  )
}

#' Create a 'Close' Button to Exit the Survey
#'
#' This function creates a 'Close' button that, when clicked, will trigger the exit process
#' for the survey. Depending on the server-side configuration, this may show a rating question
#' or a simple confirmation dialog before attempting to close the current browser tab or window.
#'
#' @param label_close Character string. The label of the 'Close' button. Defaults to
#'    `NULL`, in which case the word `"Exit Survey"` will be used.
#' @param label_previous Character string. The label for the 'Previous' button. Defaults to
#'   `NULL`, which uses "← Previous" (or the translated equivalent).
#' @param show_previous Logical. Whether to show the Previous button alongside the Close button.
#'   Set to `TRUE` to allow users to go back before closing. Defaults to `FALSE`. Note: Unlike
#'   `sd_nav()`, this parameter does NOT read from the `show-previous` YAML setting.
#' @param show_restart Logical. Whether to show a 'Restart Survey' button to the right
#'   of the Close button. The respondent is asked to confirm before the survey
#'   restarts. Defaults to `FALSE`.
#' @param label_restart Character string. The label for the 'Restart Survey' button.
#'   Defaults to `NULL`, which uses "Restart Survey" (or the translated equivalent).
#' @param clear_cookies Logical. Whether to clear cookies on exit without showing a
#'   restart button. Use for use cases where the restart button isn't needed but
#'   cookies should be cleared for later resubmission. Defaults to `FALSE`.
#'
#' @return A 'shiny' tagList containing the 'Close' button UI element and
#' associated JavaScript for the exit process.
#'
#' @details
#' The function generates a 'shiny' action button that, when clicked, triggers
#' the 'show_exit_modal' event. The server-side logic (controlled by the
#' `rate_survey` parameter in `sd_server()`) determines whether to show a
#' rating question or a simple confirmation dialog.
#'
#' The function also includes a custom message handler for closing the window.
#' This is necessary because some browsers may not allow JavaScript to close
#' windows that were not opened by JavaScript. In such cases, the user will be
#' prompted to close the tab manually.
#'
#' @note The actual behavior of the exit process (whether to show a rating
#' question or not) is controlled by the `rate_survey` parameter in the
#' `sd_server()` function, not in this UI function.
#'
#' @examples
#' if (interactive()) {
#'   library(surveydown)
#'
#'   # Use sd_close() in survey.qmd on the last page:
#'   # --- end
#'   #
#'   # Thank you for completing the survey!
#'   #
#'   # `r sd_close(label_close = "Exit Survey", show_previous = TRUE)`
#'
#'   # Find a working directory and start from a template:
#'   sd_create_survey(template = "default")
#'   # This creates survey.qmd and app.R - launch the survey using app.R
#' }
#'
#' @seealso \code{\link{sd_server}}
#'
#' @export
sd_close <- function(
  label_close = NULL,
  label_previous = NULL,
  show_previous = NULL,
  show_restart = FALSE,
  label_restart = NULL,
  clear_cookies = FALSE
) {
  # Get messages
  messages <- get_messages()$messages

  # If no label provided, use default
  if (is.null(label_close)) {
    label_close <- messages[['exit']]
  }

  # For sd_close(), show_previous is ONLY controlled by the parameter, NOT by YAML settings
  # Default to FALSE if not explicitly provided
  if (is.null(show_previous)) {
    show_previous <- FALSE
  }

  # Default label for previous button
  if (is.null(label_previous)) {
    label_previous <- paste0("\u2190 ", messages[['previous']]) # ← Previous
  }

  # Default label for restart button
  if (is.null(label_restart)) {
    label_restart <- messages[['restart']]
  }

  button_id <- "close-survey-button"
  restart_button_id <- "restart-survey-button"

  # One row: Previous on the left, Exit in the middle, Restart on the right
  shiny::tagList(
    shiny::div(
      class = "sd-nav-container sd-nav-closing",

      if (show_previous) {
        shiny::actionButton(
          inputId = "page_id_prev",
          label = label_previous,
          class = "sd-nav-button sd-nav-prev",
          onclick = "Shiny.setInputValue('prev_page', true, {priority: 'event'});"
        )
      },

      shiny::actionButton(
        inputId = button_id,
        label = label_close,
        class = "sd-enter-button sd-nav-button sd-nav-exit",
        onclick = paste0(
          "Shiny.setInputValue('show_exit_modal', true, {priority: 'event'}); ",
          "Shiny.setInputValue('clear_cookies_on_exit', ",
          tolower(as.character(clear_cookies)),
          ", {priority: 'event'});"
        )
      ),

      if (show_restart) {
        shiny::actionButton(
          inputId = restart_button_id,
          label = label_restart,
          class = "sd-nav-button sd-nav-restart",
          onclick = "Shiny.setInputValue('show_restart_modal', true, {priority: 'event'});"
        )
      }
    ),
    shiny::tags$script(htmltools::HTML(
      "
      Shiny.addCustomMessageHandler('closeWindow', function(message) {
        window.close();
        if (!window.closed) {
          alert('Please close this tab manually to exit the survey.');
        }
      });

      Shiny.addCustomMessageHandler('clearCookies', function(message) {
        if (typeof surveydownCookies !== 'undefined' && surveydownCookies.clear) {
          surveydownCookies.clear();
        }
      });

      Shiny.addCustomMessageHandler('forceRestart', function(message) {
        if (typeof surveydownCookies !== 'undefined' && surveydownCookies.forceRestart) {
          surveydownCookies.forceRestart();
        } else if (typeof surveydownCookies !== 'undefined' && surveydownCookies.clear) {
          surveydownCookies.clear();
        }
        window.location.reload();
      });
    "
    ))
  )
}

#' Create a Redirect Element for 'shiny' Applications
#'
#' This function creates a UI element that redirects the user to a specified
#' URL. It can be used in both reactive and non-reactive contexts within
#' 'shiny' applications.
#'
#' @param id A character string of a unique id to be used to identify the
#'   redirect button in the survey body. In reactive contexts, this becomes
#'   the output ID, while the actual button gets the ID `id + "_btn"` to
#'   avoid input/output conflicts.
#' @param url A character string specifying the URL to redirect to.
#' @param button A logical value indicating whether to create a button (`TRUE`)
#'   or a text element (`FALSE`) for the redirect. Default is `TRUE`.
#' @param label A character string for the button or text label. Defaults to
#'   `NULL`, in which case the words `"Click here"` will be used.
#' @param delay An optional numeric value specifying the delay in seconds before
#'   automatic redirection. If `NULL` (default), no automatic redirection
#'   occurs.
#' @param newtab A logical value indicating whether to open the URL in a new
#'   tab (`TRUE`) or in the current tab (`FALSE`). Default is `FALSE`.
#'
#' @return In a reactive context, creates an output with the specified ID that
#' can be displayed using `sd_output()`. The actual button element gets the
#' ID `id + "_btn"` to prevent input/output conflicts. In a non-reactive
#' context, returns the redirect element directly.
#'
#' @examples
#' if (interactive()) {
#'   library(surveydown)
#'
#'   # Use sd_redirect() to create redirect in R chunks of survey.qmd:
#'   # sd_redirect(
#'   #   id     = "redirect",
#'   #   url    = "https://www.google.com",
#'   #   label  = "Redirect to Google",
#'   #   button = TRUE,
#'   #   newtab = TRUE
#'   # )
#'
#'   # sd_redirect() also supports reactive redirections.
#'   # Find a working directory and start from a template:
#'   sd_create_survey(template = "external_redirect")
#'   # This creates survey.qmd and app.R - launch the survey using app.R
#' }
#' @export
sd_redirect <- function(
  id,
  url,
  button = TRUE,
  label = "Click here",
  delay = NULL,
  newtab = FALSE
) {
  # Get messages
  messages <- get_messages()$messages

  # If no label provided, use default
  if (is.null(label)) {
    label <- messages[['click']]
  }

  if (!is.null(shiny::getDefaultReactiveDomain())) {
    # In a reactive context, directly add to output with renderUI
    shiny::isolate({
      output <- shiny::getDefaultReactiveDomain()$output
      output[[id]] <- shiny::renderUI({
        # Use a different ID for the actual input element to avoid conflicts
        button_id <- paste0(id, "_btn")
        create_redirect_element(button_id, url, button, label, delay, newtab)
      })
    })
  } else {
    # If not in a reactive context, just return the element
    return(create_redirect_element(id, url, button, label, delay, newtab))
  }
}

# Function to create the redirect element
create_redirect_element <- function(
  id,
  url,
  button,
  label,
  delay,
  newtab = FALSE
) {
  # Validate URL
  if (!grepl("^https?://", url)) {
    url <- paste0("https://", url)
  }

  # Create JavaScript for redirection
  redirect_js <- if (newtab) {
    paste0("window.open('", url, "', '_blank');")
  } else {
    paste0("window.location.href = '", url, "';")
  }

  # Create button or text element
  if (button) {
    element <- shiny::actionButton(
      inputId = id,
      label = label,
      onclick = redirect_js
    )
  } else {
    element <- shiny::span(label)
  }

  # Get messages
  messages <- get_messages()$messages
  text_redirect <- messages[["redirect"]]
  text_seconds <- messages[["seconds"]]
  text_newtab <- messages[["new-tab"]]
  text_error <- messages[["redirect-error"]]

  # Add automatic redirection if delay is specified
  if (!is.null(delay) && is.numeric(delay) && delay > 0) {
    countdown_id <- paste0("countdown_", id)
    element <- shiny::tagList(
      shiny::div(
        class = "sd-wrapper",
        shiny::div(
          id = id,
          class = "sd-container",
          element,
          shiny::p(
            style = "margin: 0.5rem 0 0 0;",
            text_redirect,
            " ",
            shiny::tags$strong(id = countdown_id, delay),
            " ",
            text_seconds,
            ".",
            if (newtab) {
              glue::glue(" ({text_newtab})")
            } else {
              NULL
            }
          )
        )
      ),
      shiny::tags$script(htmltools::HTML(sprintf(
        "startCountdown(%d, function() { %s }, '%s', '%s');",
        delay,
        redirect_js,
        countdown_id,
        id
      )))
    )
  } else if (!button) {
    # If no delay and no button, inform the user that no action is possible
    element <- shiny::div(
      class = "sd-wrapper",
      shiny::div(
        class = "sd-container",
        element,
        shiny::p(style = "margin: 0.5rem 0 0 0;", text_error)
      )
    )
  } else {
    # If it's a button without delay, just wrap it in the styled container
    element <- shiny::div(
      class = "sd-wrapper",
      shiny::div(
        class = "sd-container",
        element
      )
    )
  }

  return(element)
}

#' Get URL Parameters in a 'shiny' Application
#'
#' This function retrieves URL parameters from the current 'shiny' session.
#' It must be called from within a 'shiny' reactive context.
#'
#' @param ... Optional. Names of specific URL parameters to retrieve.
#'   If none are specified, all URL parameters are returned.
#'
#' @return A reactive expression that returns a list of URL parameters.
#'
#' @examples
#' if (interactive()) {
#'   library(surveydown)
#'
#'   # Use sd_get_url_pars() to parse URL parameters:
#'   # server <- function(input, output, session) {
#'   #   # Get all URL parameters
#'   #   all_params <- sd_get_url_pars()
#'   #
#'   #   # Get specific parameters
#'   #   user_id <- sd_get_url_pars("user_id")
#'   #
#'   #   # Use in reactive expressions
#'   #   url_redirect <- reactive({
#'   #     params <- sd_get_url_pars()
#'   #     paste0("https://example.com?id=", params["id"])
#'   #   })
#'   #   sd_server()
#'   # }
#'
#'   # Find a working directory and start from a template:
#'   sd_create_survey(template = "external_redirect")
#'   # This creates survey.qmd and app.R - launch the survey using app.R
#' }
#'
#' @export
sd_get_url_pars <- function(...) {
  shiny::reactive({
    session <- shiny::getDefaultReactiveDomain()

    if (is.null(session)) {
      stop(
        "sd_get_url_pars() must be called from within a Shiny reactive context"
      )
    }

    full_url <- session$clientData$url_search
    parsed_query <- shiny::parseQueryString(full_url)

    requested_params <- list(...)

    if (length(requested_params) == 0) {
      return(parsed_query)
    }

    requested_params <- unlist(requested_params)
    filtered_query <- parsed_query[requested_params]
    filtered_query[!sapply(filtered_query, is.null)]
  })()
  # Extra parentheses is added so that the reactive expression is evaluated
  # when the function is called
}

#' Create a placeholder for a reactive survey question
#'
#' This function is depreciated - use `sd_output()` instead.
#'
#' @param id A unique identifier for the question.
#' @return A 'shiny' UI element that serves as a placeholder for the reactive
#' question.
#'
#' @export
sd_display_question <- function(id) {
  # v0.2.1
  .Deprecated("sd_output")
}

#' Display the value of a survey question
#'
#' This function is depreciated - use `sd_output()` instead.
#' @param id The ID of the question to display
#' @param display_type The type of display. Can be `"inline"` (default),
#'   `"text"`, `"verbatim"`, or `"ui"`.
#' @param wrapper A function to wrap the output
#' @param ... Additional arguments passed to the wrapper function
#'
#' @return A 'shiny' UI element displaying the question's value
#'
#' @export
sd_display_value <- function(id, display_type = "inline", wrapper = NULL, ...) {
  # v0.2.1
  .Deprecated("sd_output")
}

#' Output Function for Displaying reactive objects and values
#'
#' @param id Character string. A unique identifier for the output element.
#' @param type Character string. Specifies the type of output corresponding
#'   with the question `id`. Can be `"question"`, `"value"`, `"label_option"`,
#'    `"label_question"`, or `NULL.` If `"question"`, it will display a
#'    question defined in the server. If `"value"`, it will display the value
#'    of question `id` selected by the respondent. If `"label_option"`, it will
#'    display the label of the option for question `id` selected by the
#'    respondent. If `"label_question"`, it will display the `label` argument
#'    value for question `id`. Finally, if `NULL`, the function behaves like
#'    `shiny::uiOutput()`.
#' @param width Character string. The width of the UI element. Defaults to
#'   `"100%"`.
#' @param display Character string. Specifies the display type for `"value"`
#'    outputs. Can be `"text"`, `"verbatim"`, or `"ui"`. Only used when
#'   `type = "value"`.
#' @param inline Logical. Whether to render the output inline. Defaults to
#'   `TRUE`.
#' @param wrapper Function. A function to wrap the output. Only used when
#'   `type = "value"`.
#' @param ... Additional arguments passed to the underlying 'shiny' functions
#'   or the wrapper function.
#'
#' @return A 'shiny' UI element, the type of which depends on the input
#' parameters.
#'
#' @details
#' The function behaves differently based on the `type` parameter:
#' - If `type` is `NULL`, it acts like `shiny::uiOutput()`.
#' - If `type` is `"question"`, it creates a placeholder for a reactive survey question.
#' - If `type` is `"value"`, it creates an output to display the value of a survey question,
#'   with the display style determined by the `display` parameter.
#'
#' @examples
#' if (interactive()) {
#'   library(surveydown)
#'
#'   # Use sd_output() to display reactive questions or values:
#'   # First, define something in server of app.R:
#'   # server <- function(input, output, session) {
#'   #   completion_code <- sd_completion_code(10)
#'   #   sd_store_value(completion_code)
#'   #   sd_server()
#'   # }
#'
#'   # Then, display in R chunks of survey.qmd:
#'   # Your code is: `r sd_output("completion_code", type = 'value')`
#'
#'   # Find a working directory and start from a template:
#'   sd_create_survey(template = "reactive_questions")
#'   # This creates survey.qmd and app.R - launch the survey using app.R
#' }
#'
#' @export
sd_output <- function(
  id,
  type = NULL,
  width = "100%",
  display = "text",
  inline = TRUE,
  wrapper = NULL,
  ...
) {
  # Use localStorage for reactive output restoration (simpler approach)
  js_localStorage_restore <- sprintf(
    "
    $(document).ready(function() {
      var id = '%s', key = 'surveydown_reactive_' + id;

      function save() {
        var content = $('#' + id).html();
        if (content && content.trim()) {
          try {
            localStorage.setItem(key, content);
          } catch(e) {
            console.warn('Could not save to localStorage:', e);
          }
        }
      }

      function restore() {
        try {
          var saved = localStorage.getItem(key);
          var el = $('#' + id);
          if (saved && el.length && !el.html().trim()) {
            el.html(saved);
          }
        } catch(e) {
          console.warn('Could not restore from localStorage:', e);
        }
      }

      setTimeout(restore, 100);
      new MutationObserver(function() { setTimeout(save, 200); })
        .observe(document.getElementById(id) || document.body, {childList: true, subtree: true});
      $(window).on('beforeunload', save);
    });
    ",
    id
  )

  if (is.null(type)) {
    output_element <- shiny::uiOutput(id, inline = inline, ...)
    return(shiny::tagList(
      output_element,
      shiny::tags$script(htmltools::HTML(js_localStorage_restore))
    ))
  }

  if (type == "question") {
    type_id <- paste0(id, "_", type)
    return(shiny::tagList(
      make_question_container(id, shiny::uiOutput(type_id), width),
      shiny::tags$script(htmltools::HTML(js_localStorage_restore))
    ))
  }

  if (type %in% c("value", "label_option", "label_question")) {
    type_id <- paste0(id, "_", type)

    if (!display %in% c("text", "verbatim", "ui")) {
      stop("Invalid display type. Choose 'text', 'verbatim', or 'ui'.")
    }

    output <- switch(
      display,
      "text" = shiny::textOutput(type_id, inline = inline),
      "verbatim" = shiny::verbatimTextOutput(type_id, inline = inline),
      "ui" = shiny::uiOutput(type_id, inline = inline),
      # Default to textOutput if display is not specified
      shiny::textOutput(type_id, inline = inline)
    )

    if (!is.null(wrapper)) {
      output <- wrapper(output, ...)
    }

    return(output)
  }

  stop("Invalid type. Choose 'question' or 'value'.")
}

#' Depreciated Survey Dashboard
#'
#' This dashboard was depreciated in version v0.13.0. Now the sdstudio package
#' fully includes the functionality that was previously included in this function.
#' @param gssencmode Character string. The GSS encryption mode for the database
#'   connection. Defaults to `"auto"`. Options are:
#'   - `"auto"`: Tries `"prefer"` first, then falls back to `"disable"` if GSSAPI negotiation fails
#'   - `"prefer"`: Uses GSSAPI encryption if available, plain connection otherwise
#'   - `"disable"`: Disables GSSAPI encryption entirely
#'   Set to `"disable"` if you're having connection issues on a secure connection like a VPN.
#'
#' @export
sd_dashboard <- function(gssencmode = "auto") {
  # v0.13.0
  .Deprecated(
    "This function was depreciated in v0.13.0; use the sdstudio package instead"
  )
}
