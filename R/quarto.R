# Thin wrappers around the Quarto command-line tool.
#
# surveydown only needs Quarto at *build* time, in build_survey(): to read
# survey.qmd's YAML (`quarto inspect`) and to render it to HTML
# (`quarto render`). Both results are saved in '_survey/', and a deployed app
# runs entirely from that folder: a server never builds (see sd_ui()).
# Calling the CLI directly (instead of through the 'quarto' R package) keeps
# Quarto out of the package's Imports, so installing surveydown on a server
# never pulls Quarto in.

# Locate the Quarto executable. Returns the path, or "" if none is found.
find_quarto <- function() {
  # Explicit override, same variable the 'quarto' R package honours
  env_path <- Sys.getenv("QUARTO_PATH", unset = "")
  if (nzchar(env_path) && file.exists(env_path)) {
    return(normalizePath(env_path))
  }

  on_path <- unname(Sys.which("quarto"))
  if (nzchar(on_path)) {
    return(on_path)
  }

  # Quarto bundled with RStudio / Positron, or a standard install that is
  # not on the PATH (common for GUI-launched R sessions on macOS)
  exe <- if (.Platform$OS.type == "windows") "quarto.exe" else "quarto"
  candidates <- character(0)
  rstudio_pandoc <- Sys.getenv("RSTUDIO_PANDOC", unset = "")
  if (nzchar(rstudio_pandoc)) {
    candidates <- c(
      candidates,
      file.path(dirname(rstudio_pandoc), "quarto", "bin", exe),
      file.path(rstudio_pandoc, "..", "..", "quarto", "bin", exe)
    )
  }
  if (Sys.info()[["sysname"]] == "Darwin") {
    candidates <- c(
      candidates,
      "/Applications/quarto/bin/quarto",
      "/Applications/RStudio.app/Contents/Resources/app/quarto/bin/quarto",
      "/Applications/Positron.app/Contents/Resources/app/quarto/bin/quarto"
    )
  } else if (.Platform$OS.type == "windows") {
    candidates <- c(
      candidates,
      file.path(Sys.getenv("LOCALAPPDATA"), "Programs", "Quarto", "bin", exe),
      file.path(Sys.getenv("ProgramFiles"), "Quarto", "bin", exe),
      file.path(Sys.getenv("ProgramFiles"), "RStudio", "resources", "app", "quarto", "bin", exe)
    )
  } else {
    candidates <- c(
      candidates,
      "/opt/quarto/bin/quarto",
      "/usr/lib/rstudio/resources/app/quarto/bin/quarto",
      "/usr/lib/rstudio-server/bin/quarto/bin/quarto"
    )
  }

  for (path in candidates) {
    if (file.exists(path)) {
      return(normalizePath(path))
    }
  }
  ""
}

quarto_available <- function() {
  nzchar(find_quarto())
}

# Stop because the survey has to be built, but Quarto isn't installed
stop_no_quarto <- function(reason = NULL) {
  cli::cli_abort(c(
    "Quarto is needed to build this survey, but it couldn't be found.",
    if (!is.null(reason)) c("x" = "{reason}"),
    "i" = "Install it from {.url https://quarto.org/docs/get-started/}, or set
           the {.envvar QUARTO_PATH} environment variable to its location.",
    "i" = "If this is a server, Quarto isn't needed here. Build the survey on
           your own computer (run app.R once), then deploy the '_survey' folder
           with the other files."
  ))
}

# Whether sd_ui() found no build it could run the survey from. sd_server()
# then does nothing, so the page explaining why stays up.
not_built <- new.env(parent = emptyenv())
not_built$active <- FALSE

# What to say when a server has no build it can run the survey from: a
# heading, the reason, and how to fix it
not_built_text <- function(reason) {
  list(
    heading = "This survey has to be built before it is deployed.",
    reason = reason,
    fixes = c(
      "Surveys aren't built on a server. Run the survey on your own computer
       (run app.R once), then deploy the '_survey' folder with the other
       files.",
      "If you deploy from a git repository, check that '_survey' isn't listed
       in '.gitignore'.",
      "If this isn't a server but a script, a CI service or an AI agent, call
       surveydown::sd_build() first."
    )
  )
}

# A server has no build it can run the survey from. Stopping the app would
# leave the host's generic error page, which doesn't say why, so this writes
# the reason to the log and returns a page that shows it.
not_built_page <- function(reason) {
  text <- not_built_text(reason)
  fixes <- gsub("\\s+", " ", text$fixes)
  message(paste(
    c(
      text$heading,
      paste(cli::symbol$cross, text$reason),
      paste(cli::symbol$info, fixes)
    ),
    collapse = "\n"
  ))
  not_built$active <- TRUE

  shiny::tagList(
    shiny::tags$head(
      shiny::tags$title("Survey not built"),
      shiny::tags$style(htmltools::HTML(
        "body { font-family: system-ui, sans-serif; line-height: 1.5;
                max-width: 40rem; margin: 3rem auto; padding: 0 1rem; }
         h1 { font-size: 1.5rem; }"
      ))
    ),
    shiny::tags$h1(text$heading),
    shiny::tags$p(text$reason),
    shiny::tags$ul(lapply(fixes, shiny::tags$li))
  )
}

# Run the Quarto CLI. Returns stdout as a character vector when
# `capture = TRUE`, otherwise streams output to the console.
run_quarto <- function(args, capture = FALSE) {
  quarto <- find_quarto()
  if (!nzchar(quarto)) {
    stop_no_quarto()
  }

  # Make Quarto knit with this R session's R, so the survey's R chunks see
  # the same library (and the same surveydown) as the calling session
  old_env <- Sys.getenv("QUARTO_R", unset = NA)
  Sys.setenv(QUARTO_R = R.home("bin"))
  on.exit(
    if (is.na(old_env)) Sys.unsetenv("QUARTO_R") else Sys.setenv(QUARTO_R = old_env),
    add = TRUE
  )

  stderr_file <- tempfile("quarto-stderr-")
  on.exit(unlink(stderr_file), add = TRUE)

  output <- suppressWarnings(system2(
    quarto,
    args = shQuote(args),
    stdout = if (capture) TRUE else "",
    stderr = if (capture) stderr_file else ""
  ))

  status <- if (capture) attr(output, "status") else output
  if (!is.null(status) && !identical(as.integer(status), 0L)) {
    details <- if (capture && file.exists(stderr_file)) {
      readLines(stderr_file, warn = FALSE)
    } else {
      character(0)
    }
    stop(
      sprintf("`quarto %s` failed (exit status %s).", args[1], status),
      if (length(details)) paste0("\n", paste(utils::tail(details, 20), collapse = "\n")),
      call. = FALSE
    )
  }

  if (capture) output else invisible(NULL)
}

# Equivalent of quarto::quarto_inspect(): the parsed JSON from
# `quarto inspect`. Parsed with jsonlite's default simplification, which is
# what the 'quarto' R package does, so the metadata has the same shape as
# before (see get_shuffled() for one consequence of that).
quarto_inspect <- function(input = "survey.qmd") {
  json <- run_quarto(c("inspect", path.expand(input)), capture = TRUE)
  jsonlite::fromJSON(paste(json, collapse = "\n"))
}

# Equivalent of quarto::quarto_render() for the arguments surveydown uses.
# `metadata` is written to a temporary YAML file and passed with
# --metadata-file; `pandoc_args` are passed through to Pandoc.
quarto_render <- function(input, metadata = NULL, pandoc_args = NULL, quiet = FALSE) {
  args <- c("render", input)

  if (length(metadata) > 0) {
    metadata_file <- tempfile("sd-metadata-", fileext = ".yml")
    on.exit(unlink(metadata_file), add = TRUE)
    write_quarto_yaml(metadata, metadata_file)
    args <- c(args, "--metadata-file", metadata_file)
  }
  if (quiet) {
    args <- c(args, "--quiet")
  }
  args <- c(args, pandoc_args)

  run_quarto(args)
}

# yaml::write_yaml() writes TRUE/FALSE as yes/no (YAML 1.1), which Quarto
# (YAML 1.2) reads as strings. Write true/false instead.
write_quarto_yaml <- function(x, file) {
  handlers <- list(logical = function(x) {
    value <- ifelse(x, "true", "false")
    structure(value, class = "verbatim")
  })
  yaml::write_yaml(x, file, handlers = handlers)
}
