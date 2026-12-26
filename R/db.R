# Parse a PostgreSQL connection URL into components.
# Returns a list with host, port, dbname, user, and password.
# If the password is a placeholder (e.g. [YOUR-PASSWORD]), returns NULL for password.
parse_db_url <- function(url) {
    # Expected format: postgresql://user:password@host:port/dbname
    pattern <- "^postgres(?:ql)?://([^:]+):(.+)@([^:]+):(\\d+)/(.+)$"
    if (!grepl(pattern, url)) {
        cli::cli_abort(c(
            "Invalid database URL format.",
            "i" = "Expected: {.val postgresql://user:password@host:port/dbname}"
        ))
    }
    matches <- regmatches(url, regexec(pattern, url))[[1]]
    pw <- matches[3]
    # Return NULL for placeholder passwords (e.g. [YOUR-PASSWORD])
    if (grepl("^\\[.*\\]$", pw)) {
        pw <- NULL
    }
    list(
        user = matches[2],
        password = pw,
        host = matches[4],
        port = matches[5],
        dbname = matches[6]
    )
}

#' Configure database settings
#'
#' Set up or modify database configuration settings in a .env file. These settings
#' are used to establish database connections for storing survey responses.
#'
#' @param url Character string. Either a full PostgreSQL connection URL, e.g.
#'   `"postgresql://user:password@host:port/dbname"`, or the location of a
#'   SQLite database file.
#'
#'   For PostgreSQL, surveydown parses the URL to extract `host`, `port`,
#'   `dbname`, `user`, and `password`. If the password portion is a
#'   placeholder (e.g. `[YOUR-PASSWORD]`), you will be prompted to enter it.
#'   Individual parameters override values parsed from the URL.
#'
#'   For SQLite, use `"sqlite://path/to/survey.sqlite"` or a bare path ending
#'   in `.sqlite` or `.sqlite3`. surveydown then writes only `SD_URL` and
#'   `SD_TABLE` to the `.env` file and ignores `host`, `port`, `dbname`,
#'   `user` and `password`. A relative path resolves against the directory
#'   the app runs in. If the database file is inside the project folder,
#'   surveydown also adds it (and the `-wal` and `-shm` files SQLite keeps
#'   beside it) to `.gitignore`, so survey responses don't end up in git.
#'   SQLite needs the 'RSQLite' package.
#' @param host Character string. Database host
#' @param dbname Character string. Database name
#' @param port Character string. Database port
#' @param user Character string. Database user
#' @param table Character string. Table name
#' @param password Character string. Database password
#' @param interactive Logical. Whether to use interactive setup. Defaults to TRUE if no parameters provided
#'
#' @return Invisibly returns a list of the current configuration settings
#'
#' @examples
#' if (interactive()) {
#'   # Interactive setup
#'   sd_db_config()
#'
#'   # Quick setup from Supabase connection URL
#'   sd_db_config(url = "postgresql://postgres.ref:password@host:6543/postgres")
#'
#'   # Store responses in a local SQLite file
#'   sd_db_config(url = "sqlite://data/survey.sqlite")
#'
#'   # Update specific settings
#'   sd_db_config(table = "new_table")
#'
#'   # Update multiple settings
#'   sd_db_config(
#'     host = "new_host",
#'     port = "5433",
#'     table = "new_table"
#'   )
#' }
#'
#'
#' @family database functions
#' @seealso
#' * [sd_db_connect()] to connect to the database
#'
#' @export
sd_db_config <- function(
    url = NULL,
    host = NULL,
    dbname = NULL,
    port = NULL,
    user = NULL,
    table = NULL,
    password = NULL,
    interactive = NULL
) {
    path <- getwd()
    env_file <- file.path(path, ".env")

    # Get current values if file exists
    current <- list(
        host = "localhost",
        port = "6543",
        dbname = "postgres",
        user = "username",
        password = "password",
        table = "responses"
    )

    # If .env exists, read current values
    if (file.exists(env_file)) {
        dotenv::load_dot_env(env_file)
        current$host <- Sys.getenv("SD_HOST", current$host)
        current$port <- Sys.getenv("SD_PORT", current$port)
        current$dbname <- Sys.getenv("SD_DBNAME", current$dbname)
        current$user <- Sys.getenv("SD_USER", current$user)
        current$password <- Sys.getenv("SD_PASSWORD", current$password)
        current$table <- Sys.getenv("SD_TABLE", current$table)
    }

    # Add to .gitignore
    gitignore_path <- file.path(path, ".gitignore")
    if (file.exists(gitignore_path)) {
        gitignore_content <- readLines(gitignore_path)
        if (!".env" %in% gitignore_content) {
            cli::cli_alert_info("Adding {.file .env} to {.file {gitignore_path}}")
            write("\n.env", gitignore_path, append = TRUE)
        }
    } else {
        write(".env", gitignore_path)
    }

    is_sqlite <- !is.null(url) &&
        grepl(
            "^sqlite3?://|\\.sqlite3?$",
            url,
            ignore.case = TRUE
        )

    if (is_sqlite && is.null(table)) {
        table <- current$table
    }

    if (is_sqlite) {
        # Keep the responses (and the -wal and -shm files beside them) out of
        # git, unless the database lives outside the project folder
        db_path <- sub("^sqlite3?://", "", url, ignore.case = TRUE)
        db_path <- sub("^\\./", "", db_path)
        if (fs::is_absolute_path(db_path)) {
            db_path <- fs::path_rel(db_path, path)
        }
        if (!startsWith(db_path, "..")) {
            db_entry <- paste0(db_path, "*")
            gitignore_content <- readLines(gitignore_path, warn = FALSE)
            if (!db_entry %in% gitignore_content) {
                cli::cli_alert_info(
                    "Adding {.file {db_entry}} to {.file {gitignore_path}}"
                )
                writeLines(c(gitignore_content, db_entry), gitignore_path)
            }
        }

        writeLines(
            c(
                "# Database connection settings for surveydown",
                sprintf("SD_URL=%s", url),
                sprintf("SD_TABLE=%s", table)
            ),
            env_file
        )
        Sys.setenv(SD_URL = url, SD_TABLE = table)

        cli::cli_alert_success("Database configuration updated")
        cli::cli_h2("Current database configuration:")
        cli::cli_text("SD_URL={url}")
        cli::cli_text("SD_TABLE={table}")

        return(invisible(list(url = url, table = table)))
    }

    # Parse URL if provided
    if (!is.null(url)) {
        parsed <- parse_db_url(url)
        if (is.null(host)) host <- parsed$host
        if (is.null(port)) port <- parsed$port
        if (is.null(dbname)) dbname <- parsed$dbname
        if (is.null(user)) user <- parsed$user
        if (is.null(password) && !is.null(parsed$password)) {
            password <- parsed$password
        }
        # Prompt for password if not resolved
        if (is.null(password)) {
            if (!base::interactive()) {
                cli::cli_abort("Password is required but session is not interactive.")
            }
            password <- readline("Enter database password: ")
        }
        # Prompt for table name if not provided
        if (is.null(table)) {
            if (base::interactive()) {
                input <- readline(sprintf(
                    "Table name [%s]: ", current$table
                ))
                table <- if (input == "") current$table else input
            } else {
                table <- current$table
            }
        }
    }

    # If no parameters provided and interactive not set, default to interactive
    if (
        is.null(interactive) &&
            is.null(url) &&
            all(sapply(
                list(host, dbname, port, user, table, password),
                is.null
            ))
    ) {
        interactive <- TRUE
    } else if (is.null(interactive)) {
        interactive <- FALSE
    }

    if (interactive) {
        # Interactive setup
        cli::cli_h1("Database Configuration Setup")
        cli::cli_text("Press Enter to keep current value shown in brackets\n")

        # Get host
        input <- readline(sprintf("Host [%s]: ", current$host))
        host <- if (input == "") current$host else input

        # Get port
        input <- readline(sprintf("Port [%s]: ", current$port))
        port <- if (input == "") current$port else input

        # Get dbname
        input <- readline(sprintf("Database name [%s]: ", current$dbname))
        dbname <- if (input == "") current$dbname else input

        # Get user
        input <- readline(sprintf("User [%s]: ", current$user))
        user <- if (input == "") current$user else input

        # Get password
        input <- readline(sprintf(
            "Password [%s]: ",
            if (current$password == "") "" else "****"
        ))
        password <- if (input == "") current$password else input

        # Get table
        input <- readline(sprintf("Table name [%s]: ", current$table))
        table <- if (input == "") current$table else input
    } else {
        # For non-interactive mode, use current values if not provided
        host <- if (!is.null(host)) host else current$host
        port <- if (!is.null(port)) port else current$port
        dbname <- if (!is.null(dbname)) dbname else current$dbname
        user <- if (!is.null(user)) user else current$user
        password <- if (!is.null(password)) password else current$password
        table <- if (!is.null(table)) table else current$table
    }

    # Create template content using direct variables
    template <- paste(
        "# Database connection settings for surveydown",
        sprintf("SD_HOST=%s", host),
        sprintf("SD_PORT=%s", port),
        sprintf("SD_DBNAME=%s", dbname),
        sprintf("SD_USER=%s", user),
        sprintf("SD_TABLE=%s", table),
        sprintf("SD_PASSWORD=%s", password),
        sep = "\n"
    )

    # Write template to file
    writeLines(template, env_file)
    Sys.unsetenv("SD_URL")

    cli::cli_alert_success("Database configuration updated")

    # Show current config with the new values
    cli::cli_h2("Current database configuration:")
    cli::cli_text("SD_HOST={host}")
    cli::cli_text("SD_PORT={port}")
    cli::cli_text("SD_DBNAME={dbname}")
    cli::cli_text("SD_USER={user}")
    cli::cli_text("SD_TABLE={table}")
    cli::cli_text("SD_PASSWORD={if(password == '') '' else '****'}")

    # Return new configuration
    current <- list(
        host = host,
        dbname = dbname,
        port = port,
        user = user,
        password = password,
        table = table
    )
    invisible(current)
}

#' Connect to a database for storing survey responses
#'
#' Establishes a connection pool to a PostgreSQL (e.g. Supabase) or SQLite
#' database using settings from a `.env` file. The survey operating mode
#' (`"database"`, `"preview"`, or `"local"`) is controlled via the `mode` key
#' under `survey-settings` in `survey.qmd`, not by this function.
#'
#' If the `SD_URL` environment variable points to a SQLite database (see the
#' `url` argument of [sd_db_config()]), the database file and its folder are
#' created if they don't yet exist. The database runs in write-ahead logging
#' (WAL) mode, so answers can be read while another answer is being written.
#' Writes still happen one at a time: a write that arrives while another is
#' in progress waits up to 10 seconds (`busy_timeout`) for its turn instead
#' of failing. That is plenty for survey traffic.
#'
#' In WAL mode, SQLite keeps recent writes in `-wal` and `-shm` files beside
#' the database file. When the last connection closes, SQLite moves them back
#' into the database file. So to copy the data off a server, stop the app
#' first, or copy all three files together; copying only the database file
#' from a running app can miss recent responses.
#'
#' @param env_file Character string. Path to the env file. Defaults to `".env"`.
#' @param ignore Logical. Deprecated. Use `mode: preview` in `survey.qmd` YAML
#'   instead. If `TRUE`, returns `NULL` with a deprecation warning. Defaults to
#'   `NULL`.
#' @param gssencmode Character string. The GSS encryption mode for the database
#'   connection. Defaults to `"auto"`. Options are:
#'   - `"auto"`: Tries `"prefer"` first, then falls back to `"disable"` if
#'     GSSAPI negotiation fails
#'   - `"prefer"`: Uses GSSAPI encryption if available, plain connection
#'     otherwise
#'   - `"disable"`: Disables GSSAPI encryption entirely
#'   NOTE: If you have verified all connection details are correct but still
#'   cannot access the database, try setting this to `"disable"`.
#'
#' @return A list containing:
#'   - `db`: The database connection pool
#'   - `table`: The database table name
#'
#'   Returns `NULL` if the database connection fails or `ignore = TRUE`.
#'
#' @examples
#' if (interactive()) {
#'   db <- sd_db_connect()
#'
#'   # Close connection when done
#'   if (!is.null(db$db)) {
#'     pool::poolClose(db$db)
#'   }
#' }
#'
#' @export
sd_db_connect <- function(
    env_file = ".env",
    ignore = NULL,
    gssencmode = "auto"
) {
    # Handle deprecated ignore argument
    if (!is.null(ignore)) {
        warning(
            '`ignore` is deprecated. Use `mode: preview` in your survey.qmd YAML instead.',
            call. = FALSE
        )
        if (isTRUE(ignore)) return(NULL)
    }

    # Load environment variables
    if (file.exists(env_file)) {
        dotenv::load_dot_env(env_file)
    } else {
        cli::cli_alert_info(
            "No .env file found. Will attempt existing environment variables."
        )
    }

    url <- Sys.getenv("SD_URL")
    db_path <- sub("^sqlite3?://", "", url, ignore.case = TRUE)
    table <- Sys.getenv("SD_TABLE")
    is_sqlite <- grepl("^sqlite3?://|\\.sqlite3?$", url, ignore.case = TRUE)

    if (is_sqlite && !requireNamespace("RSQLite", quietly = TRUE)) {
        cli::cli_abort(c(
            "The {.pkg RSQLite} package is required to use a SQLite database.",
            "i" = "Install it with {.code install.packages(\"RSQLite\")}."
        ))
    }

    if (is_sqlite && table == "") {
        table <- "responses"
    }

    if (is_sqlite) {
        fs::dir_create(dirname(db_path))
        pool <- pool::dbPool(
            RSQLite::SQLite(),
            dbname = db_path,
            onCreate = function(conn) {
                DBI::dbGetQuery(conn, "PRAGMA journal_mode=WAL;")
                DBI::dbGetQuery(conn, "PRAGMA busy_timeout=10000;")
            }
        )
        cli::cli_alert_success(
            "Connected to {.file {db_path}}."
        )
        return(list(db = pool, table = table))
    }

    # Try to get all required parameters
    params <- list(
        host = Sys.getenv("SD_HOST"),
        port = Sys.getenv("SD_PORT"),
        dbname = Sys.getenv("SD_DBNAME"),
        user = Sys.getenv("SD_USER"),
        password = Sys.getenv("SD_PASSWORD"),
        table = Sys.getenv("SD_TABLE")
    )

    # Quit if database parameters are unavailable
    if (all(params == "")) {
        cli::cli_alert_warning(
            "No .env file found and no environment variables set."
        )
        cli::cli_alert_info("Run the following to configure your database:")
        cli::cli_code("surveydown::sd_db_config()")
        return(NULL)
    }

    # Check for missing required parameters
    missing <- names(params)[!nchar(unlist(params))]
    if (length(missing) > 0) {
        cli::cli_alert_warning("Missing required database configuration:")
        cli::cli_bullets(paste0("* ", missing))
        return(NULL)
    }

    # First attempt with the specified gssencmode
    tryCatch(
        {
            pool <- try_db_connection(params, gssencmode)
            cli::cli_alert_success(
                "Successfully connected to the database."
            )
            return(list(db = pool, table = params$table))
        },
        error = function(e) {
            # Try fallback if we're in "auto" mode
            if (gssencmode == "auto") {
                message(
                    "Initial connection failed, retrying with gssencmode='disable'..."
                )

                tryCatch(
                    {
                        pool <- try_db_connection(params, "disable")
                        cli::cli_alert_success(
                            "Successfully connected to the database with gssencmode='disable'."
                        )
                        return(list(db = pool, table = params$table))
                    },
                    error = function(e2) {
                        # Both attempts failed
                        cli::cli_alert_warning(
                            "Failed to connect to the database with both gssencmode='prefer' and 'disable':"
                        )
                        cli::cli_text(conditionMessage(e2))
                        cli::cli_text("")
                        return(NULL)
                    }
                )
            } else {
                # Not a GSSAPI error or not in auto mode, just fail normally
                cli::cli_alert_warning("Failed to connect to the database:")
                cli::cli_text(conditionMessage(e))
                cli::cli_text("")
                return(NULL)
            }
        }
    )
}

#' Fetch data from a database table with automatic reactivity detection
#'
#' This function retrieves all data from a specified table in a database.
#' It automatically detects whether it's being used in a reactive context
#' (e.g., within a 'shiny' application) and behaves accordingly. In a reactive
#' context, it returns a reactive expression that automatically refreshes
#' the data at specified intervals.
#'
#' @param db A list containing database connection details created using
#'  `sd_db_config()`. Must have elements:
#'   \itemize{
#'     \item `db`: A `DBI` database connection object
#'     \item `table`: A string specifying the name of the table to query
#'   }
#' @param table Character string. Database table name to obtain data from,
#' overrides the table provided in the `db` argument. Defaults to `NULL`.
#' @param refresh_interval Numeric. The time interval (in seconds) between data
#'  refreshes when in a reactive context. Default is `NULL`, meaning the data
#'  will not refresh.
#'
#' @return In a non-reactive context, returns a data frame containing all rows
#' and columns from the specified table. In a reactive context, returns a
#' reactive expression that, when called, returns the most recent data from
#' the specified database table.
#'
#' @examples
#' # Non-reactive context example
#' \dontrun{
#'   library(surveydown)
#'
#'   # Assuming you have a database connection called db created using
#'   # sd_database(), you can fetch data with:
#'
#'   data <- sd_get_data(db)
#'   head(data)
#'
#'   # Reactive context example (inside a surveydown app)
#'
#'   server <- function(input, output, session) {
#'     data <- sd_get_data(db, refresh_interval = 10)
#'
#'     output$data_table <- renderTable({
#'       data()  # Note the parentheses to retrieve the reactive value
#'     })
#'   }
#' }
#' @export
sd_get_data <- function(db, table = NULL, refresh_interval = NULL) {
    if (is.null(db) || is.null(db$db)) {
        warning("Database is not connected")
        return(NULL)
    }

    if (is.null(table)) {
        table <- db$table
    }

    fetch_data <- function() {
        # Check if table exists first
        table_exists <- pool::poolWithTransaction(db$db, function(conn) {
            DBI::dbExistsTable(conn, table)
        })

        if (!table_exists) {
            return(NULL)
        }

        # Only try to read if table exists
        pool::poolWithTransaction(db$db, function(conn) {
            DBI::dbReadTable(conn, table)
        })
    }

    if (!is.null(refresh_interval)) {
        if (is.null(shiny::getDefaultReactiveDomain())) {
            stop(
                'If refresh_interval is set to a positive number, sd_get_data() must be called within a reactive context for the data to continously update in the server.'
            )
        }
        if (!is.numeric(refresh_interval)) {
            stop('refresh_interval must be a positive number')
        }
        if (refresh_interval < 0) {
            stop('refresh_interval must be a positive number')
        }
        return(shiny::reactive({
            shiny::invalidateLater(refresh_interval * 1000)
            fetch_data()
        }))
    } else {
        # If not in a reactive context, just return the data once
        return(fetch_data())
    }
}

# Helper function to convert value to numeric if it looks like a number
# Handles both single values and vectors
try_numeric <- function(x) {
    if (is.null(x) || length(x) == 0) {
        return(x)
    }
    # Handle vectors element-wise
    result <- sapply(
        x,
        function(val) {
            if (is.na(val) || identical(val, "")) {
                return(val)
            }
            # Try to convert to numeric
            numeric_val <- suppressWarnings(as.numeric(val))
            if (!is.na(numeric_val)) {
                return(numeric_val)
            }
            return(val)
        },
        USE.NAMES = FALSE
    )
    return(result)
}

# Helper function to split pipe-separated string into vector
# Used for mc_multiple and mc_multiple_buttons question types
split_multi <- function(x) {
    if (is.null(x) || length(x) == 0) {
        return(x)
    }
    # Only split if it's a single string containing "|"
    if (length(x) == 1 && is.character(x) && grepl("|", x, fixed = TRUE)) {
        return(strsplit(x, "|", fixed = TRUE)[[1]])
    }
    return(x)
}

#' Access question values from survey responses
#'
#' This function provides a functional interface to access question values from
#' the `all_data` reactive values list. It is equivalent to using `all_data$question_id`
#' but allows programmatic access using a string variable or unquoted name.
#' Multiple question IDs can be provided to retrieve multiple values at once.
#'
#' @param ... One or more question IDs to retrieve. Each can be provided as an
#'   unquoted name (e.g., `age`) or a quoted string (e.g., `"age"`).
#' @param as_numeric Logical or NULL. Controls numeric type conversion:
#'
#' | Value | Behavior |
#' |-------|----------|
#' | `NULL` (default) | Auto-detect: checks if value looks numeric, converts if so. Non-numeric values stay as character. |
#' | `TRUE` | Force convert: always calls `as.numeric()`. Non-convertible values become `NA`. |
#' | `FALSE` | Never convert: returns value as-is, no detection. |
#'
#' @param as_vector Logical or NULL. Controls splitting of pipe-separated values:
#'
#' | Value | Behavior |
#' |-------|----------|
#' | `NULL` (default) | Auto-detect: checks if pipe symbol exists, splits if found. |
#' | `TRUE` | Force split: always splits on pipe. |
#' | `FALSE` | Never split: returns value as-is, no detection. |
#'
#' @return If a single question ID is provided, returns the value of that question.
#'   If multiple question IDs are provided, returns an unnamed vector of values.
#'   Returns `NULL` for any question ID that doesn't exist.
#'
#' @examples
#' \dontrun{
#'   library(surveydown)
#'
#'   server <- function(input, output, session) {
#'     # Single value access - all equivalent:
#'     age1 <- all_data$age
#'     age2 <- sd_values(age)        # Unquoted (recommended)
#'     age3 <- sd_values("age")      # Quoted (also works)
#'
#'     # Multiple values at once:
#'     values <- sd_values(age, name, country)
#'     # Returns values with auto-detection (numeric converted, pipes split)
#'
#'     # Default behavior (NULL) auto-detects and converts numeric values:
#'     age <- sd_values(age)
#'     # If age is "25", returns 25 (numeric)
#'     # If age is "hello", returns "hello" (character, not convertible)
#'
#'     # Force numeric conversion (may produce NA):
#'     val <- sd_values(some_field, as_numeric = TRUE)
#'     # "123" becomes 123, "hello" becomes NA
#'
#'     # Never convert to numeric (e.g., ZIP codes with leading zeros):
#'     zip <- sd_values(zip_code, as_numeric = FALSE)
#'     # "01234" stays as "01234", not converted to 1234
#'
#'     # Default behavior (NULL) auto-detects pipe and splits:
#'     fruits <- sd_values(fav_fruits)
#'     # If value is "apple|banana|orange", returns c("apple", "banana", "orange")
#'     # If value is "apple", returns "apple" (no pipe, no split)
#'
#'     # Force split (even if no pipe present):
#'     vals <- sd_values(some_field, as_vector = TRUE)
#'
#'     # Never split (keep as single string):
#'     raw <- sd_values(fav_fruits, as_vector = FALSE)
#'     # "apple|banana|orange" stays as "apple|banana|orange"
#'
#'     # Check number of selections:
#'     if (length(sd_values(fav_fruits)) > 3) {
#'       # User selected more than 3 fruits
#'     }
#'
#'     # Check if specific option was selected:
#'     if ("apple" %in% sd_values(fav_fruits)) {
#'       # User selected apple
#'     }
#'
#'     sd_server(db = db)
#'   }
#' }
#'
#' @export
sd_values <- function(..., as_numeric = NULL, as_vector = NULL) {
    # Capture all arguments (excluding named params)
    args <- substitute(list(...))[-1] # Remove 'list' from the beginning

    # If no arguments, stop
    if (length(args) == 0) {
        stop("At least one question ID must be provided")
    }

    # Validate as_numeric parameter
    if (!is.null(as_numeric) && !is.logical(as_numeric)) {
        stop("as_numeric must be NULL, TRUE, or FALSE")
    }

    # Validate as_vector parameter
    if (!is.null(as_vector) && !is.logical(as_vector)) {
        stop("as_vector must be NULL, TRUE, or FALSE")
    }

    calling_env <- parent.frame()

    # Check if all_data exists in the calling environment or parent environments
    if (!exists("all_data", envir = calling_env, inherits = TRUE)) {
        stop("all_data not found. Make sure sd_server() has been called.")
    }

    all_data <- get("all_data", envir = calling_env, inherits = TRUE)

    # Convert each argument to a string
    question_id_strs <- sapply(args, function(arg) {
        if (is.character(arg)) {
            # Already a string
            arg
        } else {
            # Convert symbol to string
            deparse(arg)
        }
    })

    # Get all values and apply transformations
    values <- lapply(question_id_strs, function(id) {
        val <- all_data[[id]]

        # Handle as_vector: splitting pipe-separated values
        if (isTRUE(as_vector)) {
            # Force split on pipe (no detection)
            if (!is.null(val) && length(val) == 1 && is.character(val)) {
                val <- strsplit(val, "|", fixed = TRUE)[[1]]
            }
        } else if (isFALSE(as_vector)) {
            # Never split, return as-is (no detection)
            # Do nothing, val stays as-is
        } else {
            # as_vector is NULL: auto-detect, split if pipe found
            val <- split_multi(val)
        }

        # Handle as_numeric: type conversion
        if (isTRUE(as_numeric)) {
            # Force convert to numeric (no detection, may produce NA)
            if (is.null(val)) val else as.numeric(val)
        } else if (isFALSE(as_numeric)) {
            # Never convert, return as-is (no detection)
            val
        } else {
            # as_numeric is NULL: auto-detect, convert if looks numeric
            try_numeric(val)
        }
    })

    # If only one question ID was provided
    if (length(question_id_strs) == 1) {
        result <- values[[1]]
        # For single question, return as-is (could be vector if as_vector = TRUE)
        if (length(result) == 1) {
            return(unname(result))
        }
        return(unname(result))
    }

    # For multiple question IDs, flatten to vector
    values <- unlist(values)
    return(unname(values))
}

#' Access question values from survey responses (alias)
#'
#' This is an alias for [sd_values()].
#'
#' This function provides a functional interface to access question values from
#' the `all_data` reactive values list. It is equivalent to using `all_data$question_id`
#' but allows programmatic access using a string variable or unquoted name.
#' Multiple question IDs can be provided to retrieve multiple values at once.
#'
#' @param ... One or more question IDs to retrieve. Each can be provided as an
#'   unquoted name (e.g., `age`) or a quoted string (e.g., `"age"`).
#' @param as_numeric Logical or NULL. Controls numeric type conversion:
#'
#' | Value | Behavior |
#' |-------|----------|
#' | `NULL` (default) | Auto-detect: checks if value looks numeric, converts if so. Non-numeric values stay as character. |
#' | `TRUE` | Force convert: always calls `as.numeric()`. Non-convertible values become `NA`. |
#' | `FALSE` | Never convert: returns value as-is, no detection. |
#'
#' @param as_vector Logical or NULL. Controls splitting of pipe-separated values:
#'
#' | Value | Behavior |
#' |-------|----------|
#' | `NULL` (default) | Auto-detect: checks if pipe symbol exists, splits if found. |
#' | `TRUE` | Force split: always splits on pipe. |
#' | `FALSE` | Never split: returns value as-is, no detection. |
#'
#' @return If a single question ID is provided, returns the value of that question.
#'   If multiple question IDs are provided, returns an unnamed vector of values.
#'   Returns `NULL` for any question ID that doesn't exist.
#'
#' @examples
#' \dontrun{
#'   library(surveydown)
#'
#'   server <- function(input, output, session) {
#'     # Single value access - all equivalent:
#'     age1 <- all_data$age
#'     age2 <- sd_value(age)        # Unquoted (recommended)
#'     age3 <- sd_value("age")      # Quoted (also works)
#'
#'     # Multiple values at once:
#'     values <- sd_value(age, name, country)
#'     # Returns values with auto-detection (numeric converted, pipes split)
#'
#'     # Default behavior (NULL) auto-detects and converts numeric values:
#'     age <- sd_value(age)
#'     # If age is "25", returns 25 (numeric)
#'     # If age is "hello", returns "hello" (character, not convertible)
#'
#'     # Force numeric conversion (may produce NA):
#'     val <- sd_value(some_field, as_numeric = TRUE)
#'     # "123" becomes 123, "hello" becomes NA
#'
#'     # Never convert to numeric (e.g., ZIP codes with leading zeros):
#'     zip <- sd_value(zip_code, as_numeric = FALSE)
#'     # "01234" stays as "01234", not converted to 1234
#'
#'     # Default behavior (NULL) auto-detects pipe and splits:
#'     fruits <- sd_value(fav_fruits)
#'     # If value is "apple|banana|orange", returns c("apple", "banana", "orange")
#'     # If value is "apple", returns "apple" (no pipe, no split)
#'
#'     # Force split (even if no pipe present):
#'     vals <- sd_value(some_field, as_vector = TRUE)
#'
#'     # Never split (keep as single string):
#'     raw <- sd_value(fav_fruits, as_vector = FALSE)
#'     # "apple|banana|orange" stays as "apple|banana|orange"
#'
#'     # Check number of selections:
#'     if (length(sd_value(fav_fruits)) > 3) {
#'       # User selected more than 3 fruits
#'     }
#'
#'     # Check if specific option was selected:
#'     if ("apple" %in% sd_value(fav_fruits)) {
#'       # User selected apple
#'     }
#'
#'     sd_server(db = db)
#'   }
#' }
#'
#' @seealso [sd_values()]
#' @export
sd_value <- function(..., as_numeric = NULL, as_vector = NULL) {
    # Evaluate sd_values() in the parent environment to avoid extra frame
    eval(
        substitute(sd_values(
            ...,
            as_numeric = as_numeric,
            as_vector = as_vector
        )),
        parent.frame()
    )
}

# Convert to SQL
r_to_sql_type <- function(r_type) {
    switch(
        toupper(r_type),
        CHARACTER = "TEXT",
        INTEGER = "TEXT",
        DOUBLE = "TEXT",
        LOGICAL = "TEXT",
        FACTOR = "TEXT",
        "TEXT"
    )
}

create_table <- function(data_list, db, table) {
    # Create column definitions
    col_def <- sapply(names(data_list), function(col_name) {
        r_type <- typeof(data_list[[col_name]])
        sql_type <- r_to_sql_type(r_type)
        paste0('"', col_name, '" ', sql_type)
    })

    # Ensure session_id is the first column and set as PRIMARY KEY
    col_def <- c(
        '"session_id" TEXT PRIMARY KEY',
        col_def[names(col_def) != "session_id"]
    )

    # Join column definitions
    col_def_str <- paste(col_def, collapse = ", ")

    create_table_query <- paste0(
        'CREATE TABLE IF NOT EXISTS "',
        table,
        '" (',
        col_def_str,
        ")"
    )

    pool::poolWithTransaction(db, function(conn) {
        # Create the table
        DBI::dbExecute(conn, create_table_query)

        # Enable Row Level Security
        if (inherits(conn, "PqConnection")) {
            DBI::dbExecute(
                conn,
                paste0('ALTER TABLE "', table, '" ENABLE ROW LEVEL SECURITY;')
            )
        }
    })

    message(paste0('Table "', table, '" created in the database.'))
}

# Solution found in this issue:
# https://github.com/r-dbi/DBI/issues/193
sqlInterpolateList <- function(conn, sql, vars = list(), list_vars = list()) {
    if (length(list_vars) > 0) {
        orig_names <- names(list_vars)
        safe_names <- paste0(
            "lv_",
            seq_along(list_vars),
            "_",
            gsub("[^A-Za-z0-9_]", "_", orig_names)
        )
        # Replace longest names first with a non-identifier boundary so
        # ?p1 does not match ?p10 and special characters in names are literal
        order_idx <- order(nchar(orig_names), decreasing = TRUE)
        for (i in order_idx) {
            name <- orig_names[i]
            escaped_name <- gsub(
                "([\\\\^$.|?*+(){}\\[\\]])",
                "\\\\\\1",
                name,
                perl = TRUE
            )
            replacement <- paste(
                "?",
                safe_names[i],
                "_list_var",
                seq_along(list_vars[[i]]),
                sep = "",
                collapse = " , "
            )
            pattern <- paste0("\\?", escaped_name, "(?![A-Za-z0-9_])")
            sql <- sub(pattern, replacement, sql, perl = TRUE)
        }
        flattened <- list()
        for (i in seq_along(list_vars)) {
            sublist <- list_vars[[i]]
            sub_names <- paste0(safe_names[i], "_list_var", seq_along(sublist))
            for (j in seq_along(sublist)) {
                flattened[[sub_names[j]]] <- sublist[[j]]
            }
        }
        vars <- c(vars, flattened)
    }
    DBI::sqlInterpolate(conn, sql, .dots = vars)
}

database_uploading <- function(data_list, db, table, changed_fields) {
    if (is.null(db)) {
        return(warning("Databasing is not in use"))
    }
    tryCatch(
        {
            pool::poolWithTransaction(db, function(conn) {
                # Get the actual columns in the table
                existing_cols <- DBI::dbListFields(conn, table)
                quoted_table <- as.character(DBI::dbQuoteIdentifier(conn, table))

                # Check for new fields
                new_fields <- setdiff(names(data_list), existing_cols)
                if (length(new_fields) > 0) {
                    # Add new fields to the table
                    for (field in new_fields) {
                        quoted_field <- as.character(
                            DBI::dbQuoteIdentifier(conn, field)
                        )
                        DBI::dbExecute(
                            conn,
                            sprintf(
                                "ALTER TABLE %s ADD COLUMN %s TEXT",
                                quoted_table,
                                quoted_field
                            )
                        )
                    }
                    # Update existing_cols
                    existing_cols <- c(existing_cols, new_fields)
                }

                # Filter data_list to only include existing columns and changed fields
                data_list <- data_list[
                    names(data_list) %in%
                        c(
                            "session_id",
                            intersect(changed_fields, existing_cols)
                        )
                ]

                # If there's nothing to update (only session_id), return early
                if (length(data_list) <= 1) {
                    return()
                }

                # Ensure session_id is the first column
                cols <- c("session_id", setdiff(names(data_list), "session_id"))
                data_list <- data_list[cols]

                quoted_cols <- vapply(
                    cols,
                    function(col) as.character(DBI::dbQuoteIdentifier(conn, col)),
                    character(1)
                )

                quoted_vals <- vapply(
                    cols,
                    function(col) {
                        val <- data_list[[col]]
                        if (is.null(val) || length(val) == 0) {
                            val <- NA_character_
                        } else if (length(val) > 1) {
                            val <- paste(val, collapse = "|")
                        }
                        as.character(DBI::dbQuoteLiteral(conn, val))
                    },
                    character(1)
                )

                # Prepare the update set
                update_cols <- setdiff(cols, "session_id")
                update_set <- paste(
                    sapply(update_cols, function(col) {
                        qcol <- as.character(DBI::dbQuoteIdentifier(conn, col))
                        sprintf("%s = EXCLUDED.%s", qcol, qcol)
                    }),
                    collapse = ", "
                )

                # Quote values directly via DBI::dbQuoteLiteral() so backtick-quoted
                # SQLite identifiers containing quotes never hit DBI::sqlInterpolate()
                query <- sprintf(
                    "INSERT INTO %s (%s) VALUES (%s) ON CONFLICT (session_id) DO UPDATE SET %s",
                    quoted_table,
                    paste(quoted_cols, collapse = ", "),
                    paste(quoted_vals, collapse = ", "),
                    update_set
                )

                # Execute the query
                DBI::dbExecute(conn, query)
            })
        },
        error = function(e) {
            warning("Error in database operation: ", e$message)
            print(e) # Print the full error for debugging
        }
    )
}


#' Connect to a 'PostgreSQL' Database with Automatic Cleanup
#'
#' This function establishes a connection pool to a 'PostgreSQL' database
#' (e.g. Supabase) and sets up automatic cleanup when the 'shiny' session ends.
#'
#' @param host Character string. The host address of the PostgreSQL database.
#' @param dbname Character string. The name of the PostgreSQL database.
#' @param port Integer. The port number for the PostgreSQL database connection.
#' @param user Character string. The username for the PostgreSQL database
#'   connection.
#' @param table Character string. The name of the table to interact with in
#'   the Supabase database.
#' @param password Character string. The password for the PostgreSQL database
#'   connection. NOTE: While you can provide a hard-coded password here, we do
#'   NOT recommend doing so for security purposes. Instead, you should establish
#'   a password with `surveydown::sd_set_password()`, which will create a local
#'   `.Renviron` file that stores your password as a `SURVEYDOWN_PASSWORD`
#'    environment
#'   variable. The `password` argument uses this as the default value, so if you
#'   set a password properly with `surveydown::sd_set_password()`, then you can
#'   safely ignore using the `password` argument here.
#' @param gssencmode Character string. The GSS encryption mode for the database
#'   connection. Defaults to `"prefer"`. NOTE: If you have verified all
#'   connection details are correct but still cannot access the database,
#'   consider setting this to `"disable"`. This can be necessary if you're on a
#'   secure connection, such as a VPN.
#' @param ignore Logical. If `TRUE`, data will be saved to a local CSV file
#'  instead of the database. Defaults to `FALSE`.
#' @param min_size Integer. The minimum number of connections in the pool.
#'  Defaults to 1.
#' @param max_size Integer. The maximum number of connections in the pool.
#'  Defaults to `Inf`.
#'
#' @return A list containing the database connection pool (`db`) and the table
#'  name (`table`), or `NULL` if in ignore mode or if there's an error.
#'
#' @examples
#' if (interactive()) {
#'   # Assuming SURVEYDOWN_PASSWORD is set in .Renviron
#'   db <- sd_database(
#'     host   = "aws-0-us-west-1.pooler.supabase.com",
#'     dbname = "postgres",
#'     port   = "6---",
#'     user   = "postgres.k----------i",
#'     table  = "your-table-name",
#'     ignore = FALSE
#'   )
#'
#'   # Print the structure of the connection
#'   str(db)
#'
#'   # Close the connection pool when done
#'   if (!is.null(db)) {
#'     pool::poolClose(db$db)
#'   }
#' }
#' @export
sd_database <- function(
    host = NULL,
    dbname = NULL,
    port = NULL,
    user = NULL,
    table = NULL,
    password = Sys.getenv("SURVEYDOWN_PASSWORD"),
    gssencmode = "prefer",
    ignore = FALSE,
    min_size = 1,
    max_size = Inf
) {
    # v0.8.0
    .Deprecated("sd_db_connect")

    if (ignore) {
        message("Database connection ignored. Saving data to local CSV file.\n")
        return(NULL)
    }

    # Authentication/Checks for NULL Values
    if (
        is.null(host) |
            is.null(dbname) |
            is.null(port) |
            is.null(user) |
            is.null(table)
    ) {
        message(
            "One or more of the required arguments in sd_database() are NULL, so the database is NOT connected; writing responses to local data.csv file *for previewing purposes only*."
        )
        return(NULL)
    }

    if (!nchar(password)) {
        stop(
            "Please define your password using surveydown::sd_set_password().\n If you just did this, RESTART the R session to make sure the password environment variable is loaded."
        )
    }

    tryCatch(
        {
            pool <- pool::dbPool(
                RPostgres::Postgres(),
                host = host,
                dbname = dbname,
                port = port,
                user = user,
                password = password,
                gssencmode = gssencmode,
                minSize = min_size,
                maxSize = max_size
            )

            # Set up automatic cleanup when the Shiny session ends
            shiny::onStop(function() {
                pool::poolClose(pool)
            })

            message("Successfully connected to the database.")
            return(list(db = pool, table = table))
        },
        error = function(e) {
            stop(paste(
                "Error: Failed to connect to the database.",
                "Details:",
                conditionMessage(e),
                "\nPlease check your connection details:",
                "\n- host:    ",
                host,
                "\n- dbname:  ",
                dbname,
                "\n- port:    ",
                port,
                "\n- user:    ",
                user,
                "\nTo update password, please use surveydown::sd_set_password().",
                "\nIf you have verified all connection details are correct but still cannot access the database, consider setting the 'gssencmode' parameter to 'disable' in the sd_database() function."
            ))
        }
    )
}
