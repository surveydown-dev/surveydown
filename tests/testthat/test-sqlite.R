connect_file_db <- function(url, table = NULL) {
  dir <- tempfile("sd-file-db-")
  dir.create(dir)
  env_file <- file.path(dir, ".env")
  env_lines <- sprintf("SD_URL=%s", sub("DIR", dir, url, fixed = TRUE))
  if (!is.null(table)) {
    env_lines <- c(env_lines, sprintf("SD_TABLE=%s", table))
  }
  writeLines(env_lines, env_file)
  Sys.unsetenv(c("SD_URL", "SD_TABLE"))
  db <- suppressMessages(sd_db_connect(env_file = env_file))
  cleanup <- function() {
    pool::poolClose(db$db)
    Sys.unsetenv(c("SD_URL", "SD_TABLE"))
    unlink(dir, recursive = TRUE)
  }
  list(db = db, dir = dir, cleanup = cleanup)
}

test_that("sd_db_config() writes SD_URL and SD_TABLE for a SQLite URL", {
  dir <- tempfile("sd-config-")
  dir.create(dir)
  old_wd <- setwd(dir)
  on.exit({
    setwd(old_wd)
    Sys.unsetenv(c("SD_URL", "SD_TABLE"))
    unlink(dir, recursive = TRUE)
  })

  result <- suppressMessages(
    sd_db_config(url = "sqlite://data/survey.sqlite", table = "answers")
  )

  expect_equal(
    result,
    list(url = "sqlite://data/survey.sqlite", table = "answers")
  )
  expect_equal(
    readLines(file.path(dir, ".env")),
    c(
      "# Database connection settings for surveydown",
      "SD_URL=sqlite://data/survey.sqlite",
      "SD_TABLE=answers"
    )
  )
  expect_equal(
    readLines(file.path(dir, ".gitignore")),
    c(".env", "data/survey.sqlite*")
  )
  expect_equal(Sys.getenv("SD_URL"), "sqlite://data/survey.sqlite")
})

test_that("sd_db_config() adds the SQLite file to .gitignore only once", {
  dir <- tempfile("sd-config-")
  dir.create(dir)
  old_wd <- setwd(dir)
  on.exit({
    setwd(old_wd)
    Sys.unsetenv(c("SD_URL", "SD_TABLE"))
    unlink(dir, recursive = TRUE)
  })
  writeLines(c("*.html", ".env"), file.path(dir, ".gitignore"))

  suppressMessages(sd_db_config(url = "./survey.sqlite3", table = "responses"))
  suppressMessages(sd_db_config(url = "./survey.sqlite3", table = "responses"))

  expect_equal(
    readLines(file.path(dir, ".gitignore")),
    c("*.html", ".env", "survey.sqlite3*")
  )
})

test_that("sd_db_config() leaves a SQLite file outside the project out of .gitignore", {
  dir <- tempfile("sd-config-")
  dir.create(dir)
  old_wd <- setwd(dir)
  on.exit({
    setwd(old_wd)
    Sys.unsetenv(c("SD_URL", "SD_TABLE"))
    unlink(dir, recursive = TRUE)
  })

  suppressMessages(sd_db_config(
    url = "sqlite:///app/data/survey.sqlite",
    table = "responses"
  ))

  expect_equal(readLines(file.path(dir, ".gitignore")), ".env")
})

test_that("sd_db_config() treats a bare .sqlite3 path as SQLite", {
  dir <- tempfile("sd-config-")
  dir.create(dir)
  old_wd <- setwd(dir)
  on.exit({
    setwd(old_wd)
    Sys.unsetenv(c("SD_URL", "SD_TABLE"))
    unlink(dir, recursive = TRUE)
  })

  suppressMessages(sd_db_config(url = "survey.sqlite3", table = "responses"))

  expect_equal(
    readLines(file.path(dir, ".env")),
    c(
      "# Database connection settings for surveydown",
      "SD_URL=survey.sqlite3",
      "SD_TABLE=responses"
    )
  )
})

test_that("sd_db_config() falls back to the current table when none is given", {
  dir <- tempfile("sd-config-")
  dir.create(dir)
  old_wd <- setwd(dir)
  on.exit({
    setwd(old_wd)
    Sys.unsetenv(c("SD_URL", "SD_TABLE"))
    unlink(dir, recursive = TRUE)
  })
  Sys.unsetenv("SD_TABLE")

  result <- suppressMessages(sd_db_config(url = "sqlite://survey.sqlite"))

  expect_equal(result$table, "responses")
})

test_that("sd_db_config() rejects a DuckDB path", {
  dir <- tempfile("sd-config-")
  dir.create(dir)
  old_wd <- setwd(dir)
  on.exit({
    setwd(old_wd)
    unlink(dir, recursive = TRUE)
  })

  expect_error(
    sd_db_config(url = "duckdb://survey.duckdb", table = "responses"),
    "Invalid database URL format"
  )
})

test_that("sd_db_config() for PostgreSQL clears a SQLite SD_URL", {
  dir <- tempfile("sd-config-")
  dir.create(dir)
  old_wd <- setwd(dir)
  on.exit({
    setwd(old_wd)
    Sys.unsetenv(c(
      "SD_URL",
      "SD_HOST",
      "SD_PORT",
      "SD_DBNAME",
      "SD_USER",
      "SD_PASSWORD",
      "SD_TABLE"
    ))
    unlink(dir, recursive = TRUE)
  })

  suppressMessages(sd_db_config(url = "sqlite://survey.sqlite", table = "t1"))
  expect_equal(Sys.getenv("SD_URL"), "sqlite://survey.sqlite")

  suppressMessages(sd_db_config(
    host = "localhost",
    port = "5432",
    dbname = "postgres",
    user = "me",
    password = "pw",
    table = "t2"
  ))

  expect_equal(Sys.getenv("SD_URL"), "")
  expect_false(any(grepl("^SD_URL=", readLines(file.path(dir, ".env")))))
})

test_that("sd_db_connect() opens SQLite for every SQLite form", {
  skip_if_not_installed("RSQLite")

  for (url in c(
    "sqlite://DIR/a.sqlite",
    "sqlite3://DIR/b.db",
    "DIR/c.sqlite",
    "DIR/d.sqlite3"
  )) {
    con <- connect_file_db(url, table = "responses")
    conn_class <- pool::poolWithTransaction(con$db$db, function(conn) {
      class(conn)[1]
    })
    expect_equal(conn_class, "SQLiteConnection")
    con$cleanup()
  }
})

test_that("sd_db_connect() creates the folder and defaults the table name", {
  skip_if_not_installed("RSQLite")

  con <- connect_file_db("sqlite://DIR/nested/deeper/survey.sqlite")
  on.exit(con$cleanup())

  expect_true(file.exists(file.path(
    con$dir,
    "nested",
    "deeper",
    "survey.sqlite"
  )))
  expect_equal(con$db$table, "responses")
  expect_s3_class(con$db$db, "Pool")
})

test_that("sd_db_connect() turns on WAL mode and a busy timeout for SQLite", {
  skip_if_not_installed("RSQLite")

  con <- connect_file_db("sqlite://DIR/survey.sqlite", table = "responses")
  on.exit(con$cleanup())

  expect_equal(DBI::dbGetQuery(con$db$db, "PRAGMA journal_mode;")[[1]], "wal")
  expect_equal(
    DBI::dbGetQuery(con$db$db, "PRAGMA busy_timeout;")[[1]],
    10000L
  )
})

test_that("surveydown stores and reads answers with SQLite", {
  skip_if_not_installed("RSQLite")

  con <- connect_file_db("sqlite://DIR/survey.sqlite", table = "responses")
  on.exit(con$cleanup())
  db <- con$db

  suppressMessages(surveydown:::create_table(
    list(
      session_id = character(0),
      time_start = character(0),
      time_end = character(0)
    ),
    db$db,
    db$table
  ))
  expect_equal(
    DBI::dbListFields(db$db, "responses"),
    c("session_id", "time_start", "time_end")
  )

  surveydown:::database_uploading(
    list(session_id = "abc", time_start = "2026-12-13 10:00:00", q1 = "yes"),
    db$db,
    db$table,
    changed_fields = c("time_start", "q1")
  )
  surveydown:::database_uploading(
    list(session_id = "abc", q1 = "no"),
    db$db,
    db$table,
    changed_fields = "q1"
  )

  expect_equal(
    DBI::dbListFields(db$db, "responses"),
    c("session_id", "time_start", "time_end", "q1")
  )

  result <- surveydown:::get_session_data(db, "abc")
  expect_equal(nrow(result), 1L)
  expect_equal(result$session_id, "abc")
  expect_equal(result$time_start, "2026-12-13 10:00:00")
  expect_equal(result$q1, "no")

  expect_null(surveydown:::get_session_data(db, "missing"))

  all_rows <- sd_get_data(db)
  expect_equal(nrow(all_rows), 1L)
  expect_equal(all_rows$q1, "no")
})

test_that("database_uploading() handles columns with dots, hyphens, and prefix-overlapping names", {
  skip_if_not_installed("RSQLite")

  con <- connect_file_db("sqlite://DIR/survey.sqlite", table = "responses")
  on.exit(con$cleanup())
  db <- con$db

  suppressMessages(surveydown:::create_table(
    list(
      session_id = character(0),
      time_start = character(0),
      time_end = character(0)
    ),
    db$db,
    db$table
  ))

  surveydown:::database_uploading(
    list(
      session_id = "abc",
      "var1....low" = "hello",
      "q-1" = "hyphen",
      q10 = "tenth",
      q1 = "first"
    ),
    db$db,
    db$table,
    changed_fields = c("var1....low", "q-1", "q10", "q1")
  )
  surveydown:::database_uploading(
    list(session_id = "abc", "var1....low" = "updated"),
    db$db,
    db$table,
    changed_fields = "var1....low"
  )

  result <- surveydown:::get_session_data(db, "abc")
  expect_equal(nrow(result), 1L)
  expect_equal(result[["var1....low"]], "updated")
  expect_equal(result[["q-1"]], "hyphen")
  expect_equal(result[["q10"]], "tenth")
  expect_equal(result[["q1"]], "first")
})

test_that("database_uploading() handles column names containing single and double quotes", {
  skip_if_not_installed("RSQLite")

  con <- connect_file_db("sqlite://DIR/survey.sqlite", table = "responses")
  on.exit(con$cleanup())
  db <- con$db

  suppressMessages(surveydown:::create_table(
    list(
      session_id = character(0),
      time_start = character(0),
      time_end = character(0)
    ),
    db$db,
    db$table
  ))

  surveydown:::database_uploading(
    list(
      session_id = "abc",
      "single'quote" = "val1",
      'double"quote' = "val2"
    ),
    db$db,
    db$table,
    changed_fields = c("single'quote", 'double"quote')
  )
  surveydown:::database_uploading(
    list(
      session_id = "abc",
      "single'quote" = "it's updated"
    ),
    db$db,
    db$table,
    changed_fields = "single'quote"
  )

  result <- surveydown:::get_session_data(db, "abc")
  expect_equal(nrow(result), 1L)
  expect_equal(result[["single'quote"]], "it's updated")
  expect_equal(result[['double"quote']], "val2")
})

test_that("sd_get_data() returns the column names as they are in the database", {
  skip_if_not_installed("RSQLite")

  con <- connect_file_db("sqlite://DIR/survey.sqlite", table = "responses")
  on.exit(con$cleanup())
  db <- con$db

  suppressMessages(surveydown:::create_table(
    list(session_id = character(0)),
    db$db,
    db$table
  ))
  # Valid IDs, but not names that R accepts without backticks
  answers <- list(session_id = "abc", "_note" = "hi", "2024_value" = "x")
  surveydown:::database_uploading(
    answers,
    db$db,
    db$table,
    changed_fields = names(answers)
  )

  expect_named(sd_get_data(db), names(answers))
})

test_that("checkpoint_sqlite() copies answers into the database file", {
  skip_if_not_installed("RSQLite")

  con <- connect_file_db("sqlite://DIR/survey.sqlite", table = "responses")
  on.exit(con$cleanup())
  db <- con$db

  suppressMessages(surveydown:::create_table(
    list(session_id = character(0), q1 = character(0)),
    db$db,
    db$table
  ))
  surveydown:::database_uploading(
    list(session_id = "abc", q1 = "yes"),
    db$db,
    db$table,
    changed_fields = "q1"
  )

  read_copy <- function(name) {
    copy <- file.path(con$dir, name)
    file.copy(file.path(con$dir, "survey.sqlite"), copy)
    conn <- DBI::dbConnect(RSQLite::SQLite(), copy)
    on.exit(DBI::dbDisconnect(conn))
    if (!DBI::dbExistsTable(conn, "responses")) {
      return(NULL)
    }
    DBI::dbReadTable(conn, "responses")
  }

  expect_null(read_copy("before.sqlite"))
  surveydown:::checkpoint_sqlite(db)
  expect_equal(read_copy("after.sqlite")$q1, "yes")
})

test_that("checkpoint_sqlite() does nothing without a database", {
  expect_null(surveydown:::checkpoint_sqlite(NULL))
})
