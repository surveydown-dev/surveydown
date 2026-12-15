# Connect to a database for storing survey responses

Establishes a connection pool to a PostgreSQL (e.g. Supabase) or SQLite
database using settings from a `.env` file. The survey operating mode
(`"database"`, `"preview"`, or `"local"`) is controlled via the `mode`
key under `survey-settings` in `survey.qmd`, not by this function.

## Usage

``` r
sd_db_connect(env_file = ".env", ignore = NULL, gssencmode = "auto")
```

## Arguments

- env_file:

  Character string. Path to the env file. Defaults to `".env"`.

- ignore:

  Logical. Deprecated. Use `mode: preview` in `survey.qmd` YAML instead.
  If `TRUE`, returns `NULL` with a deprecation warning. Defaults to
  `NULL`.

- gssencmode:

  Character string. The GSS encryption mode for the database connection.
  Defaults to `"auto"`. Options are:

  - `"auto"`: Tries `"prefer"` first, then falls back to `"disable"` if
    GSSAPI negotiation fails

  - `"prefer"`: Uses GSSAPI encryption if available, plain connection
    otherwise

  - `"disable"`: Disables GSSAPI encryption entirely NOTE: If you have
    verified all connection details are correct but still cannot access
    the database, try setting this to `"disable"`.

## Value

A list containing:

- `db`: The database connection pool

- `table`: The database table name

Returns `NULL` if the database connection fails or `ignore = TRUE`.

## Details

If the `SD_URL` environment variable points to a SQLite database (see
the `url` argument of
[`sd_db_config()`](https://pkg.surveydown.org/reference/sd_db_config.md)),
the database file and its folder are created if they don't yet exist.
The database runs in write-ahead logging (WAL) mode, so answers can be
read while another answer is being written. Writes still happen one at a
time: a write that arrives while another is in progress waits up to 10
seconds (`busy_timeout`) for its turn instead of failing. That is plenty
for survey traffic.

In WAL mode, SQLite keeps recent writes in `-wal` and `-shm` files
beside the database file. When the last connection closes, SQLite moves
them back into the database file. So to copy the data off a server, stop
the app first, or copy all three files together; copying only the
database file from a running app can miss recent responses.

## Examples

``` r
if (interactive()) {
  db <- sd_db_connect()

  # Close connection when done
  if (!is.null(db$db)) {
    pool::poolClose(db$db)
  }
}
```
