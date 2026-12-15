# Configure database settings

Set up or modify database configuration settings in a .env file. These
settings are used to establish database connections for storing survey
responses.

## Usage

``` r
sd_db_config(
  url = NULL,
  host = NULL,
  dbname = NULL,
  port = NULL,
  user = NULL,
  table = NULL,
  password = NULL,
  interactive = NULL
)
```

## Arguments

- url:

  Character string. Either a full PostgreSQL connection URL, e.g.
  `"postgresql://user:password@host:port/dbname"`, or the location of a
  SQLite database file.

  For PostgreSQL, surveydown parses the URL to extract `host`, `port`,
  `dbname`, `user`, and `password`. If the password portion is a
  placeholder (e.g. `[YOUR-PASSWORD]`), you will be prompted to enter
  it. Individual parameters override values parsed from the URL.

  For SQLite, use `"sqlite://path/to/survey.sqlite"` or a bare path
  ending in `.sqlite` or `.sqlite3`. surveydown then writes only
  `SD_URL` and `SD_TABLE` to the `.env` file and ignores `host`, `port`,
  `dbname`, `user` and `password`. A relative path resolves against the
  directory the app runs in. If the database file is inside the project
  folder, surveydown also adds it (and the `-wal` and `-shm` files
  SQLite keeps beside it) to `.gitignore`, so survey responses don't end
  up in git. SQLite needs the 'RSQLite' package.

- host:

  Character string. Database host

- dbname:

  Character string. Database name

- port:

  Character string. Database port

- user:

  Character string. Database user

- table:

  Character string. Table name

- password:

  Character string. Database password

- interactive:

  Logical. Whether to use interactive setup. Defaults to TRUE if no
  parameters provided

## Value

Invisibly returns a list of the current configuration settings

## See also

- [`sd_db_connect()`](https://pkg.surveydown.org/reference/sd_db_connect.md)
  to connect to the database

## Examples

``` r
if (interactive()) {
  # Interactive setup
  sd_db_config()

  # Quick setup from Supabase connection URL
  sd_db_config(url = "postgresql://postgres.ref:password@host:6543/postgres")

  # Store responses in a local SQLite file
  sd_db_config(url = "sqlite://data/survey.sqlite")

  # Update specific settings
  sd_db_config(table = "new_table")

  # Update multiple settings
  sd_db_config(
    host = "new_host",
    port = "5433",
    table = "new_table"
  )
}

```
