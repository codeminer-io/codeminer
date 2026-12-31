# Connect to the codeminer workbench

Creates an in-memory DuckDB connection and ATTACHes the codeminer
database file as read-only. Writes to the database go through a
short-lived direct connection that detaches/reattaches around the
operation.

## Usage

``` r
codeminer_connect(main = NULL)
```

## Arguments

- main:

  Path to the codeminer DuckDB database file. Defaults to the path from
  `CODEMINER_DB_PATH` env var or `rappdirs::user_data_dir("codeminer")`.

## Value

The DBI connection object, invisibly.

## Details

If called with no arguments, uses the default database path from the
`CODEMINER_DB_PATH` environment variable (or `rappdirs` default).

## Conditions about the database

The message saying which database is in use, or that there is none at
the default path yet, and the errors for a database that is not found or
is at a schema version this codeminer does not support, have class
`codeminer_database_condition` as well as the usual `codeminer_message`
or `codeminer_error`. They concern how the database was set up, not the
query being run, and their text includes the database's path. They can
be raised by any function that connects, since the first query of a
session connects by itself.

## See also

[`codeminer_disconnect()`](https://codeminer-io.github.io/codeminer/reference/codeminer_disconnect.md),
[`codeminer_status()`](https://codeminer-io.github.io/codeminer/reference/codeminer_status.md)

Other Workbench management:
[`codeminer_config_app()`](https://codeminer-io.github.io/codeminer/reference/codeminer_config_app.md),
[`codeminer_disconnect()`](https://codeminer-io.github.io/codeminer/reference/codeminer_disconnect.md),
[`codeminer_refresh_cache()`](https://codeminer-io.github.io/codeminer/reference/codeminer_refresh_cache.md),
[`codeminer_settings_file`](https://codeminer-io.github.io/codeminer/reference/codeminer_settings_file.md),
[`codeminer_status()`](https://codeminer-io.github.io/codeminer/reference/codeminer_status.md),
[`get_col_filters()`](https://codeminer-io.github.io/codeminer/reference/get_col_filters.md),
[`option_version()`](https://codeminer-io.github.io/codeminer/reference/option_version.md),
[`with_col_filters()`](https://codeminer-io.github.io/codeminer/reference/with_col_filters.md)
