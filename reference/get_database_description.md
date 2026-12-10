# Describe the database build

Returns the build record of the codeminer database: when it was built,
its schema version, and the codeminer version and commit that built it.
These are the fields settings files record in their provenance (see
[`write_codeminer_settings()`](https://codeminer-io.github.io/codeminer/reference/codeminer_settings_file.md)),
so a front end that supplies its own `metadata` can pass the result as
`database` to record the build too.

## Usage

``` r
get_database_description(con = NULL)
```

## Arguments

- con:

  Optional DBI connection. If `NULL` (default), uses the workbench
  connection.

## Value

A named list with any of `built_at`, `schema_version`,
`built_with_codeminer_version` and `built_with_sha`, each a string.
Fields the database does not record are left out, so an empty list means
the database records no build.

## See also

[`get_codeminer_metadata()`](https://codeminer-io.github.io/codeminer/reference/get_codeminer_metadata.md)
for the tables the database holds,
[`codeminer_status()`](https://codeminer-io.github.io/codeminer/reference/codeminer_status.md)
for the session.

## Examples

``` r
create_dummy_database()
#> ✔ Dummy database ready to use!
#> ℹ To reconnect to your previous database:
#>   `Sys.setenv(CODEMINER_DB_PATH = "/tmp/RtmpIGOCwJ/file1e127ab35dfa.duckdb")`
#>   `codeminer_connect()`
get_database_description()
#> $built_at
#> [1] "2026-12-10T05:27:45Z"
#> 
#> $schema_version
#> [1] "5"
#> 
#> $built_with_codeminer_version
#> [1] "0.2.0"
#> 
```
