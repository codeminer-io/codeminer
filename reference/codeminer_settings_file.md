# Save and load query settings as a JSON file

A settings file holds the settings that change query results: the
`codeminer.lookup_version`, `codeminer.relationship_version`,
`codeminer.map_version` and `codeminer.col_filters` options. It is plain
JSON, so it can be kept with a project's recipes, shared with a
colleague, and read by any program. See
[`vignette("settings-files")`](https://codeminer-io.github.io/codeminer/articles/settings-files.md)
for the format.

## Usage

``` r
write_codeminer_settings(
  path,
  overwrite = FALSE,
  description = NULL,
  metadata = NULL,
  source = NULL,
  database = NULL
)

read_codeminer_settings(path)

use_codeminer_settings(
  x,
  apply = c("changes", "full"),
  strict = FALSE,
  metadata = NULL,
  database = NULL
)
```

## Arguments

- path:

  Path to the settings file.

- overwrite:

  Whether to replace an existing file.

- description:

  Optional free text saved in the file, for people.

- metadata:

  `NULL` (the default) for the connected database, or the table metadata
  from another source (see below).

- source:

  A short label for where the settings came from, saved in the file's
  provenance. Defaults to the database file name, never a full path.

- database:

  `NULL` (the default) to describe the connected database in the
  provenance, or a named list from another source (see below).

- x:

  A path to a settings file, or the result of
  `read_codeminer_settings()`.

- apply:

  Which of the file's two sets of settings to apply: `"changes"` (the
  default), what was changed from the database's defaults, or `"full"`,
  the version and filters of every table as they were when the file was
  written.

- strict:

  If `TRUE`, refuse a file that does not match the database (unknown
  tables, versions or filter values, or columns filtered by default that
  the file's filters would leave unfiltered), rather than warn. Needs a
  database to check against.

## Value

`write_codeminer_settings()` returns `path` invisibly.
`read_codeminer_settings()` returns a `codeminer_settings` object: a
list with `changes`, `full`, `description`, `provenance` and `path`.
`use_codeminer_settings()` returns the previous values of the four
options invisibly, so `options(old)` restores them.

## Details

- `write_codeminer_settings()` saves the session's settings.

- `read_codeminer_settings()` reads and checks a file without changing
  the session.

- `use_codeminer_settings()` sets the options from a file, replacing all
  four: an option the file does not set is cleared, so the file is a
  complete statement of the settings.

## Changes or full

A file holds the settings twice. `changes` is what was changed from the
database's defaults: a table left on `"latest"` or on its default
filters is left out, so it follows the database as new versions are
added. `full` is every table as it was when the file was written: its
version and its filters, written out.

By default `use_codeminer_settings()` applies `changes`, and warns
(class `codeminer_settings_drift`) about any table that is then on a
different version or different filters from those in `full`. Use this to
refresh a codelist on a new release, or to share settings with a
colleague whose database holds other versions. With `apply = "full"` it
applies `full` instead, so every table uses the version and filters it
used when the file was written, whatever the database's defaults are
now: use this to reproduce or audit a result exactly.

## Files that do not match the database

A file that is not a settings file, or is malformed, is refused, and the
session keeps its settings. Entries that do not match the database's
registered tables (an unknown code type, version or filter value) give a
warning, as the options do, and the file still loads, so a file from a
related database can be used.

A table's filters in the file replace its defaults as a whole, so a
column the database has started filtering since the file was written
would not be filtered. `use_codeminer_settings()` warns about these
columns, using the file's `full` settings to tell a new column from one
the file leaves unfiltered on purpose.

`write_codeminer_settings()` records the session as it is. If a version
option names a version the database does not register, queries of that
table error, and the file says so: its `full` settings hold that version
and no filters for the table, and writing warns.

With `strict = TRUE`, any of these mismatches is an error and nothing is
set. The file's `provenance` is for people: it is never checked, but
`use_codeminer_settings()` says when the file was written against
another build of the database.

## Other sources of metadata

By default the tables are those of the connected database. Like
[`codeminer_config_app()`](https://codeminer-io.github.io/codeminer/reference/codeminer_config_app.md),
these functions take the table metadata from another source as
`metadata` (the shape
[`get_codeminer_metadata()`](https://codeminer-io.github.io/codeminer/reference/get_codeminer_metadata.md)
returns), with `source`, a short label for where it comes from, and
`database`, a named list describing the database build (`built_at`,
`schema_version`, `built_with_codeminer_version`, `built_with_sha`), as
[`get_database_description()`](https://codeminer-io.github.io/codeminer/reference/get_database_description.md)
returns.

## See also

[`codeminer_config_app()`](https://codeminer-io.github.io/codeminer/reference/codeminer_config_app.md)
saves and loads the same files.

Other Workbench management:
[`codeminer_config_app()`](https://codeminer-io.github.io/codeminer/reference/codeminer_config_app.md),
[`codeminer_connect()`](https://codeminer-io.github.io/codeminer/reference/codeminer_connect.md),
[`codeminer_disconnect()`](https://codeminer-io.github.io/codeminer/reference/codeminer_disconnect.md),
[`codeminer_refresh_cache()`](https://codeminer-io.github.io/codeminer/reference/codeminer_refresh_cache.md),
[`codeminer_status()`](https://codeminer-io.github.io/codeminer/reference/codeminer_status.md),
[`get_col_filters()`](https://codeminer-io.github.io/codeminer/reference/get_col_filters.md),
[`option_version()`](https://codeminer-io.github.io/codeminer/reference/option_version.md),
[`with_col_filters()`](https://codeminer-io.github.io/codeminer/reference/with_col_filters.md)

## Examples

``` r
if (FALSE) { # \dontrun{
write_codeminer_settings("settings.json")

# In a recipe's setup block
use_codeminer_settings("settings.json")

# Exactly as the file was written, whatever "latest" now means
use_codeminer_settings("settings.json", apply = "full")
} # }
```
