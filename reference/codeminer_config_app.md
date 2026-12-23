# Choose table versions and column filters in an app

Opens a small Shiny app to choose a version and the column filters for
each lookup, relationship and mapping table, and write the R code that
sets them.

## Usage

``` r
codeminer_config_app(
  metadata = NULL,
  source = NULL,
  database = NULL,
  launch = interactive()
)
```

## Arguments

- metadata:

  `NULL` (the default) for the connected database, or the table metadata
  from another source (see below).

- source:

  A short description of where `metadata` comes from, shown in the
  header. Defaults to the database path.

- database:

  `NULL` (the default) to describe the connected database in the
  provenance of saved settings files, or a named list from another
  source (see below).

- launch:

  If `TRUE` (the default in an interactive session), run the app. If
  `FALSE`, return it without running it.

## Value

When `launch` is `TRUE`, the
[`options()`](https://rdrr.io/r/base/options.html) call for the
session's settings as a string, invisibly (`NULL` if the app is closed
another way). Otherwise the app, a `shiny.appobj`.

## Details

The commands sit at the top and follow every change. Each has a copy
button, folds away, and can be resized from its corner:

- **Draft**: the [`options()`](https://rdrr.io/r/base/options.html) call
  that sets your choices, to paste into a recipe, and the same filters
  as a `col_filters` argument for one query. Only settings that differ
  from the defaults are written.

- **Current session**: an
  [`options()`](https://rdrr.io/r/base/options.html) call that restores
  the session as it is, with every table pinned to the version it uses
  now and every filter written out, so it does not depend on the
  defaults a database registers. Tables whose session settings differ
  from the database defaults are listed above it and marked with a dot.

- **Settings file**: the draft as a settings file (see
  [`write_codeminer_settings()`](https://codeminer-io.github.io/codeminer/reference/codeminer_settings_file.md)),
  which **Save draft** downloads. **Load** reads a settings file into
  the draft, so nothing changes until you apply it. Choose first what
  Load takes from the file: **Changes only**, the default, takes what
  the file's author changed and puts every other table on this
  database's latest version and default filters; **Exact copy** takes
  every table as it was when the file was written, which reproduces the
  author's results. These are the file's `changes` and `full` settings,
  `apply = "changes"` and `apply = "full"` in
  [`use_codeminer_settings()`](https://codeminer-io.github.io/codeminer/reference/codeminer_settings_file.md).
  Both replace the whole draft. The draft holds only what the database
  registers, so a table whose version in the file is not registered is
  put on its latest version, a filter value that is not registered is
  left out, and so is a filter on a column the table registers no filter
  for. All three are reported when the file is loaded. A left-out value
  matched no rows, so results are the same; a left-out column is no
  longer filtered on, so results can differ from
  [`use_codeminer_settings()`](https://codeminer-io.github.io/codeminer/reference/codeminer_settings_file.md),
  which sets it as written.

Below them is a tab for each table type and, within it, a tab for each
table, with its version and its registered filter values. `"latest"`
leaves a table on its latest version, shown alongside. The **Don't
filter** switches write `NA`, which keeps every row, including rows
whose value is missing or not registered, so it is not the same as
ticking every value.

Changes are a draft until you press **Apply to session**, which sets the
`codeminer.lookup_version`, `codeminer.relationship_version`,
`codeminer.map_version` and `codeminer.col_filters` options in this R
session. Anything that differs from the session is marked: a table, its
version, a column and each value. You can reset everything, or one
table, to the session's settings or to the database defaults. Applying
replaces the four options as a whole, so entries for tables that are not
listed are dropped.

**Done** closes the app (offering to apply unapplied changes first) and
prints the [`options()`](https://rdrr.io/r/base/options.html) call for
the session's settings in the console. Closing the browser window also
closes the app.

Run the app from the console of the R session you want to configure. Run
as a background job, it sets the options of the background process
instead, and your session is unchanged. Requires the shiny package.

## Other sources of metadata

By default the app lists the tables in the connected database. A front
end that reads the same metadata from elsewhere, such as a server, can
pass it as `metadata`: a list with any of `lookup`, `relationship` and
`mapping`, each a data frame shaped like the corresponding element of
[`get_codeminer_metadata()`](https://codeminer-io.github.io/codeminer/reference/get_codeminer_metadata.md),
including its `col_filters` column. `source` is shown in the header in
place of the database path, and `database` describes the database build
in the provenance of settings files saved from the app (see
[`get_database_description()`](https://codeminer-io.github.io/codeminer/reference/get_database_description.md)).
The app then sets the same options, so it suits any front end that reads
them.

## See also

[`get_col_filters()`](https://codeminer-io.github.io/codeminer/reference/get_col_filters.md),
[`option_version()`](https://codeminer-io.github.io/codeminer/reference/option_version.md),
[`codeminer_status()`](https://codeminer-io.github.io/codeminer/reference/codeminer_status.md).

Other Workbench management:
[`codeminer_connect()`](https://codeminer-io.github.io/codeminer/reference/codeminer_connect.md),
[`codeminer_disconnect()`](https://codeminer-io.github.io/codeminer/reference/codeminer_disconnect.md),
[`codeminer_refresh_cache()`](https://codeminer-io.github.io/codeminer/reference/codeminer_refresh_cache.md),
[`codeminer_settings_file`](https://codeminer-io.github.io/codeminer/reference/codeminer_settings_file.md),
[`codeminer_status()`](https://codeminer-io.github.io/codeminer/reference/codeminer_status.md),
[`get_col_filters()`](https://codeminer-io.github.io/codeminer/reference/get_col_filters.md),
[`option_version()`](https://codeminer-io.github.io/codeminer/reference/option_version.md),
[`with_col_filters()`](https://codeminer-io.github.io/codeminer/reference/with_col_filters.md)

## Examples

``` r
if (FALSE) { # \dontrun{
codeminer_config_app()
} # }
```
