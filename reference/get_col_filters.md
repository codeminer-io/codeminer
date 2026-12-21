# Column filters: registered defaults, active settings, or full specification

Reads the column filters registered in the connected database's
metadata, for the table versions queries would use. Returns a nested
list keyed by table type and table key (code type, or `"from > to"` for
mappings).

## Usage

``` r
get_col_filters(
  what = c("defaults", "active", "spec"),
  lookup_version = "latest",
  relationship_version = "latest",
  map_version = "latest"
)
```

## Arguments

- what:

  What to return:

  - `"defaults"` (the default): each table's registered default
    selections, `list(col = c(values))`. This is the shape you amend and
    pass back.

  - `"active"`: what queries would apply now. For each table this is the
    `codeminer.col_filters` option's entry where set (including one set
    by
    [`with_col_filters()`](https://codeminer-io.github.io/codeminer/reference/with_col_filters.md),
    and `NA` for a table that is not filtered), else the registered
    defaults. Same shape as `"defaults"`.

  - `"spec"`: the full specification,
    `list(col = list(values = ..., defaults = ..., description = ..., value_labels = ...))`,
    useful for building filter UIs. It cannot be passed back as
    `col_filters`.

- lookup_version, relationship_version, map_version:

  The table versions to read: `"latest"` (the default, meaning the
  option's entry, else the latest version), or a named character vector
  keyed by code type (or `"from > to"` for `map_version`). A version
  must name the table it applies to, as in the options (see
  [`option_version()`](https://codeminer-io.github.io/codeminer/reference/option_version.md)).
  A key whose chosen version is not registered is left out with a
  warning.

## Value

A `codeminer_col_filters` object: a list with entries for `lookup`,
`mapping` and `relationship` (types with no filters are omitted), each a
named list keyed by code type or `"from > to"`. Empty if no database is
connected.

The `"defaults"` and `"active"` forms are accepted by the `col_filters`
argument on query functions (see
[`CODES()`](https://codeminer-io.github.io/codeminer/reference/CODES.md)),
the `codeminer.col_filters` option and
[`with_col_filters()`](https://codeminer-io.github.io/codeminer/reference/with_col_filters.md).
Each column's default is its applied value set (a column included in
full by default lists all of its values), so passing either back
unchanged reproduces the query exactly. Narrow a column by assigning a
subset (e.g.
`cf$lookup[["SNOMED CT"]]$moduleId_concept <- "999000011000001104"`),
drop a column's filter with `NA`, or clear a whole table with `NA`.

## Details

Each version of a table registers its own filters, so the result depends
on which version is read for each key. By default that is the version a
query would use: the `codeminer.*_version` option's entry for the key,
else the latest version (see
[`option_version()`](https://codeminer-io.github.io/codeminer/reference/option_version.md)).
Pass `lookup_version`, `relationship_version` or `map_version` to read
other versions.

## See also

Other Workbench management:
[`codeminer_config_app()`](https://codeminer-io.github.io/codeminer/reference/codeminer_config_app.md),
[`codeminer_connect()`](https://codeminer-io.github.io/codeminer/reference/codeminer_connect.md),
[`codeminer_disconnect()`](https://codeminer-io.github.io/codeminer/reference/codeminer_disconnect.md),
[`codeminer_refresh_cache()`](https://codeminer-io.github.io/codeminer/reference/codeminer_refresh_cache.md),
[`codeminer_settings_file`](https://codeminer-io.github.io/codeminer/reference/codeminer_settings_file.md),
[`codeminer_status()`](https://codeminer-io.github.io/codeminer/reference/codeminer_status.md),
[`option_version()`](https://codeminer-io.github.io/codeminer/reference/option_version.md),
[`with_col_filters()`](https://codeminer-io.github.io/codeminer/reference/with_col_filters.md)

## Examples

``` r
if (FALSE) { # \dontrun{
# Defaults for the versions queries use
get_col_filters()

# What the session's options make queries apply
get_col_filters("active")

# The full specification of an older SNOMED CT release
get_col_filters(
  "spec",
  lookup_version = c("SNOMED CT" = "uk_sct2mo_40.0.0")
)
} # }
```
