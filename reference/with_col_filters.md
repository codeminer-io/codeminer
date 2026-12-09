# Temporarily override column filters

Applies column filters for the duration of the supplied expression, then
restores the previous setting (even on error). This is useful when you
need different filters for a group of calls without changing the setting
for the whole session. For a single call, prefer the `col_filters`
argument on the query function itself (see
[`CODES()`](https://codeminer-io.github.io/codeminer/reference/CODES.md))
— it has the same semantics, scoped to that call.

## Usage

``` r
with_col_filters(col_filters, code)
```

## Arguments

- col_filters:

  The filters to apply: a type-layered list or
  [`get_col_filters()`](https://codeminer-io.github.io/codeminer/reference/get_col_filters.md)
  object (each table entry replaces that table's current filters
  wholesale), or `NULL` / `NA` for no filtering at all.

- code:

  Code to execute with the temporary filters. The scope covers query
  *construction*: every codeminer read made while `code` evaluates
  resolves against the temporary filters.

## Value

The result of evaluating `code`.

## Details

Note the argument order (filters first, code last, as in
`withr::with_*()`): wrap the expression rather than piping into this
function.

The function works through the `codeminer.col_filters` option: it merges
`col_filters` into the option's current value by table key, sets the
option for the duration of `code`, and restores the previous value
afterwards. Tables `col_filters` does not name keep whatever the option
or the metadata defaults give them. Because the option is the mechanism,
the scope applies to any code that reads the option, not just to the
query functions in this package. See
[`vignette("configure-queries")`](https://codeminer-io.github.io/codeminer/articles/configure-queries.md).

## See also

[`get_col_filters()`](https://codeminer-io.github.io/codeminer/reference/get_col_filters.md),
[`codeminer_status()`](https://codeminer-io.github.io/codeminer/reference/codeminer_status.md)

Other Workbench management:
[`codeminer_config_app()`](https://codeminer-io.github.io/codeminer/reference/codeminer_config_app.md),
[`codeminer_connect()`](https://codeminer-io.github.io/codeminer/reference/codeminer_connect.md),
[`codeminer_disconnect()`](https://codeminer-io.github.io/codeminer/reference/codeminer_disconnect.md),
[`codeminer_refresh_cache()`](https://codeminer-io.github.io/codeminer/reference/codeminer_refresh_cache.md),
[`codeminer_settings_file`](https://codeminer-io.github.io/codeminer/reference/codeminer_settings_file.md),
[`codeminer_status()`](https://codeminer-io.github.io/codeminer/reference/codeminer_status.md),
[`get_col_filters()`](https://codeminer-io.github.io/codeminer/reference/get_col_filters.md),
[`option_version()`](https://codeminer-io.github.io/codeminer/reference/option_version.md)

## Examples

``` r
if (FALSE) { # \dontrun{
# Temporarily include inactive SNOMED concepts
with_col_filters(
  list(lookup = list("SNOMED CT" = list(active_concept = c("0", "1")))),
  CODES("all", type = "SNOMED CT")
)

# Temporarily disable all filtering
with_col_filters(NA, CODES("all", type = "SNOMED CT"))
} # }
```
