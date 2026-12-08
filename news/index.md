# Changelog

## codeminer 0.2.0

- New `codeminer.col_filters` option: a recipe-level column-filter
  setting that every query applies when its `col_filters` argument is
  `"default"`. It takes the same shapes as the argument, for example
  `options(codeminer.col_filters = list(relationship = list("SNOMED CT" = NA)))`
  to include inactive SNOMED CT relationships throughout a script, or
  `NA` to turn filtering off. An explicit `col_filters` argument takes
  priority over the option; nothing changes when it is unset.
  [`codeminer_status()`](https://codeminer-io.github.io/codeminer/reference/codeminer_status.md)
  shows it. A value left in `.Rprofile` from the pre-2026 flat form of
  this option is now an error at the first query.

- `codeminer_set_col_filters()` and `codeminer_clear_col_filters()` are
  removed: the option is the one session-wide setting, so there is no
  second layer to shadow it.
  [`with_col_filters()`](https://codeminer-io.github.io/codeminer/reference/with_col_filters.md)
  now works by setting the option for the duration of its expression,
  merging its entries into the current value by table key, so the
  precedence is the `col_filters` argument, then the option (or an
  enclosing
  [`with_col_filters()`](https://codeminer-io.github.io/codeminer/reference/with_col_filters.md)),
  then the metadata defaults.

- Table versions are set through the `codeminer.lookup_version`,
  `codeminer.relationship_version` and `codeminer.map_version` options,
  which now accept a named vector keyed by code type (or `"from > to"`)
  as well as a single string, e.g.
  `options(codeminer.lookup_version = c("SNOMED CT" = "uk_sct2mo_43.1.0"))`.
  `codeminer_set_version()` and `codeminer_clear_versions()` are
  removed. New
  [`option_version()`](https://codeminer-io.github.io/codeminer/reference/option_version.md)
  resolves the option for a key, so other front ends can apply the same
  setting. Adding or removing a table now drops the cached `"latest"`
  resolution for its key instead of asking you to clear it.
  [`codeminer_status()`](https://codeminer-io.github.io/codeminer/reference/codeminer_status.md)
  shows the version options and the versions `"latest"` resolved to this
  session.

- [`get_col_filters()`](https://codeminer-io.github.io/codeminer/reference/get_col_filters.md)
  now reads each table’s filters from the version a query would use (the
  version option’s entry, else the latest), instead of the last metadata
  row registered for the key. Each version of a table registers its own
  filters, so on a database with several versions of a table the old
  result could come from the wrong version, and amending and passing it
  back applied that version’s filters
  ([\#202](https://github.com/codeminer-io/codeminer/issues/202)). The
  check that warns about unknown filter columns and values uses the same
  version.

- [`get_col_filters()`](https://codeminer-io.github.io/codeminer/reference/get_col_filters.md)
  gains `what`, replacing `defaults_only`: `"defaults"` (the default, as
  before), `"spec"` (the full specification, formerly
  `defaults_only = FALSE`) and the new `"active"`, which lays the
  `codeminer.col_filters` option over the defaults to show what queries
  apply now, in the shape you can pass back. New `lookup_version`,
  `relationship_version` and `map_version` arguments read other
  versions’ filters, in the same forms as the version options.
  `default_col_filters()` is removed; use
  [`get_col_filters()`](https://codeminer-io.github.io/codeminer/reference/get_col_filters.md).

- New
  [`codeminer_config_app()`](https://codeminer-io.github.io/codeminer/reference/codeminer_config_app.md):
  a small Shiny app (shiny is a suggested package) for choosing table
  versions and column filters from those registered in the connected
  database, with a tab per table. The commands at the top follow every
  change, with copy buttons: the
  [`options()`](https://rdrr.io/r/base/options.html) call for a recipe
  (and the `col_filters` argument for one query), and a call that
  restores the current session exactly, with every table pinned to the
  version it uses now and every filter written out. Changes are marked
  per table, version, column and value, and tables whose session
  settings differ from the database defaults are listed and marked;
  resets go back to the session or the database defaults; “Don’t filter”
  switches write `NA` for a table or a column. *Apply to session* sets
  the options, and *Done* closes the app and prints the session’s
  [`options()`](https://rdrr.io/r/base/options.html) call. A front end
  that reads the table metadata from elsewhere can pass it as
  `metadata`, in the shape
  [`get_codeminer_metadata()`](https://codeminer-io.github.io/codeminer/reference/get_codeminer_metadata.md)
  returns
  ([\#200](https://github.com/codeminer-io/codeminer/issues/200)).

- Documentation fixes: `preferred_description_only` defaults to `TRUE`
  and `chunk_batch_size` to 200000, as the code always did.

- New vignette
  [`vignette("configure-queries")`](https://codeminer-io.github.io/codeminer/articles/configure-queries.md):
  a task-led guide to setting table versions and column filters per
  call, per session and per script, with SNOMED CT scenarios (inactive
  concepts, inactive relationships, one module, inactive map rows).
