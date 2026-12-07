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

- Documentation fixes: `preferred_description_only` defaults to `TRUE`
  and `chunk_batch_size` to 200000, as the code always did.

- New vignette
  [`vignette("configure-queries")`](https://codeminer-io.github.io/codeminer/articles/configure-queries.md):
  a task-led guide to setting table versions and column filters per
  call, per session and per script, with SNOMED CT scenarios (inactive
  concepts, inactive relationships, one module, inactive map rows).
