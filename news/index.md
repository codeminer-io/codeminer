# Changelog

## codeminer 0.2.0

- Conditions about the database itself now have the class
  `codeminer_database_condition`, alongside `codeminer_message` or
  `codeminer_error`: the “Using database at …” and “No database at …
  yet” messages, and the errors for a database that is not found or is
  at an unsupported schema version. A program that passes codeminer’s
  conditions on to its own users can now tell them from conditions about
  the query with one handler. Their text includes the database’s path.
  See
  [`?codeminer_connect`](https://codeminer-io.github.io/codeminer/reference/codeminer_connect.md)
  ([\#220](https://github.com/codeminer-io/codeminer/issues/220)).

- A settings file’s two sets of settings have plainer names: `changes`
  (was `settings`) is what was changed from the database’s defaults, and
  `full` (was `resolved`) is every table as it was when the file was
  written.
  [`read_codeminer_settings()`](https://codeminer-io.github.io/codeminer/reference/codeminer_settings_file.md)
  returns them under the same names. The format has not been in a
  release, so it stays at version 1, and a file written with the earlier
  names is refused. The entries below use the earlier names.

- [`use_codeminer_settings()`](https://codeminer-io.github.io/codeminer/reference/codeminer_settings_file.md)
  gains `apply`, which names the set to apply: `apply = "changes"` (the
  default) or `apply = "full"`. It replaces `pinned`, which is removed:
  `pinned = TRUE` is now `apply = "full"`. In
  [`codeminer_config_app()`](https://codeminer-io.github.io/codeminer/reference/codeminer_config_app.md)
  the two Load choices are **Changes only** and **Exact copy**.

- [`codeminer_config_app()`](https://codeminer-io.github.io/codeminer/reference/codeminer_config_app.md)
  now says in plain words what Load takes from a settings file. The
  “Load pinned versions” switch is replaced by two choices, each with a
  description: **Changes only (as set)**, the default, and **Exact copy
  (pinned)**. They are `pinned = FALSE` and `pinned = TRUE` in
  [`use_codeminer_settings()`](https://codeminer-io.github.io/codeminer/reference/codeminer_settings_file.md).
  A line beneath says that both replace the whole draft. Loading a file
  with no `resolved` record as an exact copy now explains why it cannot,
  and what to do. The app’s other messages say “the database does not
  have” a version or value where they said it “does not register” one
  ([\#235](https://github.com/codeminer-io/codeminer/issues/235)).

- [`use_codeminer_settings()`](https://codeminer-io.github.io/codeminer/reference/codeminer_settings_file.md)
  now warns, where it used to give a message, when a file applied with
  `pinned = FALSE` leaves a table on a different version or different
  filters from those the file recorded when it was written. A message is
  easy to miss in a script, and results then differ from the author’s
  without notice. The warning has class `codeminer_settings_drift`, so
  it can be handled or silenced by class. `pinned = FALSE` stays the
  default, and nothing that is set has changed
  ([\#236](https://github.com/codeminer-io/codeminer/issues/236)).

- The warning given when a settings file does not match the database is
  reworded. Each line now says what does not match and what was done
  about it, as in
  `mv (lookup): the database has no version "v9" (it has "v1", "v2"). The latest version is used instead.`
  The closing paragraph that listed every rule, whichever applied, has
  gone. This covers
  [`use_codeminer_settings()`](https://codeminer-io.github.io/codeminer/reference/codeminer_settings_file.md)
  and loading a file into
  [`codeminer_config_app()`](https://codeminer-io.github.io/codeminer/reference/codeminer_config_app.md).
  A table named for both a version and a filter that the database does
  not have is now reported once
  ([\#238](https://github.com/codeminer-io/codeminer/issues/238)).

- Loading a settings file into
  [`codeminer_config_app()`](https://codeminer-io.github.io/codeminer/reference/codeminer_config_app.md)
  now says when it leaves out a filter on a column the table registers
  no filter for. The app draws only registered filter columns, so such a
  column never reached the draft, and the table was then not filtered on
  it, with no message.
  [`use_codeminer_settings()`](https://codeminer-io.github.io/codeminer/reference/codeminer_settings_file.md)
  sets the column as written, so the two could give different results
  without saying so
  ([\#238](https://github.com/codeminer-io/codeminer/issues/238)).

- A column’s filter values are now kept in the order the table registers
  them: in the app’s draft when a file is loaded, and in the file
  [`write_codeminer_settings()`](https://codeminer-io.github.io/codeminer/reference/codeminer_settings_file.md)
  writes. The values selected are the same. Before, the file written
  from the app could differ according to which tables had been opened,
  and a file written from the console followed the order the values were
  typed in
  ([\#238](https://github.com/codeminer-io/codeminer/issues/238)).

- A session whose version option names a version the database does not
  register is now described as it is. Queries of such a table error, but
  three reports treated it as being on its latest version
  ([\#234](https://github.com/codeminer-io/codeminer/issues/234)):

  - [`write_codeminer_settings()`](https://codeminer-io.github.io/codeminer/reference/codeminer_settings_file.md)
    recorded the latest version and its filters in the file’s `resolved`
    layer. It now records the version the session holds, with no filters
    for that table, and warns.
  - [`codeminer_config_app()`](https://codeminer-io.github.io/codeminer/reference/codeminer_config_app.md)
    said the session used the database defaults, and its session command
    named the latest version. The command now shows the version held,
    the table is marked as changed, and a note says that queries of it
    error until a version is chosen and applied.
  - [`use_codeminer_settings()`](https://codeminer-io.github.io/codeminer/reference/codeminer_settings_file.md)
    checked that table’s filter values against the latest version and
    named that version in its warning. It now reports only that the
    version is not registered.

  Also, when a file’s `resolved` record names a version the database
  does not register, the message about tables that now resolve
  differently no longer suggests `pinned = TRUE`, which would set a
  version that errors.

- `get_col_filters("active")`, the `resolved` layer written by
  [`write_codeminer_settings()`](https://codeminer-io.github.io/codeminer/reference/codeminer_settings_file.md)
  and
  [`codeminer_config_app()`](https://codeminer-io.github.io/codeminer/reference/codeminer_config_app.md)
  no longer report a mapping filter on a table it does not apply to.
  Where a pair has a mapping table registered in each direction, a
  filter keyed `"from > to"` applies only to the table registered that
  way round, and the other table keeps its own filters. Queries already
  worked like this, but the three reports showed the filter on both
  tables, so loading such a settings file with `pinned = TRUE` changed
  the second table’s results. A filter is also now checked against the
  columns and values of the table in its own direction. A pair with one
  registered table is unchanged
  ([\#225](https://github.com/codeminer-io/codeminer/issues/225)).

- Breaking change: the `lookup_version`, `relationship_version` and
  `map_version` arguments of
  [`get_col_filters()`](https://codeminer-io.github.io/codeminer/reference/get_col_filters.md)
  must now name the table each version applies to, as the version
  options and settings files must. One unnamed string used to be read as
  that version for every table of the type, and left out, with a
  warning, every table that does not register it. It is now an error of
  class `codeminer_version_option_invalid`. Name the table instead, as
  in `lookup_version = c("ICD-10" = "UKB v5")`. `"latest"` on its own is
  still accepted. The version arguments of the query functions are
  unchanged: each reads one table, so a single string there is
  unambiguous
  ([\#233](https://github.com/codeminer-io/codeminer/issues/233)).

- [`codeminer_config_app()`](https://codeminer-io.github.io/codeminer/reference/codeminer_config_app.md)
  now says that no database is attached, and where it looked, when there
  is none. It used to fail with “Error in
  [`basename()`](https://rdrr.io/r/base/basename.html): a character
  vector argument expected”. The condition has class
  `codeminer_config_app_no_database`.
  [`codeminer_connect()`](https://codeminer-io.github.io/codeminer/reference/codeminer_connect.md),
  called without a path, also no longer says “Using database at …” for a
  path that holds no database: it says there is none there yet and that
  none is attached
  ([\#230](https://github.com/codeminer-io/codeminer/issues/230)).

- Breaking change: a version in the `codeminer.lookup_version`,
  `codeminer.relationship_version` and `codeminer.map_version` options,
  and in the same fields of a settings file, must now name the table it
  applies to. One unnamed string used to mean that version for every
  table, which only works when every table registers a version of that
  name, and otherwise failed at some later query. It is now an error of
  class `codeminer_version_option_invalid` at the first query that reads
  the option, and a settings file that holds one is refused with class
  `codeminer_settings_invalid`. Name the table instead:

  ``` r

  # Before
  options(codeminer.lookup_version = "UKB v4")
  # Now
  options(codeminer.lookup_version = c("ICD-10" = "UKB v4"))
  ```

  ``` json
  "lookup_version": {"ICD-10": "UKB v4"}
  ```

  `"latest"` is still accepted on its own, and in a settings file reads
  as if the field were left out. The settings file format stays at
  version 1; in the JSON Schema each version field is now `"latest"` or
  an object keyed by table. The example file `every-key.json` is
  replaced by `unnamed-version.json`, an example of a file that is
  refused, and `latest-version.json` is new. The `*_version` arguments
  of the query functions are unchanged.

- Loading a settings file into
  [`codeminer_config_app()`](https://codeminer-io.github.io/codeminer/reference/codeminer_config_app.md)
  now leaves out filter values the database does not register, and says
  so. Such a value used to stay in the draft until its table was looked
  at, when it went without a message, because the app only has tick
  boxes for registered values. The settings applied, and the file **Save
  draft** wrote, so depended on which tables had been opened. Now the
  warning shown at Load says an unknown value is left out of the draft,
  and the “Loaded … into the draft” message names the values, and any
  column left with no value. That column keeps an empty selection, so it
  still returns no rows, as the unregistered value did. Values are
  checked against the version the draft ends up on. No query result
  changes, and
  [`use_codeminer_settings()`](https://codeminer-io.github.io/codeminer/reference/codeminer_settings_file.md)
  still sets the values as written
  ([\#229](https://github.com/codeminer-io/codeminer/issues/229)).

- **Apply to session** in
  [`codeminer_config_app()`](https://codeminer-io.github.io/codeminer/reference/codeminer_config_app.md)
  no longer shows the warning about column filters that do not match the
  registered tables twice. It was shown twice whenever the draft held an
  unregistered filter value, as it could after loading a file, and still
  can when the session’s options name one as the app opens.

- A settings file that cannot be read is reported more plainly. A file
  that is not JSON is said to be “not valid JSON”, with the first line
  of the parser’s message rather than all of it, an empty file is said
  to be empty, and a binary file is said not to be a text file. In
  [`codeminer_config_app()`](https://codeminer-io.github.io/codeminer/reference/codeminer_config_app.md),
  the message names the file chosen, not the temporary copy it was read
  from. The condition classes are unchanged.

- [`use_codeminer_settings()`](https://codeminer-io.github.io/codeminer/reference/codeminer_settings_file.md)
  no longer reports that a table is on its latest version when the file
  gives it a version the database does not register. That version is set
  as written, so a query of the table errors, as the warning says, but
  the report of tables that “now resolve differently” read, for example,
  `version "v9" then, "v2" now`. The report now compares the file’s
  record with what was set. A table is left out if the record names the
  same unregistered version, since nothing changed and the warning
  covers it. Otherwise the line says the version is not registered and
  errors at the query. Its filters are not compared.
  [`codeminer_config_app()`](https://codeminer-io.github.io/codeminer/reference/codeminer_config_app.md),
  which does put such a table on its latest version, is unchanged.

- Loading a settings file into
  [`codeminer_config_app()`](https://codeminer-io.github.io/codeminer/reference/codeminer_config_app.md)
  now says what happens to a version the database does not register. The
  warning said such a version “errors at the query”, which is true of
  [`use_codeminer_settings()`](https://codeminer-io.github.io/codeminer/reference/codeminer_settings_file.md)
  but not of the app: the app puts that table on its latest version in
  the draft, so no query errors. The warning shown in the app now says
  so, and the “Loaded … into the draft” message names the tables put on
  the latest version. The warning from
  [`use_codeminer_settings()`](https://codeminer-io.github.io/codeminer/reference/codeminer_settings_file.md)
  and what either does with the file are unchanged.

- [`vignette("settings-files")`](https://codeminer-io.github.io/codeminer/articles/settings-files.md)
  now says what a program that writes a settings file should produce, in
  a new “Writing a file” section, and the package includes the exact
  files
  [`write_codeminer_settings()`](https://codeminer-io.github.io/codeminer/reference/codeminer_settings_file.md)
  produces for a few settings on the dummy database, so other writers
  can be tested against them
  (`system.file("extdata", "settings", "written", package = "codeminer")`).
  There is also a new reading example, `empty-table.json`, and the JSON
  Schema is published on the package website at the address in its
  `$id`. The format and the files
  [`write_codeminer_settings()`](https://codeminer-io.github.io/codeminer/reference/codeminer_settings_file.md)
  writes are unchanged.

- [`DESCRIPTION_CHUNK()`](https://codeminer-io.github.io/codeminer/reference/DESCRIPTION_CHUNK.md),
  [`CODES_LIKE_CHUNK()`](https://codeminer-io.github.io/codeminer/reference/CODES_LIKE_CHUNK.md)
  and
  [`CODES_ALL_CHUNK()`](https://codeminer-io.github.io/codeminer/reference/CODES_ALL_CHUNK.md)
  now work on a database stored as a folder of `.duckdb` files. They
  failed there with a DuckDB error about a missing `rowid` column,
  because a folder database exposes each table through a view. On a
  folder of parquet files, which have no `rowid`, they now stop with a
  clear error of class `codeminer_chunking_unsupported`; the check meant
  to do this never ran.

- [`get_codeminer_metadata()`](https://codeminer-io.github.io/codeminer/reference/get_codeminer_metadata.md)
  now says which version of each table is the latest. Each data frame it
  returns has a new logical column, `is_latest`, that is `TRUE` on the
  version `"latest"` means for that code type (or `from` and `to` pair,
  for mappings). It is worked out from the registered versions each time
  and is not stored, so adding a release changes no existing row. Code
  that expects the exact set of columns needs to allow for the new one.

- The “latest” version of a table is now chosen by comparing every
  number in the version names, not only the first. Names such as
  `uk_sct2mo_42.4.0_...` and `uk_sct2mo_43.1.0_...`, `OPCS-4.9` and
  `OPCS-4.10`, or `v1.2` and `v1.10` share their first number, so the
  earlier rule returned whichever version was registered first. This
  changes results only where a database holds several versions of one
  table and no version is set: such calls may now use a different, later
  version. Set a version with the `*_version` arguments or options to
  keep an earlier one.

- Functions that take or return many codes are much faster. The code
  inputs to
  [`CODES()`](https://codeminer-io.github.io/codeminer/reference/CODES.md),
  [`MAP()`](https://codeminer-io.github.io/codeminer/reference/MAP.md),
  [`CHILDREN()`](https://codeminer-io.github.io/codeminer/reference/parent_child_retrieval.md),
  [`PARENTS()`](https://codeminer-io.github.io/codeminer/reference/parent_child_retrieval.md)
  and the other code-set functions were parsed one at a time, about 0.2
  ms each, and
  [`CHILDREN()`](https://codeminer-io.github.io/codeminer/reference/parent_child_retrieval.md),
  [`PARENTS()`](https://codeminer-io.github.io/codeminer/reference/parent_child_retrieval.md)
  and
  [`DESCRIPTION()`](https://codeminer-io.github.io/codeminer/reference/DESCRIPTION.md)
  parse every code they find when they look up descriptions. Parsing is
  now vectorised: 100,000 codes take well under a second instead of
  about 20. Results are unchanged.

- Long lists of codes are matched with a join instead of an SQL
  `IN (...)` list.
  [`CODES()`](https://codeminer-io.github.io/codeminer/reference/CODES.md),
  [`MAP()`](https://codeminer-io.github.io/codeminer/reference/MAP.md),
  [`CHILDREN()`](https://codeminer-io.github.io/codeminer/reference/parent_child_retrieval.md),
  [`PARENTS()`](https://codeminer-io.github.io/codeminer/reference/parent_child_retrieval.md),
  [`DESCRIPTION()`](https://codeminer-io.github.io/codeminer/reference/DESCRIPTION.md),
  the attributes functions and
  [`get_relationship_tree()`](https://codeminer-io.github.io/codeminer/reference/get_relationship_tree.md)
  register a list of more than 5,000 codes as a temporary view on the
  connection and join to it, which avoids writing every code into the
  query text. On a SNOMED CT release,
  [`CHILDREN()`](https://codeminer-io.github.io/codeminer/reference/parent_child_retrieval.md)
  of a concept with 138,000 descendants takes under 2 seconds instead of
  about 5. Shorter lists are queried as before, results are unchanged,
  and nothing is written to the database files.

- An `NA` among the codes passed to these functions now fails with a
  clear error (class `codeminer_na_code_input`) instead of “missing
  value where TRUE/FALSE needed”.

- [`read_snomed_ct_uk_monolith()`](https://codeminer-io.github.io/codeminer/reference/read_snomed_ct_uk_monolith.md)
  and the other zip readers
  ([`read_icd10_trud()`](https://codeminer-io.github.io/codeminer/reference/read_icd10_trud.md),
  [`read_opcs4_trud()`](https://codeminer-io.github.io/codeminer/reference/read_opcs4_trud.md),
  [`read_read2_trud()`](https://codeminer-io.github.io/codeminer/reference/read_read2_trud.md),
  [`read_read3_trud()`](https://codeminer-io.github.io/codeminer/reference/read_read3_trud.md),
  [`read_nhs_data_migration()`](https://codeminer-io.github.io/codeminer/reference/read_nhs_data_migration.md)
  and
  [`read_nhsbsa_bnf_snomed()`](https://codeminer-io.github.io/codeminer/reference/read_nhsbsa_bnf_snomed.md))
  now extract each zip into a fresh temporary folder and remove it when
  done. Reading a second release in the same session no longer fails
  with “Multiple directories found in extracted zip”, and the extracted
  files no longer stay on disk until the session ends.

- [`read_snomed_ct_uk_monolith()`](https://codeminer-io.github.io/codeminer/reference/read_snomed_ct_uk_monolith.md)
  and
  [`add_snomed_ct_uk_monolith()`](https://codeminer-io.github.io/codeminer/reference/add_snomed_ct_uk_monolith.md)
  now default to `tables = NULL`. Early UK Monolith releases (for
  example 32.11.0) ship map snapshot files with headers only; with the
  default, the ICD-10 and OPCS-4 mapping tables are then skipped with a
  warning naming the release, instead of failing. Asking for a mapping
  table by name for such a release is an error that suggests
  `tables = c("sct_lookup", "sct_relationship")`. Map files that have
  rows, but none for the ICD-10 refset, still fail as before, and an
  explicit `.opcs4_refset_id` with no rows now fails in the same way
  rather than storing an empty mapping table.

- New
  [`get_database_description()`](https://codeminer-io.github.io/codeminer/reference/get_database_description.md)
  returns the database’s build record (`built_at`, `schema_version`,
  `built_with_codeminer_version` and `built_with_sha`), the fields
  settings files record in their provenance.
  [`codeminer_config_app()`](https://codeminer-io.github.io/codeminer/reference/codeminer_config_app.md)
  gains a `database` argument, like
  [`write_codeminer_settings()`](https://codeminer-io.github.io/codeminer/reference/codeminer_settings_file.md),
  so front ends that supply their own `metadata` can record the build in
  files saved from the app too.

- The folder layout with per-table `.duckdb` files is now called
  `duckdb_folder` (it was `codeminer_folder`), to match `duckdb_file`,
  `parquet_folder` and `build_database(format = "duckdb")`. A folder
  database stamped with the old name is not recognised; rebuild it.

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

- New settings files:
  [`write_codeminer_settings()`](https://codeminer-io.github.io/codeminer/reference/codeminer_settings_file.md)
  saves the table versions and column filters as JSON,
  [`read_codeminer_settings()`](https://codeminer-io.github.io/codeminer/reference/codeminer_settings_file.md)
  reads and checks a file without changing the session, and
  [`use_codeminer_settings()`](https://codeminer-io.github.io/codeminer/reference/codeminer_settings_file.md)
  sets the four options from it. A file records the settings as set, and
  what every table resolved to when it was written, which
  `pinned = TRUE` applies for an exact rerun; otherwise tables that now
  resolve differently are reported. A malformed file is refused and sets
  nothing; entries the database does not register warn when the file is
  used, as do columns the database now filters by default that the
  file’s filters would leave unfiltered; `strict = TRUE` makes these
  errors instead. JSON `null` means “don’t filter” (`NA`) and is never
  dropped, identifiers are always written as strings, and keys are
  sorted at every depth, so files diff cleanly.
  [`codeminer_config_app()`](https://codeminer-io.github.io/codeminer/reference/codeminer_config_app.md)
  can save its draft as a file and load one, and shows the draft as
  JSON. Example files for each edge case and a JSON Schema are in
  `inst/extdata/settings/`, and
  [`vignette("settings-files")`](https://codeminer-io.github.io/codeminer/articles/settings-files.md)
  describes the format. jsonlite moves from Suggests to Imports
  ([\#205](https://github.com/codeminer-io/codeminer/issues/205)).

- Documentation fixes: `preferred_description_only` defaults to `TRUE`
  and `chunk_batch_size` to 200000, as the code always did.

- New vignette
  [`vignette("configure-queries")`](https://codeminer-io.github.io/codeminer/articles/configure-queries.md):
  a task-led guide to setting table versions and column filters per
  call, per session and per script, with SNOMED CT scenarios (inactive
  concepts, inactive relationships, one module, inactive map rows).
