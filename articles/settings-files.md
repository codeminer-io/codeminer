# Settings files

``` r

library(codeminer)

create_dummy_database()
#> ✔ Dummy database ready to use!
```

> **Who this is for:** anyone who wants results to stay the same as new
> releases are added, or to share settings with a colleague. A settings
> file is also the easiest way to keep a project’s settings in one
> place.

The settings that change query results are the table versions and the
column filters: the `codeminer.lookup_version`,
`codeminer.relationship_version`, `codeminer.map_version` and
`codeminer.col_filters` options
([`vignette("configure-queries")`](https://codeminer-io.github.io/codeminer/articles/configure-queries.md)).
Options last one session. A settings file saves them as JSON, so they
can be kept with a project’s recipes, shared with a colleague, and read
by any program.

The code type options (`codeminer.code_type`, `codeminer.map_from` and
`codeminer.map_to`) are not saved. They only fill in arguments a call
leaves out, so a colleague can use the same settings for another code
type.

## Saving and using settings

Set the options as usual, or choose them in
[`codeminer_config_app()`](https://codeminer-io.github.io/codeminer/reference/codeminer_config_app.md),
then write them to a file:

``` r

options(
  codeminer.map_version = c("Read v3 > ICD-10" = "UKB v4"),
  codeminer.col_filters = list(
    mapping = list("Read v3 > ICD-10" = list(mapping_status = "E"))
  )
)

path <- tempfile(fileext = ".json")
write_codeminer_settings(path, description = "Exact Read v3 to ICD-10 maps")
```

[`read_codeminer_settings()`](https://codeminer-io.github.io/codeminer/reference/codeminer_settings_file.md)
reads a file and checks it, without changing the session:

``` r

settings <- read_codeminer_settings(path)
settings
#> <codeminer_settings>
#> Description: Exact Read v3 to ICD-10 maps
#> Changes:
#>   map_version: Read v3 > ICD-10 = UKB v4
#>   col_filters:
#>     mapping Read v3 > ICD-10: mapping_status: E
#> Full: versions for 21 tables (applied with `apply = "full"`)
#> Written 2026-12-23T12:42:58Z from file14f5630c44194.duckdb with codeminer 0.2.0
```

[`use_codeminer_settings()`](https://codeminer-io.github.io/codeminer/reference/codeminer_settings_file.md)
sets the options from a file. Put it in a recipe’s setup block:

``` r

options(codeminer.map_version = NULL, codeminer.col_filters = NULL)

use_codeminer_settings(path)
getOption("codeminer.col_filters")
#> $mapping
#> $mapping$`Read v3 > ICD-10`
#> $mapping$`Read v3 > ICD-10`$mapping_status
#> [1] "E"
```

It replaces all four options: one the file does not set is cleared, so
the file is a complete statement of the settings. It returns the
previous options, so `options(old)` restores them:

``` r

old <- use_codeminer_settings(path)
options(old)
```

## In the app

[`codeminer_config_app()`](https://codeminer-io.github.io/codeminer/reference/codeminer_config_app.md)
reads and writes the same files
([`vignette("configure-queries")`](https://codeminer-io.github.io/codeminer/articles/configure-queries.md)
shows the app):

- The *Settings file* box shows the draft as a settings file, as you
  change it.
- *Save draft* downloads it.
- *Load* reads a file into the draft, so you can review it before *Apply
  to session*. Choose first what it takes from the file. *Changes only*,
  the default, takes what the file’s author changed and puts every other
  table on this database’s latest version and default filters. *Exact
  copy* takes every table as it was when the file was written, which
  reproduces the author’s results (see below). Both replace the whole
  draft.

A file that does not match the database is reported in the app, as it is
by
[`use_codeminer_settings()`](https://codeminer-io.github.io/codeminer/reference/codeminer_settings_file.md).
The app can only show what the database registers, so the draft differs
from the file in three ways, each named when the file is loaded: a table
whose version is not registered is put on its latest version, a filter
value that is not registered is left out, and so is a filter on a column
the table registers no filter for. An unregistered value matches no
rows, so leaving it out changes no result, and a column left with no
value still keeps no rows. A column that is left out is no longer
filtered on, so results can change.
[`use_codeminer_settings()`](https://codeminer-io.github.io/codeminer/reference/codeminer_settings_file.md)
sets all three as written.

A column’s values are written in the order the table registers them,
whatever order they were given in, so two files with the same selection
read the same.

## Changes or full

A file holds the settings twice:

- `changes` is what was changed from the database’s defaults. A table
  left on `"latest"`, or on its default filters, is left out, so it
  follows the database as new versions are added.
- `full` is every table as it was when the file was written: its version
  and its filters, written out. It is the database’s defaults at that
  time with the changes applied.

[`use_codeminer_settings()`](https://codeminer-io.github.io/codeminer/reference/codeminer_settings_file.md)
applies `changes` by default, and warns, naming each table that is no
longer as `full` has it, for example because a newer release has been
added. The warning has class `codeminer_settings_drift`. If the
database’s defaults are as they were when the file was written, there is
no warning, and the result is the same as applying `full`. Apply
`changes` to:

- refresh a codelist on a new release, keeping your choices but taking
  the latest version of everything else;
- share settings with a colleague whose database holds other versions;
- set defaults for a whole project.

Apply `full` to reproduce or audit a result exactly: every table uses
the version and filters it used when the file was written, whatever the
database’s latest versions and default filters are now:

``` r

use_codeminer_settings(path, apply = "full")
getOption("codeminer.lookup_version")
#>           BNF          DM+D        ICD-10         ICD-9       Read v2 
#>      "UKB v4"      "UKB v4"      "UKB v4"      "UKB v4"      "UKB v4" 
#> Read v2 drugs       Read v3 
#>      "UKB v4"      "UKB v4"
```

## Files that do not match the database

A file that is not a settings file, or is malformed, is refused, and the
session keeps its settings:

``` r

bad <- tempfile(fileext = ".json")
writeLines('{"format": "codeminer_settings", "format_version": 1,
  "changes": {"col_filters": {"lookup": {"ICD-10": ["E"]}}}}', bad)
use_codeminer_settings(bad)
#> Error:
#> ! /tmp/Rtmpn4MS0u/file14f5661c7b4d5.json is not a valid codeminer
#>   settings file.
#> ✖ changes$col_filters$lookup$ICD-10 must be an object or `null`.
```

Entries the database does not register (a code type, a version or a
filter value) give a warning when the file is used, not later at a
query. The file still loads, so you can use a file written against a
related database. Filter values are checked against the version the file
selects for that table:

``` r

writeLines('{"format": "codeminer_settings", "format_version": 1,
  "changes": {"lookup_version": {"ICD-10": "UKB v9"}}}', bad)
use_codeminer_settings(bad)
#> Warning: ! This settings file does not fully match the database:
#> ✖ ICD-10 (lookup): the database has no version "UKB v9" (it has "UKB v4"). It
#>   is set as written, so queries of this table will error.
```

A database may also filter a column that it did not when the file was
written, such as a new status column with a restrictive default. A
table’s filters in the file replace its defaults as a whole, so that
column would not be filtered.
[`use_codeminer_settings()`](https://codeminer-io.github.io/codeminer/reference/codeminer_settings_file.md)
warns about it: the file’s `full` settings list every column each table
could be filtered on, so a column it does not list is new, not one the
file leaves unfiltered on purpose. Add the column to the file to filter
it.

To refuse a file that does not match, rather than warn, use
`strict = TRUE`. Nothing is set if any entry is unknown or a new column
would go unfiltered:

``` r

use_codeminer_settings(bad, strict = TRUE)
#> Error:
#> ! This settings file does not match the database, so it was not applied:
#> ✖ ICD-10 (lookup): the database has no version "UKB v9" (it has "UKB v4").
#> ℹ Use `strict = FALSE` to apply it with a warning.
```

The file’s `provenance` (when and from what it was written) is for
people. It is never checked, but
[`use_codeminer_settings()`](https://codeminer-io.github.io/codeminer/reference/codeminer_settings_file.md)
says when the file was written against another build of the database.

## The format

Any program can read and write settings files. This is format version 1.

``` json
{
  "format": "codeminer_settings",
  "format_version": 1,
  "description": "Optional free text, for people",
  "changes": {
    "lookup_version": {"SNOMED CT": "uk_sct2mo_43.1.0"},
    "col_filters": {
      "lookup": {"SNOMED CT": {"active_concept": ["1"]}},
      "relationship": {"SNOMED CT": null}
    }
  },
  "full": {
    "lookup_version": {"ICD-10": "UKB v4", "SNOMED CT": "uk_sct2mo_43.1.0"},
    "relationship_version": {"SNOMED CT": "uk_sct2mo_43.1.0"},
    "map_version": {"Read v3 > ICD-10": "UKB v4"},
    "col_filters": {
      "lookup": {"SNOMED CT": {"active_concept": ["1"], "active_description": ["1"]}},
      "relationship": {"SNOMED CT": null}
    }
  },
  "provenance": {
    "written_at": "2026-12-08T11:00:00Z",
    "codeminer_version": "0.2.0",
    "source": "codeminer.duckdb",
    "database": {"built_at": "2026-12-01T09:00:00Z", "schema_version": "5"}
  }
}
```

- `format` must be `"codeminer_settings"`, and `format_version` a whole
  number. A reader refuses a `format_version` newer than it knows.
- `changes` is required. `full`, `description` and `provenance` are
  optional, and a reader ignores unknown fields with a warning.
- `changes` and `full` may each hold `lookup_version`,
  `relationship_version`, `map_version` and `col_filters`. Versions are
  an object keyed by code type (`"from > to"` for mappings, matched in
  either direction), so each version names the table it applies to. A
  version string on its own, such as `"lookup_version": "UKB v4"`, is
  refused. The one string accepted is `"latest"`, which means the same
  as leaving the field out.
- `col_filters` is keyed by table type, then by code type or
  `"from > to"`, then by column. A table’s entry replaces its default
  filters as a whole.
- Filter values are arrays of strings. One string is read as an array of
  one. Numbers are refused, because identifiers such as SNOMED CT’s
  `999000011000001104` are larger than JSON numbers hold exactly in many
  programs (a whole number below 2^53 is read with a warning).
- Files are UTF-8. A byte-order mark is ignored. Writers put the
  top-level fields in the order `format`, `format_version`,
  `description`, `changes`, `full`, `provenance`, sort the keys of every
  object below them, and end the file with a newline, so files diff
  cleanly.
- Files never hold credentials or full paths.

Absent, `null` and `[]` mean different things:

| In `changes` or `full` | Meaning | In R |
|----|----|----|
| a setting is absent | unset: latest versions, default filters | option unset |
| `"col_filters": null` | nothing is filtered | `NA` |
| a table is absent | that table keeps its default filters | entry absent |
| a table is `null` | that table is not filtered | `NA` |
| a column is absent or `null` | that column is not filtered | entry absent or `NA` |
| a column is `[]` | no value is kept: the table returns no rows | [`character()`](https://rdrr.io/r/base/character.html) |

Not filtering a column keeps every row, including rows whose value is
missing or not registered, so it is not the same as listing every value.

Take care when reading `null` in R:
[`jsonlite::fromJSON()`](https://rdrr.io/pkg/jsonlite/man/fromJSON.html)
returns `NULL` for it, and assigning `NULL` to a list element deletes
the element, which turns “don’t filter” into “use the defaults”.
[`read_codeminer_settings()`](https://codeminer-io.github.io/codeminer/reference/codeminer_settings_file.md)
converts `null` to `NA` explicitly.

### Writing a file

A reader accepts more than one spelling of the same settings, so writers
follow these rules to produce the same file for the same settings:

- In `changes`, leave out a table that is on the latest version and its
  default filters.
- In `changes`, leave an unfiltered column out of its table’s entry. A
  table whose columns are all unfiltered is written as
  [`{}`](https://rdrr.io/r/base/Paren.html).
- Write `null` for a table only when the table is unfiltered as a whole
  (`NA` for the table in R).
- Write versions as an object keyed by table, in both `changes` and
  `full`. Leave a version field out rather than write `"latest"`.
- In `full`, name every table’s version, and give each filtered table’s
  entry in full: every column the table can be filtered on, with `null`
  for a column that is not filtered.

For example, filtering the Read v3 to ICD-10 mapping on `mapping_status`
and leaving `refine_flag` unfiltered writes this entry in `changes`:

``` json
"Read v3 > ICD-10": {
  "mapping_status": ["E"]
}
```

and this one in `full`:

``` json
"Read v3 > ICD-10": {
  "block_num": null,
  "element_num": null,
  "mapping_status": ["E"],
  "refine_flag": null
}
```

`full` spells out `null` so that a reader can tell the two kinds of
missing column apart. A column written as `null` was left unfiltered on
purpose. A column that `full` does not list was not there when the file
was written: the database started filtering it later, and
[`use_codeminer_settings()`](https://codeminer-io.github.io/codeminer/reference/codeminer_settings_file.md)
warns about it.

### Examples and schema

The package includes a JSON Schema for the format, and an example file
for each of the cases a reader must handle, so other programs can test
against the same files. The `written` folder holds the exact file
[`write_codeminer_settings()`](https://codeminer-io.github.io/codeminer/reference/codeminer_settings_file.md)
produces for a few settings on the dummy database, for testing a program
that writes files. The schema is also published at
<https://codeminer-io.github.io/codeminer/codeminer-settings.schema.json>.

``` r

dir(system.file("extdata", "settings", package = "codeminer"))
#>  [1] "absent-table.json"              "absent.json"                   
#>  [3] "bom.json"                       "codeminer-settings.schema.json"
#>  [5] "empty-array.json"               "empty-table.json"              
#>  [7] "example.json"                   "format-version-2.json"         
#>  [9] "keys.json"                      "large-identifier.json"         
#> [11] "latest-version.json"            "not-settings.json"             
#> [13] "null-column.json"               "null-table.json"               
#> [15] "null-whole.json"                "number-large.json"             
#> [17] "number-small.json"              "one-value.json"                
#> [19] "README.md"                      "unknown-field.json"            
#> [21] "unnamed-version.json"           "unregistered.json"             
#> [23] "written"
```
