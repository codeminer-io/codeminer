# Configuring versions and filters

``` r

library(codeminer)

create_dummy_database()
#> ✔ Dummy database ready to use!
```

> **Who this is for:** anyone who needs a version or filter other than
> the default. If the defaults suit you,
> [`vignette("codeminer")`](https://codeminer-io.github.io/codeminer/articles/codeminer.md)
> is enough.

Every query function has sensible defaults: the latest version of each
table, and the column filters the table author registered (active SNOMED
CT relationships, assured mappings, and so on). This guide is about
changing those defaults when a piece of work needs something else, and
about doing it once rather than on every call.

## Choose them in the app

The easiest way to see and change the settings is the app. Run it from
the console of the session you want to configure (it needs the shiny
package):

``` r

codeminer_config_app()
```

![The app, showing the filters for the Read v3 to ICD-10
map](figures/config-app.png)

The app, showing the filters for the Read v3 to ICD-10 map

- Pick a table on the left, under the lookup, relationship or mapping
  tab. The app shows the versions the database holds and, for each
  filterable column, the values with their meanings. Tick the values to
  keep, or turn a column’s filter off.
- As you go, the app writes your choices as an
  [`options()`](https://rdrr.io/r/base/options.html) call (*Draft*), the
  same filters as a `col_filters` argument for one query, and a settings
  file (*Settings file*). Only settings that differ from the defaults
  are written, and “Don’t filter” writes `NA`.
- *Apply to session* sets the options in your R session. *Done* closes
  the app and prints the call, ready to paste into a script’s setup
  block.
- *Save draft* saves the settings as a file, to keep with a project or
  share, and *Load* reads one back. See
  [`vignette("settings-files")`](https://codeminer-io.github.io/codeminer/articles/settings-files.md).

The rest of this guide shows the code the app writes, for scripts and
for one-off queries.

## Three places to set things

Each setting can be made at three levels. The narrowest one that names a
table wins:

| Level | Versions | Column filters |
|----|----|----|
| One call | `lookup_version =`, `relationship_version =`, `map_version =` | `col_filters =` |
| An expression | — | [`with_col_filters()`](https://codeminer-io.github.io/codeminer/reference/with_col_filters.md) |
| The session or a script | `options(codeminer.lookup_version = ...)` etc. | `options(codeminer.col_filters = ...)` |

For column filters, the first of these that is set wins, per table:

1.  the `col_filters` argument on the call
2.  the `codeminer.col_filters` option, which
    [`with_col_filters()`](https://codeminer-io.github.io/codeminer/reference/with_col_filters.md)
    sets for the duration of an expression
3.  the default filters registered in the database

For table versions, likewise per code type:

1.  the version argument on the call (`lookup_version =` etc.)
2.  the `codeminer.*_version` option’s entry for the code type
3.  the latest registered version

The options a script can set, all read when a query runs:

| Option | Default | Used for |
|----|----|----|
| `codeminer.code_type` | unset | `type` on lookup and relationship queries (not [`MAP()`](https://codeminer-io.github.io/codeminer/reference/MAP.md)) |
| `codeminer.map_from`, `codeminer.map_to` | unset | `from` and `to` in [`MAP()`](https://codeminer-io.github.io/codeminer/reference/MAP.md) |
| `codeminer.lookup_version` | unset | `lookup_version`: a named vector with a version per code type |
| `codeminer.relationship_version` | unset | `relationship_version`, likewise |
| `codeminer.map_version` | unset | `map_version` in [`MAP()`](https://codeminer-io.github.io/codeminer/reference/MAP.md), keyed `"from > to"` |
| `codeminer.col_filters` | unset | `col_filters`, when a call leaves it at `"default"` |
| `codeminer.max_traversal_nodes` | `20000` | `max_nodes` on hierarchy queries |
| `codeminer.max_tree_codes` | `10000` | `max_codes` in [`get_relationship_tree()`](https://codeminer-io.github.io/codeminer/reference/get_relationship_tree.md) |

Put the options at the top of a script, in the same block that attaches
the package, so anyone reading the script sees what every result depends
on.
[`codeminer_status()`](https://codeminer-io.github.io/codeminer/reference/codeminer_status.md)
prints the options in force and the versions `"latest"` resolved to.

## Use a specific table version

A database can hold several versions of a lookup, relationship or
mapping table. `"latest"` means the version whose string contains the
largest number (alphabetical order when a version has no digits). It is
resolved once per session and cached, with a message the first time, so
a script is consistent; but a result you want to reproduce later should
name its version.

As the value of a version argument or option, `"latest"` means “no
choice here”: the option’s entry applies if there is one, and the latest
version otherwise.

``` r

# What is in the database. `is_latest` marks the version that "latest"
# means for each code type
get_codeminer_metadata("lookup")[, c("code_type", "lookup_version", "is_latest")]
#>       code_type lookup_version is_latest
#> 1           BNF         UKB v4      TRUE
#> 2          DM+D         UKB v4      TRUE
#> 3         ICD-9         UKB v4      TRUE
#> 4        ICD-10         UKB v4      TRUE
#> 5       Read v2         UKB v4      TRUE
#> 6 Read v2 drugs         UKB v4      TRUE
#> 7       Read v3         UKB v4      TRUE

# One code type on a particular version; others stay on "latest"
options(codeminer.lookup_version = c("ICD-10" = "UKB v4"))
option_version("lookup", "ICD-10")
#> [1] "UKB v4"
option_version("lookup", "Read v3")
#> [1] "latest"
codeminer_status()
#> ℹ Workbench active
#>   Database: /tmp/RtmpWuJrfZ/file126c055a132da.duckdb
#> ℹ Option `codeminer.lookup_version`:
#>   "ICD-10" = "UKB v4"

options(codeminer.lookup_version = NULL)
```

A version in an option must name the table it applies to. Version names
come from each source’s release, so one name rarely exists for every
table, and an unnamed string other than `"latest"` is an error at the
first query that reads the option:

``` r

options(codeminer.lookup_version = "UKB v4")
CODES("E10", type = "ICD-10")
#> Error in `getOption()`:
#> ! Invalid `codeminer.lookup_version` option.
#> ✖ A version must name the table it applies to; got "UKB v4" without a name.
#> ℹ For example, `c("ICD-10" = "UKB v4")`.
```

To put several tables on one version, name each of them:

``` r

options(codeminer.lookup_version = c("ICD-10" = "UKB v4", "Read v3" = "UKB v4"))
```

An explicit `lookup_version =` argument always wins over the option.

### Recording the versions a recipe used

Over a local database,
[`codeminer_status()`](https://codeminer-io.github.io/codeminer/reference/codeminer_status.md)
lists the versions `"latest"` resolved to in this session. Everywhere,
[`get_codeminer_metadata()`](https://codeminer-io.github.io/codeminer/reference/get_codeminer_metadata.md)
lists the registered versions, so a recipe can record what it ran
against by printing the rows for the code types it used, or by naming
the versions in its setup block as above.

## The SNOMED CT filters

The remaining scenarios are about SNOMED CT, whose tables carry `active`
flags that are filtered by default. The dummy database used in this
vignette has no SNOMED CT, so the evaluated examples register a tiny
table shaped like it, and each one is followed by the command to run
against a real database. Discover a real database’s filters with:

``` r

get_col_filters("spec")
```

On a database built from the UK SNOMED CT release that returns, among
others:

| Table | Column | Values | Default |
|----|----|----|----|
| `lookup` / `"SNOMED CT"` | `active_concept` | `0`, `1` | both |
| `lookup` / `"SNOMED CT"` | `active_description` | `0`, `1` | `1` |
| `lookup` / `"SNOMED CT"` | `moduleId_concept` | the release’s module ids | all of them |
| `relationship` / `"SNOMED CT"` | `active` | `0`, `1` | `1` |
| `mapping` / `"SNOMED CT > ICD-10"` and others | `active` | `0`, `1` | `1` |

``` r

# A lookup shaped like the SNOMED CT one: concepts and descriptions carry
# active flags, and each concept belongs to a module.
demo <- data.frame(
  code = c("100", "100", "200", "300", "D1", "D2", "DF1"),
  description = c(
    "Warfarin", "Warfarin (old term)", "Heparin", "Aspirin",
    "Anticoagulant", "Antiplatelet", "Oral tablet"
  ),
  active_concept = c("1", "1", "0", "1", "1", "1", "1"),
  active_description = c("1", "0", "1", "1", "1", "1", "1"),
  module = c("core", "core", "core", "drug", "core", "core", "core")
)
add_lookup_table(
  demo,
  lookup_metadata(
    "Demo SCT",
    col_filters = list(
      active_concept = list(
        values = c("0", "1"),
        defaults = c("0", "1"),
        description = "Whether the concept is active in the release."
      ),
      active_description = list(
        values = c("0", "1"),
        defaults = "1",
        description = "Whether the description (term) is active."
      ),
      module = list(
        values = c("core", "drug"),
        defaults = c("core", "drug"),
        description = "Module the concept belongs to."
      )
    )
  )
)
#> ✔ Lookup table Demo SCT_v0 added successfully.
```

### Include inactive descriptions, or restrict to one module

By default each concept returns with its active descriptions only. To
see retired terms as well, un-filter `active_description`; to work with
the UK drug extension only, narrow the module column. Both are
table-keyed entries under `lookup`:

``` r

# Default: active descriptions
CODES("all", type = "Demo SCT", preferred_description_only = FALSE)
#> ℹ Using "v0" as the latest lookup version for "Demo SCT".
#> <codeminer_codelist>: 6 codes
#> 
#> Code type: "Demo SCT"
#> # A tibble: 6 × 3
#>   code  description   code_type
#>   <chr> <chr>         <chr>    
#> 1 100   Warfarin      Demo SCT 
#> 2 200   Heparin       Demo SCT 
#> 3 300   Aspirin       Demo SCT 
#> 4 D1    Anticoagulant Demo SCT 
#> 5 D2    Antiplatelet  Demo SCT 
#> 6 DF1   Oral tablet   Demo SCT

# Retired terms too, for this call
CODES(
  "all",
  type = "Demo SCT",
  preferred_description_only = FALSE,
  col_filters = list(lookup = list("Demo SCT" = list(active_description = NA)))
)
#> <codeminer_codelist>: 7 codes
#> Code type: "Demo SCT"
#> # A tibble: 7 × 3
#>   code  description         code_type
#>   <chr> <chr>               <chr>    
#> 1 100   Warfarin            Demo SCT 
#> 2 100   Warfarin (old term) Demo SCT 
#> 3 200   Heparin             Demo SCT 
#> 4 300   Aspirin             Demo SCT 
#> 5 D1    Anticoagulant       Demo SCT 
#> 6 D2    Antiplatelet        Demo SCT 
#> 7 DF1   Oral tablet         Demo SCT

# One module only, for the whole script
options(
  codeminer.col_filters = list(lookup = list("Demo SCT" = list(module = "drug")))
)
CODES("all", type = "Demo SCT")
#> <codeminer_codelist>: 1 code
#> Code type: "Demo SCT"
#> # A tibble: 1 × 3
#>   code  description code_type
#>   <chr> <chr>       <chr>    
#> 1 300   Aspirin     Demo SCT

options(codeminer.col_filters = NULL)
```

Note what the second call did: an entry for a table *replaces* that
table’s default filters wholesale, so naming only
`active_description = NA` also dropped the default `module` filter. That
is harmless here, because the module default includes every value, but
when a table has several restrictive defaults start from
[`get_col_filters()`](https://codeminer-io.github.io/codeminer/reference/get_col_filters.md)
and amend it (see
[`vignette("col_filters")`](https://codeminer-io.github.io/codeminer/articles/col_filters.md),
“Amending filters”).

On a real database:

``` r

# Retired descriptions too
options(codeminer.col_filters = list(
  lookup = list("SNOMED CT" = list(active_description = NA))
))

# UK drug extension only
options(codeminer.col_filters = list(
  lookup = list("SNOMED CT" = list(moduleId_concept = "999000011000001104"))
))
```

### Include inactive relationships

Relationships carry an `active` flag and queries use active ones by
default. That is right for a current hierarchy, but it hides retired
links: a product withdrawn years ago still appears in old records, and
its “has active ingredient” relationship is inactive, so a prescription
list built from ingredients misses it. Un-filter the relationship table,
and only that table, for the whole script:

``` r

rel <- data.frame(
  from = c("100", "200", "300", "100"),
  to = c("D1", "D1", "D2", "DF1"),
  type = c("is a", "is a", "is a", "has dose form"),
  active = c("1", "0", "1", "1")
)
add_relationship_table(
  rel,
  relationship_metadata(
    "Demo SCT",
    type_col = "type",
    child_parent_relationship_code = "is a",
    col_filters = list(
      active = list(
        values = c("0", "1"),
        defaults = "1",
        description = "Whether the relationship edge is active.",
        value_labels = c("1" = "Active", "0" = "Inactive")
      )
    )
  )
)
#> ✔ Relationship table Demo SCT_relationship_v0 added
#> successfully.

# Default: only the active "is a" link reaches Warfarin
CHILDREN("D1", type = "Demo SCT")
#> ℹ Using "v0" as the latest relationship version for "Demo SCT".
#> <codeminer_codelist>: 2 codes
#> 
#> Code type: "Demo SCT"
#> # A tibble: 2 × 3
#>   code  description   code_type
#>   <chr> <chr>         <chr>    
#> 1 100   Warfarin      Demo SCT 
#> 2 D1    Anticoagulant Demo SCT

# The script-wide setting: all relationships, lookup filters untouched
options(
  codeminer.col_filters = list(relationship = list("Demo SCT" = NA))
)
CHILDREN("D1", type = "Demo SCT")
#> <codeminer_codelist>: 3 codes
#> Code type: "Demo SCT"
#> # A tibble: 3 × 3
#>   code  description   code_type
#>   <chr> <chr>         <chr>    
#> 1 100   Warfarin      Demo SCT 
#> 2 200   Heparin       Demo SCT 
#> 3 D1    Anticoagulant Demo SCT
```

Keep `codeminer.col_filters` set for the rest of the recipe, so every
[`CHILDREN()`](https://codeminer-io.github.io/codeminer/reference/parent_child_retrieval.md),
[`PARENTS()`](https://codeminer-io.github.io/codeminer/reference/parent_child_retrieval.md),
[`ATTRIBUTES_FOR()`](https://codeminer-io.github.io/codeminer/reference/attributes.md)
and
[`HAS_ATTRIBUTES()`](https://codeminer-io.github.io/codeminer/reference/attributes.md)
call sees the same relationships. Don’t reach for `col_filters = NA`
instead: that turns off the *lookup* filters too, which returns retired
descriptions as extra rows and changes the row count of every result.

On a real database:

``` r

options(codeminer.col_filters = list(relationship = list("SNOMED CT" = NA)))
```

### Restrict relationship types

Relationship *types* are not a filter. They are the `relationship_types`
argument of
[`ATTRIBUTES_FOR()`](https://codeminer-io.github.io/codeminer/reference/attributes.md)
and
[`HAS_ATTRIBUTES()`](https://codeminer-io.github.io/codeminer/reference/attributes.md),
because which types matter differs from one question to the next within
the same recipe (ingredients for one part, dose forms for another).
[`RELATIONSHIP_TYPES_TO()`](https://codeminer-io.github.io/codeminer/reference/relationship_types.md)
lists the types that point at a code:

``` r

RELATIONSHIP_TYPES_TO("DF1", type = "Demo SCT")
#> <codeminer_codelist>: 1 code
#> Code type: "Demo SCT"
#> 
#> # A tibble: 1 × 3
#>   code          description   code_type
#>   <chr>         <chr>         <chr>    
#> 1 has dose form has dose form Demo SCT

ATTRIBUTES_FOR("100", type = "Demo SCT", relationship_types = "has dose form")
#> <codeminer_codelist>: 1 code
#> Code type: "Demo SCT"
#> 
#> # A tibble: 1 × 3
#>   code  description code_type
#>   <chr> <chr>       <chr>    
#> 1 DF1   Oral tablet Demo SCT
```

The `codeminer.col_filters` option set above is still in force, so these
calls also use inactive relationships. Clear it when a recipe moves on:

``` r

options(codeminer.col_filters = NULL)
```

### Include inactive map rows

Mapping tables have filters of their own. The dummy database’s Read v3
to ICD-10 map registers `mapping_status`, selecting exact, general and
default mappings; SNOMED CT maps register `active`, selecting active
rows. The key is the `"from > to"` pair:

``` r

nrow(MAP("all", from = "Read v3", to = "ICD-10"))
#> ℹ Using "UKB v4" as the latest mapping version for
#> "Read v3 > ICD-10".
#> [1] 5

# Every row, whatever its status, for the rest of the script
options(
  codeminer.col_filters = list(mapping = list("Read v3 > ICD-10" = NA))
)
nrow(MAP("all", from = "Read v3", to = "ICD-10"))
#> [1] 36

options(codeminer.col_filters = NULL)
```

A filter belongs to one table. Where a pair has a table registered in
each direction, as Read v2 and Read v3 do, `"Read v2 > Read v3"` filters
only that table, and `"Read v3 > Read v2"` needs an entry of its own.
This differs from a version, where one `map_version` entry covers both
directions.

On a real database:

``` r

options(codeminer.col_filters = list(mapping = list("SNOMED CT > ICD-10" = NA)))
```

## Settings and the rest of the session

The option sits just above the registered defaults, so a narrower
setting still works as before while it is set:

- A `col_filters` argument on one call overrides it for the tables it
  names.
- A
  [`with_col_filters()`](https://codeminer-io.github.io/codeminer/reference/with_col_filters.md)
  block merges its filters into the option for the duration of the
  expression, then puts the previous value back.
- Tables the option does not name keep their registered defaults.

Two things to know:

- `options(codeminer.col_filters = NULL)` *removes* the option, which
  returns to the defaults. To turn all filtering off through the option,
  use `options(codeminer.col_filters = NA)`.
- The value is checked at the first query that uses it. A misspelt code
  type is a warning, and the query runs with the defaults for that
  table; a misspelt top-level name (anything other than `lookup`,
  `relationship` and `mapping`) is an error. A misspelt option *name* is
  silent, as with any R option, so copy the name from here.

## Storing settings in a recipe

A recipe’s setup block is the place for every setting that changes
results:

``` r

library(codeminer)
options(
  codeminer.code_type = "SNOMED CT",
  codeminer.col_filters = list(relationship = list("SNOMED CT" = NA))
)
options(
  codeminer.lookup_version = c("SNOMED CT" = "uk_sct2mo_43.1.0_20261021000001Z.zip"),
  codeminer.relationship_version = c("SNOMED CT" = "uk_sct2mo_43.1.0_20261021000001Z.zip")
)
```

The app writes this block for you: choose the settings, then copy its
*Draft*, or click *Done*. Its *Current session* box shows a longer call
that restores the session exactly, with every table pinned to the
version it uses now.

For a project that shares settings between scripts, or with a colleague,
save them to a settings file and use it in the setup block instead:

``` r

library(codeminer)
use_codeminer_settings("settings.json")
```

`write_codeminer_settings("settings.json")` writes the session’s
settings, and the app’s *Save draft* and *Load* buttons save and load
the same files. A file also records the version every table used when it
was written, so
`use_codeminer_settings("settings.json", apply = "full")` reruns a
recipe exactly. See
[`vignette("settings-files")`](https://codeminer-io.github.io/codeminer/articles/settings-files.md).
