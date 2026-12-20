# Resolve a table version from the `codeminer.*_version` options

The `codeminer.lookup_version`, `codeminer.relationship_version` and
`codeminer.map_version` options hold the table versions a session or
script uses when a query leaves its version argument at `"latest"`. Each
accepts:

## Usage

``` r
option_version(type, key)
```

## Arguments

- type:

  One of `"lookup"`, `"relationship"` or `"mapping"`.

- key:

  The code type, or `"from > to"` pair, to resolve for.

## Value

A single version string, or `"latest"` when the option gives none for
this key.

## Details

|  |  |
|----|----|
| Value | Meaning |
| unset, or `"latest"` | the latest registered version for every key |
| a named character vector (or named list) | per key; keys it does not name resolve to latest |

Keys are code types, or `"from > to"` pairs for mappings (spacing around
`>` is normalised, and a pair matches in either direction). A version
must name the table it applies to: version names come from each source's
release, so one version rarely exists for every table, and an unnamed
string other than `"latest"` is an error. The query functions call this
where the key is known, after the code type has been settled. It is
exported so other front ends can apply the same options the same way.

"Latest" means the version whose string contains the largest number
(falling back to alphabetical order when a version has no digits). The
first time it is resolved for a key, a message says which version was
chosen and the result is cached for the session;
[`codeminer_status()`](https://codeminer-io.github.io/codeminer/reference/codeminer_status.md)
lists both the options in force and those resolved versions.

A malformed option (not character, a version without a name, `NA` or
empty strings, a mapping key without exactly one `>`) aborts with class
`codeminer_version_option_invalid` at the first query that reads it. A
key or version that matches no registered table warns once per option
value, class `codeminer_version_option_unmatched`; the query then uses
the latest version (unknown key) or errors (unknown version for a known
key). See
[`vignette("configure-queries")`](https://codeminer-io.github.io/codeminer/articles/configure-queries.md).

## See also

Other Workbench management:
[`codeminer_config_app()`](https://codeminer-io.github.io/codeminer/reference/codeminer_config_app.md),
[`codeminer_connect()`](https://codeminer-io.github.io/codeminer/reference/codeminer_connect.md),
[`codeminer_disconnect()`](https://codeminer-io.github.io/codeminer/reference/codeminer_disconnect.md),
[`codeminer_refresh_cache()`](https://codeminer-io.github.io/codeminer/reference/codeminer_refresh_cache.md),
[`codeminer_settings_file`](https://codeminer-io.github.io/codeminer/reference/codeminer_settings_file.md),
[`codeminer_status()`](https://codeminer-io.github.io/codeminer/reference/codeminer_status.md),
[`get_col_filters()`](https://codeminer-io.github.io/codeminer/reference/get_col_filters.md),
[`with_col_filters()`](https://codeminer-io.github.io/codeminer/reference/with_col_filters.md)

## Examples

``` r
if (FALSE) { # \dontrun{
options(codeminer.lookup_version = c("SNOMED CT" = "uk_sct2mo_43.1.0"))
option_version("lookup", "SNOMED CT") # "uk_sct2mo_43.1.0"
option_version("lookup", "ICD-10") # "latest"
} # }
```
