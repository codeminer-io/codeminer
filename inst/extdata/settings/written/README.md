# Settings files as written

Example files for testing any program that writes codeminer settings files.
Each is the exact text `write_codeminer_settings()` produces for the settings
below on the package's dummy database (`create_dummy_database()`). See
"Writing a file" in `vignette("settings-files")` for the conventions they
follow.

| File | Settings | What it shows |
|---|---|---|
| `defaults.json` | Nothing set | `settings` is `{}`. `resolved` names every table's version, and the filters of every table filtered by default |
| `column-unfiltered.json` | Read v3 > ICD-10 mapping: `mapping_status` is `"E"` and `refine_flag` is unfiltered (`NA`) | `settings` leaves `refine_flag` out. `resolved` writes it as `null`, with the table's other columns, which the entry also leaves unfiltered |
| `table-columns-unfiltered.json` | Read v2 > ICD-10 mapping: its only column, `icd10_code_def`, is unfiltered (`NA`) | The table is `{}` in `settings`. `resolved` writes the column as `null` |
| `table-unfiltered-pinned.json` | Read v3 > ICD-10 mapping: unfiltered as a whole (`NA`). Read v2 > ICD-10 mapping: version `"UKB v4"` | The unfiltered table is `null` in both layers. The version is in `settings` although it is the latest, because it was set |

In R, the settings are these options:

```r
# column-unfiltered.json
options(codeminer.col_filters = list(mapping = list(
  "Read v3 > ICD-10" = list(mapping_status = "E", refine_flag = NA)
)))

# table-columns-unfiltered.json
options(codeminer.col_filters = list(mapping = list(
  "Read v2 > ICD-10" = list(icd10_code_def = NA)
)))

# table-unfiltered-pinned.json
options(
  codeminer.map_version = c("Read v2 > ICD-10" = "UKB v4"),
  codeminer.col_filters = list(mapping = list("Read v3 > ICD-10" = NA))
)
```

The tables the settings apply to are the dummy database's: every table has one
version, `"UKB v4"`, and four mapping tables are filtered by default, as
`resolved` in `defaults.json` shows.

The values in `provenance` change from one file to the next, so compare
everything else: `written_at`, `codeminer_version`, `source`, and `built_at`,
`built_with_codeminer_version` and `schema_version` in `database`.
