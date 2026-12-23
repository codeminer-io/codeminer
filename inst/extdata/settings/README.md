# Settings file examples

Example codeminer settings files, one per edge case of format version 1, for
testing any program that reads them. `codeminer-settings.schema.json` is a JSON
Schema for the format. See `vignette("settings-files")` for the format itself.

| File | Expected result |
|---|---|
| `example.json` | Valid, with `changes`, `full` and provenance |
| `null-whole.json` | `col_filters` is `null`: nothing is filtered |
| `null-table.json` | The SNOMED CT relationship table is not filtered |
| `null-column.json` | SNOMED CT lookup filtered on `active_concept` only; `moduleId_concept` is not filtered |
| `absent.json` | Empty settings: every table on its latest version and default filters |
| `absent-table.json` | An empty `relationship` object: every relationship table keeps its defaults |
| `empty-table.json` | An empty entry for the SNOMED CT lookup table: none of its columns is filtered. This differs from `absent-table.json`, where the table has no entry and keeps its defaults |
| `one-value.json` | `"1"` and `["1"]` both read as the array `["1"]` |
| `empty-array.json` | `active_concept` is `[]` (no rows kept), which differs from `null` |
| `large-identifier.json` | The identifier `"999000011000001104"` is kept exactly, as a string |
| `number-small.json` | The number `1` is read as `"1"`, with a warning |
| `number-large.json` | Refused: a number too large to hold exactly |
| `keys.json` | Keys with spaces and symbols; mapping keys normalise to `"ICD-10 > Read v3"` and `"Read v2 > ICD-10"` |
| `latest-version.json` | `lookup_version` is the string `"latest"`, which reads as if it were left out |
| `unnamed-version.json` | Refused: `lookup_version` is a version string on its own. A version must name the table it applies to, as in `{"ICD-10": "UKB v4"}` |
| `unregistered.json` | Valid format; a reader checking against a database warns about the unknown code type, version and value |
| `unknown-field.json` | Read with warnings about `future_field` and `future_setting`, which are ignored |
| `format-version-2.json` | Refused: a newer format version |
| `bom.json` | Starts with a UTF-8 byte-order mark, which is ignored; otherwise as `null-whole.json` |
| `not-settings.json` | Refused: not a settings file |

The `written` folder holds example files for testing a program that writes
settings files. See its `README.md`.
