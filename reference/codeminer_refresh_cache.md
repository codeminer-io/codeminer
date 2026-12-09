# Refresh the metadata cache

Re-reads metadata tables from all attached databases and updates the
internal cache. Called automatically by
[`codeminer_connect()`](https://codeminer-io.github.io/codeminer/reference/codeminer_connect.md)
and after write operations.

## Usage

``` r
codeminer_refresh_cache()
```

## Value

`NULL`, invisibly.

## Details

This refreshes the *metadata inventory* (which tables and versions exist
in the database). It does not touch the versions `"latest"` has resolved
to this session; adding or removing a table drops that cache for its
key.

## See also

Other Workbench management:
[`codeminer_config_app()`](https://codeminer-io.github.io/codeminer/reference/codeminer_config_app.md),
[`codeminer_connect()`](https://codeminer-io.github.io/codeminer/reference/codeminer_connect.md),
[`codeminer_disconnect()`](https://codeminer-io.github.io/codeminer/reference/codeminer_disconnect.md),
[`codeminer_settings_file`](https://codeminer-io.github.io/codeminer/reference/codeminer_settings_file.md),
[`codeminer_status()`](https://codeminer-io.github.io/codeminer/reference/codeminer_status.md),
[`get_col_filters()`](https://codeminer-io.github.io/codeminer/reference/get_col_filters.md),
[`option_version()`](https://codeminer-io.github.io/codeminer/reference/option_version.md),
[`with_col_filters()`](https://codeminer-io.github.io/codeminer/reference/with_col_filters.md)
