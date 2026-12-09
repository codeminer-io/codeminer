# Disconnect the codeminer workbench

Tears down the in-memory DuckDB connection and clears cached metadata.
Non-connection state (e.g. extracted file paths) is preserved.

## Usage

``` r
codeminer_disconnect()
```

## Value

`NULL`, invisibly.

## See also

Other Workbench management:
[`codeminer_config_app()`](https://codeminer-io.github.io/codeminer/reference/codeminer_config_app.md),
[`codeminer_connect()`](https://codeminer-io.github.io/codeminer/reference/codeminer_connect.md),
[`codeminer_refresh_cache()`](https://codeminer-io.github.io/codeminer/reference/codeminer_refresh_cache.md),
[`codeminer_settings_file`](https://codeminer-io.github.io/codeminer/reference/codeminer_settings_file.md),
[`codeminer_status()`](https://codeminer-io.github.io/codeminer/reference/codeminer_status.md),
[`get_col_filters()`](https://codeminer-io.github.io/codeminer/reference/get_col_filters.md),
[`option_version()`](https://codeminer-io.github.io/codeminer/reference/option_version.md),
[`with_col_filters()`](https://codeminer-io.github.io/codeminer/reference/with_col_filters.md)
