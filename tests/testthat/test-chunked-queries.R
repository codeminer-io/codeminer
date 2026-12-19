# Chunked queries (`*_CHUNK()`) on each storage layout.

# Build a database in the given layout holding one lookup, "ct", at two
# versions whose rows and column filters differ, and connect to it.
local_chunk_database <- function(
  layout = c("duckdb_file", "duckdb_folder", "parquet_folder"),
  .envir = parent.frame()
) {
  layout <- rlang::arg_match(layout)
  if (layout == "duckdb_file") {
    local_build_temp_database(.envir = .envir)
  } else {
    if (
      exists("con", envir = .codeminer_env) &&
        DBI::dbIsValid(.codeminer_env$con)
    ) {
      codeminer_disconnect()
    }
    temp_dir <- withr::local_tempfile(.local_envir = .envir)
    dir.create(temp_dir)
    withr::local_envvar(CODEMINER_DB_PATH = temp_dir, .local_envir = .envir)
    withr::defer(codeminer_disconnect(), envir = .envir)
    build_database(
      overwrite = TRUE,
      format = if (layout == "parquet_folder") "parquet" else "duckdb"
    )
    codeminer_connect(main = temp_dir)
  }

  v2 <- data.frame(
    code = c("A1", "A2", "B1", "B2", "C1", "C2", "D1"),
    description = c(
      "alpha cyst",
      "alpha other",
      "beta cyst",
      "beta other",
      "gamma cyst",
      "gamma other",
      "delta cyst"
    ),
    module = c("m1", "m1", "m2", "m2", "m3", "m3", "m1")
  )
  v1 <- data.frame(
    code = c("A1", "B1", "C1"),
    description = c("alpha cyst", "beta cyst (old)", "gamma cyst"),
    module = c("m1", "m2", "m2")
  )
  suppressMessages(add_lookup_table(
    v2,
    lookup_metadata(
      "ct",
      lookup_version = "v2",
      col_filters = list(
        module = list(values = c("m1", "m2", "m3"), defaults = c("m1", "m3"))
      )
    )
  ))
  suppressMessages(add_lookup_table(
    v1,
    lookup_metadata(
      "ct",
      lookup_version = "v1",
      col_filters = list(
        module = list(values = c("m1", "m2"), defaults = "m2")
      )
    )
  ))
  withr::local_options(
    codeminer.lookup_version = NULL,
    codeminer.col_filters = NULL,
    .local_envir = .envir
  )
}

# Call a chunked function until it reports `exhausted`, two rows at a time so
# every result crosses chunk boundaries, and return the rows sorted by code.
walk_chunks <- function(chunk_fn, ..., batch_size = 2L) {
  cursor <- 0L
  total_rows <- NULL
  rows <- list()
  repeat {
    chunk <- suppressMessages(chunk_fn(
      ...,
      cursor = cursor,
      batch_size = batch_size,
      total_rows = total_rows
    ))
    rows <- c(rows, list(tibble::as_tibble(chunk$result)))
    cursor <- chunk$next_cursor
    total_rows <- chunk$total_rows
    if (chunk$exhausted) {
      break
    }
  }
  dplyr::bind_rows(rows) |>
    dplyr::distinct() |>
    dplyr::arrange(.data$code)
}

sorted_rows <- function(codelist) {
  tibble::as_tibble(codelist) |> dplyr::arrange(.data$code)
}

# Every chunked call the tests compare across layouts.
chunked_results <- function() {
  list(
    description = walk_chunks(DESCRIPTION_CHUNK, "cyst", type = "ct"),
    description_pinned = walk_chunks(
      DESCRIPTION_CHUNK,
      "cyst",
      type = "ct",
      lookup_version = "v1"
    ),
    description_unfiltered = walk_chunks(
      DESCRIPTION_CHUNK,
      "cyst",
      type = "ct",
      col_filters = list(lookup = list(ct = NA))
    ),
    codes_like = walk_chunks(CODES_LIKE_CHUNK, "^[AB]", type = "ct"),
    codes_all = walk_chunks(CODES_ALL_CHUNK, type = "ct"),
    codes_all_pinned = walk_chunks(
      CODES_ALL_CHUNK,
      type = "ct",
      lookup_version = "v1"
    )
  )
}

test_that("chunked queries on a single file match the unchunked functions", {
  local_chunk_database("duckdb_file")
  chunked <- chunked_results()

  expect_equal(
    chunked$description,
    sorted_rows(suppressMessages(DESCRIPTION("cyst", type = "ct")))
  )
  expect_equal(chunked$description$code, c("A1", "C1", "D1"))
  expect_equal(
    chunked$description_pinned,
    sorted_rows(suppressMessages(
      DESCRIPTION("cyst", type = "ct", lookup_version = "v1")
    ))
  )
  expect_equal(chunked$description_pinned$code, c("B1", "C1"))
  expect_equal(chunked$description_unfiltered$code, c("A1", "B1", "C1", "D1"))
  expect_equal(
    chunked$codes_like,
    sorted_rows(suppressMessages(CODES_LIKE("^[AB]", type = "ct")))
  )
  expect_equal(chunked$codes_all$code, c("A1", "A2", "C1", "C2", "D1"))
  expect_equal(chunked$codes_all_pinned$code, c("B1", "C1"))
})

test_that("chunked queries on a folder of .duckdb files match a single file", {
  local_chunk_database("duckdb_file")
  expected <- chunked_results()

  local_chunk_database("duckdb_folder")
  expect_equal(chunked_results(), expected)
})

test_that("chunked queries refuse a folder of parquet files clearly", {
  local_chunk_database("parquet_folder")

  expect_error(
    DESCRIPTION_CHUNK("cyst", type = "ct"),
    class = "codeminer_chunking_unsupported"
  )
  expect_error(
    CODES_LIKE_CHUNK("^A", type = "ct"),
    class = "codeminer_chunking_unsupported"
  )
  expect_error(
    CODES_ALL_CHUNK(type = "ct"),
    class = "codeminer_chunking_unsupported"
  )
})
