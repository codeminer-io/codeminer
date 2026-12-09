test_that("get_database_description() returns the build record", {
  local_build_temp_database()
  database <- get_database_description()
  expect_type(database, "list")
  expect_true(all(
    names(database) %in%
      c(
        "built_at",
        "schema_version",
        "built_with_codeminer_version",
        "built_with_sha"
      )
  ))
  expect_identical(
    database$schema_version,
    as.character(current_schema_version())
  )
  expect_true(all(purrr::map_lgl(database, rlang::is_string)))
})

test_that("get_database_description() is what settings files record", {
  local_build_temp_database()
  path <- withr::local_tempfile(fileext = ".json")
  suppressMessages(write_codeminer_settings(path))
  # Writers sort keys, so compare regardless of order
  expect_mapequal(
    read_codeminer_settings(path)$provenance$database,
    get_database_description()
  )
})

test_that("a database with no build record gives an empty named list", {
  con <- DBI::dbConnect(duckdb::duckdb())
  withr::defer(DBI::dbDisconnect(con, shutdown = TRUE))
  database <- get_database_description(con)
  expect_length(database, 0)
  expect_identical(names(database), character())
})
