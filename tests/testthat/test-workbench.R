# codeminer_connect() -------------------------------------------------------

test_that("codeminer_connect() errors when explicit path does not exist", {
  expect_error(
    codeminer_connect(main = "/nonexistent/path/to/database.duckdb"),
    "Database not found",
    class = "codeminer_database_condition"
  )
})

test_that("codeminer_connect() gives the message naming the database its own class", {
  temp_db <- local_build_temp_database()
  codeminer_disconnect()

  connected <- expect_message(
    codeminer_connect(),
    "Using database at",
    class = "codeminer_database_condition"
  )
  expect_s3_class(connected, "codeminer_message")

  # An error about the query does not have the class
  query <- expect_error(
    CODES("A00", type = "not a code type"),
    class = "codeminer_error"
  )
  expect_false(inherits(query, "codeminer_database_condition"))
})

test_that("codeminer_connect() creates a valid persistent connection", {
  temp_db <- local_build_temp_database()

  expect_true(exists("con", envir = .codeminer_env))
  expect_true(DBI::dbIsValid(.codeminer_env$con))
})

test_that("codeminer_connect() expands a home-relative (~) main path", {
  # A temp directory inside the home directory so the DB can be addressed
  # with a `~/...` path.
  home_tmp <- withr::local_tempdir(tmpdir = path.expand("~"))
  tilde_db <- file.path("~", basename(home_tmp), "tilde.duckdb")
  withr::local_envvar(CODEMINER_DB_PATH = path.expand(tilde_db))
  if (
    exists("con", envir = .codeminer_env) && DBI::dbIsValid(.codeminer_env$con)
  ) {
    codeminer_disconnect()
  }
  withr::defer(codeminer_disconnect())
  build_database(overwrite = TRUE)

  codeminer_connect(main = tilde_db)

  expect_equal(.codeminer_env$db_path, path.expand(tilde_db))
  expect_s3_class(get_codeminer_metadata("lookup"), "data.frame")
})

test_that("get_db_con() keeps an explicitly connected database despite CODEMINER_DB_PATH", {
  # Default DB from the environment variable...
  env_db <- local_build_temp_database()
  # ...and a second, separately built DB connected to explicitly.
  other_db <- withr::local_tempfile(fileext = ".duckdb")
  withr::with_envvar(c(CODEMINER_DB_PATH = other_db), build_database())
  codeminer_disconnect()
  codeminer_connect(main = other_db)

  expect_equal(.codeminer_env$db_path, other_db)
  con <- get_db_con()
  expect_true(DBI::dbIsValid(con))
  expect_equal(.codeminer_env$db_path, other_db)
  expect_false(identical(db_path(), other_db))
})

test_that("get_db_con() follows a changed CODEMINER_DB_PATH after an implicit connect", {
  first_db <- local_build_temp_database()
  second_db <- withr::local_tempfile(fileext = ".duckdb")
  withr::with_envvar(c(CODEMINER_DB_PATH = second_db), build_database())

  # Implicit connect (no `main`) follows the env var
  codeminer_disconnect()
  codeminer_connect()
  expect_equal(.codeminer_env$db_path, first_db)

  withr::local_envvar(CODEMINER_DB_PATH = second_db)
  get_db_con()
  expect_equal(.codeminer_env$db_path, second_db)
})

test_that("get_db_con() returns the same connection on repeated calls", {
  local_build_temp_database()

  con1 <- get_db_con()
  con2 <- get_db_con()
  expect_identical(con1, con2)
})

test_that("get_db_con() auto-initializes workbench on first query", {
  temp_db <- local_temp_database()
  build_database(overwrite = TRUE)

  # Don't call codeminer_connect() -- let auto-init handle it
  con <- get_db_con()
  expect_true(DBI::dbIsValid(con))
  expect_true(exists("con", envir = .codeminer_env))
})

# codeminer_disconnect() ----------------------------------------------------

test_that("codeminer_disconnect() tears down connection", {
  local_build_temp_database()

  codeminer_disconnect()

  expect_false(exists("con", envir = .codeminer_env))
  expect_false(exists("db_path", envir = .codeminer_env))
  expect_false(exists("metadata", envir = .codeminer_env))
})

test_that("codeminer_disconnect() preserves non-connection state", {
  local_build_temp_database()

  .codeminer_env$snomed_path <- "/tmp/test"
  codeminer_disconnect()

  expect_equal(.codeminer_env$snomed_path, "/tmp/test")

  # Clean up
  rm("snomed_path", envir = .codeminer_env)
})

# Metadata cache -----------------------------------------------------------

test_that("metadata cache list is initialized after connect", {
  local_build_temp_database()

  # The metadata list should exist (even if individual entries are NULL
  # for an empty database with no data rows)
  expect_true(!is.null(.codeminer_env$metadata))
  expect_true(is.list(.codeminer_env$metadata))
})

# READ_ONLY ----------------------------------------------------------------

test_that("main database is attached as READ_ONLY", {
  local_build_temp_database()

  expect_error(
    DBI::dbExecute(
      .codeminer_env$con,
      paste0(
        "CREATE TABLE ",
        CODEMINER_SCHEMA,
        "._test_write (x INTEGER)"
      )
    )
  )
})

# connect_to_db() write path -----------------------------------------------

test_that("connect_to_db(read_only=FALSE) detaches and re-attaches", {
  temp_db <- local_build_temp_database()

  # Workbench should have the main db attached

  expect_identical(.codeminer_env$db_path, temp_db)

  # Open a write connection (this should DETACH main from workbench)
  write_con <- connect_to_db(read_only = FALSE)

  # While write_con is open, workbench should not hold the file
  expect_null(.codeminer_env$db_path)

  # Write connection should be valid and writable
  expect_true(DBI::dbIsValid(write_con))
})

# Version options ------------------------------------------------------------

local_unset_version_options <- function(.env = parent.frame()) {
  withr::local_options(
    codeminer.lookup_version = NULL,
    codeminer.relationship_version = NULL,
    codeminer.map_version = NULL,
    .local_envir = .env
  )
}

test_that("option_version() resolves unset, latest and named options", {
  local_build_temp_database()
  local_unset_version_options()

  expect_identical(option_version("lookup", "ICD-10"), "latest")
  expect_identical(option_version("lookup", NULL), "latest")

  # A named vector applies per key; other keys stay on latest
  withr::with_options(
    list(codeminer.lookup_version = c("ICD-10" = "UKB v4")),
    {
      expect_identical(option_version("lookup", "ICD-10"), "UKB v4")
      expect_identical(option_version("lookup", "Read v3"), "latest")
    }
  )

  # A named list (as jsonlite::fromJSON() returns) and whitespace are fine
  withr::with_options(
    list(codeminer.relationship_version = list(" ICD-10 " = " UKB v4 ")),
    expect_identical(option_version("relationship", "ICD-10"), "UKB v4")
  )

  # "latest" is the same as unset, and the one value accepted unnamed
  withr::with_options(
    list(codeminer.lookup_version = "latest"),
    expect_identical(option_version("lookup", "ICD-10"), "latest")
  )
  withr::with_options(
    list(codeminer.lookup_version = " latest "),
    expect_identical(option_version("lookup", "ICD-10"), "latest")
  )
})

test_that("an unnamed version option aborts and shows the keyed form", {
  local_build_temp_database()
  local_unset_version_options()

  withr::with_options(list(codeminer.lookup_version = "UKB v4"), {
    expect_error(
      option_version("lookup", "ICD-10"),
      "must name the table it applies to",
      class = "codeminer_version_option_invalid"
    )
    expect_error(
      option_version("lookup", "ICD-10"),
      'c("ICD-10" = "UKB v4")',
      fixed = TRUE
    )
  })
  withr::with_options(
    list(codeminer.relationship_version = "UKB v4"),
    expect_error(
      option_version("relationship", "ICD-10"),
      "must name the table it applies to",
      class = "codeminer_version_option_invalid"
    )
  )
  withr::with_options(
    list(codeminer.map_version = "UKB v4"),
    expect_error(
      option_version("mapping", "Read v3 > ICD-10"),
      'c("Read v3 > ICD-10" = "UKB v4")',
      fixed = TRUE,
      class = "codeminer_version_option_invalid"
    )
  )
  # More than one unnamed string is the same error
  withr::with_options(
    list(codeminer.lookup_version = c("UKB v4", "UKB v5")),
    expect_error(
      option_version("lookup", "ICD-10"),
      "must name the table it applies to",
      class = "codeminer_version_option_invalid"
    )
  )
})

test_that("mapping keys normalise and match in either direction", {
  local_build_temp_database()
  local_unset_version_options()
  withr::local_options(codeminer.map_version = c("Read v3>ICD-10" = "UKB v4"))

  expect_identical(option_version("mapping", "Read v3 > ICD-10"), "UKB v4")
  expect_identical(option_version("mapping", "ICD-10 >Read v3"), "UKB v4")
  expect_identical(option_version("mapping", "Read v2 > ICD-10"), "latest")
})

test_that("malformed version options abort with their own class", {
  local_build_temp_database()
  local_unset_version_options()

  bad <- list(
    c("UKB v4", "UKB v5"), # unnamed, more than one
    4,
    c("ICD-10" = NA_character_),
    c("ICD-10" = ""),
    c("UKB v4", "ICD-10" = "UKB v5"), # partly named
    list("ICD-10" = c("UKB v4", "UKB v5"))
  )
  for (value in bad) {
    withr::with_options(
      list(codeminer.lookup_version = value),
      expect_error(
        option_version("lookup", "ICD-10"),
        class = "codeminer_version_option_invalid"
      )
    )
  }
  withr::with_options(
    list(codeminer.map_version = c("bad_format" = "v1")),
    expect_error(
      option_version("mapping", "Read v3 > ICD-10"),
      class = "codeminer_version_option_invalid"
    )
  )
})

test_that("a version option naming an unknown key or version warns once", {
  suppressMessages(local_build_temp_dummy_database())
  local_unset_version_options()

  withr::local_options(codeminer.lookup_version = c("ICD-10" = "nonexistent"))
  expect_warning(
    option_version("lookup", "ICD-10"),
    class = "codeminer_version_option_unmatched"
  )
  expect_no_warning(option_version("lookup", "ICD-10"))

  withr::local_options(codeminer.lookup_version = c("ICD-1O" = "UKB v4"))
  expect_warning(
    option_version("lookup", "Read v3"),
    class = "codeminer_version_option_unmatched"
  )

  withr::local_options(codeminer.lookup_version = c("ICD-10" = "UKB v4"))
  expect_no_warning(option_version("lookup", "ICD-10"))
})

# The latest-version cache ----------------------------------------------------

test_that("'latest' is resolved once per key and adding a table drops it", {
  suppressMessages(local_build_temp_dummy_database())
  local_unset_version_options()

  result1 <- CODES("E10", type = "ICD-10")
  expect_identical(.codeminer_env$latest_versions$lookup[["ICD-10"]], "UKB v4")
  result2 <- CODES("E10", type = "ICD-10")
  expect_identical(result1, result2)

  suppressMessages(add_lookup_table(
    data.frame(code = "NEW1", description = "new"),
    lookup_metadata("ICD-10", lookup_version = "UKB v5")
  ))
  expect_null(.codeminer_env$latest_versions$lookup[["ICD-10"]])
  expect_true("NEW1" %in% CODES("all", type = "ICD-10")$code)
  expect_identical(.codeminer_env$latest_versions$lookup[["ICD-10"]], "UKB v5")

  suppressMessages(remove_lookup_table("ICD-10", "UKB v5"))
  expect_null(.codeminer_env$latest_versions$lookup[["ICD-10"]])
})

test_that("codeminer_disconnect() clears the latest-version cache", {
  suppressMessages(local_build_temp_dummy_database())
  local_unset_version_options()

  CODES("E10", type = "ICD-10")
  codeminer_disconnect()
  expect_false(exists("latest_versions", envir = .codeminer_env))
})

# Version options affect resolution --------------------------------------------

test_that("the lookup version option selects per key; an explicit version wins", {
  suppressMessages(local_build_temp_dummy_database())
  local_unset_version_options()

  suppressMessages(add_lookup_table(
    data.frame(code = c("PIN1", "PIN2"), description = c("p1", "p2")),
    lookup_metadata("ICD-10", lookup_version = "UKB v5")
  ))

  # Unset: latest is v5
  expect_true("PIN1" %in% CODES("all", type = "ICD-10")$code)

  # Named option: ICD-10 on v4, Read v3 untouched
  withr::local_options(codeminer.lookup_version = c("ICD-10" = "UKB v4"))
  expect_false("PIN1" %in% CODES("all", type = "ICD-10")$code)
  expect_gt(nrow(CODES("all", type = "Read v3")), 0)

  # Explicit version wins over the option
  expect_true(
    "PIN1" %in% CODES("all", type = "ICD-10", lookup_version = "UKB v5")$code
  )

  # An unnamed option errors at the first query that reads it, and not at a
  # query that names its version
  withr::local_options(codeminer.lookup_version = "UKB v4")
  expect_error(
    CODES("all", type = "ICD-10"),
    class = "codeminer_version_option_invalid"
  )
  expect_true(
    "PIN1" %in% CODES("all", type = "ICD-10", lookup_version = "UKB v5")$code
  )

  # "latest" names no version, so it is still accepted unnamed
  withr::local_options(codeminer.lookup_version = "latest")
  expect_true("PIN1" %in% CODES("all", type = "ICD-10")$code)
})

test_that("an unnamed version argument still selects that call's table", {
  suppressMessages(local_build_temp_dummy_database())
  local_unset_version_options()
  suppressMessages(add_lookup_table(
    data.frame(code = c("PIN1", "E10"), description = c("p1", "pinned")),
    lookup_metadata("ICD-10", lookup_version = "UKB v5")
  ))

  expect_identical(
    CODES("E10", type = "ICD-10", lookup_version = "UKB v4")$description,
    "Type 1 diabetes mellitus"
  )
  expect_identical(
    CODES("E10", type = "ICD-10", lookup_version = "UKB v5")$description,
    "pinned"
  )
  expect_identical(
    DESCRIPTION("pinned", type = "ICD-10", lookup_version = "UKB v5")$code,
    "E10"
  )
  expect_gt(
    nrow(CHILDREN(
      "E10",
      type = "ICD-10",
      lookup_version = "UKB v4",
      relationship_version = "UKB v4"
    )),
    0
  )
  # In MAP() it reaches the target lookup only: "UKB v5" is registered for
  # ICD-10 and not for Read v3
  expect_no_error(suppressWarnings(
    MAP(
      "X40J4",
      from = "Read v3",
      to = "ICD-10",
      map_version = "UKB v4",
      lookup_version = "UKB v5"
    )
  ))
  # get_col_filters() needs the table named too
  expect_error(
    get_col_filters(map_version = "UKB v4"),
    class = "codeminer_version_option_invalid"
  )
})

test_that("relationship and mapping version options are used", {
  suppressMessages(local_build_temp_dummy_database())
  local_unset_version_options()
  con <- get_db_con()

  expect_equal(
    get_metadata_for_relationship(con, "ICD-10", "latest")$relationship_version,
    "UKB v4"
  )
  expect_equal(
    get_metadata_for_mapping(con, "Read v3", "ICD-10", "latest")$map_version,
    "UKB v4"
  )

  # The option is consulted before the cache, keyed either direction
  withr::local_options(
    codeminer.relationship_version = c("ICD-10" = "no-such"),
    codeminer.map_version = c("ICD-10 > Read v3" = "no-such")
  )
  suppressWarnings({
    expect_error(
      get_metadata_for_relationship(con, "ICD-10", "latest"),
      "no-such"
    )
    expect_error(
      get_metadata_for_mapping(con, "Read v3", "ICD-10", "latest"),
      "no-such"
    )
  })
})

# Reserved "latest" version name -----------------------------------------

test_that("add_metadata_table() rejects 'latest' as a version name", {
  local_build_temp_database()

  meta <- lookup_metadata("test-type", lookup_version = "latest")
  test_table <- data.frame(code = "X1", description = "Test")

  expect_error(
    add_lookup_table(test_table, meta),
    "latest.*reserved"
  )
})

test_that("add_metadata_table() rejects '>' in code_type values", {
  local_build_temp_database()

  meta <- lookup_metadata("ICD > 10", lookup_version = "v1")
  test_table <- data.frame(code = "X1", description = "Test")

  expect_error(
    add_lookup_table(test_table, meta),
    "must not contain"
  )
})

# codeminer_status() with version settings ---------------------------------

test_that("codeminer_status() shows version options and resolved versions", {
  suppressMessages(local_build_temp_dummy_database())
  local_unset_version_options()

  withr::local_options(
    codeminer.lookup_version = c("ICD-10" = "UKB v4"),
    codeminer.map_version = c("Read v3 > ICD-10" = "UKB v4")
  )
  get_metadata_for_lookup(get_db_con(), "Read v3", "latest")

  out <- paste(capture_messages(codeminer_status()), collapse = "\n")
  expect_match(out, "codeminer.lookup_version")
  expect_match(out, "ICD-10.*UKB v4")
  expect_match(out, "codeminer.map_version.*Read v3 > ICD-10.*UKB v4")
  expect_match(out, "Latest versions resolved")
  expect_match(out, "lookup.*Read v3.*UKB v4")

  withr::local_options(codeminer.lookup_version = c("UKB v4", "UKB v5"))
  expect_match(
    paste(capture_messages(codeminer_status()), collapse = "\n"),
    "codeminer.lookup_version.*invalid"
  )
})
