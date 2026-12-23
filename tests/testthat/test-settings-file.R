fixture <- function(name) {
  system.file("extdata", "settings", name, package = "codeminer")
}

settings_of <- function(name) {
  read_codeminer_settings(fixture(name))$changes
}

clear_settings_options <- function(.envir = parent.frame()) {
  withr::local_options(
    codeminer.lookup_version = NULL,
    codeminer.relationship_version = NULL,
    codeminer.map_version = NULL,
    codeminer.col_filters = NULL,
    .local_envir = .envir
  )
}

# The example files for writers, and the options that produce each on the dummy
# database. `written/README.md` describes the same settings.
written_cases <- list(
  "defaults.json" = list(),
  "column-unfiltered.json" = list(
    codeminer.col_filters = list(
      mapping = list(
        "Read v3 > ICD-10" = list(mapping_status = "E", refine_flag = NA)
      )
    )
  ),
  "table-columns-unfiltered.json" = list(
    codeminer.col_filters = list(
      mapping = list("Read v2 > ICD-10" = list(icd10_code_def = NA))
    )
  ),
  "table-unfiltered-pinned.json" = list(
    codeminer.map_version = c("Read v2 > ICD-10" = "UKB v4"),
    codeminer.col_filters = list(mapping = list("Read v3 > ICD-10" = NA))
  )
)

written_fixture <- function(name) {
  fixture(file.path("written", name))
}

# A file's text with the provenance values that change from one file to the
# next replaced, and line endings as the writer produces them (a checkout may
# convert those of the example files)
mask_provenance <- function(text) {
  varying <- c(
    "written_at",
    "codeminer_version",
    "source",
    "built_at",
    "built_with_codeminer_version",
    "schema_version"
  )
  pattern <- paste0('"(', paste(varying, collapse = "|"), ')": "[^"]*"')
  text |>
    stringr::str_remove_all("\r") |>
    stringr::str_replace_all(pattern, '"\\1": "<varies>"')
}

# --- Reading the fixtures -------------------------------------------------------------

test_that("null becomes NA at the whole, table and column levels", {
  expect_identical(settings_of("null-whole.json")$col_filters, NA)
  expect_identical(
    settings_of("null-table.json")$col_filters,
    list(relationship = list("SNOMED CT" = NA))
  )
  # A column left unfiltered is left out of the table's replacement set
  expect_identical(
    settings_of("null-column.json")$col_filters,
    list(lookup = list("SNOMED CT" = list(active_concept = "1")))
  )
})

test_that("absent and null mean different things", {
  expect_identical(settings_of("absent.json"), list())
  expect_null(settings_of("absent.json")$col_filters)
  expect_identical(settings_of("null-whole.json")$col_filters, NA)
  # An absent table entry keeps its defaults; a null one is unfiltered
  absent <- settings_of("absent-table.json")$col_filters
  expect_identical(absent$relationship, rlang::set_names(list(), character()))
  expect_null(absent$relationship[["SNOMED CT"]])
})

test_that("an empty table entry is kept, and leaves its columns unfiltered", {
  # An empty table type has no entry for the table, which keeps its defaults
  expect_identical(
    settings_of("empty-table.json")$col_filters,
    list(lookup = list("SNOMED CT" = rlang::set_names(list(), character())))
  )

  local_multi_version_lookup()
  clear_settings_options()
  path <- withr::local_tempfile(fileext = ".json")
  text <- read_settings_text(fixture("empty-table.json")) |>
    stringr::str_replace(stringr::fixed("SNOMED CT"), "mv")
  write_settings_text(text, path)
  use_codeminer_settings(path)
  written <- withr::local_tempfile(fileext = ".json")
  write_codeminer_settings(written)
  x <- read_codeminer_settings(written)
  expect_identical(x$full$col_filters$lookup$mv, list(module = NA))
  expect_match(read_settings_text(written), '"mv": {}', fixed = TRUE)
})

test_that("one value and an array of one are the same", {
  entry <- settings_of("one-value.json")$col_filters$lookup[["SNOMED CT"]]
  expect_identical(entry, list(active_concept = "1", active_description = "1"))
})

test_that("an empty array keeps no rows, and is not null", {
  entry <- settings_of("empty-array.json")$col_filters$lookup[["SNOMED CT"]]
  expect_identical(entry, list(active_concept = character()))
})

test_that("identifiers are strings, and large numbers are refused", {
  entry <- settings_of("large-identifier.json")$col_filters$lookup[[
    "SNOMED CT"
  ]]
  expect_identical(entry$moduleId_concept, "999000011000001104")
  expect_error(
    read_codeminer_settings(fixture("number-large.json")),
    class = "codeminer_settings_invalid"
  )
  expect_warning(
    small <- read_codeminer_settings(fixture("number-small.json")),
    class = "codeminer_settings_number"
  )
  expect_identical(
    small$changes$col_filters$lookup[["SNOMED CT"]]$active_concept,
    "1"
  )
})

test_that("keys with spaces and symbols are kept, and mapping keys normalised", {
  settings <- settings_of("keys.json")
  expect_identical(
    settings$lookup_version,
    c("Read v2 drugs" = "UKB v4", "DM+D" = "UKB v4")
  )
  expect_identical(
    settings$map_version,
    c("ICD-10 > Read v3" = "UKB v4", "Read v2 > ICD-10" = "UKB v4")
  )
  expect_named(settings$col_filters$mapping, "ICD-10 > Read v3")
})

test_that("a version without its table is refused, and \"latest\" is not", {
  expect_error(
    read_codeminer_settings(fixture("unnamed-version.json")),
    "without the table it applies to",
    class = "codeminer_settings_invalid"
  )
  expect_error(
    read_codeminer_settings(fixture("unnamed-version.json")),
    '{"ICD-10": "UKB v4"}',
    fixed = TRUE
  )
  bad <- withr::local_tempfile(fileext = ".json")
  writeLines(
    '{"format": "codeminer_settings", "format_version": 1,
      "changes": {}, "full": {"map_version": "UKB v4"}}',
    bad
  )
  expect_error(
    read_codeminer_settings(bad),
    '{"Read v3 > ICD-10": "UKB v4"}',
    fixed = TRUE,
    class = "codeminer_settings_invalid"
  )
  writeLines(
    '{"format": "codeminer_settings", "format_version": 1,
      "changes": {"lookup_version": ["UKB v4"]}}',
    bad
  )
  expect_error(
    read_codeminer_settings(bad),
    class = "codeminer_settings_invalid"
  )

  # "latest" names no version: it reads as if the field were left out
  expect_identical(
    settings_of("latest-version.json"),
    settings_of("absent.json")
  )
})

test_that("a refused version leaves the session alone; \"latest\" clears it", {
  local_multi_version_lookup()
  clear_settings_options()
  withr::local_options(codeminer.lookup_version = c(mv = "v1"))
  expect_error(
    use_codeminer_settings(fixture("unnamed-version.json")),
    class = "codeminer_settings_invalid"
  )
  expect_identical(getOption("codeminer.lookup_version"), c(mv = "v1"))

  use_codeminer_settings(fixture("latest-version.json"))
  expect_null(getOption("codeminer.lookup_version"))
  expect_identical(option_version("lookup", "mv"), "latest")
})

test_that("an unnamed version option is not written to a file", {
  local_multi_version_lookup()
  clear_settings_options()
  withr::local_options(codeminer.lookup_version = "v1")
  path <- withr::local_tempfile(fileext = ".json")
  expect_error(
    write_codeminer_settings(path),
    "must name the table it applies to"
  )
  expect_false(file.exists(path))
})

test_that("unknown fields warn and a newer format is refused", {
  expect_warning(
    expect_warning(
      read_codeminer_settings(fixture("unknown-field.json")),
      "future_field",
      class = "codeminer_settings_unknown_field"
    ),
    "future_setting",
    class = "codeminer_settings_unknown_field"
  )
  expect_error(
    read_codeminer_settings(fixture("format-version-2.json")),
    "version 2",
    class = "codeminer_settings_too_new"
  )
})

test_that("a byte-order mark is tolerated", {
  expect_identical(settings_of("bom.json")$col_filters, NA)
})

test_that("files that are not settings files are refused", {
  expect_error(
    read_codeminer_settings(fixture("not-settings.json")),
    class = "codeminer_settings_invalid"
  )
  bad <- withr::local_tempfile(fileext = ".json")
  writeLines("{ not json", bad)
  expect_error(
    read_codeminer_settings(bad),
    class = "codeminer_settings_invalid"
  )
  expect_error(
    read_codeminer_settings(withr::local_tempfile()),
    class = "codeminer_settings_invalid"
  )
  writeLines(
    '{"format": "codeminer_settings", "format_version": 1,
      "changes": {"lookup_version": null}}',
    bad
  )
  expect_error(
    read_codeminer_settings(bad),
    class = "codeminer_settings_invalid"
  )
  writeLines(
    '{"format": "codeminer_settings", "format_version": 1,
      "changes": {"col_filters": {"lookup": {"ICD-10": ["x"]}}}}',
    bad
  )
  expect_error(
    read_codeminer_settings(bad),
    class = "codeminer_settings_invalid"
  )
})

test_that("the example file reads `changes` and `full`, and prints", {
  settings <- read_codeminer_settings(fixture("example.json"))
  expect_s3_class(settings, "codeminer_settings")
  expect_identical(
    settings$full$col_filters$lookup[["SNOMED CT"]]$moduleId_concept,
    c("999000011000001104", "900000000000207008")
  )
  expect_identical(settings$provenance$source, "codeminer.duckdb")
  expect_output(print(settings), "SNOMED CT on one release")
})

test_that("a file under the earlier names for the two sets is refused", {
  expect_error(
    parse_settings_json(
      '{"format": "codeminer_settings", "format_version": 1, "settings": {}}'
    ) |>
      suppressWarnings(),
    "has no changes",
    class = "codeminer_settings_invalid"
  )
})

test_that("`apply` takes only the two sets' names", {
  expect_error(
    use_codeminer_settings(fixture("example.json"), apply = "pinned"),
    "must be one of"
  )
  expect_error(use_codeminer_settings(fixture("example.json"), pinned = TRUE))
})

test_that("the fixtures follow the JSON Schema", {
  skip_if_not_installed("jsonvalidate")
  schema <- fixture("codeminer-settings.schema.json")
  validator <- jsonvalidate::json_validator(schema, engine = "ajv")
  valid <- c(
    "null-whole.json",
    "null-table.json",
    "null-column.json",
    "absent.json",
    "absent-table.json",
    "empty-table.json",
    "one-value.json",
    "empty-array.json",
    "large-identifier.json",
    "keys.json",
    "latest-version.json",
    "unregistered.json",
    "example.json"
  )
  purrr::walk(valid, \(name) {
    expect_true(validator(read_settings_text(fixture(name))), label = name)
  })
  purrr::walk(names(written_cases), \(name) {
    expect_true(
      validator(read_settings_text(written_fixture(name))),
      label = name
    )
  })
  invalid <- c(
    "number-large.json",
    "format-version-2.json",
    "unnamed-version.json",
    "not-settings.json"
  )
  purrr::walk(invalid, \(name) {
    expect_false(validator(read_settings_text(fixture(name))), label = name)
  })
})

# --- Writing --------------------------------------------------------------------------

test_that("writing then using a file gives the same options", {
  local_multi_version_lookup()
  clear_settings_options()
  withr::local_options(
    codeminer.lookup_version = c(mv = "v1"),
    codeminer.col_filters = list(
      lookup = list(mv = list(module = character())),
      mapping = list("A > B" = NA)
    )
  )
  before <- settings_from_options()
  path <- withr::local_tempfile(fileext = ".json")
  suppressWarnings(write_codeminer_settings(path))

  withr::local_options(
    codeminer.lookup_version = NULL,
    codeminer.col_filters = NULL
  )
  suppressWarnings(use_codeminer_settings(path))
  expect_identical(settings_from_options(), before)
  expect_identical(getOption("codeminer.lookup_version"), c(mv = "v1"))
  expect_identical(
    getOption("codeminer.col_filters")$lookup$mv$module,
    character()
  )
})

test_that("NA at every level round-trips", {
  local_multi_version_lookup()
  clear_settings_options()
  path <- withr::local_tempfile(fileext = ".json")

  withr::local_options(codeminer.col_filters = NA)
  write_codeminer_settings(path)
  expect_identical(read_codeminer_settings(path)$changes$col_filters, NA)

  withr::local_options(codeminer.col_filters = list(lookup = list(mv = NA)))
  write_codeminer_settings(path, overwrite = TRUE)
  expect_identical(
    read_codeminer_settings(path)$changes$col_filters,
    list(lookup = list(mv = NA))
  )
})

test_that("a session on the defaults writes empty settings", {
  local_multi_version_lookup()
  clear_settings_options()
  path <- withr::local_tempfile(fileext = ".json")
  write_codeminer_settings(path)
  settings <- read_codeminer_settings(path)
  expect_identical(settings$changes, list())
  expect_identical(settings$full$lookup_version, c(mv = "v2"))
  expect_identical(
    settings$full$col_filters,
    list(lookup = list(mv = list(module = c("m1", "m3"))))
  )
  expect_match(read_settings_text(path), '"changes": \\{\\}')
})

test_that("the writer produces the example files for writers exactly", {
  local_build_temp_dummy_database()
  expect_setequal(
    dir(fixture("written"), pattern = "\\.json$"),
    names(written_cases)
  )
  purrr::iwalk(written_cases, \(options, name) {
    clear_settings_options()
    withr::local_options(options)
    path <- withr::local_tempfile(fileext = ".json")
    write_codeminer_settings(path)
    expect_identical(
      mask_provenance(read_settings_text(path)),
      mask_provenance(read_settings_text(written_fixture(name))),
      label = paste("the file written for", name)
    )
    # Only provenance values are masked
    expect_identical(
      read_codeminer_settings(path)[c("changes", "full")],
      read_codeminer_settings(written_fixture(name))[c("changes", "full")]
    )
  })
})

test_that("the schema published on the website is the package's schema", {
  # The website serves a copy at the schema's `$id`. The copy is not part of
  # the built package, so this runs from the package source only.
  published <- test_path(
    "..",
    "..",
    "pkgdown",
    "assets",
    "codeminer-settings.schema.json"
  )
  skip_if_not(file.exists(published), "not run from the package source")
  schema <- fixture("codeminer-settings.schema.json")
  expect_identical(
    unname(tools::md5sum(published)),
    unname(tools::md5sum(schema))
  )
  expect_identical(
    jsonlite::read_json(schema)[["$id"]],
    "https://codeminer-io.github.io/codeminer/codeminer-settings.schema.json"
  )
})

test_that("files are sorted, end in a newline and hold no paths", {
  local_multi_version_lookup()
  clear_settings_options()
  withr::local_options(
    codeminer.col_filters = list(lookup = list(mv = list(module = "m2")))
  )
  path <- withr::local_tempfile(fileext = ".json")
  write_codeminer_settings(path, description = "Notes")
  text <- read_settings_text(path)
  expect_match(text, "\n$")
  expect_false(grepl(dirname(.codeminer_env$db_path), text, fixed = TRUE))
  expect_match(text, basename(.codeminer_env$db_path), fixed = TRUE)
  expect_match(text, '"module": \\["m2"\\]')
  doc <- jsonlite::parse_json(text)
  expect_identical(
    names(doc),
    c(
      "format",
      "format_version",
      "description",
      "changes",
      "full",
      "provenance"
    )
  )
  expect_identical(
    names(doc$provenance),
    sort(names(doc$provenance), method = "radix")
  )
  expect_identical(doc$provenance$database$schema_version, "5")
  expect_gt(length(doc$provenance$database), 1)
  expect_identical(
    names(doc$provenance$database),
    sort(names(doc$provenance$database), method = "radix")
  )
})

test_that("every object below the top level of a file has sorted keys", {
  local_multi_version_lookup()
  clear_settings_options()
  withr::local_options(
    codeminer.lookup_version = c(mv = "v1"),
    codeminer.col_filters = list(
      lookup = list(mv = list(module = c("m2", "m1"), description = "a"))
    )
  )
  path <- withr::local_tempfile(fileext = ".json")
  write_codeminer_settings(path, description = "Notes")
  doc <- jsonlite::parse_json(read_settings_text(path))

  # The paths of objects whose keys are out of order
  unsorted <- function(x, path = "") {
    if (!is.list(x) || is.null(names(x))) {
      return(character())
    }
    here <- if (!identical(names(x), sort(names(x), method = "radix"))) path
    c(
      here,
      purrr::imap(x, \(value, key) unsorted(value, paste0(path, "/", key))) |>
        purrr::list_c(ptype = character())
    )
  }
  checked <- purrr::imap(doc, \(value, key) unsorted(value, key)) |>
    purrr::list_c(ptype = character())
  expect_identical(checked, character())
  expect_identical(
    names(doc$changes$col_filters$lookup$mv),
    c("description", "module")
  )
})

test_that("writing refuses to replace a file unless asked", {
  local_multi_version_lookup()
  clear_settings_options()
  path <- withr::local_tempfile(fileext = ".json")
  writeLines("{}", path)
  expect_error(
    write_codeminer_settings(path),
    class = "codeminer_settings_exists"
  )
  expect_no_error(write_codeminer_settings(path, overwrite = TRUE))
})

test_that("metadata from another source can be used", {
  local_multi_version_lookup()
  clear_settings_options()
  metadata <- get_codeminer_metadata()
  path <- withr::local_tempfile(fileext = ".json")
  write_codeminer_settings(
    path,
    metadata = metadata,
    source = "https://example.org",
    database = list(built_at = "then")
  )
  settings <- read_codeminer_settings(path)
  expect_identical(settings$provenance$source, "https://example.org")
  expect_identical(settings$full$lookup_version, c(mv = "v2"))
  expect_message(
    use_codeminer_settings(
      settings,
      metadata = metadata,
      database = list(built_at = "now")
    ),
    "built at"
  )
})

# --- Using ----------------------------------------------------------------------------

test_that("using a file replaces all four options and returns the old ones", {
  local_multi_version_lookup()
  clear_settings_options()
  withr::local_options(
    codeminer.lookup_version = c(mv = "v1"),
    codeminer.map_version = c("A > B" = "UKB v4"),
    codeminer.col_filters = NA
  )
  old <- use_codeminer_settings(fixture("absent.json"))
  expect_null(getOption("codeminer.lookup_version"))
  expect_null(getOption("codeminer.map_version"))
  expect_null(getOption("codeminer.col_filters"))
  expect_identical(old$codeminer.lookup_version, c(mv = "v1"))
  options(old)
  expect_identical(getOption("codeminer.col_filters"), NA)
})

test_that("a file that fails to read leaves the session alone", {
  local_multi_version_lookup()
  clear_settings_options()
  withr::local_options(codeminer.lookup_version = c(mv = "v1"))
  expect_error(use_codeminer_settings(fixture("not-settings.json")))
  expect_identical(getOption("codeminer.lookup_version"), c(mv = "v1"))
})

test_that("unregistered entries warn when the file is used, not at the query", {
  local_multi_version_lookup()
  clear_settings_options()
  path <- withr::local_tempfile(fileext = ".json")
  writeLines(
    '{"format": "codeminer_settings", "format_version": 1, "changes": {
      "lookup_version": {"mv": "v9", "nope": "v1"},
      "col_filters": {"lookup": {"mv": {"module": ["m1", "m9"]}}}}}',
    path
  )
  expect_warning(
    use_codeminer_settings(path),
    class = "codeminer_settings_unmatched"
  )
  warning <- tryCatch(
    use_codeminer_settings(path),
    codeminer_settings_unmatched = function(w) conditionMessage(w)
  )
  expect_match(warning, "the database has no version \"v9\"")
  expect_match(warning, "no lookup table called \"nope\"")
  # "mv" stays on "v9", which has no registered values to check "m9" against
  expect_no_match(warning, "m9")
  # The option readers do not warn again
  expect_no_warning(option_versions("lookup"))
  expect_no_warning(option_col_filters())
})

test_that("the warning says what happens to unregistered entries when used", {
  local_multi_version_lookup()
  clear_settings_options()
  use_file <- function(settings) {
    path <- withr::local_tempfile(fileext = ".json")
    writeLines(
      paste0(
        '{"format": "codeminer_settings", "format_version": 1, "changes": ',
        settings,
        "}"
      ),
      path
    )
    expect_warning(
      use_codeminer_settings(path),
      class = "codeminer_settings_unmatched"
    )
  }
  mv_codes <- function() suppressMessages(CODES("all", type = "mv"))$code
  path <- withr::local_tempfile(fileext = ".json")
  writeLines(
    '{"format": "codeminer_settings", "format_version": 1,
      "changes": {"lookup_version": {"mv": "v9"}}}',
    path
  )
  warning <- tryCatch(
    use_codeminer_settings(path),
    codeminer_settings_unmatched = function(w) conditionMessage(w)
  )
  expect_match(warning, "does not fully match the database:")
  expect_match(warning, "queries of this\\s+table\\s+will\\s+error")
  expect_no_match(warning, "the app")

  # An unknown version is set as written, and errors at the query
  use_file('{"lookup_version": {"mv": "v9"}}')
  expect_identical(getOption("codeminer.lookup_version"), c(mv = "v9"))
  expect_error(mv_codes(), "No lookup metadata found for \"mv\" version \"v9\"")

  # An unknown table is ignored
  use_file('{"lookup_version": {"nope": "v1"}}')
  expect_identical(mv_codes(), c("A", "C"))

  # An unknown value matches no rows
  use_file('{"col_filters": {"lookup": {"mv": {"module": ["m1", "m9"]}}}}')
  expect_identical(mv_codes(), "A")
  use_file('{"col_filters": {"lookup": {"mv": {"module": ["m9"]}}}}')
  expect_identical(mv_codes(), character())
})

test_that("the warning can say an unregistered version falls back to latest", {
  local_multi_version_lookup()
  tables <- config_app_tables()
  table <- purrr::detect(tables, \(table) table$key == "mv")
  settings <- list(
    lookup_version = c(mv = "v9", nope = "v1"),
    col_filters = list(lookup = list(mv = list(module = c("m1", "m9"))))
  )
  warning <- tryCatch(
    settings_check_tables(settings, tables, unknown_version = "latest"),
    codeminer_settings_unmatched = function(w) conditionMessage(w)
  )
  expect_match(warning, "the database has no version \"v9\"")
  expect_match(warning, "The latest\\s+version\\s+is\\s+used\\s+instead")
  expect_match(warning, "Its settings\\s+are\\s+ignored")
  expect_match(warning, "It matches no\\s+rows")
  expect_no_match(warning, "errors at the")

  # Which is what the records for those settings do
  record <- config_settings_records(
    tables,
    settings,
    unknown_version = "latest"
  )[[table$id]]
  expect_identical(record$version, "latest")
  expect_identical(config_resolve_version(table, record$version), "v2")
  expect_identical(config_entry(table, record), list(module = c("m1", "m9")))
  expect_identical(
    settings_unregistered_versions(settings, tables),
    "mv (lookup)"
  )
  expect_identical(
    settings_unregistered_versions(list(lookup_version = c(mv = "v1")), tables),
    character()
  )

  # Only a table put on its latest version has its values checked
  on_latest <- suppressWarnings(
    settings_check_tables(settings, tables, unknown_version = "latest")
  )
  as_written <- suppressWarnings(settings_check_tables(settings, tables))
  expect_identical(
    unname(setdiff(on_latest, as_written)),
    paste(
      "mv (lookup), column module: the database has no value \"m9\" in",
      "version \"v2\"."
    )
  )
  expect_length(setdiff(as_written, on_latest), 0)
  expect_error(settings_check_tables(settings, tables, unknown_version = "x"))
})

test_that("filter values are checked against the version the file selects", {
  local_multi_version_lookup()
  clear_settings_options()
  path <- withr::local_tempfile(fileext = ".json")
  # m3 is registered in v2 only
  writeLines(
    '{"format": "codeminer_settings", "format_version": 1, "changes": {
      "lookup_version": {"mv": "v1"},
      "col_filters": {"lookup": {"mv": {"module": ["m3"]}}}}}',
    path
  )
  expect_warning(use_codeminer_settings(path), "m3")
  writeLines(
    '{"format": "codeminer_settings", "format_version": 1, "changes": {
      "col_filters": {"lookup": {"mv": {"module": ["m3"]}}}}}',
    path
  )
  expect_no_warning(use_codeminer_settings(path))
})

test_that("apply = \"full\" applies every table as it was written", {
  local_multi_version_lookup()
  clear_settings_options()
  path <- withr::local_tempfile(fileext = ".json")
  write_codeminer_settings(path)

  use_codeminer_settings(path, apply = "full")
  expect_identical(getOption("codeminer.lookup_version"), c(mv = "v2"))
  expect_identical(
    getOption("codeminer.col_filters"),
    list(lookup = list(mv = list(module = c("m1", "m3"))))
  )
  expect_identical(
    unclass(get_col_filters("active")),
    unclass(get_col_filters("defaults")),
    ignore_attr = TRUE
  )
})

test_that("a file without full settings cannot be applied in full", {
  expect_error(
    use_codeminer_settings(fixture("absent.json"), apply = "full"),
    class = "codeminer_settings_invalid"
  )
})

test_that("tables that now resolve differently are reported", {
  local_multi_version_lookup()
  clear_settings_options()
  path <- withr::local_tempfile(fileext = ".json")
  # Written while "latest" meant v1
  withr::local_options(codeminer.lookup_version = c(mv = "v1"))
  write_codeminer_settings(path)
  doc <- jsonlite::parse_json(read_settings_text(path))
  doc$changes <- rlang::set_names(list(), character())
  write_settings_text(
    jsonlite::toJSON(doc, auto_unbox = TRUE, null = "null", pretty = TRUE),
    path
  )

  # A warning, so that it is not missed in a script
  expect_warning(
    use_codeminer_settings(path),
    "\"v1\" then, \"v2\" now",
    class = "codeminer_settings_drift"
  )
  expect_no_warning(use_codeminer_settings(path, apply = "full"))
  expect_no_message(use_codeminer_settings(path, apply = "full"))
  expect_identical(getOption("codeminer.lookup_version"), c(mv = "v1"))
})

# A file whose `changes` and `full` each give "mv" a version, or `NULL` for none
write_version_file <- function(changes, full, .envir = parent.frame()) {
  path <- withr::local_tempfile(fileext = ".json", .local_envir = .envir)
  layer <- function(version) {
    if (is.null(version)) {
      "{}"
    } else {
      paste0('{"lookup_version": {"mv": "', version, '"}}')
    }
  }
  writeLines(
    paste0(
      '{"format": "codeminer_settings", "format_version": 1, "changes": ',
      layer(changes),
      ', "full": ',
      layer(full),
      "}"
    ),
    path
  )
  path
}

# The drift report's bullets for "mv" when a file is used
drift_report <- function(path, ...) {
  messages <- character()
  withCallingHandlers(
    suppressWarnings(
      use_codeminer_settings(path, ...),
      classes = "codeminer_settings_unmatched"
    ),
    codeminer_settings_drift = function(w) {
      messages <<- c(messages, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  lines <- unlist(strsplit(gsub("\n  ", " ", messages), "\n"))
  sub("^\\S+ ", "", grep("mv \\(lookup\\): ", lines, value = TRUE))
}

expect_mv_query_errors <- function() {
  expect_error(
    suppressMessages(CODES("all", type = "mv")),
    "No lookup metadata found for \"mv\" version \"v9\""
  )
}

test_that("a file written from a session on an unregistered version says so", {
  local_multi_version_lookup()
  clear_settings_options()
  withr::local_options(
    codeminer.lookup_version = c(mv = "v9"),
    codeminer.col_filters = list(lookup = list(mv = list(module = "m1")))
  )
  # The option's own notice, given once when it is first read
  expect_warning(
    option_versions("lookup"),
    class = "codeminer_version_option_unmatched"
  )
  expect_mv_query_errors()

  path <- withr::local_tempfile(fileext = ".json")
  expect_warning(
    write_codeminer_settings(path),
    "mv (lookup): version \"v9\" (registered: \"v2\", \"v1\")",
    fixed = TRUE,
    class = "codeminer_settings_unmatched"
  )
  file <- read_codeminer_settings(path)
  # The record of what was in force is the version held, and no filters:
  # not the latest version and its filters, which no query used
  expect_identical(file$changes$lookup_version, c(mv = "v9"))
  expect_identical(file$full$lookup_version, c(mv = "v9"))
  expect_null(file$full$col_filters)
})

test_that("a file written from a session on registered versions does not warn", {
  local_multi_version_lookup()
  clear_settings_options()
  withr::local_options(codeminer.lookup_version = c(mv = "v1"))
  path <- withr::local_tempfile(fileext = ".json")
  expect_no_warning(write_codeminer_settings(path))
})

test_that("values are not checked against another version than the one set", {
  local_multi_version_lookup()
  clear_settings_options()
  tables <- config_app_tables()
  settings <- list(
    lookup_version = c(mv = "v9"),
    col_filters = list(lookup = list(mv = list(module = "zz")))
  )
  version_bullet <- paste(
    "mv (lookup): the database has no version \"v9\"",
    "(it has \"v2\", \"v1\")."
  )

  # Set as written, the table stays on "v9", which has no values to check
  expect_identical(
    unname(settings_check_tables(settings, tables, warn = FALSE)),
    version_bullet
  )
  # Put on its latest version, its values are checked against that version
  expect_identical(
    unname(settings_check_tables(
      settings,
      tables,
      warn = FALSE,
      unknown_version = "latest"
    )),
    c(
      version_bullet,
      paste(
        "mv (lookup), column module: the database has no value \"zz\" in",
        "version \"v2\"."
      )
    )
  )
})

test_that("the drift report does not offer full for an unregistered version", {
  local_multi_version_lookup()
  clear_settings_options()
  report <- function(path) {
    messages <- character()
    withCallingHandlers(
      use_codeminer_settings(path),
      codeminer_settings_drift = function(w) {
        messages <<- c(messages, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )
    gsub("\\s+", " ", paste(messages, collapse = " "))
  }

  # Written on a version since withdrawn: pinning would set a version that
  # errors
  withdrawn <- report(write_version_file(NULL, "v9"))
  expect_match(withdrawn, "version \"v9\" then, \"v2\" now", fixed = TRUE)
  expect_match(
    withdrawn,
    "does not register for: mv (lookup). i `apply = \"full\"` would set that version",
    fixed = TRUE
  )
  expect_no_match(withdrawn, "to apply the settings exactly as they were")

  # Written on a version still registered: pinning is the way back
  kept <- report(write_version_file(NULL, "v1"))
  expect_match(
    kept,
    "Use `apply = \"full\"` to apply the settings exactly as they were"
  )
})

test_that("the drift report never says an unregistered version is on latest", {
  local_multi_version_lookup()
  clear_settings_options()

  # Unregistered in both layers: set as written, as it was then, so no drift
  path <- write_version_file("v9", "v9")
  expect_warning(
    use_codeminer_settings(path),
    "the database has no version \"v9\"",
    class = "codeminer_settings_unmatched"
  )
  expect_identical(drift_report(path), character())
  expect_identical(getOption("codeminer.lookup_version"), c(mv = "v9"))
  expect_mv_query_errors()

  # Unregistered in the settings only: the report agrees with the warning
  purrr::walk(c("v1", "v2"), \(then) {
    path <- write_version_file("v9", then)
    expect_identical(
      drift_report(path),
      paste0(
        "mv (lookup): version \"",
        then,
        "\" then, \"v9\" now, which is not registered, so it errors at the ",
        "query."
      )
    )
    expect_identical(getOption("codeminer.lookup_version"), c(mv = "v9"))
    expect_mv_query_errors()
  })

  # Unregistered in the record only: what is set now is registered and used
  path <- write_version_file("v1", "v9")
  expect_identical(
    drift_report(path),
    "mv (lookup): version \"v9\" then, \"v1\" now."
  )
  expect_identical(suppressMessages(CODES("all", type = "mv"))$code, "B")
  path <- write_version_file(NULL, "v9")
  expect_identical(
    drift_report(path),
    "mv (lookup): version \"v9\" then, \"v2\" now."
  )
  expect_identical(
    suppressMessages(CODES("all", type = "mv"))$code,
    c("A", "C")
  )

  # Pinned, the record is set as written and there is no report
  expect_identical(drift_report(path, apply = "full"), character())
  expect_identical(getOption("codeminer.lookup_version"), c(mv = "v9"))
  expect_mv_query_errors()
})

test_that("the filters of a table on an unregistered version are not compared", {
  local_multi_version_lookup()
  clear_settings_options()
  path <- withr::local_tempfile(fileext = ".json")
  layer <- function(module) {
    paste0(
      '{"lookup_version": {"mv": "v9"}, "col_filters": {"lookup": {"mv": ',
      '{"module": ["',
      module,
      '"]}}}}'
    )
  }
  writeLines(
    paste0(
      '{"format": "codeminer_settings", "format_version": 1, "changes": ',
      layer("m1"),
      ', "full": ',
      layer("m2"),
      "}"
    ),
    path
  )
  expect_identical(drift_report(path), character())
  expect_mv_query_errors()
})

test_that("strict refuses an unregistered version before any drift report", {
  local_multi_version_lookup()
  clear_settings_options()
  path <- write_version_file("v9", "v1")
  expect_error(
    expect_no_message(use_codeminer_settings(path, strict = TRUE)),
    "the database has no version \"v9\"",
    class = "codeminer_settings_unmatched"
  )
  expect_null(getOption("codeminer.lookup_version"))
  expect_identical(
    suppressMessages(CODES("all", type = "mv"))$code,
    c("A", "C")
  )
})

test_that("one function says what settings select and what is registered", {
  local_multi_version_lookup()
  tables <- config_app_tables()
  table <- purrr::detect(tables, \(table) table$key == "mv")
  choice <- function(version, unknown_version) {
    settings <- list(lookup_version = c(mv = version))
    settings_table_versions(settings, tables, unknown_version)[[table$id]]
  }

  # The two callers differ only in what an unregistered version becomes
  expect_identical(
    choice("v9", "error"),
    list(named = "v9", registered = FALSE, version = "v9")
  )
  expect_identical(
    choice("v9", "latest"),
    list(named = "v9", registered = FALSE, version = "latest")
  )
  purrr::walk(c("v1", "latest"), \(version) {
    expect_identical(choice(version, "error"), choice(version, "latest"))
    expect_true(choice(version, "error")$registered)
    expect_identical(choice(version, "error")$version, version)
  })
  expect_identical(
    settings_table_versions(list(), tables, "error")[[table$id]],
    list(named = "latest", registered = TRUE, version = "latest")
  )
  expect_error(choice("v9", "x"))
  expect_error(settings_table_versions(list(), tables))

  # And the records follow it
  settings <- list(
    lookup_version = c(mv = "v9"),
    col_filters = list(lookup = list(mv = list(module = "m1")))
  )
  as_written <- config_settings_records(tables, settings, "error")[[table$id]]
  expect_identical(as_written$version, "v9")
  expect_identical(
    settings_full(tables, list(as_written) |> rlang::set_names(table$id)),
    list(lookup_version = c(mv = "v9"))
  )
  on_latest <- config_settings_records(tables, settings, "latest")[[table$id]]
  expect_identical(on_latest$version, "latest")
  expect_identical(config_entry(table, on_latest), list(module = "m1"))
})

add_v3_with_status <- function() {
  suppressMessages(add_lookup_table(
    data.frame(
      code = c("A", "B", "C"),
      description = c("a", "b", "c"),
      module = c("m1", "m2", "m3"),
      status = c("on", "on", "off")
    ),
    lookup_metadata(
      "mv",
      lookup_version = "v3",
      col_filters = list(
        module = list(values = c("m1", "m2", "m3"), defaults = c("m1", "m3")),
        status = list(values = c("on", "off"), defaults = "on")
      )
    )
  ))
}

test_that("full keeps the columns it leaves unfiltered", {
  local_multi_version_lookup()
  clear_settings_options()
  withr::local_options(
    codeminer.col_filters = list(lookup = list(mv = list(module = NA)))
  )
  path <- withr::local_tempfile(fileext = ".json")
  write_codeminer_settings(path)
  x <- read_codeminer_settings(path)
  expect_identical(x$full$col_filters$lookup$mv, list(module = NA))
  # The settings layer drops it, as the options do
  expect_length(x$changes$col_filters$lookup$mv, 0)
})

test_that("columns the database now filters by default are reported", {
  local_multi_version_lookup()
  clear_settings_options()
  withr::local_options(
    codeminer.col_filters = list(lookup = list(mv = list(module = "m1")))
  )
  path <- withr::local_tempfile(fileext = ".json")
  write_codeminer_settings(path)
  clear_settings_options()
  # A new release filters a column the file did not know about
  add_v3_with_status()

  # The new release is also a change of version, reported in its own warning
  expect_warning(
    expect_warning(
      use_codeminer_settings(path),
      "\"mv\" \\(lookup\\): status, filtered by default to \"on\"",
      class = "codeminer_settings_new_filters"
    ),
    "version \"v2\" then, \"v3\" now",
    class = "codeminer_settings_drift"
  )

  # Pinned to v2, which has no status column
  expect_no_warning(use_codeminer_settings(path, apply = "full"))
})

test_that("strict refuses mismatches and sets nothing", {
  local_multi_version_lookup()
  clear_settings_options()
  withr::local_options(
    codeminer.col_filters = list(lookup = list(mv = list(module = "m1")))
  )
  path <- withr::local_tempfile(fileext = ".json")
  write_codeminer_settings(path)
  clear_settings_options()

  expect_no_warning(use_codeminer_settings(path, strict = TRUE))
  clear_settings_options()

  add_v3_with_status()
  expect_error(
    use_codeminer_settings(path, strict = TRUE),
    class = "codeminer_settings_unmatched"
  )
  expect_null(getOption("codeminer.col_filters"))

  bad <- withr::local_tempfile(fileext = ".json")
  writeLines(
    '{"format": "codeminer_settings", "format_version": 1,
      "changes": {"lookup_version": {"mv": "v9"}}}',
    bad
  )
  expect_error(
    use_codeminer_settings(bad, strict = TRUE),
    "the database has no version \"v9\"",
    class = "codeminer_settings_unmatched"
  )
  expect_null(getOption("codeminer.lookup_version"))
})

test_that("without a database, only the format is checked", {
  withr::local_envvar(CODEMINER_DB_PATH = "")
  if (
    exists("con", envir = .codeminer_env) && DBI::dbIsValid(.codeminer_env$con)
  ) {
    codeminer_disconnect()
  }
  clear_settings_options()
  local_mocked_bindings(get_db_con = function(...) stop("no database"))
  expect_message(
    use_codeminer_settings(fixture("null-table.json")),
    "not checked"
  )
  expect_identical(
    getOption("codeminer.col_filters"),
    list(relationship = list("SNOMED CT" = NA))
  )
})

# --- Filter values the database does not register -------------------------------

test_that("one function finds the filter values that are not registered", {
  local_multi_version_lookup()
  tables <- config_app_tables()
  values_of <- function(settings) {
    settings_unregistered_values(settings, tables) |>
      purrr::map(\(found) found[c("column", "values", "version", "emptied")])
  }
  filters <- function(...) {
    list(col_filters = list(lookup = list(mv = list(...))))
  }

  # Against the latest version, v2, which registers m1 to m3
  expect_identical(
    values_of(filters(module = c("m1", "m9", "m3", "m8"))),
    list(list(
      column = "module",
      values = c("m9", "m8"),
      version = "v2",
      emptied = FALSE
    ))
  )
  expect_true(values_of(filters(module = "m9"))[[1]]$emptied)
  found <- settings_unregistered_values(filters(module = "m9"), tables)[[1]]
  expect_identical(
    found[c("type", "key", "table")],
    list(
      type = "lookup",
      key = "mv",
      table = "mv"
    )
  )

  # Against the version the settings select: v1 does not register m3
  on_v1 <- c(list(lookup_version = c(mv = "v1")), filters(module = "m3"))
  expect_identical(values_of(on_v1)[[1]]$version, "v1")
  # And against the latest, for a version that is not registered
  on_v9 <- c(list(lookup_version = c(mv = "v9")), filters(module = "m3"))
  expect_identical(values_of(on_v9), list())

  # Nothing to find: registered values, an empty selection, unfiltered
  # columns and tables, a column with no registered filter, an unknown table
  expect_identical(values_of(filters(module = c("m1", "m2"))), list())
  expect_identical(values_of(filters(module = character())), list())
  expect_identical(values_of(filters(module = NA)), list())
  expect_identical(values_of(filters(description = "zz")), list())
  expect_identical(
    values_of(list(col_filters = list(lookup = list(mv = NA)))),
    list()
  )
  expect_identical(
    values_of(list(col_filters = list(lookup = list(nope = list(a = "b"))))),
    list()
  )
  expect_identical(values_of(list(col_filters = NA)), list())
  expect_identical(values_of(list()), list())
})

test_that("a caller says whether unregistered filter values are kept", {
  local_multi_version_lookup()
  tables <- config_app_tables()
  table <- purrr::detect(tables, \(table) table$key == "mv")
  settings <- list(
    col_filters = list(
      lookup = list(
        mv = list(module = c("m1", "m9"), description = "zz"),
        nope = list(a = "b")
      )
    )
  )
  # Kept as written unless asked, as `use_codeminer_settings()` needs
  expect_identical(settings_col_filters(settings, tables), settings$col_filters)
  expect_identical(
    settings_col_filters(settings, tables, "keep"),
    settings$col_filters
  )
  # Dropping touches nothing else
  dropped <- settings_col_filters(settings, tables, "drop")
  expect_identical(dropped$lookup$mv$module, "m1")
  expect_identical(dropped$lookup$mv$description, "zz")
  expect_identical(dropped$lookup$nope, list(a = "b"))
  expect_error(settings_col_filters(settings, tables, "x"))

  entry <- function(settings, ...) {
    record <- config_settings_records(tables, settings, ...)[[table$id]]
    config_entry(table, record)
  }
  expect_identical(entry(settings, "latest"), list(module = c("m1", "m9")))
  expect_identical(entry(settings, "latest", "drop"), list(module = "m1"))

  # A column naming only such values keeps an empty selection
  none <- list(col_filters = list(lookup = list(mv = list(module = "m9"))))
  expect_identical(
    settings_col_filters(none, tables, "drop"),
    list(lookup = list(mv = list(module = character())))
  )
  expect_identical(entry(none, "latest", "drop"), list(module = character()))

  # Whole-file and whole-table "don't filter" pass through
  expect_identical(
    settings_col_filters(list(col_filters = NA), tables, "drop"),
    NA
  )
  expect_null(settings_col_filters(list(), tables, "drop"))
  off <- list(col_filters = list(lookup = list(mv = NA)))
  expect_identical(settings_col_filters(off, tables, "drop"), off$col_filters)

  # A mapping keyed in the other direction is found
  local_build_temp_dummy_database()
  mapping_tables <- config_app_tables()
  reversed <- list(
    col_filters = list(
      mapping = list("ICD-10 > Read v2" = list(icd10_code_def = c("1", "99")))
    )
  )
  expect_identical(
    settings_col_filters(reversed, mapping_tables, "drop"),
    list(mapping = list("ICD-10 > Read v2" = list(icd10_code_def = "1")))
  )
})

test_that("columns with no registered filter are found, and reported if dropped", {
  local_multi_version_lookup()
  tables <- config_app_tables()
  settings <- list(
    lookup_version = c(mv = "v1"),
    col_filters = list(
      lookup = list(
        mv = list(module = "m1", description = "a"),
        nope = list(other = "x")
      )
    )
  )
  expect_identical(
    settings_unregistered_columns(settings, tables),
    list(list(
      type = "lookup",
      key = "mv",
      table = "mv",
      column = "description",
      version = "v1"
    ))
  )
  expect_identical(settings_unregistered_columns(list(), tables), list())
  off <- list(col_filters = list(lookup = list(mv = NA)))
  expect_identical(settings_unregistered_columns(off, tables), list())

  # Set as written, such a column is a filter like any other, so no mismatch
  no_table <- "The database has no lookup table called \"nope\"."
  expect_identical(
    unname(settings_check_tables(settings, tables, warn = FALSE)),
    no_table
  )
  # Loaded into the app's draft, it is left out, which the warning says
  expect_identical(
    unname(settings_check_tables(
      settings,
      tables,
      warn = FALSE,
      unknown_value = "drop"
    )),
    c(
      no_table,
      paste(
        "mv (lookup): the file filters on column description, which the app",
        "cannot show."
      )
    )
  )
})

test_that("a column's values are put in the order its table registers them", {
  expect_identical(
    order_filter_values(c("3", "x", "1"), c("1", "2", "3")),
    c("1", "3", "x")
  )
  expect_identical(order_filter_values(character(), c("1", "2")), character())

  local_multi_version_lookup()
  clear_settings_options()
  tables <- config_app_tables()
  table <- purrr::detect(tables, \(table) table$key == "mv")
  # v2 registers m1, m2, m3; "m9" is not registered and "nope" is no table
  settings <- list(
    col_filters = list(
      lookup = list(
        mv = list(module = c("m3", "m9", "m1"), description = c("b", "a")),
        nope = list(other = c("z", "y"))
      )
    )
  )
  expect_identical(
    settings_ordered_col_filters(settings, tables),
    list(
      lookup = list(
        mv = list(module = c("m1", "m3", "m9"), description = c("b", "a")),
        nope = list(other = c("z", "y"))
      )
    )
  )
  expect_identical(
    settings_ordered_col_filters(list(col_filters = NA), tables),
    NA
  )

  # A record holds them that way round, as the app's tick boxes give them
  record <- config_settings_records(tables, settings, "latest")[[table$id]]
  expect_identical(record$cols$module, c("m1", "m3", "m9"))

  # So a written file does not depend on how a selection was typed
  written <- function(modules) {
    withr::local_options(
      codeminer.col_filters = list(lookup = list(mv = list(module = modules)))
    )
    path <- withr::local_tempfile(fileext = ".json")
    write_codeminer_settings(path)
    file <- read_codeminer_settings(path)
    list(
      changes = file$changes$col_filters$lookup$mv$module,
      full = file$full$col_filters$lookup$mv$module
    )
  }
  expect_identical(written(c("m3", "m1")), written(c("m1", "m3")))
  expect_identical(
    written(c("m3", "m1")),
    list(changes = c("m1", "m3"), full = c("m1", "m3"))
  )
})

test_that("each line of the warning says what is done about a value", {
  local_multi_version_lookup()
  tables <- config_app_tables()
  settings <- list(
    col_filters = list(lookup = list(mv = list(module = c("m1", "m9"))))
  )
  warning_for <- function(...) {
    tryCatch(
      settings_check_tables(settings, tables, ...),
      codeminer_settings_unmatched = function(w) conditionMessage(w)
    )
  }
  expect_match(warning_for(), "It matches no rows\\.$")
  expect_no_match(warning_for(), "left out")
  expect_match(
    warning_for(unknown_version = "latest", unknown_value = "drop"),
    "It was left out, which changes\\s+no\\s+results\\.$"
  )
  # A column given no other value returns no rows, kept or left out
  only_unknown <- list(
    col_filters = list(lookup = list(mv = list(module = "m9")))
  )
  purrr::walk(c("keep", "drop"), \(unknown_value) {
    expect_warning(
      settings_check_tables(
        only_unknown,
        tables,
        unknown_value = unknown_value
      ),
      "No other value was given, so this\\s+filter\\s+returns\\s+no\\s+rows"
    )
  })
  # The mismatches found are the same whatever is done with them
  expect_identical(
    suppressWarnings(settings_check_tables(settings, tables)),
    suppressWarnings(
      settings_check_tables(settings, tables, unknown_value = "drop")
    )
  )
  expect_identical(
    suppressWarnings(settings_check_tables(settings, tables)),
    "mv (lookup), column module: the database has no value \"m9\" in version \"v2\"."
  )
  expect_error(settings_check_tables(settings, tables, unknown_value = "x"))
})

test_that("using a file sets unregistered filter values as written", {
  local_multi_version_lookup()
  clear_settings_options()
  path <- withr::local_tempfile(fileext = ".json")
  writeLines(
    '{"format": "codeminer_settings", "format_version": 1, "changes": {
      "col_filters": {"lookup": {"mv": {"module": ["m1", "m9"]}}}}}',
    path
  )
  warning <- tryCatch(
    use_codeminer_settings(path),
    codeminer_settings_unmatched = function(w) conditionMessage(w)
  )
  expect_match(warning, "the database has no\\s+value\\s+\"m9\"")
  expect_match(warning, "It matches no rows\\.$")
  expect_no_match(warning, "the app")
  suppressWarnings(use_codeminer_settings(path))
  expect_identical(
    getOption("codeminer.col_filters"),
    list(lookup = list(mv = list(module = c("m1", "m9"))))
  )
  suppressWarnings(use_codeminer_settings(
    path,
    apply = "changes",
    strict = FALSE
  ))
  expect_error(
    use_codeminer_settings(path, strict = TRUE),
    class = "codeminer_settings_unmatched"
  )
})

# --- Files that cannot be read ---------------------------------------------------

test_that("a file that is not JSON, or is empty, is refused plainly", {
  path <- withr::local_tempfile(fileext = ".json")
  message_for <- function(text) {
    writeLines(text, path, sep = "")
    error <- expect_error(
      read_codeminer_settings(path),
      class = "codeminer_settings_invalid"
    )
    cli::ansi_strip(conditionMessage(error))
  }
  not_json <- message_for("hello, this is not json")
  expect_match(not_json, "is not a valid codeminer settings file")
  expect_match(not_json, "It is not valid JSON\\.")
  expect_match(
    not_json,
    "The JSON parser reported: lexical error: invalid char in json text\\.$"
  )
  # Not the parser's pointer into the text
  expect_no_match(not_json, "right here")
  expect_no_match(not_json, "---")

  cut_off <- message_for('{"format": "codeminer_settings", "format_ver')
  expect_match(cut_off, "It is not valid JSON\\.")
  expect_match(
    cut_off,
    "The JSON parser reported: parse error: premature EOF\\.$"
  )
  expect_no_match(cut_off, "right here")

  expect_match(message_for(""), "It is empty\\.$")
  expect_match(message_for(" \n\t\n"), "It is empty\\.$")
  expect_no_match(message_for(""), "parse")

  # Braces in the text are not read as cli markup
  expect_match(message_for("{.nope {x}}"), "It is not valid JSON\\.")

  writeBin(as.raw(c(0, 1, 2, 255, 0, 7)), path)
  expect_error(
    read_codeminer_settings(path),
    "is not a text file",
    class = "codeminer_settings_invalid"
  )
  # JSON that is not a settings file says what is wrong, as before
  expect_match(message_for("[1, 2]"), "It must be a JSON object")
})

test_that("a file can be named as something other than its path", {
  path <- withr::local_tempfile(fileext = ".json")
  message_for <- function(text, class = "codeminer_settings_invalid") {
    writeLines(text, path, sep = "")
    error <- expect_error(
      read_settings_file(path, name = "chosen.json"),
      class = class
    )
    cli::ansi_strip(conditionMessage(error))
  }
  messages <- c(
    message_for("nope"),
    message_for(""),
    message_for('{"format": "other"}'),
    message_for(
      '{"format": "codeminer_settings", "format_version": 9, "changes": {}}',
      class = "codeminer_settings_too_new"
    ),
    message_for(
      '{"format": "codeminer_settings", "format_version": 1,
        "changes": {"lookup_version": null}}'
    )
  )
  expect_match(messages, "chosen.json", fixed = TRUE)
  expect_no_match(messages, basename(path), fixed = TRUE)
  writeBin(as.raw(c(0xff, 0xfe, 0x41)), path)
  expect_error(
    read_settings_file(path, name = "chosen.json"),
    "chosen.json. is not valid UTF-8",
    class = "codeminer_settings_invalid"
  )
  expect_error(
    read_settings_file(withr::local_tempfile(), name = "chosen.json"),
    "chosen.json. does not exist",
    class = "codeminer_settings_invalid"
  )

  # The result still records where it was read from, and the exported
  # function names the path it was given
  writeLines(
    '{"format": "codeminer_settings", "format_version": 1, "changes": {}}',
    path
  )
  expect_identical(read_settings_file(path, name = "chosen.json")$path, path)
  expect_identical(read_codeminer_settings(path)$path, path)
  writeLines("nope", path)
  expect_error(read_codeminer_settings(path), basename(path), fixed = TRUE)
})
