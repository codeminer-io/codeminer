# --- r_literal -------------------------------------------------------------------

test_that("r_literal writes values that parse back to the same value", {
  values <- list(
    NA,
    "a",
    c("a", "b"),
    character(),
    c("SNOMED CT" = "v1", "Read v3 > ICD-10" = "v2"),
    list(
      lookup = list(
        "SNOMED CT" = list(module = c("1", "2"), active = NA),
        "ICD-10" = NA
      ),
      mapping = list("Read v3 > ICD-10" = list(status = "a\"b"))
    )
  )
  purrr::walk(values, \(value) {
    expect_identical(eval(parse(text = r_literal(value))), value)
  })
})

test_that("r_literal quotes only names that are not syntactic", {
  expect_identical(
    r_literal(c(ICD10 = "v1", "SNOMED CT" = "v2", "if" = "v3")),
    "c(\n  ICD10 = \"v1\",\n  \"SNOMED CT\" = \"v2\",\n  \"if\" = \"v3\"\n)"
  )
  expect_identical(r_literal(c(ICD10 = "v1")), "c(ICD10 = \"v1\")")
  expect_identical(r_literal(c("a", "b")), "c(\"a\", \"b\")")
})

# --- diff_col_filters ---------------------------------------------------------------

test_that("diff_col_filters keeps only tables that differ, in full", {
  draft <- list(
    lookup = list(
      same_order = list(m = c("2", "1"), n = "x"),
      narrowed = list(m = "1", n = "x"),
      off = NA,
      col_off = list(m = NA, n = "x")
    ),
    mapping = list("A > B" = list(m = "1"))
  )
  defaults <- list(
    lookup = list(
      same_order = list(n = "x", m = c("1", "2")),
      narrowed = list(m = c("1", "2"), n = "x"),
      off = list(m = "1"),
      col_off = list(m = "1", n = "x")
    ),
    mapping = list("A > B" = list(m = "1"))
  )
  expect_identical(
    diff_col_filters(draft, defaults),
    list(lookup = draft$lookup[c("narrowed", "off", "col_off")])
  )
})

test_that("an unfiltered column matches a table with no filters for it", {
  expect_true(same_filter_entry(list(m = NA), list()))
  expect_false(same_filter_entry(NA, list(m = "1")))
  expect_false(same_filter_entry(list(m = character()), list(m = NA)))
})

# --- Commands --------------------------------------------------------------------

test_that("config_options_command writes only what is set", {
  expect_match(config_options_command(list(), list()), "^# Nothing to set")
  expect_null(col_filters_command(list()))

  versions <- versions_option_values(list(
    lookup = c("SNOMED CT" = "v1", "ICD-10" = "latest"),
    mapping = c("Read v3 > ICD-10" = "latest")
  ))
  expect_identical(versions, list(lookup = c("SNOMED CT" = "v1")))

  col_filters <- list(lookup = list("ICD-10" = NA))
  expect_identical(
    config_options_command(col_filters, versions),
    paste(
      "options(",
      "  codeminer.lookup_version = c(\"SNOMED CT\" = \"v1\"),",
      "  codeminer.col_filters = list(",
      "    lookup = list(",
      "      \"ICD-10\" = NA",
      "    )",
      "  )",
      ")",
      sep = "\n"
    )
  )
  expect_identical(
    col_filters_command(col_filters),
    paste(
      "col_filters = list(",
      "  lookup = list(",
      "    \"ICD-10\" = NA",
      "  )",
      ")",
      sep = "\n"
    )
  )
})

test_that("generated commands set valid options", {
  local_multi_version_lookup()
  col_filters <- list(lookup = list(mv = list(module = c("m1", "m2"))))
  versions <- list(lookup = c(mv = "v2"))
  withr::local_options(codeminer.lookup_version = NULL)
  eval(parse(text = config_options_command(col_filters, versions)))
  expect_no_warning(expect_identical(option_versions("lookup"), c(mv = "v2")))
  expect_no_warning(expect_identical(option_col_filters(), col_filters))
  expect_identical(
    get_col_filters("active")$lookup$mv$module,
    c("m1", "m2")
  )
})
