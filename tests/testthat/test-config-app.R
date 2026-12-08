skip_if_not_installed("shiny")

# The "mv" lookup from local_multi_version_lookup(): v2 is latest, with
# modules m1-m3 and defaults m1, m3; v1 has modules m1-m2 and default m2.
mv_table <- function(tables) {
  purrr::detect(tables, \(table) table$type == "lookup" && table$key == "mv")
}

# Set one input whose id is built at run time
set_input <- function(session, id, value) {
  do.call(session$setInputs, rlang::set_names(list(value), id))
}

test_that("codeminer_config_app() returns the app without launching it", {
  local_multi_version_lookup()
  expect_s3_class(codeminer_config_app(launch = FALSE), "shiny.appobj")
})

test_that("the server starts outside a reactive context", {
  # testServer() runs the server inside isolate(); a browser session does not
  local_multi_version_lookup()
  session <- shiny::MockShinySession$new()
  on.exit(session$close(), add = TRUE)
  expect_no_error(
    config_app_server(config_app_tables())(
      input = session$input,
      output = session$output,
      session = session
    )
  )
})

test_that("config_app_tables() lists each table's versions and filters", {
  local_multi_version_lookup()
  table <- mv_table(config_app_tables())
  expect_setequal(table$versions, c("v1", "v2"))
  expect_identical(table$latest, "v2")
  expect_identical(table$specs$v1$module$values, c("m1", "m2"))
  expect_identical(names(table$col_ids), "module")
})

test_that("records start from the session's options", {
  local_multi_version_lookup()
  tables <- config_app_tables()
  table <- mv_table(tables)

  record <- config_session_records(tables)[[table$id]]
  expect_identical(record$version, "latest")
  expect_identical(config_entry(table, record), list(module = c("m1", "m3")))

  withr::local_options(
    codeminer.lookup_version = c(mv = "v1"),
    codeminer.col_filters = list(lookup = list(mv = NA))
  )
  record <- config_session_records(tables)[[table$id]]
  expect_identical(record$version, "v1")
  expect_true(record$off)
  # The ticks behind an unfiltered table are the defaults
  expect_identical(record$cols$module, "m2")
})

test_that("switching version keeps edited ticks and drops unregistered ones", {
  local_multi_version_lookup()
  table <- mv_table(config_app_tables())

  # Untouched: moves to the new version's defaults
  switched <- config_switch_version(table, config_record(table, "v2"), "v1")
  expect_identical(switched$record$cols$module, "m2")
  expect_length(switched$dropped, 0)

  # Edited: keeps what v1 registers, reports the rest
  record <- config_record(table, "v2", list(module = c("m2", "m3")))
  switched <- config_switch_version(table, record, "v1")
  expect_identical(switched$record$cols$module, "m2")
  expect_identical(switched$dropped, "module: m3")
})

test_that("the app's controls change the draft and its commands", {
  local_multi_version_lookup()
  tables <- config_app_tables()
  table <- mv_table(tables)
  id <- table$id

  shiny::testServer(config_app_server(tables), {
    # A browser session flushes once on start; testServer() does not
    session$flushReact()
    changed <- function() output[[paste0(id, "_changed_filters")]]
    expect_match(output$options_command, "^# Nothing to set")
    expect_identical(changed(), "")

    # Narrow the filter
    set_input(session, paste0(id, "_c1_values"), "m1")
    expect_identical(draft[[id]]$cols$module, "m1")
    expect_match(output$options_command, "codeminer.col_filters")
    expect_match(output$col_filters_command, "module = \"m1\"", fixed = TRUE)
    expect_identical(changed(), "(changed)")

    # "Don't filter" writes NA, for a column and for a table
    set_input(session, paste0(id, "_c1_off"), TRUE)
    expect_match(output$col_filters_command, "module = NA", fixed = TRUE)
    set_input(session, paste0(id, "_off"), TRUE)
    expect_match(output$col_filters_command, "mv = NA", fixed = TRUE)

    # Reset this table to its defaults
    set_input(session, paste0(id, "_reset"), 1)
    expect_identical(
      config_entry(table, draft[[id]]),
      list(module = c("m1", "m3"))
    )
    expect_identical(changed(), "")
  })
})

test_that("choosing a version swaps the filter choices", {
  local_multi_version_lookup()
  tables <- config_app_tables()
  id <- mv_table(tables)$id

  shiny::testServer(config_app_server(tables), {
    # A browser session flushes once on start; testServer() does not
    session$flushReact()
    set_input(session, paste0(id, "_version"), "v1")
    expect_identical(draft[[id]]$version, "v1")
    expect_identical(draft[[id]]$cols$module, "m2")
    expect_match(
      output$options_command,
      "codeminer.lookup_version = c(mv = \"v1\")",
      fixed = TRUE
    )
    # v1's defaults are not written as filters
    expect_no_match(output$options_command, "col_filters")
    ui <- as.character(output[[paste0(id, "_filters_ui")]]$html)
    expect_match(ui, "Version v1.", fixed = TRUE)
    expect_no_match(ui, "m3", fixed = TRUE)
  })
})

test_that("the tab resets restore the session and the database defaults", {
  local_multi_version_lookup()
  withr::local_options(
    codeminer.lookup_version = c(mv = "v1"),
    codeminer.col_filters = list(lookup = list(mv = list(module = "m1")))
  )
  tables <- config_app_tables()
  table <- mv_table(tables)
  id <- table$id

  shiny::testServer(config_app_server(tables), {
    # A browser session flushes once on start; testServer() does not
    session$flushReact()
    expect_identical(draft[[id]]$version, "v1")
    expect_identical(draft[[id]]$cols$module, "m1")

    set_input(session, "versions_reset_defaults", 1)
    expect_identical(draft[[id]]$version, "latest")
    # Edited filters carry over to the new version
    expect_identical(draft[[id]]$cols$module, "m1")

    set_input(session, "filters_reset_defaults", 1)
    expect_identical(draft[[id]]$cols$module, c("m1", "m3"))
    expect_match(output$options_command, "^# Nothing to set")

    set_input(session, "versions_reset_session", 1)
    set_input(session, "filters_reset_session", 1)
    expect_identical(draft[[id]]$version, "v1")
    expect_identical(draft[[id]]$cols$module, "m1")
    expect_identical(output[[paste0(id, "_changed_versions")]], "")
  })
})

test_that("Apply sets the options and the session follows", {
  local_multi_version_lookup()
  tables <- config_app_tables()
  id <- mv_table(tables)$id

  shiny::testServer(config_app_server(tables), {
    # A browser session flushes once on start; testServer() does not
    session$flushReact()
    set_input(session, paste0(id, "_version"), "v1")
    set_input(session, paste0(id, "_off"), TRUE)
    expect_identical(output[[paste0(id, "_changed_versions")]], "(changed)")

    set_input(session, "apply", 1)
    expect_identical(getOption("codeminer.lookup_version"), c(mv = "v1"))
    expect_identical(
      getOption("codeminer.col_filters"),
      list(lookup = list(mv = NA))
    )
    expect_identical(output[[paste0(id, "_changed_versions")]], "")
    expect_match(output$status, "codeminer.lookup_version", fixed = TRUE)

    # Back to the defaults clears the options
    set_input(session, "versions_reset_defaults", 1)
    set_input(session, "filters_reset_defaults", 1)
    set_input(session, "apply", 2)
    expect_null(getOption("codeminer.lookup_version"))
    expect_null(getOption("codeminer.col_filters"))
  })
})
