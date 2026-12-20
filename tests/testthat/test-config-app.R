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
    changed <- function() output[[paste0(id, "_changed")]]
    expect_match(output$options_command, "^# Nothing to set")
    expect_identical(changed(), "")
    expect_identical(output$lookup_changed, "")

    # Narrow the filter
    set_input(session, paste0(id, "_c1_values"), "m1")
    expect_identical(draft[[id]]$cols$module, "m1")
    expect_match(output$options_command, "codeminer.col_filters")
    expect_match(output$col_filters_command, "module = \"m1\"", fixed = TRUE)
    expect_identical(changed(), " (changed)")
    expect_identical(output$lookup_changed, " (1 changed)")

    # "Don't filter" writes NA, for a column and for a table
    set_input(session, paste0(id, "_c1_off"), TRUE)
    expect_match(output$col_filters_command, "module = NA", fixed = TRUE)
    set_input(session, paste0(id, "_off"), TRUE)
    expect_match(output$col_filters_command, "mv = NA", fixed = TRUE)

    # Reset this table to its defaults
    set_input(session, paste0(id, "_reset_defaults"), 1)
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
    expect_match(ui, "version v1.", fixed = TRUE)
    expect_no_match(ui, "m3", fixed = TRUE)
    version_ui <- as.character(output[[paste0(id, "_version_ui")]]$html)
    expect_match(version_ui, "(changed)", fixed = TRUE)
  })
})

test_that("changed columns and values are marked", {
  local_multi_version_lookup()
  table <- mv_table(config_app_tables())
  session_record <- config_record(table, "latest")

  record <- config_record(table, "latest", list(module = c("m1", "m2")))
  changes <- config_column_changes(table, record, session_record)
  expect_true(changes$module$changed)
  expect_identical(sort(changes$module$values), c("m2", "m3"))
  ui <- as.character(config_filters_ui(table, record, session_record))
  expect_match(ui, "<span class=\"cm-changed\">m2</span>", fixed = TRUE)
  expect_no_match(ui, "<span class=\"cm-changed\">m1</span>", fixed = TRUE)

  # An unfiltered column is changed, but its values are not compared
  record$col_off[["module"]] <- TRUE
  changes <- config_column_changes(table, record, session_record)
  expect_true(changes$module$changed)
  expect_length(changes$module$values, 0)

  unchanged <- config_column_changes(table, session_record, session_record)
  expect_false(unchanged$module$changed)
})

test_that("the resets restore the session and the database defaults", {
  local_multi_version_lookup()
  withr::local_options(
    codeminer.lookup_version = c(mv = "v1"),
    codeminer.col_filters = list(lookup = list(mv = list(module = "m1")))
  )
  tables <- config_app_tables()
  table <- mv_table(tables)
  id <- table$id

  shiny::testServer(config_app_server(tables), {
    session$flushReact()
    expect_identical(draft[[id]]$version, "v1")
    expect_identical(draft[[id]]$cols$module, "m1")

    set_input(session, "reset_defaults", 1)
    expect_identical(draft[[id]]$version, "latest")
    expect_identical(draft[[id]]$cols$module, c("m1", "m3"))
    expect_match(output$options_command, "^# Nothing to set")
    expect_identical(output[[paste0(id, "_changed")]], " (changed)")

    set_input(session, "reset_session", 1)
    expect_identical(draft[[id]]$version, "v1")
    expect_identical(draft[[id]]$cols$module, "m1")
    expect_identical(output[[paste0(id, "_changed")]], "")

    # One table
    set_input(session, paste0(id, "_reset_defaults"), 1)
    expect_identical(draft[[id]]$version, "latest")
    set_input(session, paste0(id, "_reset_session"), 1)
    expect_identical(draft[[id]]$version, "v1")
  })
})

test_that("Apply sets the options and the session follows", {
  local_multi_version_lookup()
  tables <- config_app_tables()
  id <- mv_table(tables)$id

  shiny::testServer(config_app_server(tables), {
    session$flushReact()
    expect_match(output$session_command, "c(mv = \"v2\")", fixed = TRUE)
    set_input(session, paste0(id, "_version"), "v1")
    set_input(session, paste0(id, "_off"), TRUE)
    expect_identical(output[[paste0(id, "_changed")]], " (changed)")

    set_input(session, "apply", 1)
    expect_identical(getOption("codeminer.lookup_version"), c(mv = "v1"))
    expect_identical(
      getOption("codeminer.col_filters"),
      list(lookup = list(mv = NA))
    )
    expect_identical(output[[paste0(id, "_changed")]], "")
    expect_match(output$session_command, "c(mv = \"v1\")", fixed = TRUE)
    expect_match(output$session_command, "mv = NA", fixed = TRUE)

    # Back to the defaults clears the options
    set_input(session, "reset_defaults", 1)
    set_input(session, "apply", 2)
    expect_null(getOption("codeminer.lookup_version"))
    expect_null(getOption("codeminer.col_filters"))
  })
})

test_that("the session command restores the session exactly", {
  local_multi_version_lookup()
  tables <- config_app_tables()
  withr::local_options(
    codeminer.col_filters = list(lookup = list(mv = list(module = "m2")))
  )
  command <- config_session_command(tables, config_session_records(tables))
  # "latest" is pinned to the version it resolves to now
  expect_match(
    command,
    "codeminer.lookup_version = c(mv = \"v2\")",
    fixed = TRUE
  )
  expect_match(command, "codeminer.map_version = NULL", fixed = TRUE)

  withr::local_options(
    codeminer.lookup_version = c(mv = "v1"),
    codeminer.col_filters = NA
  )
  eval(parse(text = command))
  expect_identical(getOption("codeminer.lookup_version"), c(mv = "v2"))
  expect_identical(
    getOption("codeminer.col_filters"),
    list(lookup = list(mv = list(module = "m2")))
  )
})

test_that("the session command writes default filters out in full", {
  local_multi_version_lookup()
  tables <- config_app_tables()
  command <- config_session_command(tables, config_session_records(tables))
  expect_match(command, "module = c(\"m1\", \"m3\")", fixed = TRUE)

  # An unfiltered table is written as NA
  withr::local_options(codeminer.col_filters = NA)
  command <- config_session_command(tables, config_session_records(tables))
  expect_match(command, "mv = NA", fixed = TRUE)
})

test_that("tables whose session differs from the defaults are marked", {
  local_multi_version_lookup()
  tables <- config_app_tables()
  id <- mv_table(tables)$id

  shiny::testServer(config_app_server(tables), {
    session$flushReact()
    expect_identical(output[[paste0(id, "_session_dot")]], "")
    expect_match(output$session_note, "uses the database defaults")

    set_input(session, paste0(id, "_version"), "v1")
    set_input(session, "apply", 1)
    expect_identical(output[[paste0(id, "_session_dot")]], " \u2022")
    expect_match(
      output$session_note,
      "differs from the database defaults for: mv (lookup)",
      fixed = TRUE
    )
    expect_match(
      output[[paste0(id, "_session_note")]],
      "differs from the database"
    )
  })
})

test_that("the app can list tables from metadata passed in", {
  local_multi_version_lookup()
  metadata <- get_codeminer_metadata()
  tables <- config_app_tables(
    check_config_app_metadata(metadata),
    local = FALSE
  )
  table <- mv_table(tables)
  expect_identical(table$latest, "v2")
  expect_identical(table$specs$v1$module$values, c("m1", "m2"))

  app <- codeminer_config_app(
    metadata = metadata,
    source = "https://example.org/api",
    launch = FALSE
  )
  expect_s3_class(app, "shiny.appobj")
  expect_match(
    as.character(config_app_ui(tables, source = "https://example.org/api")),
    "https://example.org/api",
    fixed = TRUE
  )
})

test_that("metadata passed in is checked", {
  expect_error(
    check_config_app_metadata(data.frame()),
    class = "codeminer_config_app_metadata_invalid"
  )
  expect_error(
    check_config_app_metadata(list(lookup = data.frame(code_type = "A"))),
    class = "codeminer_config_app_metadata_invalid"
  )
})

test_that("Done offers to apply unapplied changes, then reports the session", {
  local_multi_version_lookup()
  tables <- config_app_tables()
  id <- mv_table(tables)$id
  closed <- NULL
  on_done <- function(command) closed <<- command

  shiny::testServer(config_app_server(tables, on_done = on_done), {
    session$flushReact()
    set_input(session, paste0(id, "_version"), "v1")
    set_input(session, "done", 1)
    expect_null(closed)

    set_input(session, "done_apply", 1)
    expect_identical(getOption("codeminer.lookup_version"), c(mv = "v1"))
    expect_match(
      closed,
      "codeminer.lookup_version = c(mv = \"v1\")",
      fixed = TRUE
    )
  })
})

test_that("reopening the app returns to the table last shown", {
  local_multi_version_lookup()
  withr::defer(.codeminer_env$config_app_view <- NULL)
  .codeminer_env$config_app_view <- NULL
  tables <- config_app_tables()
  id <- mv_table(tables)$id
  expect_null(config_app_last_view(tables)$type)

  shiny::testServer(config_app_server(tables), {
    session$flushReact()
    set_input(session, "type", "lookup")
    set_input(session, "lookup_table", id)
  })
  view <- config_app_last_view(tables)
  expect_identical(view$type, "lookup")
  expect_identical(view$tables$lookup, id)
  ui <- as.character(config_app_ui(tables))
  expect_match(ui, paste0("class=\"active\"[^>]*>\\s*<a[^>]*data-value=\"", id))

  # A key the tables do not have is ignored
  .codeminer_env$config_app_view <- list(
    type = "mapping",
    tables = list(lookup = "gone")
  )
  view <- config_app_last_view(tables)
  expect_null(view$type)
  expect_length(view$tables, 0)
})

test_that("the header shows the mark and the page has a favicon", {
  local_multi_version_lookup()
  rendered <- htmltools::renderTags(
    config_app_ui(config_app_tables(), logo = TRUE)
  )
  expect_match(
    rendered$html,
    "codeminer-app/codeminer-mark-orange.svg",
    fixed = TRUE
  )
  expect_match(
    rendered$head,
    "codeminer-app/codeminer-mark-orange-square.svg",
    fixed = TRUE
  )
  expect_match(
    rendered$head,
    "codeminer-app/codeminer-mark-orange-square-32.png",
    fixed = TRUE
  )
  expect_true(all(file.exists(file.path(
    system.file("app", package = "codeminer"),
    c(
      "codeminer-mark-orange.svg",
      "codeminer-mark-orange-square.svg",
      "codeminer-mark-orange-square-32.png"
    )
  ))))
})

test_that("the settings file box shows the draft, and Save writes it", {
  local_multi_version_lookup()
  tables <- config_app_tables()
  id <- mv_table(tables)$id

  shiny::testServer(config_app_server(tables, source = "test.duckdb"), {
    session$flushReact()
    set_input(session, paste0(id, "_version"), "v1")
    set_input(session, paste0(id, "_c1_values"), character())
    text <- output$settings_json
    settings <- parse_settings_json(text)
    expect_identical(settings$settings$lookup_version, c(mv = "v1"))
    expect_identical(
      settings$settings$col_filters,
      list(lookup = list(mv = list(module = character())))
    )
    expect_identical(settings$resolved$lookup_version, c(mv = "v1"))
    expect_identical(settings$provenance$source, "test.duckdb")

    saved <- read_codeminer_settings(output$save)
    expect_identical(saved$settings, settings$settings)
    # Nothing is applied by showing or saving the draft
    expect_null(getOption("codeminer.lookup_version"))
  })
})

test_that("Load reads a file into the draft without applying it", {
  local_multi_version_lookup()
  tables <- config_app_tables()
  table <- mv_table(tables)
  id <- table$id
  path <- withr::local_tempfile(fileext = ".json")
  writeLines(
    '{"format": "codeminer_settings", "format_version": 1,
      "settings": {"col_filters": {"lookup": {"mv": null}}},
      "resolved": {"lookup_version": {"mv": "v1"},
                   "col_filters": {"lookup": {"mv": {"module": ["m1"]}}}}}',
    path
  )
  upload <- data.frame(name = "settings.json", datapath = path)

  shiny::testServer(config_app_server(tables), {
    session$flushReact()
    session$setInputs(load = upload)
    expect_true(draft[[id]]$off)
    expect_identical(output[[paste0(id, "_changed")]], " (changed)")
    expect_null(getOption("codeminer.col_filters"))

    session$setInputs(load_pinned = TRUE)
    session$setInputs(load = upload)
    expect_identical(draft[[id]]$version, "v1")
    expect_identical(config_entry(table, draft[[id]]), list(module = "m1"))

    session$setInputs(apply = 1)
    expect_identical(getOption("codeminer.lookup_version"), c(mv = "v1"))
  })
})

test_that("Load puts a table on latest when its version is not registered", {
  local_multi_version_lookup()
  tables <- config_app_tables()
  table <- mv_table(tables)
  id <- table$id
  path <- withr::local_tempfile(fileext = ".json")
  writeLines(
    '{"format": "codeminer_settings", "format_version": 1,
      "settings": {"lookup_version": {"mv": "v9"}}}',
    path
  )
  upload <- data.frame(name = "settings.json", datapath = path)
  shown <- list()
  local_mocked_bindings(
    showNotification = function(ui, ..., type = "default") {
      shown[[length(shown) + 1]] <<- list(text = ui, type = type)
      invisible("id")
    },
    .package = "shiny"
  )

  shiny::testServer(config_app_server(tables), {
    session$flushReact()
    set_input(session, paste0(id, "_version"), "v1")
    session$setInputs(load = upload)
    expect_identical(draft[[id]]$version, "latest")
    expect_identical(
      parse_settings_json(output$settings_json)$resolved$lookup_version,
      c(mv = "v2")
    )

    # Applying it sets no version, so a query uses the latest and does not error
    session$setInputs(apply = 1)
    expect_null(getOption("codeminer.lookup_version"))
    expect_identical(
      suppressMessages(CODES("all", type = "mv"))$code,
      c("A", "C")
    )
  })

  warning <- purrr::detect(shown, \(note) note$type == "warning")$text
  expect_match(warning, "\"mv\" has no version \"v9\"")
  expect_match(warning, "put on the database's latest version")
  expect_no_match(warning, "errors at the")
  loaded <- purrr::detect(shown, \(note) grepl("^Loaded", note$text))$text
  expect_identical(
    loaded,
    paste(
      "Loaded settings.json into the draft. The database does not register",
      "the version the file names for mv (lookup), so it is on the latest",
      "version. Apply it to use it in this session."
    )
  )
})

test_that("Load puts an unregistered version on latest, pinned or not", {
  local_multi_version_lookup()
  tables <- config_app_tables()
  id <- mv_table(tables)$id
  path <- withr::local_tempfile(fileext = ".json")
  writeLines(
    '{"format": "codeminer_settings", "format_version": 1,
      "settings": {"lookup_version": {"mv": "v9"}},
      "resolved": {"lookup_version": {"mv": "v9"}}}',
    path
  )
  upload <- data.frame(name = "settings.json", datapath = path)
  shown <- list()
  local_mocked_bindings(
    showNotification = function(ui, ..., type = "default") {
      shown[[length(shown) + 1]] <<- list(text = ui, type = type)
      invisible("id")
    },
    .package = "shiny"
  )

  purrr::walk(c(FALSE, TRUE), \(pinned) {
    shown <<- list()
    shiny::testServer(config_app_server(tables), {
      session$flushReact()
      set_input(session, paste0(id, "_version"), "v1")
      session$setInputs(load_pinned = pinned)
      session$setInputs(load = upload)
      expect_identical(draft[[id]]$version, "latest")
      expect_identical(
        parse_settings_json(output$settings_json)$resolved$lookup_version,
        c(mv = "v2")
      )
      expect_match(output$options_command, "Nothing to set")
    })
    texts <- purrr::map_chr(shown, "text")
    expect_match(texts, "put on the database's latest version", all = FALSE)
    expect_match(
      texts,
      "for mv (lookup), so it is on the latest version",
      fixed = TRUE,
      all = FALSE
    )
    # The app compares nothing with the file's record
    expect_no_match(texts, "then,")
    expect_no_match(texts, "errors at the")
  })
})

test_that("the Load message names tables only when some fell back", {
  expect_identical(
    config_load_message("s.json"),
    "Loaded s.json into the draft. Apply it to use it in this session."
  )
  expect_match(
    config_load_message("s.json", c("a (lookup)", "b > c (mapping)")),
    "for a (lookup), b > c (mapping), so they are on the latest version.",
    fixed = TRUE
  )
  expect_match(
    config_load_message("s.json", paste0("t", 1:8, " (lookup)")),
    "t5 (lookup) and 3 more, so they are",
    fixed = TRUE
  )
})

test_that("the app records the database build in saved files", {
  local_multi_version_lookup()
  captured <- NULL
  local_mocked_bindings(
    config_app_server = function(tables, ..., database = NULL) {
      captured <<- database
      function(input, output, session) NULL
    }
  )
  codeminer_config_app(launch = FALSE)
  expect_identical(captured, get_database_description())

  metadata <- get_codeminer_metadata()
  codeminer_config_app(metadata = metadata, launch = FALSE)
  expect_null(captured)

  codeminer_config_app(
    metadata = metadata,
    database = list(built_at = "then"),
    launch = FALSE
  )
  expect_identical(captured, list(built_at = "then"))
})
