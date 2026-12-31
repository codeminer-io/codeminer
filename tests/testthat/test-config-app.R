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

test_that("a session on an unregistered version is shown as it is", {
  local_multi_version_lookup()
  withr::local_options(codeminer.lookup_version = c(mv = "v9"))
  # The option's own notice, given once when it is first read
  expect_warning(
    option_versions("lookup"),
    class = "codeminer_version_option_unmatched"
  )
  tables <- config_app_tables()
  id <- mv_table(tables)$id

  shiny::testServer(config_app_server(tables), {
    session$flushReact()
    # The draft can only be on a registered version, so it starts as a change
    expect_identical(draft[[id]]$version, "latest")
    expect_identical(output[[paste0(id, "_changed")]], " (changed)")
    expect_match(output$session_command, "mv = \"v9\"", fixed = TRUE)
    expect_match(
      output$session_note,
      paste(
        "does not have: mv (lookup) on \"v9\". Queries of that table will",
        "error until you choose a version here and apply it."
      ),
      fixed = TRUE
    )

    # Resetting to the session cannot put the draft on that version
    set_input(session, paste0(id, "_version"), "v1")
    set_input(session, "reset_session", 1)
    expect_identical(draft[[id]]$version, "latest")

    # Applying puts the session on a registered version, and the note goes
    set_input(session, "apply", 1)
    expect_null(getOption("codeminer.lookup_version"))
    expect_identical(output[[paste0(id, "_changed")]], "")
    expect_match(output$session_note, "uses the database defaults")
  })
})

test_that("Load says in plain words what its two choices take from a file", {
  html <- as.character(config_load_choice())
  expect_match(html, "Changes only:", fixed = TRUE)
  expect_match(html, "Exact copy:", fixed = TRUE)
  expect_match(html, "Both replace the whole draft", fixed = TRUE)
  # "Changes only" is selected, as `apply = "changes"` is the default
  expect_match(html, 'value="changes" checked="checked"', fixed = TRUE)
  expect_no_match(html, 'value="full" checked', fixed = TRUE)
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
    expect_identical(settings$changes$lookup_version, c(mv = "v1"))
    expect_identical(
      settings$changes$col_filters,
      list(lookup = list(mv = list(module = character())))
    )
    expect_identical(settings$full$lookup_version, c(mv = "v1"))
    expect_identical(settings$provenance$source, "test.duckdb")

    saved <- read_codeminer_settings(output$save)
    expect_identical(saved$changes, settings$changes)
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
      "changes": {"col_filters": {"lookup": {"mv": null}}},
      "full": {"lookup_version": {"mv": "v1"},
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

    session$setInputs(load_mode = "full")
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
      "changes": {"lookup_version": {"mv": "v9"}}}',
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
      parse_settings_json(output$settings_json)$full$lookup_version,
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
  expect_match(warning, "the database has no version \"v9\"")
  expect_match(warning, "The latest\\s+version\\s+is\\s+used\\s+instead")
  expect_no_match(warning, "errors at the")
  loaded <- purrr::detect(shown, \(note) grepl("^Loaded", note$text))$text
  expect_identical(
    loaded,
    paste(
      "Loaded settings.json into the draft. The database does not have the",
      "version the file names for mv (lookup), so the latest version is",
      "used. Apply it to use it in this session."
    )
  )
})

test_that("Load puts an unregistered version on latest, changes or full", {
  local_multi_version_lookup()
  tables <- config_app_tables()
  id <- mv_table(tables)$id
  path <- withr::local_tempfile(fileext = ".json")
  writeLines(
    '{"format": "codeminer_settings", "format_version": 1,
      "changes": {"lookup_version": {"mv": "v9"}},
      "full": {"lookup_version": {"mv": "v9"}}}',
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

  purrr::walk(c(FALSE, TRUE), \(apply_full) {
    shown <<- list()
    shiny::testServer(config_app_server(tables), {
      session$flushReact()
      set_input(session, paste0(id, "_version"), "v1")
      session$setInputs(load_mode = if (apply_full) "full" else "changes")
      session$setInputs(load = upload)
      expect_identical(draft[[id]]$version, "latest")
      expect_identical(
        parse_settings_json(output$settings_json)$full$lookup_version,
        c(mv = "v2")
      )
      expect_match(output$options_command, "Nothing to set")
    })
    texts <- purrr::map_chr(shown, "text")
    expect_match(
      texts,
      "The latest\\s+version\\s+is\\s+used\\s+instead",
      all = FALSE
    )
    expect_match(
      texts,
      "for mv (lookup), so the latest version is used",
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
    "for a (lookup), b > c (mapping), so the latest version is used.",
    fixed = TRUE
  )
  expect_match(
    config_load_message("s.json", paste0("t", 1:8, " (lookup)")),
    "t5 (lookup) and 3 more, so the latest",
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

# --- Loading filter values the database does not register ---------------------

# Write a settings file, and give it as the app's upload input would
settings_upload <- function(json, .envir = parent.frame()) {
  path <- withr::local_tempfile(fileext = ".json", .local_envir = .envir)
  writeLines(
    paste0('{"format": "codeminer_settings", "format_version": 1, ', json, "}"),
    path
  )
  data.frame(name = "settings.json", datapath = path)
}

# Collect the app's notifications in `shown`, in the calling frame
local_shown_notifications <- function(.envir = parent.frame()) {
  assign("shown", list(), envir = .envir)
  local_mocked_bindings(
    showNotification = function(ui, ..., duration = 5, type = "default") {
      shown <- get("shown", envir = .envir)
      shown[[length(shown) + 1]] <- list(
        text = ui,
        type = type,
        duration = duration
      )
      assign("shown", shown, envir = .envir)
      invisible("id")
    },
    .package = "shiny",
    .env = .envir
  )
}

notes_of_type <- function(shown, type) {
  purrr::keep(shown, \(note) note$type == type) |> purrr::map_chr("text")
}

test_that("the Loaded message stays up only when it reports a change", {
  local_build_temp_dummy_database()
  withr::local_options(codeminer.col_filters = NULL)
  tables <- config_app_tables()
  local_shown_notifications()
  loaded_duration <- function(json) {
    shown <<- list()
    upload <- settings_upload(json)
    shiny::testServer(config_app_server(tables), {
      session$flushReact()
      session$setInputs(load = upload)
    })
    purrr::detect(shown, \(note) grepl("^Loaded", note$text))$duration
  }

  expect_null(loaded_duration(
    '"changes": {"col_filters": {"mapping": {"Read v2 > ICD-10":
      {"icd10_code_def": ["1", "99"]}}}}'
  ))
  expect_identical(
    loaded_duration(
      '"changes": {"col_filters": {"mapping": {"Read v2 > ICD-10":
        {"icd10_code_def": ["1"]}}}}'
    ),
    5
  )
})

test_that("Load leaves out a filter value the database does not register", {
  local_build_temp_dummy_database()
  withr::local_options(codeminer.col_filters = NULL)
  tables <- config_app_tables()
  table <- purrr::detect(tables, \(table) table$key == "Read v2 > ICD-10")
  id <- table$id
  values_id <- paste0(table$col_ids[["icd10_code_def"]], "_values")
  expect_false("99" %in% table$specs[[table$latest]]$icd10_code_def$values)
  upload <- settings_upload(
    '"changes": {"col_filters": {"mapping": {"Read v2 > ICD-10":
      {"icd10_code_def": ["1", "99"]}}}}'
  )
  local_shown_notifications()

  # What the draft holds, shows, would save and applies, with and without
  # the input the table's tick boxes send once the browser has drawn them.
  # They can only send registered values, so here that is "1".
  run <- function(viewed) {
    shown <<- list()
    state <- NULL
    shiny::testServer(config_app_server(tables), {
      session$flushReact()
      session$setInputs(load = upload)
      if (viewed) {
        set_input(session, values_id, "1")
      }
      at_load <- length(shown)
      session$setInputs(apply = 1)
      state <<- list(
        entry = config_entry(table, draft[[id]]),
        preview = parse_settings_json(output$settings_json)[
          c("changes", "full")
        ],
        saved = read_codeminer_settings(output$save)[c("changes", "full")],
        applied = getOption("codeminer.col_filters"),
        on_apply = utils::tail(shown, -at_load)
      )
    })
    state$shown <- shown
    state
  }
  unviewed <- run(viewed = FALSE)
  viewed <- run(viewed = TRUE)

  expect_identical(unviewed$entry, list(icd10_code_def = "1"))
  expect_identical(
    unviewed$applied,
    list(mapping = list("Read v2 > ICD-10" = list(icd10_code_def = "1")))
  )
  expect_identical(unviewed$preview$changes$col_filters, unviewed$applied)
  expect_identical(unviewed$saved, unviewed$preview)
  expect_identical(
    viewed[c("entry", "preview", "saved", "applied")],
    unviewed[c("entry", "preview", "saved", "applied")]
  )

  # One warning, at Load, and none when applying
  purrr::walk(list(unviewed, viewed), \(state) {
    warnings <- notes_of_type(state$shown, "warning")
    expect_length(warnings, 1)
    expect_match(
      warnings,
      "column icd10_code_def: the\\s+database\\s+has\\s+no\\s+value\\s+\"99\""
    )
    expect_match(warnings, "It was left out, which\\s+changes\\s+no\\s+results")
    expect_identical(
      purrr::map_chr(state$on_apply, "text"),
      "Applied to this session."
    )
    expect_identical(
      notes_of_type(state$shown, "message")[[1]],
      paste(
        "Loaded settings.json into the draft. The database does not have",
        "the filter value \"99\" for icd10_code_def of",
        "Read v2 > ICD-10 (mapping), so it was left out. Apply it to use it",
        "in this session."
      )
    )
  })
})

test_that("a column left with no registered value keeps an empty selection", {
  local_multi_version_lookup()
  tables <- config_app_tables()
  table <- mv_table(tables)
  id <- table$id
  upload <- settings_upload(
    '"changes": {"col_filters": {"lookup": {"mv": {"module": ["m8", "m9"]}}}}'
  )
  local_shown_notifications()

  shiny::testServer(config_app_server(tables), {
    session$flushReact()
    session$setInputs(load = upload)
    # Not the defaults and not unfiltered: either would return rows
    expect_identical(
      config_entry(table, draft[[id]]),
      list(module = character())
    )
    expect_identical(
      parse_settings_json(output$settings_json)$changes$col_filters,
      list(lookup = list(mv = list(module = character())))
    )
    session$setInputs(apply = 1)
    expect_identical(
      getOption("codeminer.col_filters"),
      list(lookup = list(mv = list(module = character())))
    )
    expect_identical(
      suppressMessages(CODES("all", type = "mv"))$code,
      character()
    )
  })
  expect_length(notes_of_type(shown, "warning"), 1)
  expect_identical(
    notes_of_type(shown, "message")[[1]],
    paste(
      "Loaded settings.json into the draft. The database does not have the",
      "filter values \"m8\", \"m9\" for module of mv (lookup), so they",
      "were left out. No value is left for module of mv (lookup), so that",
      "filter returns no rows. Apply it to use it in this session."
    )
  )
})

test_that("Load checks filter values against the version the draft ends on", {
  local_multi_version_lookup()
  tables <- config_app_tables()
  table <- mv_table(tables)
  id <- table$id
  local_shown_notifications()
  load <- function(json, apply = "changes") {
    apply_full <- identical(apply, "full")
    upload <- settings_upload(json)
    shown <<- list()
    entry <- NULL
    shiny::testServer(config_app_server(tables), {
      session$flushReact()
      session$setInputs(load_mode = if (apply_full) "full" else "changes")
      session$setInputs(load = upload)
      entry <<- list(
        version = draft[[id]]$version,
        filters = config_entry(table, draft[[id]])
      )
    })
    entry
  }

  # m3 is registered by v2 (the latest) and not by v1. A table whose version
  # is not registered is put on the latest, so m3 stays and only m9 goes
  on_latest <- load(
    '"changes": {"lookup_version": {"mv": "v9"},
      "col_filters": {"lookup": {"mv": {"module": ["m1", "m3", "m9"]}}}}'
  )
  expect_identical(on_latest$version, "latest")
  expect_identical(on_latest$filters, list(module = c("m1", "m3")))
  message <- notes_of_type(shown, "message")
  expect_match(
    message,
    "for mv (lookup), so the latest version is used",
    fixed = TRUE
  )
  expect_match(message, "filter value \"m9\" for module of mv", fixed = TRUE)
  expect_no_match(message, "m3")

  # On v1, m3 goes too
  on_v1 <- load(
    '"changes": {"lookup_version": {"mv": "v1"},
      "col_filters": {"lookup": {"mv": {"module": ["m1", "m3"]}}}}'
  )
  expect_identical(on_v1$version, "v1")
  expect_identical(on_v1$filters, list(module = "m1"))
  expect_match(notes_of_type(shown, "warning"), "\"m3\" in version \"v1\"")

  # Pinned, the file's record is loaded, and is treated the same
  json <- '"changes": {},
    "full": {"lookup_version": {"mv": "v1"},
      "col_filters": {"lookup": {"mv": {"module": ["m2", "m3"]}}}}'
  full <- load(json, apply = "full")
  expect_identical(full$version, "v1")
  expect_identical(full$filters, list(module = "m2"))
  expect_match(
    notes_of_type(shown, "message"),
    "filter value \"m3\" for module of mv (lookup), so it was left out",
    fixed = TRUE
  )
  changes <- load(json)
  expect_identical(changes$version, "latest")
  expect_identical(changes$filters, list(module = c("m1", "m3")))
  expect_length(notes_of_type(shown, "warning"), 0)
})

test_that("Load leaves registered values and unfiltered columns alone", {
  local_multi_version_lookup()
  tables <- config_app_tables()
  table <- mv_table(tables)
  id <- table$id
  local_shown_notifications()
  entry_for <- function(json) {
    upload <- settings_upload(json)
    entry <- NULL
    shiny::testServer(config_app_server(tables), {
      session$flushReact()
      session$setInputs(load = upload)
      entry <<- config_entry(table, draft[[id]])
    })
    entry
  }
  expect_identical(
    entry_for(
      '"changes": {"col_filters": {"lookup": {"mv": {"module": []}}}}'
    ),
    list(module = character())
  )
  expect_identical(
    entry_for(
      '"changes": {"col_filters": {"lookup": {"mv": {"module": null}}}}'
    ),
    list(module = NA)
  )
  expect_identical(
    entry_for('"changes": {"col_filters": {"lookup": {"mv": null}}}'),
    NA
  )
  expect_identical(
    entry_for(
      '"changes": {"col_filters": {"lookup": {"mv": {"module": ["m2"]}}}}'
    ),
    list(module = "m2")
  )
  expect_length(notes_of_type(shown, "warning"), 0)
  expect_no_match(notes_of_type(shown, "message"), "left out")
})

test_that("the Load message names the values left out, a few at a time", {
  found <- function(table, values, emptied = FALSE) {
    list(
      type = "lookup",
      table = table,
      column = "status",
      values = values,
      emptied = emptied
    )
  }
  expect_identical(
    config_load_message(
      "s.json",
      "a (lookup)",
      list(found("a", "x"), found("b", c("y", "z"), emptied = TRUE))
    ),
    paste(
      "Loaded s.json into the draft. The database does not have the version",
      "the file names for a (lookup), so the latest version is used. The",
      "database does not have the filter values \"x\" for status of a",
      "(lookup), \"y\", \"z\" for status of b (lookup), so they were left",
      "out. No value is left for status of b (lookup), so that filter",
      "returns no rows. Apply it to use it in this session."
    )
  )
  many <- purrr::map(paste0("t", 1:8), \(table) found(table, "x", TRUE))
  message <- config_load_message("s.json", dropped = many)
  expect_match(
    message,
    "status of t5 (lookup) and 3 more, so they were left out.",
    fixed = TRUE
  )
  expect_match(
    message,
    "status of t5 (lookup) and 3 more, so those filters return no rows.",
    fixed = TRUE
  )
  expect_no_match(message, "t6")
})

test_that("Load says which columns it leaves out for want of a registered filter", {
  # The draft holds a table's registered columns only, so such a column
  # never reaches it, and the table is then not filtered on it
  local_multi_version_lookup()
  tables <- config_app_tables()
  table <- mv_table(tables)
  id <- table$id
  upload <- settings_upload(
    '"changes": {"col_filters": {"lookup": {"mv":
      {"module": ["m1"], "description": ["a"]}}}}'
  )
  local_shown_notifications()
  shiny::testServer(config_app_server(tables), {
    session$flushReact()
    session$setInputs(load = upload)
    expect_identical(config_entry(table, draft[[id]]), list(module = "m1"))
  })
  expect_match(
    notes_of_type(shown, "warning"),
    "the file filters on column description, which\\s+the\\s+app\\s+cannot\\s+show"
  )
  expect_match(
    notes_of_type(shown, "message"),
    paste(
      "The app cannot show the file's filter on column description of mv",
      "(lookup), so it was left out and results may differ from the file's."
    ),
    fixed = TRUE
  )
})

test_that("the Load message names the columns left out", {
  column <- function(table, column) {
    list(type = "lookup", table = table, column = column)
  }
  expect_identical(
    config_load_message(
      "s.json",
      columns = list(column("a", "x"), column("b", "y"))
    ),
    paste(
      "Loaded s.json into the draft. The app cannot show the file's filter",
      "on columns x of a (lookup), y of b (lookup), so they were left out",
      "and results may differ from the file's. Apply it to use it in this",
      "session."
    )
  )
})

test_that("a loaded selection keeps its order when its table is viewed", {
  local_multi_version_lookup()
  tables <- config_app_tables()
  table <- mv_table(tables)
  id <- table$id
  upload <- settings_upload(
    '"changes": {"col_filters": {"lookup": {"mv": {"module": ["m3", "m1"]}}}}'
  )
  local_shown_notifications()
  shiny::testServer(config_app_server(tables), {
    session$flushReact()
    session$setInputs(load = upload)
    # Already as the tick boxes will send it back once the panel is drawn
    expect_identical(draft[[id]]$cols$module, c("m1", "m3"))
    set_input(session, table$col_ids[["module"]], c("m1", "m3"))
    expect_identical(draft[[id]]$cols$module, c("m1", "m3"))
  })
})

test_that("Apply warns once about a filter value that is not registered", {
  # A draft can still hold such a value: the session's own, when the app
  # opens on options that name one
  local_build_temp_dummy_database()
  held <- list(icd10_code_def = c("1", "99"))
  withr::local_options(
    codeminer.col_filters = list(mapping = list("Read v2 > ICD-10" = held))
  )
  tables <- config_app_tables()
  table <- purrr::detect(tables, \(table) table$key == "Read v2 > ICD-10")
  other <- purrr::detect(tables, \(other) other$key == "Read v3 > ICD-10")
  local_shown_notifications()
  # Opening the app reads the options, which warns in the console
  suppressWarnings(
    shiny::testServer(config_app_server(tables), {
      session$flushReact()
      expect_identical(config_entry(table, draft[[table$id]]), held)
      # Change another table, so the filters applied are not those just read
      set_input(session, paste0(other$id, "_off"), TRUE)
      shown <<- list()
      session$setInputs(apply = 1)
      expect_identical(
        getOption("codeminer.col_filters")$mapping[["Read v2 > ICD-10"]],
        held
      )
      expect_identical(
        getOption("codeminer.col_filters")$mapping[[other$key]],
        NA
      )
    })
  )
  warnings <- notes_of_type(shown, "warning")
  expect_length(warnings, 1)
  expect_match(warnings, "Some column filters do not match")
  expect_match(warnings, "Value \"99\"")
  # Reading the options afterwards does not warn again either
  expect_no_warning(option_col_filters())
})

test_that("Load names the file chosen when it cannot be read", {
  local_multi_version_lookup()
  tables <- config_app_tables()
  local_shown_notifications()
  refuse <- function(text) {
    path <- withr::local_tempfile(fileext = ".json")
    writeLines(text, path, sep = "")
    shown <<- list()
    shiny::testServer(config_app_server(tables), {
      session$flushReact()
      session$setInputs(
        load = data.frame(name = "my settings.json", datapath = path)
      )
    })
    expect_length(shown, 1)
    expect_identical(shown[[1]]$type, "error")
    # Not the temporary copy the upload is read from
    expect_no_match(shown[[1]]$text, basename(path), fixed = TRUE)
    expect_no_match(shown[[1]]$text, "Rtmp")
    shown[[1]]$text
  }
  expect_match(
    refuse("hello, this is not json"),
    paste0(
      "^.my settings.json. is not a valid codeminer settings file.\\s+",
      ". It is not valid JSON."
    )
  )
  expect_match(refuse(""), "my settings.json.*It is empty")
  expect_match(refuse('{"format": "other"}'), "my settings.json.*format")
  expect_match(
    refuse(
      '{"format": "codeminer_settings", "format_version": 9, "changes": {}}'
    ),
    "my settings.json. uses settings format version 9"
  )
})

test_that("codeminer_config_app() says when no database is attached", {
  path <- withr::local_tempfile(fileext = ".duckdb")
  withr::local_envvar(CODEMINER_DB_PATH = path)
  withr::defer(codeminer_disconnect())
  expect_message(
    codeminer_connect(),
    "No database at .* yet",
    class = "codeminer_database_condition"
  )

  error <- expect_error(
    codeminer_config_app(launch = FALSE),
    class = "codeminer_config_app_no_database"
  )
  expect_match(
    conditionMessage(error),
    basename(path),
    fixed = TRUE
  )
})

test_that("an exact copy of a file with no record of every table is refused", {
  local_multi_version_lookup()
  tables <- config_app_tables()
  id <- mv_table(tables)$id
  upload <- settings_upload(
    '"changes": {"lookup_version": {"mv": "v1"}}'
  )
  local_shown_notifications()
  shiny::testServer(config_app_server(tables), {
    session$flushReact()
    session$setInputs(load_mode = "full")
    session$setInputs(load = upload)
    # The draft is left alone
    expect_identical(draft[[id]]$version, "latest")
  })
  expect_identical(
    notes_of_type(shown, "error"),
    paste(
      "settings.json has no record of every table's settings (it may have",
      "been written by hand), so it cannot be loaded as an exact copy.",
      "Choose \"Changes only\" and load it again."
    )
  )
})
