#' Choose table versions and column filters in an app
#'
#' Opens a small Shiny app for the connected database. It shows what the
#' session's options are set to, lets you choose a version for each table and
#' the column filters for each table, and writes the R code that sets them.
#'
#' The app has three tabs:
#'
#' * **Versions**: a version for each lookup, relationship and mapping table,
#'   from those registered in the database. `"latest"` leaves the table on
#'   its latest version, shown alongside.
#' * **Filters**: the registered filter values for each table, at the version
#'   chosen on the Versions tab. "Don't filter this table" and "Don't filter
#'   this column" write `NA`, which also keeps rows whose value is missing or
#'   not registered, so it is not the same as ticking every value.
#' * **Commands**: the `options()` call that sets your choices, to paste into
#'   a recipe, and the same filters as a `col_filters` argument for one query.
#'   Only settings that differ from the defaults are written.
#'
#' Changes are a draft until you press **Apply to session**, which sets the
#' `codeminer.lookup_version`, `codeminer.relationship_version`,
#' `codeminer.map_version` and `codeminer.col_filters` options in this R
#' session. Tables whose draft differs from the session are marked
#' "(changed)". Each tab can be reset to the session's settings or to the
#' database defaults, and each table to its defaults.
#'
#' Applying replaces the four options as a whole. Entries for tables that are
#' not in the database are dropped.
#'
#' Requires the shiny package.
#'
#' @param launch If `TRUE` (the default in an interactive session), run the
#'   app. If `FALSE`, return it without running it.
#' @return The app, a `shiny.appobj`, invisibly when `launch` is `TRUE`.
#' @seealso [get_col_filters()], [option_version()], [codeminer_status()].
#' @examples
#' \dontrun{
#' codeminer_config_app()
#' }
#' @export
#' @family Workbench management
codeminer_config_app <- function(launch = interactive()) {
  rlang::check_installed("shiny", reason = "to run the configuration app.")
  get_db_con()
  tables <- config_app_tables()
  if (length(tables) == 0) {
    codeminer_abort(
      "The database has no lookup, relationship or mapping tables to configure.",
      class = "codeminer_config_app_empty"
    )
  }
  app <- shiny::shinyApp(
    ui = config_app_ui(tables),
    server = config_app_server(tables)
  )
  if (!launch) {
    return(app)
  }
  shiny::runApp(app)
  invisible(app)
}

# --- Tables ---------------------------------------------------------------------

#' The tables the app configures, read from the metadata cache
#'
#' @return A list named by input id prefix (`"t1"`, `"t2"`, ...), one entry
#'   per lookup, relationship and mapping key, each with `type`, `key`,
#'   `versions`, `latest` (the version `"latest"` resolves to), `specs` (the
#'   filter specification of each version, named by version), and
#'   `col_ids` (an input id prefix for each column found in any version).
#' @keywords internal
#' @noRd
config_app_tables <- function() {
  tables <- c("lookup", "relationship", "mapping") |>
    purrr::map(\(type) {
      meta <- .codeminer_env$metadata[[type]]
      if (is.null(meta) || nrow(meta) == 0) {
        return(list())
      }
      unique(metadata_keys(meta, type)) |>
        purrr::map(\(key) {
          versions <- registered_versions(type, key)
          specs <- rlang::set_names(versions) |>
            purrr::map(\(version) {
              spec <- col_filter_spec_for(type, key, version)
              if (is.null(spec)) list() else spec
            })
          list(
            type = type,
            key = key,
            versions = versions,
            latest = latest_version_for(type, key),
            specs = specs,
            columns = unique(unlist(purrr::map(specs, names)))
          )
        })
    }) |>
    purrr::list_flatten()
  ids <- paste0("t", seq_along(tables))
  purrr::map2(tables, ids, \(table, id) {
    table$id <- id
    table$col_ids <- rlang::set_names(
      paste0(id, "_c", seq_along(table$columns)),
      table$columns
    )
    table
  }) |>
    rlang::set_names(ids)
}

#' The concrete version a choice refers to
#' @keywords internal
#' @noRd
config_resolve_version <- function(table, version) {
  if (identical(version, "latest")) table$latest else version
}

#' The filter specification of the version a choice refers to
#' @keywords internal
#' @noRd
config_table_spec <- function(table, version) {
  spec <- table$specs[[config_resolve_version(table, version)]]
  if (is.null(spec)) list() else spec
}

#' The default filter entry of the version a choice refers to
#' @keywords internal
#' @noRd
config_table_defaults <- function(table, version) {
  purrr::map(config_table_spec(table, version), "defaults")
}

# --- Draft records ----------------------------------------------------------------
#
# The app keeps one record per table: `version` (a registered version or
# "latest"), `off` (the table is unfiltered), and for each column of that
# version's specification `cols` (the ticked values) and `col_off` (the column
# is unfiltered). The ticks are kept while a table or column is unfiltered, so
# switching it back restores them.

#' A table's record from a filter entry
#'
#' @param entry `NA` (unfiltered), a named list of column values (a column
#'   that is absent or `NA` is unfiltered), or `NULL` for the defaults.
#' @keywords internal
#' @noRd
config_record <- function(table, version, entry = NULL) {
  defaults <- config_table_defaults(table, version)
  columns <- as.character(names(defaults))
  if (is.null(entry)) {
    entry <- defaults
  }
  off <- is_col_filters_off(entry)
  cols <- purrr::map(rlang::set_names(columns), \(col) {
    value <- if (off) NULL else entry[[col]]
    if (is.null(value) || is_col_filters_off(value)) {
      defaults[[col]]
    } else {
      as.character(value)
    }
  })
  col_off <- purrr::map_lgl(rlang::set_names(columns), \(col) {
    !off && (is.null(entry[[col]]) || is_col_filters_off(entry[[col]]))
  })
  list(version = version, off = off, cols = cols, col_off = col_off)
}

#' The filter entry a record applies
#'
#' @return `NA` for an unfiltered table, else a named list with each column's
#'   ticked values, or `NA` for an unfiltered column.
#' @keywords internal
#' @noRd
config_entry <- function(table, record) {
  if (record$off) {
    return(NA)
  }
  columns <- as.character(names(config_table_spec(table, record$version)))
  purrr::map(rlang::set_names(columns), \(col) {
    if (isTRUE(record$col_off[[col]])) NA else record$cols[[col]]
  })
}

#' Do two records give the same version and filters?
#' @keywords internal
#' @noRd
config_same_record <- function(table, x, y) {
  identical(x$version, y$version) &&
    same_filter_entry(config_entry(table, x), config_entry(table, y))
}

#' Move a record to another version
#'
#' A table still on its defaults moves to the new version's defaults.
#' Otherwise the choices carry over: ticks are kept where the new version
#' registers the value, and a column the old version did not have starts
#' from its defaults.
#'
#' @return A list with `record` and `dropped`, the ticked values the new
#'   version does not register (as `"column: value"`).
#' @keywords internal
#' @noRd
config_switch_version <- function(table, record, version) {
  if (identical(record$version, version)) {
    return(list(record = record, dropped = character()))
  }
  on_defaults <- !record$off &&
    same_filter_entry(
      config_entry(table, record),
      config_table_defaults(table, record$version)
    )
  new <- config_record(table, version)
  if (on_defaults) {
    return(list(record = new, dropped = character()))
  }

  spec <- config_table_spec(table, version)
  kept <- intersect(names(spec), names(record$cols))
  lost <- purrr::map(rlang::set_names(kept), \(col) {
    setdiff(record$cols[[col]], spec[[col]]$values)
  })
  new$cols[kept] <- purrr::map(kept, \(col) {
    setdiff(record$cols[[col]], lost[[col]])
  })
  new$col_off[kept] <- record$col_off[kept]
  new$off <- record$off
  dropped <- purrr::imap(lost, \(values, col) paste0(col, ": ", values)) |>
    purrr::list_c(ptype = character())
  list(record = new, dropped = dropped)
}

#' Each table's record from the session's options
#' @keywords internal
#' @noRd
config_session_records <- function(tables) {
  active <- get_col_filters("active")
  purrr::map(tables, \(table) {
    version <- option_version(table$type, table$key)
    if (!version %in% c("latest", table$versions)) {
      version <- "latest"
    }
    entry <- active[[table$type]][[table$key]]
    if (!is.null(entry) && !is_col_filters_off(entry)) {
      # A column the entry leaves out is unfiltered
      columns <- as.character(names(config_table_spec(table, version)))
      entry <- purrr::map(rlang::set_names(columns), \(col) {
        if (is.null(entry[[col]])) NA else entry[[col]]
      })
    }
    config_record(table, version, entry)
  })
}

#' The draft's version option values and column filters
#'
#' @return A list with `versions` (from [versions_option_values()]) and
#'   `col_filters` (from [diff_col_filters()]).
#' @keywords internal
#' @noRd
config_draft <- function(tables, records) {
  by_type <- function(f) {
    c("lookup", "relationship", "mapping") |>
      rlang::set_names() |>
      purrr::map(\(type) {
        of_type <- purrr::keep(tables, \(table) table$type == type)
        purrr::map(of_type, \(table) f(table, records[[table$id]])) |>
          rlang::set_names(purrr::map_chr(of_type, "key"))
      }) |>
      purrr::discard(\(x) length(x) == 0)
  }
  versions <- by_type(\(table, record) record$version) |>
    purrr::map(unlist)
  entries <- by_type(config_entry)
  defaults <- by_type(\(table, record) {
    config_table_defaults(table, record$version)
  })
  list(
    versions = versions_option_values(versions),
    col_filters = diff_col_filters(entries, defaults)
  )
}

#' Set the options for a draft
#'
#' Validates first, so nothing is set if any value is invalid.
#' @keywords internal
#' @noRd
config_apply <- function(draft) {
  purrr::iwalk(draft$versions, \(value, type) {
    validate_version_option(value, type)
  })
  col_filters <- if (length(draft$col_filters) > 0) draft$col_filters
  if (!is.null(col_filters)) {
    validate_col_filters_value(col_filters)
  }
  options(
    codeminer.lookup_version = draft$versions$lookup,
    codeminer.relationship_version = draft$versions$relationship,
    codeminer.map_version = draft$versions$mapping,
    codeminer.col_filters = col_filters
  )
  invisible()
}

#' `codeminer_status()` as plain text
#' @keywords internal
#' @noRd
config_status_text <- function() {
  lines <- character()
  withCallingHandlers(
    codeminer_status(),
    message = function(m) {
      lines <<- c(lines, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  cli::ansi_strip(paste(lines, collapse = ""))
}

#' Run code, showing its warnings and errors as notifications
#'
#' @return The value of `expr`, or `NULL` after an error.
#' @keywords internal
#' @noRd
config_notify <- function(expr) {
  tryCatch(
    withCallingHandlers(
      expr,
      warning = function(w) {
        shiny::showNotification(
          cli::ansi_strip(conditionMessage(w)),
          type = "warning",
          duration = NULL
        )
        invokeRestart("muffleWarning")
      }
    ),
    error = function(e) {
      shiny::showNotification(
        cli::ansi_strip(conditionMessage(e)),
        type = "error",
        duration = NULL
      )
      NULL
    }
  )
}

# --- Interface ----------------------------------------------------------------------

config_type_labels <- c(
  lookup = "Lookup tables",
  relationship = "Relationship tables",
  mapping = "Mapping tables"
)

#' @keywords internal
#' @noRd
config_app_ui <- function(tables) {
  by_type <- function(tables, f) {
    names(config_type_labels) |>
      purrr::map(\(type) {
        of_type <- purrr::keep(tables, \(table) table$type == type)
        if (length(of_type) == 0) {
          return(NULL)
        }
        shiny::tagList(
          shiny::h3(config_type_labels[[type]]),
          purrr::map(of_type, f)
        )
      })
  }
  reset_buttons <- function(prefix) {
    shiny::div(
      shiny::actionButton(paste0(prefix, "_reset_session"), "Reset to session"),
      shiny::actionButton(
        paste0(prefix, "_reset_defaults"),
        "Reset to database defaults"
      ),
      style = "margin-bottom: 1em;"
    )
  }
  changed <- function(table, tab) {
    shiny::span(
      shiny::textOutput(paste0(table$id, "_changed_", tab), inline = TRUE),
      style = "color: #b35900; font-weight: normal;"
    )
  }
  filterable <- purrr::keep(tables, \(table) length(table$columns) > 0)

  shiny::navbarPage(
    title = "codeminer configuration",
    header = shiny::fluidRow(
      shiny::column(8, shiny::verbatimTextOutput("status")),
      shiny::column(
        4,
        shiny::actionButton("apply", "Apply to session", class = "btn-primary"),
        shiny::helpText(
          "Sets the options in this R session. To keep them, copy the",
          "Commands tab into your recipe."
        )
      ),
      style = "margin: 0 1em;"
    ),
    shiny::tabPanel(
      "Versions",
      reset_buttons("versions"),
      by_type(tables, \(table) {
        shiny::fluidRow(
          shiny::column(
            4,
            shiny::strong(table$key),
            " ",
            changed(table, "versions")
          ),
          shiny::column(4, shiny::uiOutput(paste0(table$id, "_version_ui"))),
          shiny::column(
            4,
            shiny::helpText(paste0("\"latest\" is ", table$latest, "."))
          )
        )
      })
    ),
    shiny::tabPanel(
      "Filters",
      reset_buttons("filters"),
      by_type(filterable, \(table) {
        shiny::wellPanel(
          shiny::h4(table$key, " ", changed(table, "filters")),
          shiny::uiOutput(paste0(table$id, "_filters_ui"))
        )
      })
    ),
    shiny::tabPanel(
      "Commands",
      shiny::h4("For a recipe"),
      shiny::verbatimTextOutput("options_command"),
      shiny::h4("For one query"),
      shiny::verbatimTextOutput("col_filters_command")
    )
  )
}

#' The filter controls for one table
#' @keywords internal
#' @noRd
config_filters_ui <- function(table, record) {
  version <- config_resolve_version(table, record$version)
  spec <- config_table_spec(table, record$version)
  if (length(spec) == 0) {
    return(shiny::helpText(
      paste0("Version ", version, " registers no column filters.")
    ))
  }
  columns <- if (!record$off) {
    purrr::imap(spec, \(col_spec, col) {
      col_id <- table$col_ids[[col]]
      values <- col_spec$values
      if (!is.null(col_spec$value_labels)) {
        labels <- unname(col_spec$value_labels[values])
        names(values) <- ifelse(
          is.na(labels),
          values,
          paste0(values, " (", labels, ")")
        )
      }
      shiny::div(
        if (!isTRUE(record$col_off[[col]])) {
          shiny::checkboxGroupInput(
            paste0(col_id, "_values"),
            label = col,
            choices = values,
            selected = record$cols[[col]]
          )
        } else {
          shiny::strong(col)
        },
        if (!is.null(col_spec$description)) {
          shiny::helpText(col_spec$description)
        },
        shiny::checkboxInput(
          paste0(col_id, "_off"),
          "Don't filter this column",
          value = isTRUE(record$col_off[[col]])
        ),
        style = "margin-left: 1em;"
      )
    })
  }
  shiny::tagList(
    shiny::helpText(paste0("Version ", version, ".")),
    shiny::checkboxInput(
      paste0(table$id, "_off"),
      "Don't filter this table",
      value = record$off
    ),
    columns,
    shiny::actionButton(
      paste0(table$id, "_reset"),
      "Reset this table to defaults",
      class = "btn-sm"
    )
  )
}

# --- Server ------------------------------------------------------------------------

#' @keywords internal
#' @noRd
config_app_server <- function(tables) {
  function(input, output, session) {
    initial <- config_session_records(tables)
    session_records <- shiny::reactiveVal(initial)
    draft <- do.call(shiny::reactiveValues, initial)
    applied <- shiny::reactiveVal(0)

    # Replace one table's record, reporting ticks a version change dropped
    set_version <- function(table, version) {
      switched <- config_switch_version(table, draft[[table$id]], version)
      draft[[table$id]] <- switched$record
      if (length(switched$dropped) > 0) {
        shiny::showNotification(
          paste0(
            table$key,
            ": version ",
            config_resolve_version(table, version),
            " does not register ",
            paste(switched$dropped, collapse = ", "),
            ", so these were unticked."
          ),
          type = "warning"
        )
      }
    }
    update_record <- function(table, f) {
      record <- draft[[table$id]]
      draft[[table$id]] <- f(record)
    }

    purrr::walk(tables, \(table) {
      id <- table$id

      output[[paste0(id, "_version_ui")]] <- shiny::renderUI({
        shiny::selectInput(
          paste0(id, "_version"),
          label = NULL,
          choices = c("latest", table$versions),
          selected = draft[[id]]$version
        )
      })
      output[[paste0(id, "_filters_ui")]] <- shiny::renderUI({
        config_filters_ui(table, draft[[id]])
      })
      changed <- shiny::reactive({
        same <- config_same_record(table, draft[[id]], session_records()[[id]])
        if (same) "" else "(changed)"
      })
      output[[paste0(id, "_changed_versions")]] <- shiny::renderText(changed())
      output[[paste0(id, "_changed_filters")]] <- shiny::renderText(changed())

      shiny::observeEvent(
        input[[paste0(id, "_version")]],
        set_version(table, input[[paste0(id, "_version")]]),
        ignoreInit = TRUE
      )
      shiny::observeEvent(
        input[[paste0(id, "_off")]],
        update_record(table, \(record) {
          record$off <- isTRUE(input[[paste0(id, "_off")]])
          record
        }),
        ignoreInit = TRUE
      )
      shiny::observeEvent(
        input[[paste0(id, "_reset")]],
        draft[[id]] <- config_record(table, draft[[id]]$version),
        ignoreInit = TRUE
      )
      purrr::iwalk(table$col_ids, \(col_id, col) {
        values_id <- paste0(col_id, "_values")
        off_id <- paste0(col_id, "_off")
        shiny::observeEvent(
          input[[values_id]],
          update_record(table, \(record) {
            if (col %in% names(record$cols)) {
              record$cols[[col]] <- as.character(input[[values_id]])
            }
            record
          }),
          ignoreNULL = FALSE,
          ignoreInit = TRUE
        )
        shiny::observeEvent(
          input[[off_id]],
          update_record(table, \(record) {
            if (col %in% names(record$col_off)) {
              record$col_off[[col]] <- isTRUE(input[[off_id]])
            }
            record
          }),
          ignoreInit = TRUE
        )
      })
    })

    # Tab resets change the draft only
    shiny::observeEvent(input$versions_reset_session, {
      purrr::walk(tables, \(table) {
        set_version(table, session_records()[[table$id]]$version)
      })
    })
    shiny::observeEvent(input$versions_reset_defaults, {
      purrr::walk(tables, \(table) set_version(table, "latest"))
    })
    shiny::observeEvent(input$filters_reset_session, {
      purrr::walk(tables, \(table) {
        session_record <- session_records()[[table$id]]
        draft[[table$id]] <- config_switch_version(
          table,
          session_record,
          draft[[table$id]]$version
        )$record
      })
    })
    shiny::observeEvent(input$filters_reset_defaults, {
      purrr::walk(tables, \(table) {
        draft[[table$id]] <- config_record(table, draft[[table$id]]$version)
      })
    })

    draft_config <- shiny::reactive({
      config_draft(tables, shiny::reactiveValuesToList(draft))
    })
    output$options_command <- shiny::renderText({
      config_options_command(
        draft_config()$col_filters,
        draft_config()$versions
      )
    })
    output$col_filters_command <- shiny::renderText({
      command <- col_filters_command(draft_config()$col_filters)
      if (is.null(command)) {
        "# Every table uses its default filters."
      } else {
        command
      }
    })

    shiny::observeEvent(input$apply, {
      done <- config_notify({
        config_apply(draft_config())
        TRUE
      })
      if (isTRUE(done)) {
        records <- config_notify(config_session_records(tables))
        if (!is.null(records)) {
          session_records(records)
        }
        applied(applied() + 1)
        shiny::showNotification("Applied to this session.", type = "message")
      }
    })

    output$status <- shiny::renderText({
      applied()
      config_status_text()
    })
  }
}
