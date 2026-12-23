#' Choose table versions and column filters in an app
#'
#' Opens a small Shiny app to choose a version and the column filters for
#' each lookup, relationship and mapping table, and write the R code that
#' sets them.
#'
#' The commands sit at the top and follow every change. Each has a copy
#' button, folds away, and can be resized from its corner:
#'
#' * **Draft**: the `options()` call that sets your choices, to paste into a
#'   recipe, and the same filters as a `col_filters` argument for one query.
#'   Only settings that differ from the defaults are written.
#' * **Current session**: an `options()` call that restores the session as
#'   it is, with every table pinned to the version it uses now and every
#'   filter written out, so it does not depend on the defaults a database
#'   registers. Tables whose session settings differ from the database
#'   defaults are listed above it and marked with a dot.
#' * **Settings file**: the draft as a settings file (see
#'   [write_codeminer_settings()]), which **Save draft** downloads. **Load**
#'   reads a settings file into the draft, so nothing changes until you
#'   apply it. Choose first what Load takes from the file: **Changes
#'   only**, the default, takes what the file's author changed and puts
#'   every other table on this database's latest version and default
#'   filters; **Exact copy** takes every table as it was when the file was
#'   written, which reproduces the author's results. These are the file's
#'   `changes` and `full` settings, `apply = "changes"` and `apply = "full"`
#'   in [use_codeminer_settings()]. Both
#'   replace the whole draft. The draft holds
#'   only what the database registers, so a table whose version in the file
#'   is not registered is put on its latest version, a filter value that is
#'   not registered is left out, and so is a filter on a column the table
#'   registers no filter for. All three are reported when the file is
#'   loaded. A left-out value matched no rows, so results are the same; a
#'   left-out column is no longer filtered on, so results can differ from
#'   [use_codeminer_settings()], which sets it as written.
#'
#' Below them is a tab for each table type and, within it, a tab for each
#' table, with its version and its registered filter values. `"latest"`
#' leaves a table on its latest version, shown alongside. The **Don't filter**
#' switches write `NA`, which keeps every row, including rows whose value is
#' missing or not registered, so it is not the same as ticking every value.
#'
#' Changes are a draft until you press **Apply to session**, which sets the
#' `codeminer.lookup_version`, `codeminer.relationship_version`,
#' `codeminer.map_version` and `codeminer.col_filters` options in this R
#' session. Anything that differs from the session is marked: a table, its
#' version, a column and each value. You can reset everything, or one table,
#' to the session's settings or to the database defaults. Applying replaces
#' the four options as a whole, so entries for tables that are not listed
#' are dropped.
#'
#' **Done** closes the app (offering to apply unapplied changes first) and
#' prints the `options()` call for the session's settings in the console.
#' Closing the browser window also closes the app.
#'
#' Run the app from the console of the R session you want to configure. Run
#' as a background job, it sets the options of the background process
#' instead, and your session is unchanged. Requires the shiny package.
#'
#' @section Other sources of metadata:
#' By default the app lists the tables in the connected database. A front end
#' that reads the same metadata from elsewhere, such as a server, can pass it
#' as `metadata`: a list with any of `lookup`, `relationship` and `mapping`,
#' each a data frame shaped like the corresponding element of
#' [get_codeminer_metadata()], including its `col_filters` column. `source`
#' is shown in the header in place of the database path, and `database`
#' describes the database build in the provenance of settings files saved
#' from the app (see [get_database_description()]). The app then sets the
#' same options, so it suits any front end that reads them.
#'
#' @param metadata `NULL` (the default) for the connected database, or the
#'   table metadata from another source (see below).
#' @param source A short description of where `metadata` comes from, shown in
#'   the header. Defaults to the database path.
#' @param database `NULL` (the default) to describe the connected database in
#'   the provenance of saved settings files, or a named list from another
#'   source (see below).
#' @param launch If `TRUE` (the default in an interactive session), run the
#'   app. If `FALSE`, return it without running it.
#' @return When `launch` is `TRUE`, the `options()` call for the session's
#'   settings as a string, invisibly (`NULL` if the app is closed another
#'   way). Otherwise the app, a `shiny.appobj`.
#' @seealso [get_col_filters()], [option_version()], [codeminer_status()].
#' @examples
#' \dontrun{
#' codeminer_config_app()
#' }
#' @export
#' @family Workbench management
codeminer_config_app <- function(
  metadata = NULL,
  source = NULL,
  database = NULL,
  launch = interactive()
) {
  rlang::check_installed("shiny", reason = "to run the configuration app.")
  if (is.null(metadata)) {
    get_db_con()
    if (is.null(.codeminer_env$db_path)) {
      codeminer_abort(
        c(
          "No database is attached, so there are no tables to configure.",
          "x" = "There is no database at {.file {path.expand(db_path())}}.",
          "i" = paste(
            "Set {.envvar CODEMINER_DB_PATH} or use {.fun codeminer_connect}",
            "to use an existing database, or build one with",
            "{.fun build_database}."
          )
        ),
        class = "codeminer_config_app_no_database"
      )
    }
    tables <- config_app_tables(.codeminer_env$metadata, local = TRUE)
    # Settings files name the database file, never its full path
    file_source <- source %||% basename(.codeminer_env$db_path)
    if (is.null(source)) {
      source <- .codeminer_env$db_path
    }
    database <- database %||% get_database_description(.codeminer_env$con)
  } else {
    tables <- config_app_tables(
      check_config_app_metadata(metadata),
      local = FALSE
    )
    file_source <- source
  }
  if (length(tables) == 0) {
    codeminer_abort(
      "There are no lookup, relationship or mapping tables to configure.",
      class = "codeminer_config_app_empty"
    )
  }
  assets <- system.file("app", package = "codeminer")
  if (nzchar(assets)) {
    shiny::addResourcePath("codeminer-app", assets)
  }
  app <- shiny::shinyApp(
    ui = config_app_ui(tables, source = source, logo = nzchar(assets)),
    server = config_app_server(
      tables,
      standalone = TRUE,
      source = file_source,
      database = database
    )
  )
  if (!launch) {
    return(app)
  }
  command <- shiny::runApp(app)
  if (is.character(command)) {
    cli::cli_inform(c("i" = "The options for this session's settings:"))
    cat(command, "\n", sep = "")
  }
  invisible(command)
}

#' Check metadata passed to the app from another source
#' @keywords internal
#' @noRd
check_config_app_metadata <- function(metadata, call = rlang::caller_env()) {
  types <- c("lookup", "relationship", "mapping")
  ok <- is.list(metadata) &&
    !is.data.frame(metadata) &&
    length(metadata) > 0 &&
    all(names(metadata) %in% types) &&
    all(purrr::map_lgl(metadata, is.data.frame))
  if (!ok) {
    codeminer_abort(
      c(
        "{.arg metadata} must be a list of data frames named {.val {types}}.",
        "i" = "Use the shape {.fun get_codeminer_metadata} returns."
      ),
      class = "codeminer_config_app_metadata_invalid",
      call = call
    )
  }
  purrr::iwalk(metadata, \(meta, type) {
    needed <- c(
      unlist(version_meta_cols(type), use.names = FALSE),
      "col_filters"
    )
    missing <- setdiff(needed, names(meta))
    if (length(missing) > 0) {
      codeminer_abort(
        "{.arg metadata${type}} lacks column{?s} {.val {missing}}.",
        class = "codeminer_config_app_metadata_invalid",
        call = call
      )
    }
  })
  metadata
}

# --- Tables ---------------------------------------------------------------------

#' The tables the app configures
#'
#' @param metadata A list of metadata data frames, as in the metadata cache.
#' @param local Whether `metadata` is the connected database's (the
#'   default). Then
#'   `"latest"` is what this session has resolved it to, if it has.
#' @return A list named by input id prefix (`"t1"`, `"t2"`, ...), one entry
#'   per lookup, relationship and mapping key, each with `type`, `key`,
#'   `versions`, `latest` (the version `"latest"` resolves to), `specs` (the
#'   filter specification of each version, named by version), and
#'   `col_ids` (an input id prefix for each column found in any version).
#' @keywords internal
#' @noRd
config_app_tables <- function(
  metadata = .codeminer_env$metadata,
  local = TRUE
) {
  tables <- c("lookup", "relationship", "mapping") |>
    purrr::map(\(type) {
      meta <- metadata[[type]]
      if (is.null(meta) || nrow(meta) == 0) {
        return(list())
      }
      meta_keys <- metadata_keys(meta, type)
      meta_versions <- meta[[version_meta_cols(type)$version]]
      unique(meta_keys) |>
        purrr::map(\(key) {
          rows <- which(meta_keys == key)
          versions <- unique(meta_versions[rows])
          specs <- rlang::set_names(versions) |>
            purrr::map(\(version) {
              row <- rows[meta_versions[rows] == version][[1]]
              spec <- deserialise_col_filters(meta$col_filters[[row]])
              if (is.null(spec)) list() else spec
            })
          latest <- if (local) {
            latest_version_for(type, key)
          } else {
            select_latest_version(versions)
          }
          list(
            type = type,
            key = key,
            versions = versions,
            latest = latest,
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
  spec <- config_table_spec(table, version)
  cols <- purrr::map(rlang::set_names(columns), \(col) {
    value <- if (off) NULL else entry[[col]]
    if (is.null(value) || is_col_filters_off(value)) {
      defaults[[col]]
    } else {
      # In registered order, as the tick boxes give a selection back
      order_filter_values(as.character(value), spec[[col]]$values)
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
#'
#' Reads the version options and the `codeminer.col_filters` option directly,
#' so it needs only the tables, not a database connection.
#' @keywords internal
#' @noRd
config_session_records <- function(
  tables,
  unknown_version = c("latest", "error")
) {
  unknown_version <- rlang::arg_match(unknown_version)
  versions <- purrr::map(tables, \(table) {
    table_version_choice(
      table,
      option_version(table$type, table$key),
      unknown_version = unknown_version
    )
  })
  config_records_for(tables, versions, option_col_filters())
}

#' Each table's record from a version for each table and filters
#'
#' @param versions Each table's version, named as `tables` and each from
#'   `table_version_choice()`, which decides what a version the table does
#'   not register becomes.
#' @param col_filters `NULL` (defaults), `NA` (nothing filtered), or a
#'   validated type-layered filter list.
#' @keywords internal
#' @noRd
config_records_for <- function(tables, versions, col_filters) {
  keys_by_type <- split(
    purrr::map_chr(tables, "key"),
    purrr::map_chr(tables, "type")
  )
  purrr::map(tables, \(table) {
    version <- versions[[table$id]]$version
    entry <- if (is_col_filters_off(col_filters)) {
      NA
    } else {
      config_option_entry(col_filters, table, keys_by_type[[table$type]])
    }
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

#' A table's entry in a validated `codeminer.col_filters` option, or `NULL`
#'
#' @param keys The keys of every table of `table`'s type, for
#'   `col_filter_entry_for()`.
#' @keywords internal
#' @noRd
config_option_entry <- function(option, table, keys) {
  col_filter_entry_for(option[[table$type]], table$type, table$key, keys)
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
  validated <- if (!is.null(col_filters)) {
    validate_col_filters_value(col_filters)
  }
  options(
    codeminer.lookup_version = draft$versions$lookup,
    codeminer.relationship_version = draft$versions$relationship,
    codeminer.map_version = draft$versions$mapping,
    codeminer.col_filters = col_filters
  )
  # The filters were validated just now, with a warning if they do not match
  # the registered tables: prime the option's cache, so reading the option
  # back does not give the same warning again
  if (!is.null(col_filters)) {
    .codeminer_env$option_col_filters <- list(
      raw = col_filters,
      validated = validated
    )
  }
  invisible()
}

#' An `options()` call that restores the session's versions and filters
#'
#' Every table is pinned to the version it uses now, and every table with
#' filters has its filters written out in full, so the call gives the same
#' results in any session, after newer versions are added, and on a database
#' that registers different defaults. Options with nothing to set are written
#' as `NULL`, which clears them.
#'
#' @param records Each table's session record.
#' @keywords internal
#' @noRd
config_session_command <- function(tables, records) {
  by_type <- function(f) {
    c("lookup", "relationship", "mapping") |>
      rlang::set_names() |>
      purrr::map(\(type) {
        of_type <- purrr::keep(tables, \(table) table$type == type)
        purrr::map(of_type, \(table) f(table, records[[table$id]])) |>
          rlang::set_names(purrr::map_chr(of_type, "key")) |>
          purrr::compact()
      })
  }
  versions <- by_type(\(table, record) {
    version <- config_resolve_version(table, record$version)
    if (is.na(version)) NULL else version
  }) |>
    purrr::map(unlist)
  col_filters <- by_type(\(table, record) {
    entry <- config_entry(table, record)
    if (is_col_filters_off(entry) || length(entry) > 0) entry
  }) |>
    purrr::discard(\(entries) length(entries) == 0)

  args <- c(
    purrr::imap_chr(versions, \(pinned, type) {
      value <- if (length(pinned) > 0) r_literal(pinned, 2) else "NULL"
      paste0("  ", version_option_name(type), " = ", value)
    }),
    paste0(
      "  codeminer.col_filters = ",
      if (length(col_filters) == 0) "NULL" else r_literal(col_filters, 2)
    )
  )
  paste0("options(\n", paste(unname(args), collapse = ",\n"), "\n)")
}

#' The app's line on how the session's settings stand
#'
#' @param records The session's records as they are, from
#'   `config_session_records(unknown_version = "error")`.
#' @return One string: the tables that differ from the database defaults,
#'   and the tables on a version the database does not register.
#' @keywords internal
#' @noRd
config_session_note <- function(tables, records) {
  label <- function(table) paste0(table$key, " (", table$type, ")")
  differs <- purrr::keep(tables, \(table) {
    config_differs_from_defaults(table, records[[table$id]])
  })
  if (length(differs) == 0) {
    return("The session uses the database defaults for every table.")
  }
  note <- paste0(
    "\u2022 The session differs from the database defaults for: ",
    paste(purrr::map_chr(differs, label), collapse = ", "),
    "."
  )
  unregistered <- purrr::discard(tables, \(table) {
    is_registered_version(table, records[[table$id]]$version)
  })
  if (length(unregistered) == 0) {
    return(note)
  }
  held <- purrr::map_chr(unregistered, \(table) {
    paste0(label(table), " on \"", records[[table$id]]$version, "\"")
  })
  paste0(
    note,
    " This session is set to a version the database does not have: ",
    paste(held, collapse = ", "),
    ". Queries of ",
    if (length(held) == 1) "that table" else "those tables",
    " will error until you choose a version here and apply it."
  )
}

#' Does a table's session record differ from the database defaults?
#' @keywords internal
#' @noRd
config_differs_from_defaults <- function(table, record) {
  !config_same_record(table, record, config_record(table, "latest"))
}

#' What differs between a draft record and the session's, column by column
#'
#' @return A list named by the draft version's columns, each with `changed`
#'   (the column's filter differs) and `values` (the values ticked in one and
#'   not the other, when both filter the column).
#' @keywords internal
#' @noRd
config_column_changes <- function(table, draft, session) {
  column_value <- function(entry, col) {
    if (is_col_filters_off(entry) || is.null(entry[[col]])) NA else entry[[col]]
  }
  draft_entry <- config_entry(table, draft)
  session_entry <- config_entry(table, session)
  columns <- as.character(names(config_table_spec(table, draft$version)))
  purrr::map(rlang::set_names(columns), \(col) {
    x <- column_value(draft_entry, col)
    y <- column_value(session_entry, col)
    values <- if (!is_col_filters_off(x) && !is_col_filters_off(y)) {
      union(setdiff(x, y), setdiff(y, x))
    } else {
      character()
    }
    list(
      changed = !same_filter_entry(list(x = x), list(x = y)),
      values = values
    )
  })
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

#' The message shown once a settings file is loaded into the draft
#'
#' @param on_latest The tables put on their latest version because the
#'   database does not register the version the file names for them.
#' @param dropped The filter values left out because the database does not
#'   register them, from `settings_unregistered_values()`.
#' @param columns The filter columns left out because the database registers
#'   no filter for them, from `settings_unregistered_columns()`.
#' @keywords internal
#' @noRd
config_load_message <- function(
  file_name,
  on_latest = character(),
  dropped = list(),
  columns = list()
) {
  fallback <- if (length(on_latest) > 0) {
    paste0(
      " The database does not have the version the file names for ",
      config_first_few(on_latest),
      ", so the latest version is used."
    )
  }
  column_of <- function(found) {
    paste0(found$column, " of ", found$table, " (", found$type, ")")
  }
  left_out <- if (length(dropped) > 0) {
    n <- sum(purrr::map_int(dropped, \(found) length(found$values)))
    values <- purrr::map_chr(dropped, \(found) {
      paste0(
        paste0("\"", found$values, "\"", collapse = ", "),
        " for ",
        column_of(found)
      )
    })
    paste0(
      " The database does not have the filter value",
      if (n == 1) " " else "s ",
      config_first_few(values),
      ", so ",
      if (n == 1) "it was" else "they were",
      " left out."
    )
  }
  emptied <- purrr::keep(dropped, \(found) found$emptied)
  no_rows <- if (length(emptied) > 0) {
    paste0(
      " No value is left for ",
      config_first_few(purrr::map_chr(emptied, column_of)),
      if (length(emptied) == 1) {
        ", so that filter returns no rows."
      } else {
        ", so those filters return no rows."
      }
    )
  }
  not_filtered <- if (length(columns) > 0) {
    n <- length(columns)
    paste0(
      " The app cannot show the file's filter on column",
      if (n == 1) " " else "s ",
      config_first_few(purrr::map_chr(columns, column_of)),
      ", so ",
      if (n == 1) "it was" else "they were",
      " left out and results may differ from the file's."
    )
  }
  paste0(
    "Loaded ",
    file_name,
    " into the draft.",
    fallback,
    left_out,
    no_rows,
    not_filtered,
    " Apply it to use it in this session."
  )
}

#' The first few of a list of things, in words
#'
#' A long list would fill a notification, so the rest are counted.
#' @keywords internal
#' @noRd
config_first_few <- function(x, n = 5) {
  shown <- utils::head(x, n)
  more <- length(x) - length(shown)
  paste0(
    paste(shown, collapse = ", "),
    if (more > 0) paste0(" and ", more, " more")
  )
}

# --- Interface ----------------------------------------------------------------------

config_type_labels <- c(
  lookup = "Lookup tables",
  relationship = "Relationship tables",
  mapping = "Mapping tables"
)

# Copies a command's text; the button sits in a <summary>, so the click must
# not also fold the box away
config_app_js <- "
function cmCopy(event, id) {
  event.preventDefault();
  event.stopPropagation();
  var button = event.currentTarget;
  var text = document.getElementById(id).innerText;
  navigator.clipboard.writeText(text).then(function() {
    button.textContent = 'Copied';
    setTimeout(function() { button.textContent = 'Copy'; }, 1500);
  });
}
"

# The CodeMiner orange, for the switches and the change markers
config_app_css <- "
.cm-header { display: flex; align-items: center; gap: 12px; flex-wrap: wrap;
  padding: 10px 0; }
.cm-header h3 { margin: 0; }
.cm-brand { display: flex; align-items: center; gap: 8px; }
.cm-brand img { height: 28px; }
.cm-brand .cm-subtitle { color: #777; font-weight: normal; }
.cm-header .cm-db { color: #777; font-size: 12px; }
.cm-header .cm-actions { margin-left: auto; display: flex; gap: 6px;
  flex-wrap: wrap; }
.btn-primary, .btn-primary:hover, .btn-primary:focus {
  background-color: #f15a24; border-color: #d94e1c; }
.cm-commands details { margin-bottom: 8px; }
.cm-commands summary { display: list-item; cursor: pointer; font-weight: 600;
  margin: 4px 0; }
.cm-commands details details summary { font-weight: normal; font-size: 12px; }
.cm-commands pre { height: 12em; min-height: 3em; overflow: auto; resize: vertical;
  font-size: 12px; margin-bottom: 4px; }
.cm-copy { margin-left: 8px; padding: 0 6px; font-size: 11px; font-weight: normal; }
.cm-note { font-size: 12px; color: #555; margin: 2px 0 6px; }
.cm-load-choice { margin-top: 6px; }
.cm-load-choice .form-group { margin-bottom: 2px; width: 100% !important; }
.cm-load-choice .radio { margin: 2px 0; }
.cm-load-choice label { font-weight: normal; }
.cm-load-choice .control-label { font-weight: bold; }
.cm-dot { color: #888; }
.cm-file { display: flex; align-items: center; gap: 8px; flex-wrap: wrap;
  margin: 4px 0 6px; }
.cm-file .form-group { margin-bottom: 0; }
.cm-file .shiny-input-container { width: auto !important; }
.cm-file .progress { display: none; }
.cm-file .btn, .cm-file .form-control { height: 24px; padding: 1px 8px;
  font-size: 12px; line-height: 20px; }
.cm-changed { color: #f15a24; font-weight: 600; }
.nav-pills > li.active > a, .nav-pills > li.active > a:hover,
.nav-pills > li.active > a:focus { background-color: #f15a24; }
.nav-pills > li.active .cm-changed,
.nav-pills > li.active .cm-dot { color: #fff; }
a { color: #c2410c; }
.cm-column { margin: 0 0 12px 1em; }
.cm-switch .checkbox label { padding-left: 0; display: inline-flex;
  align-items: center; gap: 8px; font-weight: 600; }
.cm-switch .checkbox input[type=checkbox] { position: relative; margin: 0;
  -webkit-appearance: none; appearance: none; width: 34px; height: 18px;
  border-radius: 9px; background: #ccc; cursor: pointer;
  transition: background 0.15s; flex: none; }
.cm-switch .checkbox input[type=checkbox]::before { content: ''; position: absolute;
  top: 2px; left: 2px; width: 14px; height: 14px; border-radius: 50%;
  background: #fff; transition: left 0.15s; }
.cm-switch .checkbox input[type=checkbox]:checked { background: #f15a24; }
.cm-switch .checkbox input[type=checkbox]:checked::before { left: 18px; }
"

#' The type tab and tables the app last showed, as ids for these tables
#'
#' The app remembers them by table key for the rest of the R session, so
#' reopening it returns to where you were. Keys that are not in `tables`
#' (another database, say) are ignored.
#' @return A list with `type` (a type, or `NULL`) and `tables` (the selected
#'   table id per type).
#' @keywords internal
#' @noRd
config_app_last_view <- function(tables) {
  view <- .codeminer_env$config_app_view
  ids <- purrr::map(rlang::set_names(names(config_type_labels)), \(type) {
    key <- view$tables[[type]]
    match <- purrr::detect(tables, \(table) {
      table$type == type && identical(table$key, key)
    })
    match$id
  }) |>
    purrr::compact()
  type <- view$type
  if (!isTRUE(type %in% purrr::map_chr(tables, "type"))) {
    type <- NULL
  }
  list(type = type, tables = ids)
}

#' Remember the type tab and the table selected in it
#' @keywords internal
#' @noRd
config_app_remember_view <- function(tables, type, id = NULL) {
  view <- .codeminer_env$config_app_view
  if (is.null(view)) {
    view <- list(type = NULL, tables = list())
  }
  view$type <- type
  if (!is.null(id) && !is.null(tables[[id]])) {
    view$tables[[type]] <- tables[[id]]$key
  }
  .codeminer_env$config_app_view <- view
  invisible()
}

#' @keywords internal
#' @noRd
config_app_ui <- function(tables, source = NULL, logo = FALSE) {
  view <- config_app_last_view(tables)
  type_tabs <- names(config_type_labels) |>
    purrr::map(\(type) {
      of_type <- purrr::keep(tables, \(table) table$type == type)
      if (length(of_type) == 0) {
        return(NULL)
      }
      table_tabs <- purrr::map(unname(of_type), \(table) {
        shiny::tabPanel(
          title = shiny::span(
            table$key,
            shiny::span(
              class = "cm-dot",
              shiny::textOutput(paste0(table$id, "_session_dot"), inline = TRUE)
            ),
            shiny::textOutput(paste0(table$id, "_changed"), inline = TRUE)
          ),
          value = table$id,
          config_table_panel(table)
        )
      })
      shiny::tabPanel(
        title = shiny::span(
          config_type_labels[[type]],
          shiny::textOutput(paste0(type, "_changed"), inline = TRUE)
        ),
        value = type,
        do.call(
          shiny::navlistPanel,
          c(
            table_tabs,
            list(
              id = paste0(type, "_table"),
              selected = view$tables[[type]],
              widths = c(3, 9),
              well = FALSE
            )
          )
        )
      )
    }) |>
    purrr::compact()

  command_box <- function(title, id, ..., open = TRUE) {
    shiny::tags$details(
      open = if (open) NA,
      shiny::tags$summary(
        title,
        shiny::tags$button(
          "Copy",
          class = "btn btn-default btn-xs cm-copy",
          onclick = paste0("cmCopy(event, '", id, "')")
        )
      ),
      ...,
      shiny::verbatimTextOutput(id)
    )
  }
  shiny::fluidPage(
    title = "codeminer configuration",
    shiny::tags$head(
      shiny::tags$style(shiny::HTML(config_app_css)),
      shiny::tags$script(shiny::HTML(config_app_js)),
      if (logo) {
        shiny::tagList(
          shiny::tags$link(
            rel = "icon",
            type = "image/svg+xml",
            href = "codeminer-app/codeminer-mark-orange-square.svg"
          ),
          shiny::tags$link(
            rel = "icon",
            type = "image/png",
            sizes = "32x32",
            href = "codeminer-app/codeminer-mark-orange-square-32.png"
          )
        )
      }
    ),
    shiny::div(
      class = "cm-header",
      shiny::div(
        shiny::h3(
          class = "cm-brand",
          if (logo) {
            shiny::tags$img(
              src = "codeminer-app/codeminer-mark-orange.svg",
              alt = ""
            )
          },
          shiny::span("codeminer"),
          shiny::span(class = "cm-subtitle", "configuration")
        ),
        if (!is.null(source)) shiny::div(class = "cm-db", source)
      ),
      shiny::div(
        class = "cm-actions",
        shiny::actionButton("reset_session", "Reset all to session"),
        shiny::actionButton("reset_defaults", "Reset all to defaults"),
        shiny::actionButton("apply", "Apply to session", class = "btn-primary"),
        shiny::actionButton("done", "Done")
      )
    ),
    shiny::fluidRow(
      class = "cm-commands",
      shiny::column(
        4,
        command_box("Draft: what Apply sets, for a recipe", "options_command"),
        shiny::div(
          style = "margin-left: 1em;",
          command_box(
            "As a col_filters argument for one query",
            "col_filters_command",
            open = FALSE
          )
        )
      ),
      shiny::column(
        4,
        command_box(
          "Current session: restores it exactly",
          "session_command",
          shiny::div(class = "cm-note", shiny::textOutput("session_note"))
        )
      ),
      shiny::column(
        4,
        command_box(
          "Settings file: the draft as JSON",
          "settings_json",
          shiny::div(
            class = "cm-file",
            shiny::downloadButton("save", "Save draft"),
            shiny::fileInput(
              "load",
              label = NULL,
              accept = c(".json", "application/json"),
              buttonLabel = "Load\u2026",
              placeholder = "a settings file"
            )
          ),
          config_load_choice()
        )
      )
    ),
    do.call(
      shiny::tabsetPanel,
      c(type_tabs, list(id = "type", selected = view$type))
    )
  )
}

#' The static part of one table's tab
#' @keywords internal
#' @noRd
config_table_panel <- function(table) {
  shiny::tagList(
    shiny::h4(table$key),
    shiny::div(
      class = "cm-note",
      shiny::textOutput(paste0(table$id, "_session_note"), inline = TRUE)
    ),
    shiny::fluidRow(
      shiny::column(5, shiny::uiOutput(paste0(table$id, "_version_ui"))),
      shiny::column(
        7,
        shiny::helpText(
          paste0("\"latest\" is ", table$latest, "."),
          shiny::br(),
          shiny::actionButton(
            paste0(table$id, "_reset_session"),
            "Reset to session",
            class = "btn-xs"
          ),
          shiny::actionButton(
            paste0(table$id, "_reset_defaults"),
            "Reset to defaults",
            class = "btn-xs"
          )
        )
      )
    ),
    shiny::uiOutput(paste0(table$id, "_filters_ui"))
  )
}

#' A "Don't filter" switch: a checkbox styled as a toggle
#' @keywords internal
#' @noRd
config_switch <- function(id, label, value) {
  shiny::div(class = "cm-switch", shiny::checkboxInput(id, label, value))
}

#' The choice of what Load takes from a settings file
#'
#' The two values are a settings file's two sets of settings, named as the
#' `apply` argument of [use_codeminer_settings()] names them. The selected
#' one is that argument's default.
#' @keywords internal
#' @noRd
config_load_choice <- function() {
  choice <- function(name, description) {
    shiny::span(shiny::strong(name), description)
  }
  shiny::div(
    class = "cm-load-choice",
    shiny::radioButtons(
      "load_mode",
      label = "What Load takes from the file",
      choiceNames = list(
        choice(
          "Changes only:",
          paste(
            " only what the file's author changed. Every other table goes",
            "to this database's latest version and default filters."
          )
        ),
        choice(
          "Exact copy:",
          paste(
            " every table as it was when the file was written. Use this to",
            "reproduce the author's results."
          )
        )
      ),
      choiceValues = c("changes", "full"),
      selected = "changes"
    ),
    shiny::div(
      class = "cm-note",
      paste(
        "Both replace the whole draft. Nothing changes in the session until",
        "you apply."
      )
    )
  )
}

#' A " (changed)" marker, or nothing
#' @keywords internal
#' @noRd
config_changed_marker <- function(changed) {
  if (changed) shiny::span(class = "cm-changed", " (changed)")
}

#' The filter controls for one table
#'
#' @param session_record The table's record in the session, for marking what
#'   the draft changes.
#' @keywords internal
#' @noRd
config_filters_ui <- function(table, record, session_record = record) {
  version <- config_resolve_version(table, record$version)
  spec <- config_table_spec(table, record$version)
  if (length(spec) == 0) {
    return(shiny::helpText(
      paste0("Version ", version, " registers no column filters.")
    ))
  }
  changes <- config_column_changes(table, record, session_record)
  columns <- if (!record$off) {
    purrr::imap(spec, \(col_spec, col) {
      col_id <- table$col_ids[[col]]
      col_off <- isTRUE(record$col_off[[col]])
      label <- shiny::span(
        shiny::strong(col),
        config_changed_marker(changes[[col]]$changed)
      )
      values <- if (!col_off) {
        value_labels <- col_spec$value_labels
        shiny::checkboxGroupInput(
          paste0(col_id, "_values"),
          label = NULL,
          choiceNames = purrr::map(col_spec$values, \(value) {
            text <- value
            if (!is.null(value_labels) && !is.na(value_labels[value])) {
              text <- paste0(value, " (", value_labels[[value]], ")")
            }
            if (value %in% changes[[col]]$values) {
              shiny::span(class = "cm-changed", text)
            } else {
              text
            }
          }),
          choiceValues = col_spec$values,
          selected = record$cols[[col]]
        )
      }
      shiny::div(
        class = "cm-column",
        label,
        if (!is.null(col_spec$description)) {
          shiny::helpText(col_spec$description)
        },
        config_switch(
          paste0(col_id, "_off"),
          "Don't filter this column",
          value = col_off
        ),
        values
      )
    })
  }
  shiny::tagList(
    shiny::helpText(paste0("Filters available in version ", version, ".")),
    config_switch(
      paste0(table$id, "_off"),
      shiny::span(
        "Don't filter this table",
        config_changed_marker(!identical(record$off, session_record$off))
      ),
      value = record$off
    ),
    shiny::helpText(
      "Not filtering keeps every row, including rows whose value is",
      "missing or not listed, so it is not the same as ticking every value."
    ),
    columns
  )
}

# --- Server ------------------------------------------------------------------------

#' @param standalone Whether the server runs the app on its own: "Done" and
#'   closing the browser window stop it. Off for tests.
#' @param on_done Called with the session's `options()` call when "Done"
#'   closes the app.
#' @param source,database The provenance saved settings files record, as in
#'   [write_codeminer_settings()].
#' @keywords internal
#' @noRd
config_app_server <- function(
  tables,
  standalone = FALSE,
  on_done = shiny::stopApp,
  source = NULL,
  database = NULL
) {
  function(input, output, session) {
    # The session as it is, and as the app can show it: a table whose version
    # option names a version it does not register is drawn on its latest
    # version, so for that table the draft starts out as a change.
    initial <- config_session_records(tables)
    session_records <- shiny::reactiveVal(
      config_session_records(tables, unknown_version = "error")
    )
    session_shown <- shiny::reactiveVal(initial)
    draft <- do.call(shiny::reactiveValues, initial)

    if (standalone) {
      session$onSessionEnded(function() shiny::stopApp())
    }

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
            " does not have ",
            paste(switched$dropped, collapse = ", "),
            ", so these were unticked."
          ),
          type = "warning"
        )
      }
    }
    update_record <- function(table, f) {
      draft[[table$id]] <- f(draft[[table$id]])
    }
    session_differs <- shiny::reactive({
      purrr::map_lgl(tables, \(table) {
        config_differs_from_defaults(table, session_records()[[table$id]])
      })
    })
    table_changed <- purrr::map(tables, \(table) {
      shiny::reactive({
        !config_same_record(
          table,
          draft[[table$id]],
          session_records()[[table$id]]
        )
      })
    })

    purrr::walk(tables, \(table) {
      id <- table$id

      output[[paste0(id, "_version_ui")]] <- shiny::renderUI({
        record <- draft[[id]]
        session_record <- session_records()[[id]]
        shiny::selectInput(
          paste0(id, "_version"),
          label = shiny::span(
            "Version",
            config_changed_marker(
              !identical(record$version, session_record$version)
            )
          ),
          choices = c("latest", table$versions),
          selected = record$version
        )
      })
      output[[paste0(id, "_filters_ui")]] <- shiny::renderUI({
        config_filters_ui(table, draft[[id]], session_records()[[id]])
      })
      output[[paste0(id, "_changed")]] <- shiny::renderText({
        if (table_changed[[id]]()) " (changed)" else ""
      })
      output[[paste0(id, "_session_dot")]] <- shiny::renderText({
        if (session_differs()[[id]]) " \u2022" else ""
      })
      output[[paste0(id, "_session_note")]] <- shiny::renderText({
        if (session_differs()[[id]]) {
          paste(
            "\u2022 In this session, this table differs from the database",
            "defaults (version or filters)."
          )
        } else {
          ""
        }
      })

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
        input[[paste0(id, "_reset_session")]],
        draft[[id]] <- session_shown()[[id]],
        ignoreInit = TRUE
      )
      shiny::observeEvent(
        input[[paste0(id, "_reset_defaults")]],
        draft[[id]] <- config_record(table, "latest"),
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

    purrr::walk(names(config_type_labels), \(type) {
      of_type <- purrr::keep(tables, \(table) table$type == type)
      output[[paste0(type, "_changed")]] <- shiny::renderText({
        n <- sum(purrr::map_lgl(of_type, \(table) table_changed[[table$id]]()))
        if (n > 0) paste0(" (", n, " changed)") else ""
      })
    })

    # Remember where the user is, so reopening the app returns there
    shiny::observeEvent(input$type, {
      config_app_remember_view(tables, input$type)
    })
    purrr::walk(names(config_type_labels), \(type) {
      table_input <- paste0(type, "_table")
      shiny::observeEvent(input[[table_input]], {
        config_app_remember_view(tables, type, input[[table_input]])
      })
    })

    # Resets change the draft only
    shiny::observeEvent(input$reset_session, {
      purrr::walk(tables, \(table) {
        draft[[table$id]] <- session_shown()[[table$id]]
      })
    })
    shiny::observeEvent(input$reset_defaults, {
      purrr::walk(tables, \(table) {
        draft[[table$id]] <- config_record(table, "latest")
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
    draft_settings_json <- shiny::reactive({
      settings_json(
        settings_from_draft(draft_config()),
        settings_full(tables, shiny::reactiveValuesToList(draft)),
        provenance = settings_provenance(source, database)
      )
    })
    output$settings_json <- shiny::renderText(draft_settings_json())
    output$save <- shiny::downloadHandler(
      filename = function() "codeminer-settings.json",
      content = function(file) write_settings_text(draft_settings_json(), file)
    )
    shiny::observeEvent(input$load, {
      file <- input$load
      loaded <- config_notify(
        read_settings_file(file$datapath, name = file$name)
      )
      if (is.null(loaded)) {
        return()
      }
      apply_full <- identical(input$load_mode, "full")
      if (apply_full && is.null(loaded$full)) {
        shiny::showNotification(
          paste0(
            file$name,
            " has no record of every table's settings (it may have been",
            " written by hand), so it cannot be loaded as an exact copy.",
            " Choose \"Changes only\" and load it again."
          ),
          type = "error",
          duration = NULL
        )
        return()
      }
      chosen <- if (apply_full) loaded$full else loaded$changes
      # The draft holds only what the app can show: a table is on a version
      # it registers, with none but that version's registered filter values
      config_notify(
        settings_check_tables(
          chosen,
          tables,
          unknown_version = "latest",
          unknown_value = "drop"
        )
      )
      records <- config_settings_records(
        tables,
        chosen,
        unknown_version = "latest",
        unknown_value = "drop"
      )
      purrr::walk(tables, \(table) {
        draft[[table$id]] <- records[[table$id]]
      })
      on_latest <- settings_unregistered_versions(chosen, tables)
      dropped <- settings_unregistered_values(chosen, tables)
      columns <- settings_unregistered_columns(chosen, tables)
      changed <- length(on_latest) + length(dropped) + length(columns)
      shiny::showNotification(
        config_load_message(file$name, on_latest, dropped, columns),
        type = "message",
        # What was changed on the way in stays until it has been read
        duration = if (changed > 0) NULL else 5
      )
    })

    output$session_command <- shiny::renderText({
      config_session_command(tables, session_records())
    })
    output$session_note <- shiny::renderText({
      config_session_note(tables, session_records())
    })

    apply_draft <- function() {
      done <- config_notify({
        config_apply(draft_config())
        TRUE
      })
      if (isTRUE(done)) {
        records <- config_notify(config_session_records(tables))
        if (!is.null(records)) {
          # What was applied came from the draft, which holds only registered
          # versions, so the session is now as the app shows it
          session_records(records)
          session_shown(records)
        }
        shiny::showNotification("Applied to this session.", type = "message")
      }
      isTRUE(done)
    }
    session_options_command <- function() {
      session_draft <- config_draft(tables, session_records())
      config_options_command(session_draft$col_filters, session_draft$versions)
    }
    finish <- function() {
      shiny::removeModal()
      on_done(session_options_command())
    }

    shiny::observeEvent(input$apply, apply_draft())
    shiny::observeEvent(input$done, {
      if (!any(purrr::map_lgl(table_changed, \(changed) changed()))) {
        return(finish())
      }
      shiny::showModal(shiny::modalDialog(
        title = "Unapplied changes",
        "Some tables differ from the session. Apply them before closing?",
        footer = shiny::tagList(
          shiny::modalButton("Cancel"),
          shiny::actionButton("done_discard", "Close without applying"),
          shiny::actionButton(
            "done_apply",
            "Apply and close",
            class = "btn-primary"
          )
        )
      ))
    })
    shiny::observeEvent(input$done_discard, finish())
    shiny::observeEvent(input$done_apply, {
      if (apply_draft()) {
        finish()
      }
    })
  }
}
