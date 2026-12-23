#' Save and load query settings as a JSON file
#'
#' A settings file holds the settings that change query results: the
#' `codeminer.lookup_version`, `codeminer.relationship_version`,
#' `codeminer.map_version` and `codeminer.col_filters` options. It is plain
#' JSON, so it can be kept with a project's recipes, shared with a colleague,
#' and read by any program. See `vignette("settings-files")` for the format.
#'
#' * `write_codeminer_settings()` saves the session's settings.
#' * `read_codeminer_settings()` reads and checks a file without changing the
#'   session.
#' * `use_codeminer_settings()` sets the options from a file, replacing all
#'   four: an option the file does not set is cleared, so the file is a
#'   complete statement of the settings.
#'
#' @section Changes or full:
#' A file holds the settings twice. `changes` is what was changed from the
#' database's defaults: a table left on `"latest"` or on its default filters
#' is left out, so it follows the database as new versions are added. `full`
#' is every table as it was when the file was written: its version and its
#' filters, written out.
#'
#' By default `use_codeminer_settings()` applies `changes`, and warns (class
#' `codeminer_settings_drift`) about any table that is then on a different
#' version or different filters from those in `full`. Use this to refresh a
#' codelist on a new release, or to share settings with a colleague whose
#' database holds other versions. With `apply = "full"` it applies `full`
#' instead, so every table uses the version and filters it used when the file
#' was written, whatever the database's defaults are now: use this to
#' reproduce or audit a result exactly.
#'
#' @section Files that do not match the database:
#' A file that is not a settings file, or is malformed, is refused, and the
#' session keeps its settings. Entries that do not match the database's
#' registered tables (an unknown code type, version or filter value) give a
#' warning, as the options do, and the file still loads, so a file from a
#' related database can be used.
#'
#' A table's filters in the file replace its defaults as a whole, so a column
#' the database has started filtering since the file was written would not be
#' filtered. `use_codeminer_settings()` warns about these columns, using the
#' file's `full` settings to tell a new column from one the file leaves
#' unfiltered on purpose.
#'
#' `write_codeminer_settings()` records the session as it is. If a version
#' option names a version the database does not register, queries of that
#' table error, and the file says so: its `full` settings hold that version
#' and no filters for the table, and writing warns.
#'
#' With `strict = TRUE`, any of these mismatches is an error and nothing is
#' set. The file's `provenance` is for people: it is never checked, but
#' `use_codeminer_settings()` says when the file was written against another
#' build of the database.
#'
#' @section Other sources of metadata:
#' By default the tables are those of the connected database. Like
#' [codeminer_config_app()], these functions take the table metadata from
#' another source as `metadata` (the shape [get_codeminer_metadata()]
#' returns), with `source`, a short label for where it comes from, and
#' `database`, a named list describing the database build (`built_at`,
#' `schema_version`, `built_with_codeminer_version`, `built_with_sha`), as
#' [get_database_description()] returns.
#'
#' @param path Path to the settings file.
#' @param overwrite Whether to replace an existing file.
#' @param description Optional free text saved in the file, for people.
#' @param metadata `NULL` (the default) for the connected database, or the
#'   table metadata from another source (see below).
#' @param source A short label for where the settings came from, saved in the
#'   file's provenance. Defaults to the database file name, never a full path.
#' @param database `NULL` (the default) to describe the connected database in
#'   the provenance, or a named list from another source (see below).
#' @param x A path to a settings file, or the result of
#'   `read_codeminer_settings()`.
#' @param apply Which of the file's two sets of settings to apply:
#'   `"changes"` (the default), what was changed from the database's
#'   defaults, or `"full"`, the version and filters of every table as they
#'   were when the file was written.
#' @param strict If `TRUE`, refuse a file that does not match the database
#'   (unknown tables, versions or filter values, or columns filtered by default
#'   that the file's filters would leave unfiltered), rather than warn. Needs a
#'   database to check against.
#' @return `write_codeminer_settings()` returns `path` invisibly.
#'   `read_codeminer_settings()` returns a `codeminer_settings` object: a list
#'   with `changes`, `full`, `description`, `provenance` and `path`.
#'   `use_codeminer_settings()` returns the previous values of the four
#'   options invisibly, so `options(old)` restores them.
#' @seealso [codeminer_config_app()] saves and loads the same files.
#' @examples
#' \dontrun{
#' write_codeminer_settings("settings.json")
#'
#' # In a recipe's setup block
#' use_codeminer_settings("settings.json")
#'
#' # Exactly as the file was written, whatever "latest" now means
#' use_codeminer_settings("settings.json", apply = "full")
#' }
#' @name codeminer_settings_file
#' @family Workbench management
NULL

#' @rdname codeminer_settings_file
#' @export
write_codeminer_settings <- function(
  path,
  overwrite = FALSE,
  description = NULL,
  metadata = NULL,
  source = NULL,
  database = NULL
) {
  check_settings_path(path)
  if (file.exists(path) && !isTRUE(overwrite)) {
    codeminer_abort(
      c(
        "{.file {path}} already exists.",
        "i" = "Use {.code overwrite = TRUE} to replace it."
      ),
      class = "codeminer_settings_exists"
    )
  }
  if (!is.null(description) && !rlang::is_string(description)) {
    codeminer_abort("{.arg description} must be a single string.")
  }
  context <- settings_context(metadata, source, database, required = TRUE)
  settings <- settings_from_options()
  if (!is.null(settings$col_filters)) {
    settings$col_filters <- settings_ordered_col_filters(
      settings,
      context$tables
    )
  }
  # The session as it is: a table whose version option names a version the
  # database does not register is recorded on that version, not on the latest
  records <- config_session_records(context$tables, unknown_version = "error")
  settings_warn_unregistered(context$tables, records)
  full <- settings_full(context$tables, records)
  json <- settings_json(
    settings,
    full,
    description = description,
    provenance = settings_provenance(context$source, context$database)
  )
  write_settings_text(json, path)
  invisible(path)
}

#' @rdname codeminer_settings_file
#' @export
read_codeminer_settings <- function(path) {
  check_settings_path(path)
  read_settings_file(path)
}

#' @rdname codeminer_settings_file
#' @export
use_codeminer_settings <- function(
  x,
  apply = c("changes", "full"),
  strict = FALSE,
  metadata = NULL,
  database = NULL
) {
  apply <- rlang::arg_match(apply)
  apply_full <- identical(apply, "full")
  if (rlang::is_string(x)) {
    x <- read_codeminer_settings(x)
  }
  if (!inherits(x, "codeminer_settings")) {
    codeminer_abort(
      "{.arg x} must be a path or the result of {.fun read_codeminer_settings}."
    )
  }
  if (apply_full && is.null(x$full)) {
    codeminer_abort(
      c(
        "This settings file has no {.field full} settings to apply.",
        "i" = "Use {.code apply = \"changes\"} to apply its changes."
      ),
      class = "codeminer_settings_invalid"
    )
  }
  chosen <- if (apply_full) x$full else x$changes

  context <- settings_context(
    metadata,
    NULL,
    database,
    required = isTRUE(strict)
  )
  if (!is.null(context$tables)) {
    mismatches <- settings_check_tables(
      chosen,
      context$tables,
      warn = !isTRUE(strict)
    )
    new_columns <- if (!is.null(x$full)) {
      settings_new_columns(chosen, x$full, context$tables)
    } else {
      character()
    }
    if (isTRUE(strict)) {
      settings_abort_strict(mismatches, new_columns)
    } else {
      settings_warn_new_columns(new_columns)
    }
  }

  old <- settings_set_options(chosen)

  if (!is.null(context$tables)) {
    if (context$local) {
      settings_warm_option_caches()
    }
    if (!apply_full && !is.null(x$full)) {
      settings_report_drift(x$full, chosen, context$tables)
    }
  }
  settings_report_database(x$provenance$database, context$database)
  invisible(old)
}

#' @export
print.codeminer_settings <- function(x, ...) {
  cli::cat_line("<codeminer_settings>")
  if (!is.null(x$description)) {
    cli::cat_line("Description: ", x$description)
  }
  cli::cat_line("Changes:")
  lines <- settings_summary_lines(x$changes)
  cli::cat_line(paste0("  ", lines))
  if (!is.null(x$full)) {
    n <- length(unlist(purrr::map(
      x$full[names(settings_version_types)],
      names
    )))
    cli::cat_line(
      "Full: versions for ",
      n,
      " table",
      if (n == 1) "" else "s",
      " (applied with `apply = \"full\"`)"
    )
  }
  provenance <- x$provenance
  if (!is.null(provenance$written_at)) {
    cli::cat_line(
      "Written ",
      provenance$written_at,
      if (!is.null(provenance$source)) paste0(" from ", provenance$source),
      if (!is.null(provenance$codeminer_version)) {
        paste0(" with codeminer ", provenance$codeminer_version)
      }
    )
  }
  invisible(x)
}

# --- Constants --------------------------------------------------------------------

settings_format_name <- "codeminer_settings"
settings_format_version <- 1L

# The settings a file holds, and the option each sets
settings_option_names <- c(
  lookup_version = "codeminer.lookup_version",
  relationship_version = "codeminer.relationship_version",
  map_version = "codeminer.map_version",
  col_filters = "codeminer.col_filters"
)

settings_version_types <- c(
  lookup_version = "lookup",
  relationship_version = "relationship",
  map_version = "mapping"
)

settings_version_field <- function(type) {
  names(settings_version_types)[settings_version_types == type]
}

# --- Settings from the session and from app records -------------------------------

#' The session's settings, from the four options
#'
#' Options left unset, on `"latest"` or on `"default"` are left out. Values
#' are checked for shape only, so writing never warns about the database.
#' @return A named list with any of `lookup_version`, `relationship_version`,
#'   `map_version` (character vectors) and `col_filters` (`NA` or a
#'   type-layered list).
#' @keywords internal
#' @noRd
settings_from_options <- function() {
  versions <- purrr::imap(settings_version_types, \(type, field) {
    name <- settings_option_names[[field]]
    raw <- getOption(name)
    if (is.null(raw) || identical(raw, "latest")) {
      return(NULL)
    }
    validate_version_option(raw, type, call = rlang::call2("getOption", name))
  })
  raw <- getOption("codeminer.col_filters")
  col_filters <- if (is.null(raw) || identical(raw, "default")) {
    NULL
  } else if (is_col_filters_off(raw)) {
    NA
  } else {
    validate_col_filters_value(
      raw,
      call = rlang::call2("getOption", "codeminer.col_filters"),
      check = FALSE
    )
  }
  purrr::compact(c(versions, list(col_filters = col_filters)))
}

#' Warn that a file being written records versions that are not registered
#'
#' @param records The session's records, from
#'   `config_session_records(unknown_version = "error")`.
#' @keywords internal
#' @noRd
settings_warn_unregistered <- function(tables, records) {
  unregistered <- purrr::discard(tables, \(table) {
    is_registered_version(table, records[[table$id]]$version)
  })
  if (length(unregistered) == 0) {
    return(invisible())
  }
  bullets <- purrr::map_chr(unregistered, \(table) {
    paste0(
      table$key,
      " (",
      table$type,
      "): version \"",
      records[[table$id]]$version,
      "\" (registered: ",
      paste0("\"", table$versions, "\"", collapse = ", "),
      ")."
    )
  })
  codeminer_warn(
    c(
      "!" = "The session holds a version the database does not register:",
      rlang::set_names(cli_literal(bullets), rep("x", length(bullets))),
      "i" = paste(
        "The file records each as it is set, with no filters, because a",
        "query of that table errors."
      )
    ),
    class = "codeminer_settings_unmatched"
  )
  invisible()
}

#' Settings from the app's draft
#' @keywords internal
#' @noRd
settings_from_draft <- function(draft) {
  versions <- purrr::map(settings_version_types, \(type) {
    draft$versions[[type]]
  })
  col_filters <- if (length(draft$col_filters) > 0) draft$col_filters
  purrr::compact(c(versions, list(col_filters = col_filters)))
}

#' What every table resolves to, from each table's record
#'
#' @param records Each table's record, as from `config_session_records()`.
#' @return A settings list: each version field names every table's concrete
#'   version, and `col_filters` holds every filtered table's entry in full
#'   (`NA` for an unfiltered table or column).
#' @keywords internal
#' @noRd
settings_full <- function(tables, records) {
  by_type <- function(type, f) {
    of_type <- purrr::keep(tables, \(table) table$type == type)
    values <- purrr::map(of_type, \(table) f(table, records[[table$id]]))
    rlang::set_names(values, purrr::map_chr(of_type, "key")) |>
      purrr::compact()
  }
  versions <- purrr::map(settings_version_types, \(type) {
    pinned <- by_type(type, \(table, record) {
      version <- config_resolve_version(table, record$version)
      if (is.na(version)) NULL else version
    })
    if (length(pinned) > 0) unlist(pinned)
  })
  col_filters <- purrr::map(settings_version_types, \(type) {
    entries <- by_type(type, \(table, record) {
      entry <- config_entry(table, record)
      if (is_col_filters_off(entry) || length(entry) > 0) entry
    })
    if (length(entries) > 0) entries
  }) |>
    rlang::set_names(unname(settings_version_types)) |>
    purrr::compact()
  purrr::compact(c(
    versions,
    list(col_filters = if (length(col_filters) > 0) col_filters)
  ))
}

#' The version a settings list selects for each table
#'
#' The one place that works out, for a settings list and a database's tables,
#' which version each table is given and whether the table registers it.
#' Callers differ only in what they then do with a version that is not
#' registered, which `unknown_version` says.
#'
#' @param unknown_version What the caller does with a version a table does
#'   not register: `"error"` if it is set as written, so a query of that table
#'   errors (as `use_codeminer_settings()` does), or `"latest"` if the table
#'   is put on its latest version instead (as loading a file into
#'   `codeminer_config_app()` does).
#' @return A list named as `tables`, each from `table_version_choice()`.
#' @keywords internal
#' @noRd
settings_table_versions <- function(settings, tables, unknown_version) {
  purrr::map(tables, \(table) {
    named <- version_for_key(
      settings[[settings_version_field(table$type)]],
      table$type,
      table$key
    )
    table_version_choice(table, named, unknown_version)
  })
}

#' A version named for a table, whether it is registered, and what is used
#'
#' @param named The version named for the table, or `"latest"`.
#' @param unknown_version As for `settings_table_versions()`.
#' @return A list with `named`, `registered` (`"latest"` always is) and
#'   `version`: `named`, unless it is not registered and `unknown_version` is
#'   `"latest"`, when it is `"latest"`.
#' @keywords internal
#' @noRd
table_version_choice <- function(table, named, unknown_version) {
  unknown_version <- rlang::arg_match(unknown_version, c("error", "latest"))
  registered <- is_registered_version(table, named)
  list(
    named = named,
    registered = registered,
    version = if (registered || unknown_version == "error") named else "latest"
  )
}

#' Is a version `"latest"` or one the table registers?
#' @keywords internal
#' @noRd
is_registered_version <- function(table, version) {
  version %in% c("latest", table$versions)
}

#' The table a settings entry refers to, or `NULL`
#'
#' A mapping key names the table registered in its direction, or failing
#' that the one registered the other way round.
#' @keywords internal
#' @noRd
settings_find_table <- function(tables, type, key) {
  keys <- key
  if (identical(type, "mapping")) {
    keys <- c(normalize_mapping_key(key), reverse_mapping_key(key))
  }
  purrr::map(keys, \(k) {
    purrr::detect(tables, \(table) {
      table$type == type && identical(table$key, k)
    })
  }) |>
    purrr::compact() |>
    purrr::pluck(1)
}

#' Each table's record for a settings list
#'
#' @param unknown_version As for `settings_table_versions()`. With `"error"`
#'   a table keeps a version it does not register, and its record has no
#'   filters, because that version has no filter specification.
#' @param unknown_value As for `settings_col_filters()`.
#' @keywords internal
#' @noRd
config_settings_records <- function(
  tables,
  settings,
  unknown_version,
  unknown_value = c("keep", "drop")
) {
  config_records_for(
    tables,
    settings_table_versions(settings, tables, unknown_version),
    settings_col_filters(settings, tables, unknown_value)
  )
}

#' The filter values a settings list names that its tables do not register
#'
#' The one place that works out which filter values are not registered.
#' Each value is checked against the specification of the version the
#' settings select for its table: the latest, for a table whose version is
#' not registered. Callers differ only in what they then do with such a
#' value, which `unknown_value` says (see `settings_col_filters()`).
#'
#' A column the version registers no filter for is not examined, because a
#' table can be filtered on any of its columns, and nor is an entry for a
#' table the database does not have.
#'
#' @return A list with an element for each column naming such a value:
#'   `type`, `key` (as the settings write it), `table` (the table's own
#'   key), `column`, `values` (those not registered), `version` (the version
#'   checked against) and `emptied` (whether the column names no other
#'   value).
#' @keywords internal
#' @noRd
settings_unregistered_values <- function(settings, tables) {
  col_filters <- settings$col_filters
  if (!is.list(col_filters)) {
    return(list())
  }
  spec_versions <- settings_table_versions(settings, tables, "latest")
  purrr::imap(col_filters, \(layer, type) {
    purrr::imap(layer, \(entry, key) {
      table <- settings_find_table(tables, type, key)
      if (is.null(table) || is_col_filters_off(entry)) {
        return(list())
      }
      version <- spec_versions[[table$id]]$version
      spec <- config_table_spec(table, version)
      purrr::imap(entry, \(values, col) {
        if (is_col_filters_off(values) || is.null(spec[[col]])) {
          return(NULL)
        }
        unknown <- setdiff(values, spec[[col]]$values)
        if (length(unknown) == 0) {
          return(NULL)
        }
        list(
          type = type,
          key = key,
          table = table$key,
          column = col,
          values = unknown,
          version = config_resolve_version(table, version),
          emptied = all(values %in% unknown)
        )
      }) |>
        purrr::compact() |>
        unname()
    }) |>
      unname() |>
      purrr::list_flatten()
  }) |>
    unname() |>
    purrr::list_flatten()
}

#' The filter columns a settings list names that its tables register no
#' filter for
#'
#' A table can be filtered on any of its columns, so such a column is not a
#' mismatch for `use_codeminer_settings()`. `codeminer_config_app()` draws
#' only the columns a version registers a filter for, so loading a file into
#' it leaves such a column out, and the table is then not filtered on it.
#'
#' Columns are checked against the same version as
#' `settings_unregistered_values()` checks values.
#'
#' @return A list with an element for each such column: `type`, `key` (as
#'   the settings write it), `table` (the table's own key), `column` and
#'   `version` (the version checked against).
#' @keywords internal
#' @noRd
settings_unregistered_columns <- function(settings, tables) {
  col_filters <- settings$col_filters
  if (!is.list(col_filters)) {
    return(list())
  }
  spec_versions <- settings_table_versions(settings, tables, "latest")
  purrr::imap(col_filters, \(layer, type) {
    purrr::imap(layer, \(entry, key) {
      table <- settings_find_table(tables, type, key)
      if (is.null(table) || is_col_filters_off(entry)) {
        return(list())
      }
      version <- spec_versions[[table$id]]$version
      spec <- config_table_spec(table, version)
      purrr::map(setdiff(names(entry), names(spec)), \(col) {
        list(
          type = type,
          key = key,
          table = table$key,
          column = col,
          version = config_resolve_version(table, version)
        )
      })
    }) |>
      unname() |>
      purrr::list_flatten()
  }) |>
    unname() |>
    purrr::list_flatten()
}

#' A column's filter values in the order its table registers them
#'
#' The order of a selection changes no result, but it would otherwise depend
#' on how the selection was typed, and in the app on whether its tick boxes
#' had been drawn. Values that are not registered follow, as given.
#' @keywords internal
#' @noRd
order_filter_values <- function(values, registered) {
  c(intersect(registered, values), setdiff(values, registered))
}

#' A settings list's column filters with each column's values in registered
#' order
#'
#' @return `settings$col_filters`, reordered as `order_filter_values()` does.
#'   An entry for a table the database does not have is left as it is.
#' @keywords internal
#' @noRd
settings_ordered_col_filters <- function(settings, tables) {
  col_filters <- settings$col_filters
  if (!is.list(col_filters)) {
    return(col_filters)
  }
  spec_versions <- settings_table_versions(settings, tables, "latest")
  purrr::imap(col_filters, \(layer, type) {
    purrr::imap(layer, \(entry, key) {
      table <- settings_find_table(tables, type, key)
      if (is.null(table) || is_col_filters_off(entry)) {
        return(entry)
      }
      spec <- config_table_spec(table, spec_versions[[table$id]]$version)
      purrr::imap(entry, \(values, col) {
        if (is_col_filters_off(values) || is.null(spec[[col]])) {
          return(values)
        }
        order_filter_values(values, spec[[col]]$values)
      })
    })
  })
}

#' A settings list's column filters, as a caller uses them
#'
#' @param unknown_value What the caller does with a filter value a table
#'   does not register: `"keep"` if it is set as written, so it matches no
#'   rows (as `use_codeminer_settings()` does), or `"drop"` if it is left
#'   out (as loading a file into `codeminer_config_app()` does, because the
#'   app can only show registered values). Dropping changes no result. A
#'   column naming only such values keeps an empty selection, which also
#'   matches no rows: it is not put back on its defaults or left unfiltered,
#'   either of which would return rows the settings did not ask for.
#' @return `settings$col_filters`, without the values that are not
#'   registered if they are dropped.
#' @keywords internal
#' @noRd
settings_col_filters <- function(
  settings,
  tables,
  unknown_value = c("keep", "drop")
) {
  unknown_value <- rlang::arg_match(unknown_value)
  col_filters <- settings$col_filters
  if (unknown_value == "keep") {
    return(col_filters)
  }
  settings_unregistered_values(settings, tables) |>
    purrr::reduce(
      \(filters, found) {
        purrr::modify_in(
          filters,
          list(found$type, found$key, found$column),
          \(values) setdiff(values, found$values)
        )
      },
      .init = col_filters
    )
}

# --- Tables, provenance and the database ----------------------------------------

#' The tables, source label and database description to work against
#'
#' @param required Whether a database is needed. If not, and none can be
#'   connected, `tables` is `NULL` and the database checks are skipped.
#' @return A list with `tables`, `local`, `source` and `database`.
#' @keywords internal
#' @noRd
settings_context <- function(metadata, source, database, required) {
  if (!is.null(metadata)) {
    tables <- config_app_tables(
      check_config_app_metadata(metadata),
      local = FALSE
    )
    return(list(
      tables = tables,
      local = FALSE,
      source = source,
      database = database
    ))
  }
  connected <- if (required) {
    get_db_con()
    TRUE
  } else {
    tryCatch(
      {
        get_db_con()
        TRUE
      },
      error = function(e) FALSE
    )
  }
  if (!connected) {
    codeminer_inform(c(
      "i" = "No database is connected, so the settings were not checked against one."
    ))
    return(list(
      tables = NULL,
      local = TRUE,
      source = source,
      database = database
    ))
  }
  if (is.null(source) && !is.null(.codeminer_env$db_path)) {
    source <- basename(.codeminer_env$db_path)
  }
  list(
    tables = config_app_tables(.codeminer_env$metadata, local = TRUE),
    local = TRUE,
    source = source,
    database = database %||% get_database_description(.codeminer_env$con)
  )
}

#' The provenance block of a new file
#' @keywords internal
#' @noRd
settings_provenance <- function(source = NULL, database = NULL) {
  purrr::compact(list(
    written_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    codeminer_version = as.character(utils::packageVersion("codeminer")),
    source = source,
    database = if (length(database) > 0) database
  ))
}

# --- Applying ------------------------------------------------------------------------

#' Set the four options from a settings list, clearing those it leaves out
#' @return The previous values of the options.
#' @keywords internal
#' @noRd
settings_set_options <- function(settings) {
  values <- purrr::map(names(settings_option_names), \(field) {
    settings[[field]]
  }) |>
    rlang::set_names(unname(settings_option_names))
  # options() drops a name whose value is NULL, which clears that option
  do.call(options, values)
}

#' Validate the newly set options once, so queries do not warn again
#'
#' The settings were already checked against the tables, so the warnings the
#' option readers would give are muffled. Their validation is cached by
#' value, and a query reading the same options does not repeat it.
#' @keywords internal
#' @noRd
settings_warm_option_caches <- function() {
  withCallingHandlers(
    {
      purrr::walk(unname(settings_version_types), option_versions)
      option_col_filters()
    },
    codeminer_version_option_unmatched = function(w) {
      invokeRestart("muffleWarning")
    },
    codeminer_col_filters_unmatched = function(w) {
      invokeRestart("muffleWarning")
    }
  )
  invisible()
}

#' Warn about settings in a file that do not match the registered tables
#'
#' Checks each code type or mapping key, each version, and each filter value
#' against the specification of the version the settings select for that
#' table. A column a version registers no filter for is reported only if the
#' caller leaves it out, because a table can be filtered on any of its
#' columns.
#'
#' Each line of the warning says what does not match and what was done about
#' it, which the two arguments decide.
#'
#' @param unknown_version What the caller does with a version a table does
#'   not register: `"error"` if the version is set as written, so a query of
#'   that table errors, or `"latest"` if the table is put on its latest
#'   version instead, as `config_settings_records()` does.
#' @param unknown_value What the caller does with a filter value a table
#'   does not register: `"keep"` or `"drop"`, as for `settings_col_filters()`.
#'   With `"drop"` the caller is the app, which also leaves out a column it
#'   cannot show.
#' @return The mismatches, one string each and without what was done about
#'   them, invisibly.
#' @keywords internal
#' @noRd
settings_check_tables <- function(
  settings,
  tables,
  warn = TRUE,
  unknown_version = c("error", "latest"),
  unknown_value = c("keep", "drop")
) {
  unknown_version <- rlang::arg_match(unknown_version)
  unknown_value <- rlang::arg_match(unknown_value)
  find_table <- function(type, key) settings_find_table(tables, type, key)
  unregistered_values <- settings_unregistered_values(settings, tables)
  if (unknown_version == "error") {
    # A table kept on a version it does not register has no specification to
    # check values against, and its version is reported above
    choices <- settings_table_versions(settings, tables, "error")
    unregistered_values <- purrr::keep(unregistered_values, \(found) {
      choices[[find_table(found$type, found$key)$id]]$registered
    })
  }
  label <- function(key, type) paste0(key, " (", type, ")")
  quoted <- function(x) paste0("\"", x, "\"", collapse = ", ")
  finding <- function(problem, outcome) {
    list(problem = problem, outcome = outcome)
  }
  no_table <- function(type, key) {
    finding(
      paste0("The database has no ", type, " table called \"", key, "\"."),
      "Its settings are ignored."
    )
  }

  version_findings <- purrr::imap(settings_version_types, \(type, field) {
    purrr::imap(as.list(settings[[field]]), \(version, key) {
      table <- find_table(type, key)
      if (is.null(table)) {
        return(no_table(type, key))
      }
      if (is_registered_version(table, version)) {
        return(NULL)
      }
      finding(
        paste0(
          label(key, type),
          ": the database has no version \"",
          version,
          "\" (it has ",
          quoted(table$versions),
          ")."
        ),
        switch(
          unknown_version,
          error = "It is set as written, so queries of this table will error.",
          latest = "The latest version is used instead."
        )
      )
    })
  })

  col_filters <- if (is.list(settings$col_filters)) settings$col_filters
  filter_findings <- purrr::imap(col_filters, \(layer, type) {
    purrr::imap(layer, \(entry, key) {
      if (is.null(find_table(type, key))) {
        return(list(no_table(type, key)))
      }
      unregistered_values |>
        purrr::keep(\(found) found$type == type && found$key == key) |>
        purrr::map(\(found) {
          finding(
            paste0(
              label(key, type),
              ", column ",
              found$column,
              ": the database has no value",
              if (length(found$values) == 1) " " else "s ",
              quoted(found$values),
              " in version \"",
              found$version,
              "\"."
            ),
            if (found$emptied) {
              "No other value was given, so this filter returns no rows."
            } else if (unknown_value == "drop") {
              "It was left out, which changes no results."
            } else {
              "It matches no rows."
            }
          )
        })
    }) |>
      purrr::list_flatten()
  })

  column_findings <- if (unknown_value == "drop") {
    settings_unregistered_columns(settings, tables) |>
      purrr::map(\(found) {
        finding(
          paste0(
            label(found$key, found$type),
            ": the file filters on column ",
            found$column,
            ", which the app cannot show."
          ),
          "That filter was left out, so results may differ from the file's."
        )
      })
  }

  findings <- c(
    purrr::list_flatten(unname(version_findings)),
    purrr::list_flatten(unname(filter_findings)),
    column_findings
  ) |>
    purrr::compact() |>
    unname()
  # A table named for both a version and a filter is reported once
  findings <- findings[!duplicated(purrr::map_chr(findings, "problem"))]
  problems <- purrr::map_chr(findings, "problem")

  if (warn && length(findings) > 0) {
    bullets <- purrr::map_chr(findings, \(found) {
      paste(found$problem, found$outcome)
    })
    codeminer_warn(
      c(
        "!" = paste0(
          "This settings file does not fully match the database",
          if (unknown_value == "drop") {
            ", so what the app loaded differs from it:"
          } else {
            ":"
          }
        ),
        rlang::set_names(cli_literal(bullets), rep("x", length(bullets)))
      ),
      class = "codeminer_settings_unmatched"
    )
  }
  invisible(problems)
}

#' The tables whose version in a settings list they do not register
#'
#' @param choices Each table's version, from `settings_table_versions()`.
#' @return The tables, as in `tables`.
#' @keywords internal
#' @noRd
settings_unregistered_tables <- function(tables, choices) {
  purrr::discard(tables, \(table) choices[[table$id]]$registered)
}

#' The names of the tables whose version in a settings list is not registered
#'
#' These are the tables `config_settings_records()` puts on `"latest"` when
#' asked to.
#' @return Each table as `"key (type)"`.
#' @keywords internal
#' @noRd
settings_unregistered_versions <- function(settings, tables) {
  choices <- settings_table_versions(settings, tables, "latest")
  settings_unregistered_tables(tables, choices) |>
    purrr::map_chr(\(table) paste0(table$key, " (", table$type, ")")) |>
    unname()
}

#' Columns the database now filters by default that a file's entries leave out
#'
#' A table's entry replaces its default filters as a whole, so a column it
#' leaves out is not filtered. The file's `full` settings name every column
#' a table could be filtered on when the file was written, so a column missing
#' from it is new to the database since, not one the file chose to leave
#' unfiltered. Only columns whose defaults leave some value out are reported.
#'
#' @param settings The settings being applied.
#' @param full The file's `full` settings.
#' @return A bullet per new column.
#' @keywords internal
#' @noRd
settings_new_columns <- function(settings, full, tables) {
  col_filters <- settings$col_filters
  if (!is.list(col_filters)) {
    return(character())
  }
  # As in `settings_check_tables()`, the latest version's specification
  # stands in for that of a version that is not registered
  spec_versions <- settings_table_versions(settings, tables, "latest")
  purrr::imap(col_filters, \(layer, type) {
    field <- settings_version_field(type)
    purrr::imap(layer, \(entry, key) {
      if (is_col_filters_off(entry)) {
        return(character())
      }
      keys <- key
      if (identical(type, "mapping")) {
        keys <- c(normalize_mapping_key(key), reverse_mapping_key(key))
      }
      table <- settings_find_table(tables, type, key)
      written_keys <- intersect(keys, names(full[[field]]))
      if (is.null(table) || length(written_keys) == 0) {
        # A table the file did not know about at all
        return(character())
      }
      written <- if (is.list(full$col_filters)) {
        full$col_filters[[type]]
      }
      written_entry <- written[intersect(keys, names(written))]
      if (
        length(written_entry) == 0 || is_col_filters_off(written_entry[[1]])
      ) {
        # The file did not record this table's columns
        return(character())
      }
      known <- union(names(entry), unlist(purrr::map(written_entry, names)))
      version <- spec_versions[[table$id]]$version
      spec <- config_table_spec(table, version)
      restrictive <- purrr::keep(spec, \(col_spec) {
        length(setdiff(col_spec$values, col_spec$defaults)) > 0
      })
      new <- setdiff(names(restrictive), known)
      purrr::map_chr(new, \(col) {
        paste0(
          "\"",
          table$key,
          "\" (",
          type,
          "): ",
          col,
          ", filtered by default to ",
          paste0("\"", restrictive[[col]]$defaults, "\"", collapse = ", ")
        )
      })
    }) |>
      purrr::list_c(ptype = character())
  }) |>
    purrr::list_c(ptype = character())
}

#' Warn that columns new to the database will not be filtered
#' @keywords internal
#' @noRd
settings_warn_new_columns <- function(new_columns) {
  if (length(new_columns) > 0) {
    codeminer_warn(
      c(
        "!" = paste(
          "The database now filters columns this file does not mention, so",
          "they will not be filtered:"
        ),
        rlang::set_names(
          cli_literal(new_columns),
          rep("*", length(new_columns))
        ),
        "i" = paste(
          "A table's entry replaces its default filters as a whole. To",
          "filter these columns, add them to the file."
        )
      ),
      class = "codeminer_settings_new_filters"
    )
  }
  invisible()
}

#' Refuse settings that do not match the database, for `strict = TRUE`
#' @keywords internal
#' @noRd
settings_abort_strict <- function(mismatches, new_columns) {
  if (length(mismatches) + length(new_columns) == 0) {
    return(invisible())
  }
  if (length(new_columns) > 0) {
    new_columns <- paste0(
      new_columns,
      ": new since the file was written, and would not be filtered."
    )
  }
  bullets <- c(mismatches, new_columns)
  bullets <- rlang::set_names(cli_literal(bullets), rep("x", length(bullets)))
  codeminer_abort(
    c(
      "This settings file does not match the database, so it was not applied:",
      bullets,
      "i" = "Use {.code strict = FALSE} to apply it with a warning."
    ),
    class = "codeminer_settings_unmatched",
    call = NULL
  )
}

#' Report tables that now resolve differently from the file's record
#'
#' "Now" is what `use_codeminer_settings()` set, so a version the database
#' does not register counts as itself, not as the latest version. Such a
#' table is reported only if the file's record names another version, and
#' in the words of the warning `settings_check_tables()` gives. Its filters
#' are not compared, because a query of it errors.
#' @keywords internal
#' @noRd
settings_report_drift <- function(full, settings, tables) {
  now <- settings_full(
    tables,
    config_settings_records(tables, settings, unknown_version = "error")
  )
  unregistered <- settings_unregistered_tables(
    tables,
    settings_table_versions(settings, tables, "error")
  )
  is_unregistered <- function(type, key) {
    purrr::some(unregistered, \(table) table$type == type && table$key == key)
  }
  changes <- purrr::imap(settings_version_types, \(type, field) {
    then <- full[[field]]
    purrr::imap_chr(then, \(version, key) {
      current <- named_value(now[[field]], key)
      if (is.null(current) || identical(current, version)) {
        return(NA_character_)
      }
      paste0(
        key,
        " (",
        type,
        "): version \"",
        version,
        "\" then, \"",
        current,
        "\" now",
        if (is_unregistered(type, key)) {
          ", which is not registered, so it errors at the query"
        },
        "."
      )
    }) |>
      purrr::discard(is.na)
  }) |>
    purrr::list_c(ptype = character())

  # Filters, for tables on the same version both times
  filter_changes <- purrr::imap(settings_version_types, \(type, field) {
    then <- full$col_filters[[type]]
    current <- now$col_filters[[type]]
    keys <- union(names(then), names(current))
    purrr::map_chr(keys, \(key) {
      same_version <- identical(
        named_value(full[[field]], key),
        named_value(now[[field]], key)
      )
      if (!same_version || is_unregistered(type, key)) {
        return(NA_character_)
      }
      if (
        same_filter_entry(then[[key]] %||% list(), current[[key]] %||% list())
      ) {
        return(NA_character_)
      }
      paste0(key, " (", type, "): the filters differ.")
    }) |>
      purrr::discard(is.na)
  }) |>
    purrr::list_c(ptype = character())

  bullets <- c(changes, filter_changes)
  if (length(bullets) > 0) {
    # `full` is no way back to a version the database does not register
    lost <- settings_unregistered_versions(full, tables)
    advice <- if (length(lost) == 0) {
      "Use {.code apply = \"full\"} to apply the settings exactly as they were."
    } else {
      c(
        paste0(
          "The file was written with a version this database does not ",
          "register for: ",
          cli_literal(paste(lost, collapse = ", ")),
          "."
        ),
        "{.code apply = \"full\"} would set that version, which errors at the query."
      )
    }
    # A warning, not a message: in a script, results that differ from the
    # file's should not pass unnoticed
    codeminer_warn(
      c(
        "!" = "Some tables are not as they were when this settings file was written:",
        rlang::set_names(cli_literal(bullets), rep("*", length(bullets))),
        rlang::set_names(advice, rep("i", length(advice)))
      ),
      class = "codeminer_settings_drift"
    )
  }
  invisible(bullets)
}

#' The element of a named vector or list called `name`, or `NULL`
#' @keywords internal
#' @noRd
named_value <- function(x, name) {
  if (name %in% names(x)) x[[name]] else NULL
}

#' Say when a file was written against another build of the database
#' @keywords internal
#' @noRd
settings_report_database <- function(then, now) {
  then_built <- then$built_at
  now_built <- now$built_at
  if (is.null(then_built) || is.null(now_built)) {
    return(invisible())
  }
  if (!identical(then_built, now_built)) {
    codeminer_inform(c(
      "i" = paste0(
        "The file was written against a database built at ",
        "{.val {then_built}}; the database in use was built at ",
        "{.val {now_built}}."
      )
    ))
  }
  invisible()
}

# --- Writing JSON ----------------------------------------------------------------------

#' A settings file's text
#'
#' Keys within each map are sorted, so an unchanged file diffs cleanly.
#' Filter values are always written as arrays of strings, and `NA` as `null`.
#' @keywords internal
#' @noRd
settings_json <- function(
  settings,
  full = NULL,
  description = NULL,
  provenance = NULL
) {
  doc <- purrr::discard(
    list(
      format = settings_format_name,
      format_version = settings_format_version,
      description = description,
      changes = settings_to_json_list(settings),
      full = if (!is.null(full)) settings_to_json_list(full),
      provenance = if (!is.null(provenance)) sort_json_keys(provenance)
    ),
    is.null
  )
  json <- jsonlite::toJSON(
    doc,
    auto_unbox = TRUE,
    na = "null",
    null = "null",
    pretty = TRUE,
    digits = NA
  )
  paste0(as.character(json), "\n")
}

#' A settings list in the shape jsonlite writes as the file format
#' @keywords internal
#' @noRd
settings_to_json_list <- function(settings) {
  out <- purrr::map(settings[names(settings_version_types)], \(value) {
    if (is.null(value)) {
      return(NULL)
    }
    as.list(value)
  })
  col_filters <- settings$col_filters
  if (!is.null(col_filters)) {
    out$col_filters <- if (is_col_filters_off(col_filters)) {
      NA
    } else {
      purrr::map(col_filters, \(layer) {
        purrr::map(layer, \(entry) {
          if (is_col_filters_off(entry)) {
            return(NA)
          }
          purrr::map(entry, \(values) {
            if (is_col_filters_off(values)) NA else I(as.character(values))
          })
        })
      })
    }
  }
  out <- purrr::compact(out)
  if (length(out) == 0) json_object() else sort_json_keys(out)
}

#' An empty list that jsonlite writes as `{}`
#' @keywords internal
#' @noRd
json_object <- function() {
  rlang::set_names(list(), character())
}

#' Sort a list's names at every depth, writing an empty one as `{}`
#'
#' Nested lists are JSON objects, so their keys are sorted too. Vectors,
#' including the `I()` arrays of filter values, are left as they are.
#' @keywords internal
#' @noRd
sort_json_keys <- function(x) {
  if (length(x) == 0) {
    return(json_object())
  }
  x <- purrr::map(x, \(value) {
    if (is.list(value) && !inherits(value, "AsIs")) {
      sort_json_keys(value)
    } else {
      value
    }
  })
  x[order(names(x), method = "radix")]
}

write_settings_text <- function(text, path) {
  con <- file(path, open = "wb")
  on.exit(close(con))
  writeBin(charToRaw(enc2utf8(text)), con)
  invisible(path)
}

# --- Reading JSON ----------------------------------------------------------------------

#' Read and check a settings file
#'
#' @param name What to call the file in an error. A file uploaded to the app
#'   is read from a temporary copy, whose path would mean nothing to the
#'   user, so the app gives the name of the file they chose.
#' @return As `read_codeminer_settings()`.
#' @keywords internal
#' @noRd
read_settings_file <- function(path, name = path) {
  if (!file.exists(path)) {
    codeminer_abort(
      "{.file {name}} does not exist.",
      class = "codeminer_settings_invalid"
    )
  }
  settings <- parse_settings_json(read_settings_text(path, name), name)
  settings$path <- path
  settings
}

#' A file's text as UTF-8, without a byte-order mark
#' @keywords internal
#' @noRd
read_settings_text <- function(path, name = path) {
  bytes <- readBin(path, "raw", n = file.size(path))
  if (
    length(bytes) >= 3 && identical(bytes[1:3], as.raw(c(0xef, 0xbb, 0xbf)))
  ) {
    bytes <- bytes[-(1:3)]
  }
  if (any(bytes == as.raw(0))) {
    # A binary file; `rawToChar()` would refuse it less clearly
    codeminer_abort(
      "{.file {name}} is not a text file.",
      class = "codeminer_settings_invalid"
    )
  }
  text <- rawToChar(bytes)
  Encoding(text) <- "UTF-8"
  if (!validUTF8(text)) {
    codeminer_abort(
      "{.file {name}} is not valid UTF-8.",
      class = "codeminer_settings_invalid"
    )
  }
  text
}

#' Parse and check a settings file's text
#' @keywords internal
#' @noRd
parse_settings_json <- function(text, path = "<text>") {
  header <- cli_literal(cli::format_inline(
    "{.file {path}} is not a valid codeminer settings file."
  ))
  # Messages are interpolated where `abort()` is called, so they can name
  # the field being read
  abort <- function(..., .envir = parent.frame()) {
    codeminer_abort(
      c(header, ...),
      class = "codeminer_settings_invalid",
      call = NULL,
      .envir = .envir
    )
  }
  if (!nzchar(trimws(text))) {
    abort("x" = "It is empty.")
  }
  doc <- tryCatch(
    jsonlite::parse_json(text, simplifyVector = FALSE),
    error = function(e) {
      # The parser's message goes on to quote the text and point into it,
      # which does not survive being reflowed: its first line says enough
      detail <- stringr::str_split_1(conditionMessage(e), "\n")[[1]] |>
        stringr::str_squish() |>
        stringr::str_remove("\\.$")
      abort(
        "x" = "It is not valid JSON.",
        "i" = paste0("The JSON parser reported: ", cli_literal(detail), ".")
      )
    }
  )
  if (!is_json_object(doc)) {
    abort("x" = "It must be a JSON object.")
  }
  if (!identical(doc$format, settings_format_name)) {
    abort("x" = "Its {.field format} must be {.val {settings_format_name}}.")
  }
  version <- doc$format_version
  if (
    !is.numeric(version) || length(version) != 1 || version != round(version)
  ) {
    abort("x" = "Its {.field format_version} must be a whole number.")
  }
  if (version > settings_format_version) {
    codeminer_abort(
      c(
        "{.file {path}} uses settings format version {version}.",
        "i" = paste0(
          "This codeminer reads version {settings_format_version}. ",
          "Update codeminer to read it."
        )
      ),
      class = "codeminer_settings_too_new",
      call = NULL
    )
  }
  if (version < 1) {
    abort("x" = "Its {.field format_version} must be at least 1.")
  }
  known <- c(
    "format",
    "format_version",
    "description",
    "changes",
    "full",
    "provenance"
  )
  warn_unknown_fields(setdiff(names(doc), known), "the file")
  if (!"changes" %in% names(doc)) {
    abort("x" = "It has no {.field changes}.")
  }
  description <- doc$description
  if (!is.null(description) && !rlang::is_string(description)) {
    abort("x" = "Its {.field description} must be a string.")
  }
  provenance <- doc$provenance
  if (!is.null(provenance) && !is_json_object(provenance)) {
    abort("x" = "Its {.field provenance} must be an object.")
  }
  layers <- unwrap_purrr_errors(list(
    changes = settings_from_json_list(doc$changes, "changes", abort),
    full = if (!is.null(doc$full)) {
      settings_from_json_list(doc$full, "full", abort)
    }
  ))
  structure(
    list(
      changes = layers$changes,
      full = layers$full,
      description = description,
      provenance = provenance
    ),
    class = "codeminer_settings"
  )
}

#' Evaluate code, re-raising an error from inside a purrr map as it was
#'
#' purrr adds the index of the failing element, which the settings messages
#' already name in full.
#' @keywords internal
#' @noRd
unwrap_purrr_errors <- function(expr) {
  tryCatch(expr, purrr_error_indexed = function(e) {
    while (inherits(e, "purrr_error_indexed") && !is.null(e$parent)) {
      e <- e$parent
    }
    rlang::cnd_signal(e)
  })
}

#' Is a parsed JSON value an object (a named list, possibly empty)?
#' @keywords internal
#' @noRd
is_json_object <- function(x) {
  is.list(x) && (length(x) == 0 || rlang::is_named(x)) && !is.null(names(x))
}

warn_unknown_fields <- function(fields, where) {
  if (length(fields) > 0) {
    codeminer_warn(
      paste0(
        "Ignoring {cli::qty(fields)}unknown field{?s} in ",
        cli_literal(where),
        ": {.field {fields}}."
      ),
      class = "codeminer_settings_unknown_field"
    )
  }
}

#' A settings list from one of a file's two sets (`changes` or `full`)
#'
#' JSON `null` becomes `NA` explicitly: assigning `NULL` to a list element
#' would delete it, turning "don't filter" into "use the defaults".
#' @keywords internal
#' @noRd
settings_from_json_list <- function(x, where, abort) {
  if (!is_json_object(x)) {
    abort("x" = "{.field {where}} must be an object.")
  }
  warn_unknown_fields(
    setdiff(names(x), names(settings_option_names)),
    paste0("`", where, "`")
  )
  out <- list()
  for (field in names(settings_version_types)) {
    if (!field %in% names(x)) {
      next
    }
    out[[field]] <- version_from_json(
      x[[field]],
      settings_version_types[[field]],
      paste0(where, "$", field),
      abort
    )
  }
  if ("col_filters" %in% names(x)) {
    out["col_filters"] <- list(col_filters_from_json(
      x$col_filters,
      paste0(where, "$col_filters"),
      abort,
      keep_na_columns = identical(where, "full")
    ))
  }
  out
}

#' One version field of a settings file, as the option value it sets
#'
#' @return A named character vector, or `NULL` for the string `"latest"`,
#'   which means the same as leaving the field out.
#' @keywords internal
#' @noRd
version_from_json <- function(value, type, where, abort) {
  if (rlang::is_string(value) && identical(trimws(value), "latest")) {
    return(NULL)
  }
  if (rlang::is_string(value)) {
    key <- if (identical(type, "mapping")) "Read v3 > ICD-10" else "ICD-10"
    # nolint next: object_usage_linter.
    example <- paste0("{\"", key, "\": \"", value, "\"}")
    # Rendered here, because the example's braces are not cli markup
    abort(
      "x" = cli_literal(cli::format_inline(
        "{.field {where}} is the version {.val {value}} without the table ",
        "it applies to."
      )),
      "i" = cli_literal(cli::format_inline(
        "A version must name its table, in an object keyed by code type",
        if (identical(type, "mapping")) " ({.val from > to})" else "",
        ". For example, {.code {example}}."
      )),
      "i" = "Only {.val latest} can be given on its own."
    )
  }
  if (
    is_json_object(value) &&
      length(value) > 0 &&
      all(purrr::map_lgl(value, rlang::is_string))
  ) {
    version <- unlist(value)
  } else {
    abort(
      "x" = paste0(
        "{.field {where}} must be an object of version strings keyed by ",
        "table, or {.val latest}. Leave it out for the latest versions."
      )
    )
  }
  validate_version_option(
    version,
    type,
    call = NULL,
    name = where,
    noun = "entry"
  )
}

col_filters_from_json <- function(
  value,
  where,
  abort,
  keep_na_columns = FALSE
) {
  if (is.null(value)) {
    return(NA)
  }
  if (!is_json_object(value)) {
    abort("x" = "{.field {where}} must be an object or {.code null}.")
  }
  types <- c("lookup", "relationship", "mapping")
  unknown <- setdiff(names(value), types)
  if (length(unknown) > 0) {
    abort(
      "x" = "{.field {where}} has unknown table type{?s} {.val {unknown}}.",
      "i" = "Use {.val {types}}."
    )
  }
  layers <- purrr::imap(value, \(layer, type) {
    layer_where <- paste0(where, "$", type)
    if (!is_json_object(layer)) {
      abort("x" = "{.field {layer_where}} must be an object.")
    }
    purrr::imap(layer, \(entry, key) {
      entry_where <- paste0(layer_where, "$", key)
      if (is.null(entry)) {
        return(NA)
      }
      if (!is_json_object(entry)) {
        abort("x" = "{.field {entry_where}} must be an object or {.code null}.")
      }
      purrr::imap(entry, \(values, col) {
        filter_values_from_json(values, paste0(entry_where, "$", col), abort)
      })
    })
  })
  validate_col_filters_value(
    layers,
    call = NULL,
    check = FALSE,
    keep_na_columns = keep_na_columns
  )
}

#' One column's values: `null` is `NA`, and values must be strings
#' @keywords internal
#' @noRd
filter_values_from_json <- function(values, where, abort) {
  if (is.null(values)) {
    return(NA)
  }
  if (!is.list(values)) {
    values <- list(values)
  } else if (!is.null(names(values))) {
    abort("x" = "{.field {where}} must be an array of strings or {.code null}.")
  }
  if (length(values) == 0) {
    return(character())
  }
  if (!all(purrr::map_lgl(values, \(v) length(v) == 1 && !is.list(v)))) {
    abort("x" = "{.field {where}} must be an array of strings or {.code null}.")
  }
  numbers <- purrr::map_lgl(values, is.numeric)
  if (any(numbers)) {
    nums <- unlist(values[numbers])
    if (!all(nums == round(nums)) || any(abs(nums) >= 2^53)) {
      abort(
        "x" = "{.field {where}} holds a number; codes and identifiers must be strings.",
        "i" = paste(
          "Large identifiers, such as SNOMED CT ones, lose digits as JSON",
          "numbers. Quote them."
        )
      )
    }
    codeminer_warn(
      c(
        "{.field {where}} holds {cli::qty(sum(numbers))}number{?s}; read as {?a string/strings}.",
        "i" = "Quote values in settings files."
      ),
      class = "codeminer_settings_number"
    )
    values[numbers] <- purrr::map(values[numbers], \(v) {
      format(v, scientific = FALSE, trim = TRUE)
    })
  }
  if (!all(purrr::map_lgl(values, is.character))) {
    abort("x" = "{.field {where}} must be an array of strings or {.code null}.")
  }
  unlist(values)
}

#' Text shown as is in a condition message
#'
#' [codeminer_abort()] and its siblings interpolate a message twice, so braces
#' in text from outside (keys, versions, parser errors) are escaped twice.
#' @keywords internal
#' @noRd
cli_literal <- function(x) {
  escape_cli(escape_cli(x))
}

#' Check a path argument
#' @keywords internal
#' @noRd
check_settings_path <- function(path, call = rlang::caller_env()) {
  if (!rlang::is_string(path) || !nzchar(path)) {
    codeminer_abort("{.arg path} must be a single file path.", call = call)
  }
}

# --- Summaries --------------------------------------------------------------------------

#' One line per setting, for printing
#' @keywords internal
#' @noRd
settings_summary_lines <- function(settings) {
  if (length(settings) == 0) {
    return("(none: every table on its latest version and default filters)")
  }
  version_lines <- purrr::imap(
    settings[names(settings_version_types)],
    \(v, field) {
      if (is.null(v)) {
        return(NULL)
      }
      paste0(field, ": ", paste0(names(v), " = ", v, collapse = ", "))
    }
  ) |>
    purrr::compact() |>
    unlist(use.names = FALSE)
  col_filters <- settings$col_filters
  filter_lines <- if (is.null(col_filters)) {
    NULL
  } else if (is_col_filters_off(col_filters)) {
    "col_filters: none (every table unfiltered)"
  } else {
    c(
      "col_filters:",
      purrr::imap(col_filters, \(layer, type) {
        purrr::imap(layer, \(entry, key) {
          paste0(
            "  ",
            type,
            " ",
            key,
            ": ",
            paste(
              format_filter_entry(entry),
              collapse = "; "
            )
          )
        })
      }) |>
        unlist(use.names = FALSE)
    )
  }
  c(version_lines, filter_lines)
}
