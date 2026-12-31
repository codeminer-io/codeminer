# Schema the read-only ontology database is attached under. "main" is reserved
# in DuckDB (the default schema for any connection), so we use "core".
CODEMINER_SCHEMA <- "core"

#' Connect to the codeminer workbench
#'
#' Creates an in-memory DuckDB connection and ATTACHes the codeminer database
#' file as read-only. Writes to the database go through a short-lived direct
#' connection that detaches/reattaches around the operation.
#'
#' If called with no arguments, uses the default database path from the
#' `CODEMINER_DB_PATH` environment variable (or `rappdirs` default).
#'
#' @param main Path to the codeminer DuckDB database file. Defaults to the
#'   path from `CODEMINER_DB_PATH` env var or
#'   `rappdirs::user_data_dir("codeminer")`.
#'
#' @section Conditions about the database:
#' The message saying which database is in use, or that there is none at the
#' default path yet, and the errors for a database that is not found or is at a schema version this codeminer does not
#' support, have class `codeminer_database_condition` as well as the usual
#' `codeminer_message` or `codeminer_error`. They concern how the database
#' was set up, not the query being run, and their text includes the
#' database's path. They can be raised by any function that connects, since
#' the first query of a session connects by itself.
#'
#' @return The DBI connection object, invisibly.
#' @export
#' @family Workbench management
#' @seealso [codeminer_disconnect()], [codeminer_status()]
codeminer_connect <- function(main = NULL) {
  main_was_explicit <- !is.null(main)
  if (is.null(main)) {
    main <- db_path()
  }
  # DuckDB's ATTACH does not expand `~`, so an unexpanded home-relative path
  # would silently attach a new, empty database at a literal "~/..." location.
  main <- path.expand(main)

  # A default path with nothing at it still connects, so that a database can
  # be built there. Say so, or it reads as though a database was found.
  exists_at_main <- backend_database_exists(main)
  if (!main_was_explicit && exists_at_main) {
    codeminer_inform(
      c(
        "i" = "Using database at {.file {main}}",
        "i" = paste(
          "Set {.envvar CODEMINER_DB_PATH} or use",
          "{.fun codeminer_connect} to change this."
        )
      ),
      class = "codeminer_database_condition"
    )
  } else if (!main_was_explicit) {
    codeminer_inform(
      c(
        "!" = "No database at {.file {main}} yet, so none is attached.",
        "i" = paste(
          "Build one there with {.fun build_database}, or set",
          "{.envvar CODEMINER_DB_PATH} or use {.fun codeminer_connect}",
          "to use an existing one."
        )
      ),
      class = "codeminer_database_condition"
    )
  }

  # Tear down existing workbench if one exists
  if (
    exists("con", envir = .codeminer_env) && DBI::dbIsValid(.codeminer_env$con)
  ) {
    DBI::dbDisconnect(.codeminer_env$con, shutdown = TRUE)
  }

  # Create in-memory workbench
  .codeminer_env$con <- DBI::dbConnect(duckdb::duckdb(), ":memory:")
  .codeminer_env$db_path <- NULL

  # If anything below throws (gate refusal, failed ATTACH, ...) the
  # workbench would be left valid but with no main file attached. The
  # next `get_db_con()` call would then short-circuit on the cached con
  # and queries would hit raw DuckDB catalog errors instead of the
  # friendly gate message. Use on.exit to tear down on any early exit
  # and clear the guard on success.
  connection_complete <- FALSE
  on.exit(
    {
      if (!connection_complete) {
        if (
          exists("con", envir = .codeminer_env) &&
            DBI::dbIsValid(.codeminer_env$con)
        ) {
          try(
            DBI::dbDisconnect(.codeminer_env$con, shutdown = TRUE),
            silent = TRUE
          )
        }
        if (exists("con", envir = .codeminer_env)) {
          rm("con", envir = .codeminer_env)
        }
        .codeminer_env$db_path <- NULL
      }
    },
    add = TRUE
  )

  # Attach main (read-only). A backend may be either a `.duckdb` file or
  # a `parquet_folder` directory; `backend_kind()` picks the right path
  # mechanically.
  if (main_was_explicit && !exists_at_main) {
    codeminer_abort(
      c(
        "Database not found at {.file {main}}.",
        "i" = paste(
          "To create a new database, use",
          "{.code Sys.setenv(CODEMINER_DB_PATH = ...)} then",
          "{.fun build_database}."
        )
      ),
      class = "codeminer_database_condition"
    )
  }
  if (exists_at_main) {
    # Gate the schema version BEFORE the read-only ATTACH so an explicit
    # rebuild request can open its own write connection without lock
    # contention.
    enforce_schema_gate(main)
    backend_attach(.codeminer_env$con, CODEMINER_SCHEMA, main)
    .codeminer_env$db_path <- main
    # Recorded so that `get_db_con()` does not replace an explicitly chosen
    # database with `CODEMINER_DB_PATH` on the next query.
    .codeminer_env$main_explicit <- main_was_explicit
    codeminer_set_search_path()
  }

  # Forget which versions "latest" resolved to: a different database may be
  # attached. Re-validate the option values against the new metadata.
  .codeminer_env$latest_versions <- list()
  clear_option_col_filters_cache()
  clear_option_versions_cache()

  # Cache metadata from the attached database
  codeminer_refresh_cache()

  connection_complete <- TRUE
  invisible(.codeminer_env$con)
}

#' Disconnect the codeminer workbench
#'
#' Tears down the in-memory DuckDB connection and clears cached metadata.
#' Non-connection state (e.g. extracted file paths) is preserved.
#'
#' @return `NULL`, invisibly.
#' @export
#' @family Workbench management
codeminer_disconnect <- function() {
  if (
    exists("con", envir = .codeminer_env) && DBI::dbIsValid(.codeminer_env$con)
  ) {
    DBI::dbDisconnect(.codeminer_env$con, shutdown = TRUE)
  }
  for (field in c(
    "con",
    "db_path",
    "main_explicit",
    "metadata",
    "latest_versions",
    "option_versions",
    "active_col_filters",
    "option_col_filters"
  )) {
    if (exists(field, envir = .codeminer_env)) {
      rm(list = field, envir = .codeminer_env)
    }
  }
  invisible()
}

#' Show workbench status
#'
#' Prints the current state of the workbench connection: the attached
#' database, the `codeminer.*_version` options and the versions `"latest"`
#' resolved to this session, and the `codeminer.col_filters` option when set.
#'
#' @return The attached database path, invisibly (`NULL` if none attached).
#' @export
#' @family Workbench management
codeminer_status <- function() {
  if (
    !exists("con", envir = .codeminer_env) ||
      !DBI::dbIsValid(.codeminer_env$con)
  ) {
    cli::cli_inform("No active workbench connection.")
    return(invisible(NULL))
  }
  db_path <- .codeminer_env$db_path
  if (is.null(db_path) || !nzchar(db_path)) {
    db_path <- "not attached"
  }
  msgs <- c(
    "i" = "Workbench active",
    " " = "Database: {.file {db_path}}"
  )

  # Show the codeminer.*_version options that are set. Everything in the
  # loops is pre-rendered: cli interpolates `msgs` only when emitted below, by
  # which point the loop variables would all hold their final values.
  for (type in c("lookup", "relationship", "mapping")) {
    name <- version_option_name(type)
    option <- tryCatch(
      option_versions(type),
      codeminer_version_option_invalid = function(e) "invalid"
    )
    if (is.null(option)) {
      next
    }
    if (identical(option, "invalid")) {
      msgs <- c(
        msgs,
        "x" = escape_cli(cli::format_inline(
          "Option {.code {name}}: invalid (queries will error)."
        ))
      )
    } else {
      msgs <- c(
        msgs,
        "i" = escape_cli(cli::format_inline("Option {.code {name}}:"))
      )
      for (key in names(option)) {
        msgs <- c(
          msgs,
          " " = escape_cli(cli::format_inline(
            "  {.val {key}} = {.val {option[[key]]}}"
          ))
        )
      }
    }
  }

  # Show which versions "latest" resolved to in this session
  latest <- .codeminer_env$latest_versions
  if (length(latest) > 0) {
    msgs <- c(msgs, "i" = "Latest versions resolved this session:")
    for (type in names(latest)) {
      for (key in names(latest[[type]])) {
        msgs <- c(
          msgs,
          " " = escape_cli(cli::format_inline(
            "  {type}: {.val {key}} = {.val {latest[[type]][[key]]}}"
          ))
        )
      }
    }
  }

  # Show the codeminer.col_filters option if set
  cf_option <- tryCatch(
    option_col_filters(),
    codeminer_col_filters_invalid = function(e) "invalid"
  )
  if (identical(cf_option, "invalid")) {
    msgs <- c(
      msgs,
      "x" = "Option {.code codeminer.col_filters}: invalid (queries will error)."
    )
  } else if (is_col_filters_off(cf_option)) {
    msgs <- c(
      msgs,
      "i" = "Option {.code codeminer.col_filters}: NA (no filtering)."
    )
  } else if (length(cf_option) > 0) {
    msgs <- c(msgs, "i" = "Option {.code codeminer.col_filters}:")
    for (type in names(cf_option)) {
      for (key in names(cf_option[[type]])) {
        filter_desc <- paste(
          format_filter_entry(cf_option[[type]][[key]]),
          collapse = "; "
        )
        # Pre-render: cli interpolates `msgs` only when emitted below, by
        # which point the loop variables would all hold their final values.
        msgs <- c(
          msgs,
          " " = escape_cli(cli::format_inline(
            "  {type}: {.val {key}} -> {filter_desc}"
          ))
        )
      }
    }
  }

  cli::cli_inform(msgs)
  invisible(.codeminer_env$db_path)
}

#' Refresh the metadata cache
#'
#' Re-reads metadata tables from all attached databases and updates
#' the internal cache. Called automatically by [codeminer_connect()] and
#' after write operations.
#'
#' This refreshes the *metadata inventory* (which tables and versions exist
#' in the database). It does not touch the versions `"latest"` has resolved
#' to this session; adding or removing a table drops that cache for its key.
#'
#' @return `NULL`, invisibly.
#' @export
#' @family Workbench management
codeminer_refresh_cache <- function() {
  con <- .codeminer_env$con
  .codeminer_env$metadata <- list()

  if (is.null(.codeminer_env$db_path)) {
    return(invisible())
  }

  schema <- CODEMINER_SCHEMA
  for (type in c("lookup", "mapping", "relationship")) {
    tbl_name <- codeminer_metadata_table_names[[type]]
    if (schema_table_exists(con, schema, tbl_name)) {
      qualified <- paste0(schema, ".", tbl_name)
      meta_df <- DBI::dbGetQuery(con, paste0("SELECT * FROM ", qualified))
      if (nrow(meta_df) > 0) {
        meta_df$.schema <- schema
        .codeminer_env$metadata[[type]] <- meta_df
      }
    }
  }

  invisible()
}


#' Temporarily override column filters
#'
#' Applies column filters for the duration of the supplied expression, then
#' restores the previous setting (even on error). This is useful when you
#' need different filters for a group of calls without changing the setting
#' for the whole session. For a single call, prefer the `col_filters`
#' argument on the query function itself (see [CODES()]) — it has the same
#' semantics, scoped to that call.
#'
#' @param col_filters The filters to apply: a type-layered list or
#'   [get_col_filters()] object (each table entry replaces that table's
#'   current filters wholesale), or `NULL` / `NA` for no filtering at all.
#' @param code Code to execute with the temporary filters. The scope covers
#'   query *construction*: every codeminer read made while `code` evaluates
#'   resolves against the temporary filters.
#'
#' @details
#' Note the argument order (filters first, code last, as in
#' `withr::with_*()`): wrap the expression rather than piping into this
#' function.
#'
#' The function works through the `codeminer.col_filters` option: it merges
#' `col_filters` into the option's current value by table key, sets the
#' option for the duration of `code`, and restores the previous value
#' afterwards. Tables `col_filters` does not name keep whatever the option
#' or the metadata defaults give them. Because the option is the mechanism,
#' the scope applies to any code that reads the option, not just to the
#' query functions in this package. See `vignette("configure-queries")`.
#'
#' @return The result of evaluating `code`.
#' @export
#' @family Workbench management
#' @seealso [get_col_filters()], [codeminer_status()]
#' @examples
#' \dontrun{
#' # Temporarily include inactive SNOMED concepts
#' with_col_filters(
#'   list(lookup = list("SNOMED CT" = list(active_concept = c("0", "1")))),
#'   CODES("all", type = "SNOMED CT")
#' )
#'
#' # Temporarily disable all filtering
#' with_col_filters(NA, CODES("all", type = "SNOMED CT"))
#' }
with_col_filters <- function(col_filters, code) {
  if (identical(col_filters, "default")) {
    return(force(code))
  }

  if (is.null(col_filters) || is_col_filters_off(col_filters)) {
    new_option <- NA
  } else {
    overlay <- validate_col_filters_value(
      col_filters,
      call = rlang::current_env()
    )
    current <- option_col_filters()
    if (is.null(current) || is_col_filters_off(current)) {
      current <- list()
    }
    for (type in names(overlay)) {
      current[[type]] <- merge_col_filter_tables(
        current[[type]],
        overlay[[type]]
      )
    }
    new_option <- current
  }

  # The merged value is already validated: prime the cache so the first
  # query inside the scope does not warn a second time, and restore it with
  # the option afterwards.
  old_cache <- .codeminer_env$option_col_filters
  on.exit(.codeminer_env$option_col_filters <- old_cache, add = TRUE)
  if (!is_col_filters_off(new_option)) {
    .codeminer_env$option_col_filters <- list(
      raw = new_option,
      validated = new_option
    )
  }

  withr::with_options(list(codeminer.col_filters = new_option), code)
}


# Internal helpers --------------------------------------------------------

#' Set the DuckDB search path to the attached main database
#' @noRd
codeminer_set_search_path <- function() {
  if (is.null(.codeminer_env$db_path)) {
    return(invisible())
  }
  DBI::dbExecute(
    .codeminer_env$con,
    paste0("SET search_path = '", CODEMINER_SCHEMA, "'")
  )
}

#' Check if a table exists in a specific attached database (catalog)
#'
#' In DuckDB, ATTACHed databases are catalogs (not schemas). The default
#' schema within each catalog is "main".
#' @noRd
schema_table_exists <- function(con, schema, tbl_name) {
  query <- glue::glue_sql(
    "SELECT 1 FROM information_schema.tables
     WHERE table_catalog = {schema}
     AND table_name = {tbl_name}",
    .con = con
  )
  nrow(DBI::dbGetQuery(con, query)) > 0
}

#' Normalize mapping pin keys to canonical "from > to" form
#'
#' Accepts flexible spacing (e.g. "Read 3>ICD-10", "Read 3 >  ICD-10") and
#' converts to the canonical form used internally by `get_metadata_for_mapping()`.
#' @noRd
normalize_mapping_keys <- function(pins) {
  new_names <- vapply(
    names(pins),
    function(key) {
      parts <- trimws(strsplit(key, ">", fixed = TRUE)[[1]])
      paste(parts, collapse = " > ")
    },
    character(1),
    USE.NAMES = FALSE
  )
  names(pins) <- new_names
  pins
}

#' Merge one type's layer of column filters (new entries overwrite by key)
#' @noRd
merge_col_filter_tables <- function(existing, new_entries) {
  if (is.null(existing)) {
    return(new_entries)
  }
  existing[names(new_entries)] <- new_entries
  existing
}
