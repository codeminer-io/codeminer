#' Get codeminer metadata
#'
#' Returns metadata about the lookup, mapping, and relationship tables in the
#' codeminer database.
#'
#' @param type The type of metadata to return. By default returns a list
#'   containing all metadata types. Otherwise, returns a data frame for the
#'   specified type. Must be one of "lookup", "mapping" or "relationship".
#' @param con Optional DBI connection. If `NULL` (default), uses the
#'   workbench connection.
#' @return If a single type is requested, a data frame. If multiple types are
#'   requested, a named list of data frames. Each data frame has one row per
#'   registered version of a table, as stored in the database, plus a logical
#'   `is_latest` column. `is_latest` is `TRUE` on the version that `"latest"`
#'   means for that code type (or `from` and `to` pair, for mappings) and
#'   `FALSE` on its other versions. It is worked out each time from the
#'   versions registered, and is not stored.
#' @export
#' @examples
#' create_dummy_database()
#' get_codeminer_metadata()
#' get_codeminer_metadata("lookup")
#' get_codeminer_metadata(c("lookup", "mapping"))
get_codeminer_metadata <- function(
  type = c("lookup", "mapping", "relationship"),
  con = NULL
) {
  # `_db_metadata` is a single-row DB-level stamp, not a per-table index — it
  # is intentionally excluded here. `get_database_description()` reads it.
  type <- rlang::arg_match(
    type,
    sort(setdiff(names(codeminer_metadata_table_names), "db")),
    multiple = TRUE
  )

  con <- get_db_con(con)

  result <- list()
  if ("lookup" %in% type) {
    result$lookup <- get_lookup_metadata(con)
  }
  if ("mapping" %in% type) {
    result$mapping <- get_mapping_metadata(con)
  }
  if ("relationship" %in% type) {
    result$relationship <- get_relationship_metadata(con)
  }
  result <- purrr::imap(result, add_is_latest)

  if (length(result) == 1L) {
    return(result[[1L]])
  }
  result
}

#' Describe the database build
#'
#' Returns the build record of the codeminer database: when it was built, its
#' schema version, and the codeminer version and commit that built it. These
#' are the fields settings files record in their provenance (see
#' [write_codeminer_settings()]), so a front end that supplies its own
#' `metadata` can pass the result as `database` to record the build too.
#'
#' @inheritParams get_codeminer_metadata
#' @return A named list with any of `built_at`, `schema_version`,
#'   `built_with_codeminer_version` and `built_with_sha`, each a string.
#'   Fields the database does not record are left out, so an empty list means
#'   the database records no build.
#' @seealso [get_codeminer_metadata()] for the tables the database holds,
#'   [codeminer_status()] for the session.
#' @export
#' @examples
#' create_dummy_database()
#' get_database_description()
get_database_description <- function(con = NULL) {
  con <- get_db_con(con)
  tbl <- codeminer_metadata_table_names$db
  empty <- rlang::set_names(list(), character())
  if (!table_exists(con, tbl)) {
    return(empty)
  }
  row <- read_table_from_db(con, tbl)
  if (nrow(row) == 0) {
    return(empty)
  }
  fields <- c(
    built_at = "built_at",
    schema_version = "schema_version",
    built_with_codeminer_version = "codeminer_version",
    built_with_sha = "codeminer_remote_sha"
  )
  fields |>
    purrr::map(\(col) {
      value <- row[[col]]
      if (is.null(value) || is.na(value[[1]])) {
        NULL
      } else {
        as.character(value[[1]])
      }
    }) |>
    purrr::compact()
}

# Return the lookup metadata table as a data frame.
# Uses cached metadata from the workbench when available.
#' @param con A database connection object. If `NULL`, uses the workbench cache.
#' @return A data frame containing the lookup metadata.
#' @noRd
#' @keywords internal
get_lookup_metadata <- function(con = NULL) {
  if (is.null(con) && !is.null(.codeminer_env$metadata$lookup)) {
    return(.codeminer_env$metadata$lookup)
  }
  con <- get_db_con(con)
  tbl_name <- codeminer_metadata_table_names$lookup
  read_table_from_db(con, tbl_name)
}

# Return the mapping metadata table as a data frame.
# Uses cached metadata from the workbench when available.
#' @param con A database connection object. If `NULL`, uses the workbench cache.
#' @return A data frame containing the mapping metadata.
#' @noRd
#' @keywords internal
get_mapping_metadata <- function(con = NULL) {
  if (is.null(con) && !is.null(.codeminer_env$metadata$mapping)) {
    return(.codeminer_env$metadata$mapping)
  }
  con <- get_db_con(con)
  tbl_name <- codeminer_metadata_table_names$mapping
  read_table_from_db(con, tbl_name)
}

# Return the relationship metadata table as a data frame.
# Uses cached metadata from the workbench when available.
#' @param con A database connection object. If `NULL`, uses the workbench cache.
#' @return A data frame containing the relationship metadata.
#' @noRd
#' @keywords internal
get_relationship_metadata <- function(con = NULL) {
  if (is.null(con) && !is.null(.codeminer_env$metadata$relationship)) {
    return(.codeminer_env$metadata$relationship)
  }
  con <- get_db_con(con)
  tbl_name <- codeminer_metadata_table_names$relationship
  read_table_from_db(con, tbl_name)
}

#' Resolve a single-row metadata entry by code_type + version
#'
#' Shared helper for `get_metadata_for_lookup()`, `get_metadata_for_mapping()`,
#' and `get_metadata_for_relationship()`. Handles "latest" resolution (the
#' `codeminer.*_version` option for the key, else the version cached in
#' `.codeminer_env$latest_versions`) and error messaging.
#'
#' @param meta Data frame of metadata rows.
#' @param code_type_val Value to match in `code_type_col`.
#' @param version_val Version string (or "latest").
#' @param code_type_col Column name containing the code type.
#' @param version_col Column name containing the version.
#' @param pin_type Table type for the version option and cache (one of
#'   "lookup", "relationship", "mapping", or NULL to skip both).
#' @param pin_key Key for the version option and the latest-version cache.
#'   Defaults to `code_type_val`.
#' @param type_label Human-readable label for error messages (e.g. "lookup").
#' @param add_fun_name Qualified function name for the "did you add..." hint.
#' @param call Calling environment for error messages.
#' @return A single-row data frame.
#' @noRd
#' @keywords internal
resolve_versioned_metadata <- function(
  meta,
  code_type_val,
  version_val,
  code_type_col = "code_type",
  version_col,
  pin_type = NULL,
  pin_key = code_type_val,
  type_label = pin_type,
  add_fun_name = NULL,
  call = rlang::caller_env()
) {
  # Check code_type exists
  if (!(code_type_val %in% meta[[code_type_col]])) {
    available <- unique(meta[[code_type_col]])

    if (length(available) == 0) {
      # Database has no types at all — hint about adding tables
      hint <- if (!is.null(add_fun_name)) {
        c(
          "i" = "Did you add the {type_label} table with {.fun {add_fun_name}}?"
        )
      }
    } else {
      # Show available types
      if (length(available) > 6) {
        n_more <- length(available) - 6
        hint <- c(
          "i" = "Available code types: {.val {available[1:6]}}, and {n_more} more",
          "i" = "Check available types with {.code get_codeminer_metadata(\"{type_label}\")}"
        )
      } else {
        hint <- c(
          "i" = "Available code types: {.val {available}}",
          "i" = "Check available types with {.code get_codeminer_metadata(\"{type_label}\")}"
        )
      }
    }

    codeminer_abort(
      c(
        "Code type {.val {code_type_val}} not found in {type_label} metadata.",
        hint
      ),
      call = call
    )
  }

  # Filter to code_type
  filtered <- meta[meta[[code_type_col]] == code_type_val, ]

  # Resolve "latest": the codeminer.*_version option's entry for this key
  # first (for mappings, in either direction), then the version cached the
  # first time "latest" was resolved this session, so the message from
  # get_latest_version() appears once per key. The cache is dropped for a key
  # when a table is added or removed for it, and reset on connect.
  if (identical(version_val, "latest") && !is.null(pin_type)) {
    version_val <- option_version(pin_type, pin_key)
  }
  if (identical(version_val, "latest")) {
    cached <- if (!is.null(pin_type)) {
      .codeminer_env$latest_versions[[pin_type]][[pin_key]]
    }
    if (!is.null(cached)) {
      version_val <- cached
    } else {
      version_val <- get_latest_version(
        filtered[[version_col]],
        type_label = type_label,
        key = pin_key
      )
      if (!is.null(pin_type)) {
        cache <- .codeminer_env$latest_versions
        if (is.null(cache)) {
          cache <- list()
        }
        if (is.null(cache[[pin_type]])) {
          cache[[pin_type]] <- list()
        }
        cache[[pin_type]][[pin_key]] <- version_val
        .codeminer_env$latest_versions <- cache
      }
    }
  }

  # Filter to version
  this_meta <- filtered[filtered[[version_col]] == version_val, ]

  if (nrow(this_meta) == 0) {
    available_versions <- unique(filtered[[version_col]])
    codeminer_abort(
      c(
        "No {type_label} metadata found for {.val {code_type_val}} version {.val {version_val}}",
        "i" = "Available versions for {.val {code_type_val}}: {.val {available_versions}}"
      ),
      call = call
    )
  }
  stopifnot(nrow(this_meta) == 1)
  return(this_meta)
}

# --- col_filters serialisation helpers ----------------------------------------

#' Serialise col_filters to JSON
#'
#' Converts a named list of column filter specifications to a JSON string for
#' storage in the database. Validates the structure before serialising.
#'
#' @param col_filters A named list where each element is a list with `values`
#'   (character vector of all valid values) and `defaults` (character vector of
#'   default values, must be a subset of `values`). Each element may also carry
#'   two optional documentation fields: `description` (a single string) and
#'   `value_labels` (a named character vector mapping values to human-readable
#'   labels, with `names(value_labels)` a subset of `values`). `NULL` is allowed
#'   and returns `NA_character_`.
#' @param call The calling environment for error messages.
#' @return A single JSON string, or `NA_character_` if `col_filters` is `NULL`.
#' @noRd
serialise_col_filters <- function(col_filters, call = rlang::caller_env()) {
  if (is.null(col_filters)) {
    return(NA_character_)
  }

  validate_col_filters_structure(col_filters, call = call)

  # `value_labels` is a named character vector, but jsonlite::toJSON() drops the
  # names of a named *atomic* vector (serialising it as a plain array). Convert
  # it to a named list so the value -> label mapping is written as a JSON
  # object; deserialise_col_filters() restores the named vector via unlist().
  # Entries without `value_labels` are returned unchanged, so a spec with
  # neither optional field serialises byte-for-byte as before.
  col_filters <- lapply(col_filters, function(entry) {
    if (!is.null(entry$value_labels)) {
      entry$value_labels <- as.list(entry$value_labels)
    }
    entry
  })

  # Return a plain string: the `json` class jsonlite attaches cannot be
  # combined with the character `col_filters` column of an existing metadata
  # table when a new row is appended.
  as.character(jsonlite::toJSON(col_filters, auto_unbox = FALSE))
}

#' Deserialise col_filters from JSON
#'
#' Converts a JSON string from the database back to a named list of column
#' filter specifications.
#'
#' @param json_string A JSON string, or `NA` / `NULL`.
#' @return A named list of column filter specs, or `NULL` if input is `NA` /
#'   `NULL` / empty string.
#' @noRd
deserialise_col_filters <- function(json_string) {
  if (is.null(json_string) || is.na(json_string) || json_string == "") {
    return(NULL)
  }

  result <- jsonlite::fromJSON(json_string, simplifyVector = TRUE)

  # jsonlite may return a data.frame or nested list — normalise `values` and
  # `defaults` to character vectors, preserving any other per-column fields
  # (e.g. the optional `description` / `value_labels` documentation fields).
  lapply(result, function(entry) {
    entry <- as.list(entry)
    entry$values <- as.character(entry$values)
    entry$defaults <- as.character(entry$defaults)
    # `value_labels` is a named value -> label map, serialised as a JSON object.
    # `unlist()` restores the named character vector; `as.character()` would
    # strip the names. Only touch it when present so absent-field specs are
    # deserialised unchanged.
    if (!is.null(entry$value_labels)) {
      entry$value_labels <- unlist(entry$value_labels)
    }
    entry
  })
}

#' Validate col_filters structure
#'
#' Checks that a col_filters list has the correct structure: a named list where
#' each element contains `values` and `defaults` character vectors, with
#' `defaults` being a subset of `values`. Each element may also carry the
#' optional `description` (single string) and `value_labels` (named character
#' vector, with `names(value_labels)` a subset of `values`) documentation fields.
#'
#' @param col_filters The col_filters list to validate.
#' @param call The calling environment for error messages.
#' @return `col_filters` invisibly if valid.
#' @noRd
validate_col_filters_structure <- function(
  col_filters,
  call = rlang::caller_env()
) {
  if (!is.list(col_filters)) {
    codeminer_abort(
      "{.arg col_filters} must be a named list, not {.cls {class(col_filters)}}.",
      call = call
    )
  }

  nms <- names(col_filters)
  if (is.null(nms) || any(nms == "")) {
    codeminer_abort(
      "{.arg col_filters} must be a named list (all elements must have names).",
      call = call
    )
  }

  if (anyDuplicated(nms)) {
    dups <- nms[duplicated(nms)]
    codeminer_abort(
      "Duplicate column names in {.arg col_filters}: {.field {dups}}.",
      call = call
    )
  }

  for (nm in nms) {
    entry <- col_filters[[nm]]

    if (!is.list(entry) || !all(c("values", "defaults") %in% names(entry))) {
      codeminer_abort(
        c(
          "Each entry in {.arg col_filters} must be a list with {.field values} and {.field defaults}.",
          "x" = "Entry {.field {nm}} is invalid."
        ),
        call = call
      )
    }

    values <- as.character(entry$values)
    defaults <- as.character(entry$defaults)

    if (length(values) == 0) {
      codeminer_abort(
        "{.field values} for column {.field {nm}} must not be empty.",
        call = call
      )
    }

    if (anyDuplicated(values)) {
      dups <- values[duplicated(values)]
      codeminer_abort(
        "Duplicate values in {.arg col_filters} for column {.field {nm}}: {.val {dups}}.",
        call = call
      )
    }

    if (anyDuplicated(defaults)) {
      dups <- defaults[duplicated(defaults)]
      codeminer_abort(
        "Duplicate defaults in {.arg col_filters} for column {.field {nm}}: {.val {dups}}.",
        call = call
      )
    }

    bad <- setdiff(defaults, values)
    if (length(bad) > 0) {
      codeminer_abort(
        c(
          "{.field defaults} must be a subset of {.field values} for column {.field {nm}}.",
          "x" = "Not found in values: {.val {bad}}."
        ),
        call = call
      )
    }

    # Optional documentation fields.
    if (!is.null(entry$description)) {
      if (
        !is.character(entry$description) ||
          length(entry$description) != 1 ||
          is.na(entry$description)
      ) {
        codeminer_abort(
          "{.field description} for column {.field {nm}} must be a single string.",
          call = call
        )
      }
    }

    if (!is.null(entry$value_labels)) {
      labels <- entry$value_labels
      label_names <- names(labels)

      if (
        !is.character(labels) ||
          is.null(label_names) ||
          any(label_names == "") ||
          anyNA(label_names) ||
          anyNA(labels)
      ) {
        codeminer_abort(
          "{.field value_labels} for column {.field {nm}} must be a named character vector.",
          call = call
        )
      }

      if (anyDuplicated(label_names)) {
        dups <- label_names[duplicated(label_names)]
        codeminer_abort(
          "Duplicate names in {.field value_labels} for column {.field {nm}}: {.val {dups}}.",
          call = call
        )
      }

      unknown <- setdiff(label_names, values)
      if (length(unknown) > 0) {
        codeminer_abort(
          c(
            "{.field value_labels} names must be a subset of {.field values} for column {.field {nm}}.",
            "x" = "Not found in values: {.val {unknown}}."
          ),
          call = call
        )
      }
    }
  }

  invisible(col_filters)
}

#' Validate col_filters column names against a data table
#'
#' Checks that all column names referenced in col_filters actually exist in the
#' given data table.
#'
#' @param col_filters A col_filters list (already validated structurally).
#' @param table_cols Character vector of column names in the data table.
#' @param table_name Name of the data table (for error messages).
#' @param call The calling environment for error messages.
#' @return `col_filters` invisibly if valid.
#' @noRd
validate_col_filters_columns <- function(
  col_filters,
  table_cols,
  table_name,
  call = rlang::caller_env()
) {
  if (is.null(col_filters)) {
    return(invisible(col_filters))
  }

  filter_cols <- names(col_filters)
  missing_cols <- setdiff(filter_cols, table_cols)

  if (length(missing_cols) > 0) {
    codeminer_abort(
      c(
        "{.arg col_filters} references columns not found in table {.field {table_name}}.",
        "x" = "Missing columns: {.field {missing_cols}}.",
        "i" = "Available columns: {.field {table_cols}}."
      ),
      call = call
    )
  }

  invisible(col_filters)
}

# --- col_filters resolution and application -----------------------------------

#' Resolve column filters for a single table read
#'
#' Determines the effective filters for one table: a call-scoped overlay
#' (the `col_filters` argument, applied via `push_col_filters()`) for the
#' table's key wins over the `codeminer.col_filters` option (which
#' [with_col_filters()] sets temporarily), which wins over the metadata
#' defaults, whole-key. The `NA` sentinel — as the whole overlay, the whole
#' option, or as a key's entry — means no filtering.
#'
#' The option is read here, once per table read, rather than as the formal
#' default of the `col_filters` argument: several query functions call other
#' query functions without passing `col_filters`, and an argument default would
#' be re-evaluated inside those nested calls and pushed over the outer call's
#' explicit overlay.
#'
#' @param metadata_col_filters The serialised JSON col_filters string from
#'   the metadata table.
#' @param pin_type Table type (one of "lookup", "mapping", or "relationship").
#' @param pin_key Key to look up (e.g. code_type or "from > to" mapping key).
#' @param alt_keys Optional fallback keys tried after `pin_key` — used for
#'   reverse-swapped mappings, where a filter may be keyed by the registered
#'   direction rather than the requested one.
#' @return A named list of `col_name = c(values)` pairs for filtering, or
#'   `NULL` if no filtering should be applied.
#' @noRd
resolve_col_filters <- function(
  metadata_col_filters,
  pin_type,
  pin_key,
  alt_keys = NULL
) {
  state <- .codeminer_env$active_col_filters

  # A whole-overlay NA (col_filters = NULL / NA on the call) disables all
  # filtering
  if (is_col_filters_off(state)) {
    return(NULL)
  }

  # The call-scoped overlay; the requested key wins over any fallback keys.
  for (key in c(pin_key, alt_keys)) {
    overlaid <- state[[pin_type]][[key]]
    if (!is.null(overlaid)) {
      # A key-level NA sentinel un-filters this one table
      if (is_col_filters_off(overlaid)) {
        return(NULL)
      }
      return(overlaid)
    }
  }

  # Then the `codeminer.col_filters` option, the session and recipe setting.
  option <- option_col_filters()
  if (!is.null(option)) {
    if (is_col_filters_off(option)) {
      return(NULL)
    }
    for (key in c(pin_key, alt_keys)) {
      entry <- option[[pin_type]][[key]]
      if (!is.null(entry)) {
        if (is_col_filters_off(entry)) {
          return(NULL)
        }
        return(entry)
      }
    }
  }

  # Fall back to metadata defaults
  full_spec <- deserialise_col_filters(metadata_col_filters)
  if (is.null(full_spec)) {
    return(NULL)
  }

  # Apply each column's default value set as-is. An empty default is an empty
  # allow-set (matches no rows), consistent with an explicit empty selection;
  # a column is left unfiltered only by `NA` or omission, never by an empty
  # default. To include every value by default, a column's `defaults` lists all
  # of its `values`.
  defaults <- lapply(full_spec, function(entry) entry$defaults)
  if (length(defaults) == 0) {
    return(NULL)
  }
  defaults
}

#' Apply resolved col_filters to a lazy dplyr table
#'
#' For each column name → values pair, applies a `dplyr::filter()` to keep only
#' rows where the column value is in the specified values.
#'
#' Columns absent from the table are silently skipped: user-supplied filters
#' (the `col_filters` argument and the option) are checked against the
#' table's real columns when they are set, and metadata defaults are checked
#' when they are written.
#'
#' @param tbl A lazy dplyr table (from `dplyr::tbl()`).
#' @param col_filters A named list of `col_name = c(values)` pairs, or `NULL`.
#' @param tbl_name The table name (unused; kept for call-site symmetry).
#' @param call The calling environment (unused; kept for call-site symmetry).
#' @return The filtered lazy dplyr table.
#' @noRd
apply_col_filters <- function(
  tbl,
  col_filters,
  tbl_name = "unknown",
  call = rlang::caller_env()
) {
  if (is.null(col_filters) || length(col_filters) == 0) {
    return(tbl)
  }

  tbl_cols <- colnames(tbl)

  for (col_name in names(col_filters)) {
    if (!col_name %in% tbl_cols) {
      next
    }

    values <- col_filters[[col_name]]
    # An empty selection matches no rows. Filter explicitly rather than
    # relying on the backend translation of `%in% character(0)`.
    if (length(values) == 0) {
      tbl <- dplyr::filter(tbl, FALSE)
      next
    }
    tbl <- dplyr::filter(tbl, .data[[col_name]] %in% values)
  }

  tbl
}

#' Column filters: registered defaults, active settings, or full specification
#'
#' Reads the column filters registered in the connected database's metadata,
#' for the table versions queries would use. Returns a nested list keyed by
#' table type and table key (code type, or `"from > to"` for mappings).
#'
#' Each version of a table registers its own filters, so the result depends on
#' which version is read for each key. By default that is the version a query
#' would use: the `codeminer.*_version` option's entry for the key, else the
#' latest version (see [option_version()]). Pass `lookup_version`,
#' `relationship_version` or `map_version` to read other versions.
#'
#' @param what What to return:
#'   - `"defaults"` (the default): each table's registered default
#'     selections, `list(col = c(values))`. This is the shape you amend and
#'     pass back.
#'   - `"active"`: what queries would apply now. For each table this is the
#'     `codeminer.col_filters` option's entry where set (including one set by
#'     [with_col_filters()], and `NA` for a table that is not filtered), else
#'     the registered defaults. Same shape as `"defaults"`.
#'   - `"spec"`: the full specification, `list(col = list(values = ...,
#'     defaults = ..., description = ..., value_labels = ...))`, useful for
#'     building filter UIs. It cannot be passed back as `col_filters`.
#' @param lookup_version,relationship_version,map_version The table versions to
#'   read: `"latest"` (the default, meaning the option's entry, else the
#'   latest version), or a named character vector keyed by code type (or
#'   `"from > to"` for `map_version`). A version must name the table it
#'   applies to, as in the options (see [option_version()]). A key whose
#'   chosen version is not registered is left out with a warning.
#'
#' @return A `codeminer_col_filters` object: a list with entries for
#'   `lookup`, `mapping` and `relationship` (types with no filters are
#'   omitted), each a named list keyed by code type or `"from > to"`. Empty if
#'   no database is connected.
#'
#'   The `"defaults"` and `"active"` forms are accepted by the `col_filters`
#'   argument on query functions (see [CODES()]), the `codeminer.col_filters`
#'   option and [with_col_filters()]. Each column's default is its applied
#'   value set (a column included in full by default lists all of its
#'   values), so passing either back unchanged reproduces the query exactly.
#'   Narrow a column by assigning a subset (e.g.
#'   `cf$lookup[["SNOMED CT"]]$moduleId_concept <- "999000011000001104"`),
#'   drop a column's filter with `NA`, or clear a whole table with `NA`.
#' @examples
#' \dontrun{
#' # Defaults for the versions queries use
#' get_col_filters()
#'
#' # What the session's options make queries apply
#' get_col_filters("active")
#'
#' # The full specification of an older SNOMED CT release
#' get_col_filters(
#'   "spec",
#'   lookup_version = c("SNOMED CT" = "uk_sct2mo_40.0.0")
#' )
#' }
#' @export
#' @family Workbench management
get_col_filters <- function(
  what = c("defaults", "active", "spec"),
  lookup_version = "latest",
  relationship_version = "latest",
  map_version = "latest"
) {
  what <- rlang::arg_match(what)
  arg_names <- c(
    lookup = "lookup_version",
    relationship = "relationship_version",
    mapping = "map_version"
  )
  # Checked one by one, not inside purrr, so the error a caller catches has
  # the class of the check and names this function.
  call <- rlang::current_env()
  check_version <- function(value, type) {
    if (identical(value, "latest")) {
      return(NULL)
    }
    validate_version_option(
      value,
      type,
      call = call,
      name = arg_names[[type]],
      noun = "argument"
    )
  }
  version_args <- list(
    lookup = check_version(lookup_version, "lookup"),
    relationship = check_version(relationship_version, "relationship"),
    mapping = check_version(map_version, "mapping")
  )

  per_type <- c("lookup", "mapping", "relationship") |>
    rlang::set_names() |>
    purrr::map(\(type) {
      col_filters_for_type(
        type,
        value = version_args[[type]],
        arg_name = arg_names[[type]],
        what = what
      )
    }) |>
    purrr::compact()

  result <- purrr::map(per_type, "filters") |>
    purrr::discard(\(filters) length(filters) == 0)
  bullets <- purrr::map(per_type, "bullets") |>
    unname() |>
    purrr::list_c()

  if (length(bullets) > 0) {
    codeminer_warn(
      c(
        "!" = "Some tables were left out of {.fun get_col_filters}:",
        bullets,
        "i" = "See {.code get_codeminer_metadata()} for the registered versions."
      ),
      class = "codeminer_version_option_unmatched"
    )
  }

  new_col_filters(result, what = what)
}

#' Column filters for one table type, at the versions chosen for each key
#'
#' @param type `"lookup"`, `"mapping"` or `"relationship"`.
#' @param value The version argument for `type`, already validated, or `NULL`
#'   for `"latest"`.
#' @param arg_name The argument's name, for warnings.
#' @param what As for [get_col_filters()].
#' @return `NULL` when nothing of `type` is registered, else a list with
#'   `filters` (named by key) and `bullets` (warning lines for keys left out).
#' @keywords internal
#' @noRd
col_filters_for_type <- function(type, value, arg_name, what) {
  meta <- .codeminer_env$metadata[[type]]
  if (is.null(meta) || nrow(meta) == 0) {
    return(NULL)
  }
  keys <- unique(metadata_keys(meta, type))

  unknown <- setdiff(names(value), keys)
  if (identical(type, "mapping")) {
    unknown <- purrr::discard(unknown, \(key) {
      reverse_mapping_key(key) %in% keys
    })
  }
  unknown_bullets <- purrr::map_chr(unknown, \(key) {
    escape_cli(cli::format_inline(
      "{.arg {arg_name}}: no registered {type} table keyed {.val {key}}."
    ))
  })

  versions <- rlang::set_names(keys) |>
    purrr::map_chr(\(key) resolve_table_version(type, key, value))
  registered <- purrr::imap_lgl(versions, \(version, key) {
    version %in% registered_versions(type, key)
  })
  unregistered_bullets <- purrr::imap_chr(
    versions[!registered],
    \(version, key) {
      escape_cli(cli::format_inline(
        "{type} {.val {key}}: version {.val {version}} is not registered."
      ))
    }
  )

  filters <- versions[registered] |>
    purrr::imap(\(version, key) col_filter_spec_for(type, key, version)) |>
    purrr::compact()
  if (!identical(what, "spec")) {
    filters <- purrr::map(filters, \(spec) purrr::map(spec, "defaults"))
  }
  if (identical(what, "active")) {
    filters <- overlay_col_filters_option(filters, type, keys)
  }

  bullets <- unname(c(unknown_bullets, unregistered_bullets))
  names(bullets) <- rep("x", length(bullets))
  list(filters = filters, bullets = bullets)
}

#' Lay the `codeminer.col_filters` option over one table type's defaults
#'
#' Mirrors `resolve_col_filters()`: an option entry for a table replaces its
#' defaults wholesale, `NA` (whole option or one entry) leaves tables
#' unfiltered, and a mapping entry is matched as `col_filter_entry_for()`
#' describes.
#'
#' @param type_result Named list of default selections for `type`, keyed by
#'   registered key.
#' @param keys All registered keys for `type`, including tables with no
#'   registered filters, which an option entry can still filter.
#' @keywords internal
#' @noRd
overlay_col_filters_option <- function(type_result, type, keys) {
  option <- option_col_filters()
  if (is.null(option)) {
    return(type_result)
  }
  if (is_col_filters_off(option)) {
    type_result[] <- list(NA)
    return(type_result)
  }
  entries <- option[[type]]
  overrides <- rlang::set_names(keys) |>
    purrr::map(\(key) col_filter_entry_for(entries, type, key, keys)) |>
    purrr::compact()
  type_result[names(overrides)] <- overrides
  type_result
}

#' A table's entry in one type's layer of a column filter setting, or `NULL`
#'
#' An entry applies to the table registered under its key. A mapping entry
#' keyed the other way round is used only when no table is registered in that
#' direction: `get_mapping_table()` reads such an entry only for a
#' reverse-swapped call, which that table would answer itself.
#'
#' @param entries One type's layer of a validated column filter setting.
#' @param key The table's registered key.
#' @param keys All registered keys for `type`.
#' @keywords internal
#' @noRd
col_filter_entry_for <- function(entries, type, key, keys) {
  entry <- entries[[key]]
  if (is.null(entry) && identical(type, "mapping")) {
    reverse <- reverse_mapping_key(key)
    if (!reverse %in% keys) {
      entry <- entries[[reverse]]
    }
  }
  entry
}

# Helper to read a table from the database as a data.frame
read_table_from_db <- function(con, tbl_name) {
  DBI::dbReadTable(con, tbl_name)
}

table_exists <- function(con, tbl_name) {
  existing_tables <- DBI::dbListTables(con)
  return(tbl_name %in% existing_tables)
}

# Check whether all specified tables already exist in the database metadata.
# Returns TRUE if every table is found, FALSE otherwise.
# Used by add_*_trud() wrappers to skip expensive read operations.
tables_all_exist <- function(table_names, types) {
  db <- db_path()
  # `file.exists()` is TRUE for a folder-backend directory as well as a
  # single-file DB.
  if (!file.exists(db)) {
    return(FALSE)
  }

  # Read each metadata table through the backend so the check works for every
  # storage format. A DB that predates a metadata table (or is not a codeminer
  # DB at all) simply has no matching entry.
  for (i in seq_along(table_names)) {
    meta <- tryCatch(
      backend_read_metadata(db, types[[i]]),
      error = function(e) NULL
    )
    if (
      is.null(meta) || !table_names[[i]] %in% meta[[backend_id_col(types[[i]])]]
    ) {
      return(FALSE)
    }
  }

  TRUE
}

# Helper to check if the database is valid or throw an error.
#
# Accepts either a path (the modern call style used by the write
# functions and the backend abstraction) or a DBI connection (for
# back-compat with older tests). For paths, dispatches through the
# backend so both duckdb_file and parquet_folder DBs are checked
# consistently.
check_database <- function(con_or_path) {
  error_msg <- c(
    "The database is not initialised.",
    "i" = "You may need to build the database first with {.fun codeminer::build_database}"
  )
  if (is.character(con_or_path)) {
    path <- con_or_path
    has_lookup_meta <- backend_table_exists(
      path,
      codeminer_metadata_table_names$lookup
    )
    has_mapping_meta <- backend_table_exists(
      path,
      codeminer_metadata_table_names$mapping
    )
    has_relationship_meta <- backend_table_exists(
      path,
      codeminer_metadata_table_names$relationship
    )
  } else {
    con <- con_or_path
    has_lookup_meta <- table_exists(con, codeminer_metadata_table_names$lookup)
    has_mapping_meta <- table_exists(
      con,
      codeminer_metadata_table_names$mapping
    )
    has_relationship_meta <- table_exists(
      con,
      codeminer_metadata_table_names$relationship
    )
  }

  if (!has_lookup_meta) {
    codeminer_abort(c(
      error_msg,
      "x" = "The lookup metadata table does not exist in the database."
    ))
  }
  if (!has_mapping_meta) {
    codeminer_abort(c(
      error_msg,
      "x" = "The mapping metadata table does not exist in the database."
    ))
  }
  if (!has_relationship_meta) {
    codeminer_abort(c(
      error_msg,
      "x" = "The relationship metadata table does not exist in the database."
    ))
  }
  return(invisible(TRUE))
}

#' Add metadata to the database
#'
#' @param con A database connection object.
#' @param metadata A data frame containing the metadata to be added.
#' @param type The type of metadata to be added. Can be one of "lookup", "mapping", or "relationship".
#' @return If successful, returns the number of rows added to the metadata
#'   table, invisibly. If not, returns `FALSE` invisibly.
#' @noRd
#' @keywords internal
add_metadata_table <- function(
  con,
  metadata,
  type = c("lookup", "mapping", "relationship")
) {
  type <- rlang::arg_match(type)
  tbl_name <- codeminer_metadata_table_names[[type]]
  stopifnot(!is.null(tbl_name)) # sanity check, not expected to ever fail

  id_col <- switch(
    type,
    lookup = "lookup_table_name",
    mapping = "mapping_table_name",
    relationship = "relationship_table_name",
    codeminer_abort("Invalid metadata type: {type}.")
  )
  ids <- metadata[[id_col]]
  if (is.null(ids)) {
    codeminer_abort("Missing field {id_col} in metadata.")
  }

  # "latest" is reserved — it's the sentinel for automatic version resolution
  version_col <- switch(
    type,
    lookup = "lookup_version",
    mapping = "map_version",
    relationship = "relationship_version"
  )
  versions <- metadata[[version_col]]
  if (!is.null(versions) && any(versions == "latest")) {
    codeminer_abort(
      "{.val latest} is a reserved version name and cannot be used."
    )
  }

  # ">" is reserved in code_type values — used as a separator in mapping keys
  code_type_cols <- switch(
    type,
    lookup = "code_type",
    mapping = c("from_code_type", "to_code_type"),
    relationship = "code_type"
  )
  for (col in code_type_cols) {
    vals <- metadata[[col]]
    if (!is.null(vals) && any(grepl(">", vals, fixed = TRUE))) {
      codeminer_abort(
        "Code type values must not contain {.val >} (found in column {.field {col}})."
      )
    }
  }

  current_metadata <- read_table_from_db(con, tbl_name)
  exists <- any(ids %in% current_metadata[[id_col]])

  # Don't allow overwriting existing metadata
  if (exists) {
    return(invisible(FALSE))
  }

  meta_df <- as.data.frame(metadata)
  rows_added <- DBI::dbAppendTable(con, tbl_name, meta_df)
  return(invisible(rows_added))
}

# Remove a data table and its metadata row from the database.
#
# Shared helper for `remove_lookup_table()`, `remove_mapping_table()`,
# and `remove_relationship_table()`.
#
# @param con A database connection object (write access required).
# @param type One of "lookup", "mapping", or "relationship".
# @param table_name The internal table name (primary key in the metadata table).
# @return `TRUE` invisibly.
# @noRd
# @keywords internal
remove_table_entry <- function(con, type, table_name) {
  meta_tbl <- codeminer_metadata_table_names[[type]]
  id_col <- switch(
    type,
    lookup = "lookup_table_name",
    mapping = "mapping_table_name",
    relationship = "relationship_table_name"
  )

  # Delete metadata row
  DBI::dbExecute(
    con,
    glue::glue_sql(
      "DELETE FROM {`meta_tbl`} WHERE {`id_col`} = {table_name}",
      .con = con
    )
  )

  # Drop data table
  if (table_exists(con, table_name)) {
    DBI::dbRemoveTable(con, table_name)
  }

  invisible(TRUE)
}

#' Keep the rows of a lazy table whose column matches a set of values
#'
#' A short set of values is matched with `%in%`. A long set is registered as a
#' temporary view on the table's connection and matched with a join, so
#' the values are not written into the SQL text one by one: rendering and
#' parsing a very long `IN (...)` list costs far more than the join.
#'
#' The view lives in the connection's own temporary catalog (nothing is written
#' to the database files, which may be attached read-only) and is removed when
#' `.envir` exits. The returned table must therefore be collected before then.
#'
#' Both paths return the same rows: the view holds each value once, so the
#' join never duplicates rows of `tbl`, and neither path matches a missing
#' value in `col`.
#'
#' @param tbl A lazy `dbplyr` table on a DuckDB connection.
#' @param col Name of the column of `tbl` to match on.
#' @param values Character vector of values to keep.
#' @param max_inline Longest set of values that is still matched with `%in%`.
#' @param .envir Environment whose exit removes the temporary view. Defaults
#'   to the caller's frame.
#'
#' @return A lazy table.
#' @keywords internal
#' @noRd
filter_in_values <- function(
  tbl,
  col,
  values,
  max_inline = filter_in_values_max_inline(),
  .envir = parent.frame()
) {
  if (length(values) <= max_inline) {
    return(dplyr::filter(tbl, .data[[col]] %in% .env$values))
  }

  con <- dbplyr::remote_con(tbl)
  view <- paste0(
    "codeminer_values_",
    paste(sample(c(letters, 0:9), 16, replace = TRUE), collapse = "")
  )
  values_df <- data.frame(
    codeminer_value = unique(values[!is.na(values)]),
    stringsAsFactors = FALSE
  )
  duckdb::duckdb_register(con, view, values_df)
  withr::defer(
    try(duckdb::duckdb_unregister(con, view), silent = TRUE),
    envir = .envir
  )

  # An inner join, not a semi-join: the view's values are unique and never
  # missing, so each row of `tbl` matches at most once and the result is the
  # same. dbplyr writes a semi-join as a correlated `WHERE EXISTS`, which
  # DuckDB runs by first holding every row of `tbl` in memory.
  dplyr::inner_join(
    tbl,
    dplyr::tbl(con, view),
    by = stats::setNames("codeminer_value", col),
    na_matches = "never"
  )
}

# Longest set of values `filter_in_values()` still writes as an `IN (...)`
# list. Registering a view and joining to it has a fixed cost of several
# hundredths of a second, which the inline list only overtakes at about 5,000
# values (measured on lookup and relationship tables of a few million rows).
# A function so that tests can force either path.
filter_in_values_max_inline <- function() {
  5000L
}
