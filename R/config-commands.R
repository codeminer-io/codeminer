# Pure helpers behind codeminer_config_app(): compare a draft configuration
# with the database defaults and write the R code that sets it. Nothing here
# needs Shiny or a database connection.

#' Write a value as R source code
#'
#' Handles the shapes of the configuration options: named lists (column
#' filters), character vectors (named or not), and the `NA` sentinel. Names
#' that are not syntactic, such as `"SNOMED CT"` and `"Read v3 > ICD-10"`,
#' are quoted.
#'
#' @param x `NA`, a character vector, or a (nested) named list of these.
#' @param indent Number of spaces the value starts at, for nested lines.
#' @return A single string.
#' @keywords internal
#' @noRd
r_literal <- function(x, indent = 0) {
  if (is_col_filters_off(x)) {
    return("NA")
  }
  if (is.list(x)) {
    if (length(x) == 0) {
      return("list()")
    }
    pad <- strrep(" ", indent + 2)
    items <- purrr::imap_chr(x, \(value, name) {
      paste0(pad, r_name(name), " = ", r_literal(value, indent + 2))
    })
    return(paste0(
      "list(\n",
      paste(items, collapse = ",\n"),
      "\n",
      strrep(" ", indent),
      ")"
    ))
  }
  if (length(x) == 0) {
    return("character()")
  }
  values <- r_quote(x)
  if (!is.null(names(x))) {
    values <- paste0(r_name(names(x)), " = ", values)
  }
  if (length(values) == 1 && is.null(names(x))) {
    return(values)
  }
  # Named vectors (one version per key) get a line per key
  if (!is.null(names(x)) && length(values) > 1) {
    pad <- strrep(" ", indent + 2)
    return(paste0(
      "c(\n",
      paste0(pad, values, collapse = ",\n"),
      "\n",
      strrep(" ", indent),
      ")"
    ))
  }
  paste0("c(", paste(values, collapse = ", "), ")")
}

#' Quote strings as R string literals
#' @keywords internal
#' @noRd
r_quote <- function(x) {
  purrr::map_chr(as.character(x), \(value) deparse(value))
}

#' Write names as R argument names, quoting those that are not syntactic
#' @keywords internal
#' @noRd
r_name <- function(x) {
  ifelse(make.names(x) == x, x, r_quote(x))
}

#' One table's filter entry in a comparable form
#'
#' `NA` for an unfiltered table, else a named list of the filtered columns
#' only (a column that is `NA` or absent is unfiltered), sorted by column
#' name with sorted, unique values.
#' @keywords internal
#' @noRd
normalise_filter_entry <- function(entry) {
  if (is_col_filters_off(entry)) {
    return(NA)
  }
  entry <- purrr::discard(entry, is_col_filters_off)
  if (length(entry) == 0) {
    return(list())
  }
  entry <- purrr::map(entry, \(values) sort(unique(as.character(values))))
  entry[sort(names(entry))]
}

#' Do two filter entries apply the same filters?
#' @keywords internal
#' @noRd
same_filter_entry <- function(x, y) {
  identical(normalise_filter_entry(x), normalise_filter_entry(y))
}

#' The tables whose draft filters differ from their defaults
#'
#' @param draft,defaults Type-layered lists (`lookup` / `relationship` /
#'   `mapping`, each keyed by code type or `"from > to"`) of filter entries.
#'   `defaults` holds the defaults of the version each draft table uses.
#' @return The entries of `draft` that differ, in full, as a type-layered
#'   list with empty types dropped. Each entry is written in full because an
#'   option entry replaces a table's defaults wholesale.
#' @keywords internal
#' @noRd
diff_col_filters <- function(draft, defaults) {
  purrr::imap(draft, \(entries, type) {
    purrr::keep(names(entries), \(key) {
      !same_filter_entry(entries[[key]], defaults[[type]][[key]])
    }) |>
      rlang::set_names() |>
      purrr::map(\(key) entries[[key]])
  }) |>
    purrr::discard(\(entries) length(entries) == 0)
}

#' The version option values for a draft
#'
#' @param versions Type-layered list of named character vectors: the version
#'   chosen for each key, or `"latest"`.
#' @return A list with an entry per type that sets a version: a named
#'   character vector of the keys not left on `"latest"`.
#' @keywords internal
#' @noRd
versions_option_values <- function(versions) {
  purrr::map(versions, \(chosen) chosen[chosen != "latest"]) |>
    purrr::discard(\(chosen) length(chosen) == 0)
}

#' The `col_filters = ...` argument for one query
#'
#' @param col_filters A type-layered list from [diff_col_filters()].
#' @return A single string, or `NULL` when nothing differs from the defaults.
#' @keywords internal
#' @noRd
col_filters_command <- function(col_filters) {
  if (length(col_filters) == 0) {
    return(NULL)
  }
  paste0("col_filters = ", r_literal(col_filters))
}

#' The `options()` call that sets a draft configuration
#'
#' @param col_filters A type-layered list from [diff_col_filters()].
#' @param versions A list from [versions_option_values()].
#' @return A single string: an `options(...)` call, or a comment when
#'   everything is at its default.
#' @keywords internal
#' @noRd
config_options_command <- function(col_filters, versions) {
  args <- purrr::imap_chr(versions, \(chosen, type) {
    paste0("  ", version_option_name(type), " = ", r_literal(chosen, 2))
  })
  if (length(col_filters) > 0) {
    args <- c(
      args,
      paste0("  codeminer.col_filters = ", r_literal(col_filters, 2))
    )
  }
  if (length(args) == 0) {
    return(paste0(
      "# Nothing to set: every table uses its latest version and its ",
      "default filters."
    ))
  }
  paste0("options(\n", paste(unname(args), collapse = ",\n"), "\n)")
}
