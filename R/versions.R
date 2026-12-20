# --- Table version options ------------------------------------------------------

#' Resolve a table version from the `codeminer.*_version` options
#'
#' The `codeminer.lookup_version`, `codeminer.relationship_version` and
#' `codeminer.map_version` options hold the table versions a session or
#' script uses when a query leaves its version argument at `"latest"`. Each
#' accepts:
#'
#' | Value | Meaning |
#' |---|---|
#' | unset, or `"latest"` | the latest registered version for every key |
#' | a named character vector (or named list) | per key; keys it does not name resolve to latest |
#'
#' Keys are code types, or `"from > to"` pairs for mappings (spacing around
#' `>` is normalised, and a pair matches in either direction). A version must
#' name the table it applies to: version names come from each source's
#' release, so one version rarely exists for every table, and an unnamed
#' string other than `"latest"` is an error. The query
#' functions call this where the key is known, after the code type has been
#' settled. It is exported so other front ends can apply the same options
#' the same way.
#'
#' "Latest" means the version whose string contains the largest number
#' (falling back to alphabetical order when a version has no digits). The
#' first time it is resolved for a key, a message says which version was
#' chosen and the result is cached for the session; `codeminer_status()`
#' lists both the options in force and those resolved versions.
#'
#' @param type One of `"lookup"`, `"relationship"` or `"mapping"`.
#' @param key The code type, or `"from > to"` pair, to resolve for.
#' @return A single version string, or `"latest"` when the option gives none
#'   for this key.
#' @details
#' A malformed option (not character, a version without a name, `NA` or
#' empty strings, a mapping key without exactly one `>`) aborts with class
#' `codeminer_version_option_invalid` at the first query that reads it.
#' A key or version that matches no registered table warns once per option
#' value, class `codeminer_version_option_unmatched`; the query then uses
#' the latest version (unknown key) or errors (unknown version for a known
#' key). See `vignette("configure-queries")`.
#' @examples
#' \dontrun{
#' options(codeminer.lookup_version = c("SNOMED CT" = "uk_sct2mo_43.1.0"))
#' option_version("lookup", "SNOMED CT") # "uk_sct2mo_43.1.0"
#' option_version("lookup", "ICD-10") # "latest"
#' }
#' @export
#' @family Workbench management
option_version <- function(type, key) {
  type <- rlang::arg_match(type, c("lookup", "relationship", "mapping"))
  if (is.null(key)) {
    return("latest")
  }
  version_for_key(option_versions(type), type, key)
}

#' Look up one key in a validated version setting
#'
#' @param value `NULL` or a named character vector, as returned by
#'   `validate_version_option()`.
#' @return A version string, or `"latest"` when `value` gives none for `key`.
#' @keywords internal
#' @noRd
version_for_key <- function(value, type, key) {
  keys <- key
  if (identical(type, "mapping")) {
    keys <- c(normalize_mapping_key(key), reverse_mapping_key(key))
  }
  hit <- keys[keys %in% names(value)]
  if (length(hit) == 0) {
    return("latest")
  }
  unname(value[[hit[[1]]]])
}

version_option_name <- function(type) {
  c(
    lookup = "codeminer.lookup_version",
    relationship = "codeminer.relationship_version",
    mapping = "codeminer.map_version"
  )[[type]]
}

version_meta_cols <- function(type) {
  switch(
    type,
    lookup = list(key = "code_type", version = "lookup_version"),
    relationship = list(key = "code_type", version = "relationship_version"),
    mapping = list(
      key = c("from_code_type", "to_code_type"),
      version = "map_version"
    )
  )
}

#' Read, validate and cache one `codeminer.*_version` option
#'
#' Validation and the registered-tables check run once per distinct option
#' value; the cache is dropped on connect and disconnect so a new database
#' re-validates. The check is skipped (and nothing cached) while no metadata
#' is loaded.
#'
#' @return `NULL` when unset or `"latest"`, else a fully named character
#'   vector (per key), trimmed and with mapping keys normalised.
#' @keywords internal
#' @noRd
option_versions <- function(type) {
  name <- version_option_name(type)
  raw <- getOption(name)
  if (is.null(raw) || identical(raw, "latest")) {
    return(NULL)
  }

  cache <- .codeminer_env$option_versions[[type]]
  if (!is.null(cache) && identical(cache$raw, raw)) {
    return(cache$validated)
  }

  validated <- validate_version_option(
    raw,
    type,
    call = rlang::call2("getOption", name)
  )
  if (check_version_option_registered(validated, type)) {
    cache <- .codeminer_env$option_versions
    if (is.null(cache)) {
      cache <- list()
    }
    cache[[type]] <- list(raw = raw, validated = validated)
    .codeminer_env$option_versions <- cache
  }
  validated
}

#' Drop the cached validation of the `codeminer.*_version` options
#' @keywords internal
#' @noRd
clear_option_versions_cache <- function() {
  if (exists("option_versions", envir = .codeminer_env)) {
    rm("option_versions", envir = .codeminer_env)
  }
  invisible()
}

#' Validate a version option, settings file entry or version argument
#'
#' @param x The value to check.
#' @param name,noun What `x` is, for error messages.
#' @param allow_unnamed Whether one unnamed version string is accepted, to
#'   mean that version for every key. Only the version arguments of
#'   [get_col_filters()] allow it; an option or a settings file must name the
#'   table each version applies to.
#' @return `NULL` for the single string `"latest"`, else a character vector,
#'   trimmed and with mapping keys normalised: fully named, or one unnamed
#'   string where `allow_unnamed` is `TRUE`.
#' @keywords internal
#' @noRd
validate_version_option <- function(
  x,
  type,
  call = rlang::caller_env(),
  name = version_option_name(type),
  noun = "option",
  allow_unnamed = FALSE
) {
  example_key <- if (identical(type, "mapping")) {
    "Read v3 > ICD-10"
  } else {
    "ICD-10"
  }
  abort <- function(...) {
    codeminer_abort(
      c(
        "Invalid {.code {name}} {noun}.",
        ...,
        "i" = paste0(
          if (allow_unnamed) {
            "Use one version string for every key, or a named character vector"
          } else {
            "Use a named character vector"
          },
          " keyed by code type",
          if (identical(type, "mapping")) " ({.val from > to})" else "",
          ". See {.fun option_version}."
        )
      ),
      class = "codeminer_version_option_invalid",
      call = call
    )
  }

  # A named list (e.g. from jsonlite::fromJSON()) of single strings is fine
  if (is.list(x)) {
    scalar_strings <- vapply(
      x,
      function(v) is.character(v) && length(v) == 1,
      logical(1)
    )
    if (length(x) == 0 || !all(scalar_strings)) {
      abort("x" = "A list must hold one version string per element.")
    }
    x <- unlist(x)
  }
  if (!is.character(x) || length(x) == 0) {
    abort("x" = "Must be a character vector; got {.obj_type_friendly {x}}.")
  }
  if (anyNA(x) || !all(nzchar(trimws(x)))) {
    abort("x" = "Version strings must not be {.code NA} or empty.")
  }
  x <- trimws(x)

  if (is.null(names(x))) {
    if (identical(x, "latest")) {
      return(NULL)
    }
    if (allow_unnamed && length(x) == 1) {
      return(x)
    }
    if (allow_unnamed) {
      abort(
        "x" = "An unnamed value must be a single version string.",
        "i" = "Name the elements to set versions per key."
      )
    }
    # nolint next: object_usage_linter.
    example <- paste0("c(\"", example_key, "\" = \"", x[[1]], "\")")
    abort(
      "x" = paste0(
        "A version must name the table it applies to; got {.val {x}} ",
        "without a name."
      ),
      "i" = "For example, {.code {example}}.",
      "i" = "Only {.val latest} can be given without a name."
    )
  }

  nms <- trimws(names(x))
  if (!all(nzchar(nms))) {
    abort("x" = "Every element must be named.")
  }
  if (identical(type, "mapping")) {
    nms <- vapply(
      nms,
      normalize_mapping_key,
      character(1),
      call = call,
      USE.NAMES = FALSE
    )
  }
  if (anyDuplicated(nms)) {
    abort("x" = "Keys must be unique: {.val {unique(nms[duplicated(nms)])}}.")
  }
  names(x) <- nms
  x
}

#' Warn once when a version option names an unknown key or version
#'
#' Lenient: an unknown key is simply never used (that key resolves to
#' latest); an unknown version for a known key will error at the query.
#' Both are called out here, once per option value.
#'
#' @return `TRUE` when metadata was available to check against.
#' @keywords internal
#' @noRd
check_version_option_registered <- function(option, type) {
  meta <- .codeminer_env$metadata[[type]]
  if (is.null(meta)) {
    return(FALSE)
  }
  cols <- version_meta_cols(type)
  name <- version_option_name(type)

  meta_keys <- metadata_keys(meta, type)
  rows_for <- function(key) {
    if (identical(type, "mapping")) {
      meta_keys == key | meta_keys == reverse_mapping_key(key)
    } else {
      meta_keys == key
    }
  }

  bullets <- character()
  for (key in names(option)) {
    rows <- rows_for(key)
    version <- option[[key]]
    if (!any(rows)) {
      bullets <- c(
        bullets,
        "x" = escape_cli(cli::format_inline(
          "No registered {type} table keyed {.val {key}}. Registered keys: {.val {unique(meta_keys)}}."
        ))
      )
    } else if (
      !identical(version, "latest") &&
        !version %in% meta[[cols$version]][rows]
    ) {
      bullets <- c(
        bullets,
        "x" = escape_cli(cli::format_inline(
          paste0(
            "No {type} table for {.val {key}} has version {.val {version}}. ",
            "Registered: {.val {meta[[cols$version]][rows]}}."
          )
        ))
      )
    }
  }

  if (length(bullets) > 0) {
    codeminer_warn(
      c(
        "!" = "Some entries of {.code {name}} do not match the registered tables:",
        bullets,
        "i" = "An unknown key is ignored (that key resolves to latest); an unknown version errors at the query.",
        "i" = "See {.code get_codeminer_metadata(\"{type}\")} for the registered tables."
      ),
      class = "codeminer_version_option_unmatched"
    )
  }
  TRUE
}

#' Normalise one mapping key to canonical "from > to" form
#' @keywords internal
#' @noRd
normalize_mapping_key <- function(key, call = rlang::caller_env()) {
  parts <- trimws(strsplit(key, ">", fixed = TRUE)[[1]])
  if (length(parts) != 2 || !all(nzchar(parts))) {
    codeminer_abort(
      "Mapping key {.val {key}} must be in {.val from > to} format.",
      class = "codeminer_version_option_invalid",
      call = call
    )
  }
  paste(parts, collapse = " > ")
}

#' The same mapping key in the other direction, or `NA` if malformed
#' @keywords internal
#' @noRd
reverse_mapping_key <- function(key) {
  parts <- trimws(strsplit(key, ">", fixed = TRUE)[[1]])
  if (length(parts) != 2) {
    return(NA_character_)
  }
  paste(rev(parts), collapse = " > ")
}

# --- Cache of resolved "latest" versions -----------------------------------------

#' Forget the version "latest" resolved to for one key
#'
#' Called when a table is added or removed for the key, so the next query
#' re-resolves (and re-announces) the latest version.
#' @keywords internal
#' @noRd
drop_latest_version <- function(type, key) {
  cache <- .codeminer_env$latest_versions
  if (!is.null(cache[[type]][[key]])) {
    cache[[type]][[key]] <- NULL
    .codeminer_env$latest_versions <- cache
  }
  invisible()
}

# --- Versions registered in the metadata -----------------------------------------

#' The key of each metadata row
#'
#' Code types for lookup and relationship tables, `"from > to"` (in the
#' registered direction) for mappings.
#' @keywords internal
#' @noRd
metadata_keys <- function(meta, type) {
  if (identical(type, "mapping")) {
    paste(meta$from_code_type, ">", meta$to_code_type)
  } else {
    meta[[version_meta_cols(type)$key]]
  }
}

#' Flag the latest registered version of each table
#'
#' Adds a logical `is_latest` column to a metadata data frame: `TRUE` on the
#' row whose version the "latest" rule picks among the rows sharing its key,
#' `FALSE` on the others. Computed from the rows given, so nothing is stored
#' and the version options and this session's resolved versions play no part.
#' @keywords internal
#' @noRd
add_is_latest <- function(meta, type) {
  if (nrow(meta) == 0) {
    meta$is_latest <- logical()
    return(meta)
  }
  versions <- meta[[version_meta_cols(type)$version]]
  keys <- metadata_keys(meta, type)
  latest <- purrr::map_chr(split(versions, keys), select_latest_version)
  meta$is_latest <- !is.na(versions) & versions == unname(latest[keys])
  meta
}

#' Versions registered for one key, from the metadata cache
#' @keywords internal
#' @noRd
registered_versions <- function(type, key) {
  meta <- .codeminer_env$metadata[[type]]
  if (is.null(meta) || nrow(meta) == 0) {
    return(character())
  }
  meta[[version_meta_cols(type)$version]][metadata_keys(meta, type) == key]
}

#' The version "latest" resolves to for one key, without side effects
#'
#' Uses the version this session already resolved (so it agrees with the
#' queries that ran), else applies the "latest" rule to the registered
#' versions. Unlike query-time resolution it prints no message and writes
#' nothing to the cache. The version options are not consulted.
#'
#' @param key A code type, or a `"from > to"` pair in the registered
#'   direction.
#' @return A version string, or `NA` when nothing is registered for `key`.
#' @keywords internal
#' @noRd
latest_version_for <- function(type, key) {
  cached <- .codeminer_env$latest_versions[[type]][[key]]
  if (!is.null(cached)) {
    return(cached)
  }
  versions <- registered_versions(type, key)
  if (length(versions) == 0) {
    return(NA_character_)
  }
  select_latest_version(versions)
}

#' The version a query would use for one key
#'
#' A concrete version from `value` (a validated version argument of
#' [get_col_filters()]) wins, then the version option's entry, then latest,
#' matching query-time resolution. Unlike the options, the argument may be
#' one unnamed string, which is that version for every key.
#' @keywords internal
#' @noRd
resolve_table_version <- function(type, key, value = NULL) {
  version <- if (!is.null(value) && is.null(names(value))) {
    unname(value)
  } else {
    version_for_key(value, type, key)
  }
  if (identical(version, "latest")) {
    version <- option_version(type, key)
  }
  if (identical(version, "latest")) {
    version <- latest_version_for(type, key)
  }
  version
}

#' The registered column-filter specification of one table version
#'
#' @return The deserialised `col_filters` (a list of column specs), or `NULL`
#'   when the version is not registered or registers no filters.
#' @keywords internal
#' @noRd
col_filter_spec_for <- function(type, key, version) {
  meta <- .codeminer_env$metadata[[type]]
  if (is.null(meta) || nrow(meta) == 0) {
    return(NULL)
  }
  rows <- metadata_keys(meta, type) == key &
    meta[[version_meta_cols(type)$version]] == version
  if (!any(rows)) {
    return(NULL)
  }
  deserialise_col_filters(meta$col_filters[which(rows)[[1]]])
}
