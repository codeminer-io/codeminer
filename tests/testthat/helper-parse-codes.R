# The implementation of parse_codes() before it was vectorised, kept unchanged
# as the reference the current one is tested against. It handles one code at a
# time, so it is slow on long vectors.
parse_codes_reference <- function(codes_vec) {
  # First, expand any strings that contain ||
  codes_expanded <- codes_vec |>
    purrr::map(\(x) {
      if (stringr::str_detect(x, "\\|\\|")) {
        split_double_pipe(x)
      } else {
        x
      }
    }) |>
    purrr::flatten_chr()

  codes_expanded <- codes_expanded |>
    stringr::str_trim() |>
    (\(x) x[nzchar(x)])()

  if (length(codes_expanded) == 0) {
    return(as_codelist(tibble::tibble(
      code = character(),
      description = character(),
      code_type = character()
    )))
  }

  # Extract: code << optional comment >>
  parsed <- codes_expanded |>
    purrr::map(\(x) {
      m <- stringr::str_match(x, "^([^< ]+)\\s*(?:<<\\s*(.*?)\\s*>>)?$")
      tibble::tibble(
        code = m[, 2],
        description = if (!is.na(m[, 3])) m[, 3] else NA_character_,
        code_type = NA_character_
      )
    }) |>
    dplyr::bind_rows()

  as_codelist(parsed)
}
