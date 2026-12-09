#' Read the NHSBSA BNF-SNOMED mapping file into a mapping table
#'
#' Reads the NHS Business Services Authority (NHSBSA) BNF-SNOMED/DM+D mapping
#' zip file and returns a structured mapping table for use with CodeMiner.
#'
#' @param path Path to the NHSBSA BNF-SNOMED mapping zip file. Default uses
#'   [get_nhsbsa_bnf_snomed()] to download the file.
#' @param version Character string for the version label (default: `"v0"`).
#' @param source Character string for the data source URL or description.
#'
#' @return A named list with element `bnf_dmd`, containing:
#'   * `mapping`: a list with `table` (data frame) and `metadata` (list)
#'
#' @seealso [add_nhsbsa_bnf_snomed()], [get_nhsbsa_bnf_snomed()]
#' @export
#' @examples
#' \dontrun{
#' path <- get_nhsbsa_bnf_snomed()
#' result <- read_nhsbsa_bnf_snomed(path)
#' result$bnf_dmd$mapping$table
#' }
read_nhsbsa_bnf_snomed <- function(
  path = get_nhsbsa_bnf_snomed(),
  version = "v0",
  source = "https://www.nhsbsa.nhs.uk/prescription-data/understanding-our-data/bnf-snomed-mapping"
) {
  # Extract into a temp directory
  # Extract into a fresh folder on each call, so a second release read in
  # the same session never lands next to the first, and remove it on exit.
  extract_dir <- tempfile("codeminer_nhsbsa_extract")
  dir.create(extract_dir, recursive = TRUE)
  on.exit(unlink(extract_dir, recursive = TRUE), add = TRUE)

  utils::unzip(path, exdir = extract_dir, overwrite = TRUE)

  extracted_files <- list.files(extract_dir, full.names = TRUE)
  xlsx_files <- extracted_files[grepl(
    "\\.xlsx?$",
    extracted_files,
    ignore.case = TRUE
  )]

  if (length(xlsx_files) == 0) {
    cli::cli_abort(c(
      "x" = "No Excel file found in the NHSBSA BNF-SNOMED zip archive.",
      "i" = "Expected a single .xlsx file."
    ))
  }

  if (length(xlsx_files) > 1) {
    cli::cli_abort(c(
      "x" = "Multiple Excel files found in the NHSBSA BNF-SNOMED zip archive.",
      "i" = "Found: {.file {basename(xlsx_files)}}"
    ))
  }

  bnf_dmd <- readxl::read_excel(xlsx_files[[1]])

  # Normalise column names: lower case, remove special characters, strip "plus_"
  col_names <- names(bnf_dmd)
  col_names <- tolower(col_names)
  col_names <- stringr::str_replace_all(col_names, "[^a-z0-9_]", "_")
  col_names <- stringr::str_replace_all(col_names, "_+", "_")
  col_names <- stringr::str_remove_all(col_names, "^_|_$")
  col_names <- stringr::str_remove_all(col_names, "plus_")
  names(bnf_dmd) <- col_names

  # dm+d codes are SNOMED CT concept IDs (the UK drug extension), so the mapping
  # target is typed as "SNOMED CT" to chain to the SNOMED CT lookup. The dm+d
  # subset can be isolated via the SNOMED lookup's `moduleId_concept` filter.
  meta <- mapping_metadata(
    from_code_type = "BNF",
    to_code_type = "SNOMED CT",
    map_version = version,
    from_col = "bnf_code",
    to_col = "snomed_code",
    map_source = source
  )

  list(
    bnf_dmd = list(
      mapping = list(
        table = bnf_dmd,
        metadata = meta
      )
    )
  )
}
