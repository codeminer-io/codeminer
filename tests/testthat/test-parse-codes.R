# parse_codes() is compared with parse_codes_reference(), the implementation
# before it was vectorised (helper-parse-codes.R).

parse_codes_cases <- function() {
  list(
    "plain code" = "E10",
    "several plain codes" = c("E10", "E11", "73211009"),
    "two codes in one string" = "E10 || E11",
    "three codes in one string" = "E10 || E11 || E12",
    "no spaces around ||" = "E10||E11",
    "comment" = "E10 << Type 1 diabetes >>",
    "comment without spaces" = "E10<<x>>",
    "comment with extra spaces" = "E10 <<   spaced   comment   >>",
    "empty comment" = "E10 <<>>",
    "blank comment" = "E10 <<  >>",
    "nested <<" = "E10 << has << nested >> >>",
    "comment then trailing text" = "E10 << a >> trailing",
    "comment with no code" = "<< only comment >>",
    "comments and ||" = "E10 << Type 1 >> || E11 << Type 2 >>",
    "comment on one side of ||" = "E10 || E11 << Type 2 >>",
    "code containing a space" = "A B",
    "code with a dot" = "X40.1",
    "leading and trailing whitespace" = c("  E10", "E11  ", "  E12  "),
    "empty and blank strings" = c("E10", "", "   ", "E11"),
    "only empty strings" = c("", "  "),
    "|| alone" = "||",
    "|| at the end" = "E10 || ",
    "|| at the start" = " || E10",
    "empty part between ||" = "E10 || || E11",
    "newlines inside a || string" = "E10 ||\nE11\n|| E12",
    "newline inside a comment" = "E10 << multi\nline >>",
    "tab around a code" = "\tE10\t",
    "mixed vector" = c(
      "73211009 << Diabetes mellitus >>",
      "44054006",
      "E10 || E11 << Type 2 >> || E12",
      "",
      "A B",
      "E13<<c>>"
    ),
    "zero-length input" = character(0)
  )
}

test_that("parse_codes() matches the reference on hand-written cases", {
  cases <- parse_codes_cases()
  purrr::iwalk(cases, \(x, name) {
    expect_identical(parse_codes(x), parse_codes_reference(x), label = name)
  })
})

test_that("parse_codes() matches the reference on generated inputs", {
  withr::local_seed(20261209)
  codes <- c("E10", "E11.9", "73211009", "A B", "X40.1", "G30", "0212000B0")
  comments <- c(
    "",
    " << Type 1 >>",
    "<<x>>",
    " <<  spaced  >>",
    " <<>>",
    " << a >> b"
  )
  one <- function() {
    paste0(sample(codes, 1), sample(comments, 1))
  }
  element <- function() {
    n <- sample(c(1, 1, 1, 2, 3), 1)
    sep <- sample(c(" || ", "||", " ||\n"), 1)
    pad <- sample(c("", " ", "  "), 1)
    paste0(
      pad,
      paste(purrr::map_chr(seq_len(n), \(i) one()), collapse = sep),
      pad
    )
  }
  purrr::walk(seq_len(300), \(i) {
    x <- purrr::map_chr(seq_len(sample(0:8, 1)), \(j) element())
    if (sample(5, 1) == 1) {
      x <- c(x, sample(c("", "  ", "||"), 1))
    }
    expect_identical(
      parse_codes(x),
      parse_codes_reference(x),
      label = paste0(
        "generated input ",
        i,
        ": ",
        paste(deparse(x), collapse = "")
      )
    )
  })
})

test_that("parse_codes() keeps input order and returns a codelist", {
  result <- parse_codes(c("C3", "A1 || B2 << two >>", "D4"))
  expect_s3_class(result, "codeminer_codelist")
  expect_identical(result$code, c("C3", "A1", "B2", "D4"))
  expect_identical(result$description, c(NA, NA, "two", NA))
  expect_identical(result$code_type, rep(NA_character_, 4))
})

test_that("parse_codes() aborts on NA input", {
  expect_error(
    parse_codes(c("E10", NA)),
    class = "codeminer_na_code_input"
  )
  expect_error(
    parse_codes(NA_character_),
    class = "codeminer_na_code_input"
  )
  # The reference failed on NA too, with a base R error.
  expect_error(parse_codes_reference(c("E10", NA)))
})

test_that("an NA code is reported against the function the user called", {
  local_build_temp_dummy_database()
  err <- expect_error(
    CODES(c("E10", NA), type = "ICD-10"),
    class = "codeminer_na_code_input"
  )
  expect_match(deparse(err$call), "CODES")
})

test_that("parse_codes() is fast on a long vector", {
  # The reference takes about 0.2 ms a code (20 s here); the vectorised
  # version well under a second. A generous limit, so slow machines pass.
  codes <- as.character(seq_len(100000))
  elapsed <- system.time(result <- parse_codes(codes))[["elapsed"]]
  expect_identical(result$code, codes)
  expect_lt(elapsed, 5)
})

test_that("collect_codes_input() matches the reference on a long mixed vector", {
  withr::local_seed(1)
  codes <- as.character(sample.int(1e6, 5000))
  codes[1:50] <- paste(codes[1:50], "<< a comment >>")
  codes[51:80] <- paste(codes[51:80], "||", codes[81:110])
  expect_identical(
    collect_codes_input(codes)$codes,
    parse_codes_reference(codes)$code
  )
})
