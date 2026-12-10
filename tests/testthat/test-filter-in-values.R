# filter_in_values() has two paths: `%in%` for a short set of values and a
# join against a temporary view for a long one. The tests run both on the
# same inputs and expect the same rows.

suppressMessages(create_dummy_database(.local = TRUE))

sorted_rows <- function(x) {
  x <- as.data.frame(x)
  x <- x[do.call(order, unname(as.list(x))), , drop = FALSE]
  rownames(x) <- NULL
  x
}

local_values_table <- function(.envir = parent.frame()) {
  con <- DBI::dbConnect(duckdb::duckdb())
  withr::defer(DBI::dbDisconnect(con, shutdown = TRUE), envir = .envir)
  DBI::dbWriteTable(
    con,
    "t",
    data.frame(
      code = c("a", "b", "b", "c", NA, "d", "e"),
      n = 1:7,
      keep = c(TRUE, TRUE, FALSE, TRUE, TRUE, FALSE, TRUE)
    )
  )
  con
}

codeminer_value_views <- function(con) {
  DBI::dbGetQuery(
    con,
    "SELECT view_name FROM duckdb_views() WHERE view_name LIKE 'codeminer_values_%'"
  )$view_name
}

# Run `fn` with every code list matched by `%in%`, then with every code list
# matched by a join, and return both results with their warnings.
both_paths <- function(fn) {
  run <- function(max_inline) {
    local_mocked_bindings(filter_in_values_max_inline = \() max_inline)
    warnings <- character()
    result <- withCallingHandlers(
      fn(),
      warning = \(w) {
        warnings <<- c(warnings, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )
    list(result = result, warnings = sort(warnings))
  }
  list(inline = run(Inf), join = run(0L))
}

expect_same_on_both_paths <- function(fn, label) {
  out <- both_paths(fn)
  expect_identical(
    sorted_rows(out$join$result),
    sorted_rows(out$inline$result),
    label = paste(label, "(join)"),
    expected.label = paste(label, "(%in%)")
  )
  expect_identical(
    out$join$warnings,
    out$inline$warnings,
    label = paste(label, "warnings (join)"),
    expected.label = paste(label, "warnings (%in%)")
  )
  expect_identical(
    codeminer_value_views(.codeminer_env$con),
    character(),
    label = paste(label, "temporary views left behind")
  )
}

# The helper ------------------------------------------------------------------

test_that("filter_in_values() returns the same rows on both paths", {
  con <- local_values_table()
  tbl <- dplyr::tbl(con, "t")
  cases <- list(
    "plain values" = c("a", "c"),
    "a value on several rows" = "b",
    "duplicated values" = c("b", "b", "a", "a"),
    "NA among the values" = c("a", NA),
    "only NA" = NA_character_,
    "values not in the table" = c("zz", "yy"),
    "present and absent values" = c("a", "zz"),
    "every value" = c("a", "b", "c", "d", "e"),
    "no values" = character()
  )
  purrr::iwalk(cases, \(values, name) {
    inline <- filter_in_values(tbl, "code", values, max_inline = Inf) |>
      dplyr::collect()
    join <- filter_in_values(tbl, "code", values, max_inline = 0L) |>
      dplyr::collect()
    expect_identical(sorted_rows(join), sorted_rows(inline), label = name)
  })
})

test_that("filter_in_values() never matches a missing value in the column", {
  con <- local_values_table()
  tbl <- dplyr::tbl(con, "t")
  join <- filter_in_values(tbl, "code", c("a", NA), max_inline = 0L) |>
    dplyr::collect()
  expect_identical(join$code, "a")
})

test_that("filter_in_values() keeps filters already on the table, and later ones", {
  con <- local_values_table()
  tbl <- dplyr::tbl(con, "t") |>
    dplyr::filter(.data$keep) |>
    dplyr::select(id = "code", "n")
  result <- purrr::map(c(Inf, 0), \(max_inline) {
    filter_in_values(tbl, "id", c("a", "b", "d"), max_inline = max_inline) |>
      dplyr::filter(.data$n > 1) |>
      dplyr::collect() |>
      sorted_rows()
  })
  expect_identical(result[[2]], result[[1]])
  expect_identical(result[[2]], data.frame(id = "b", n = 2L))
})

test_that("filter_in_values() switches to a join above max_inline", {
  con <- local_values_table()
  tbl <- dplyr::tbl(con, "t")
  inline_sql <- dbplyr::sql_render(
    filter_in_values(tbl, "code", c("a", "b"), max_inline = 2L)
  )
  join_sql <- dbplyr::sql_render(
    filter_in_values(tbl, "code", c("a", "b", "c"), max_inline = 2L)
  )
  expect_match(inline_sql, "IN \\(")
  expect_no_match(inline_sql, "codeminer_values_")
  expect_match(join_sql, "codeminer_values_")
  expect_no_match(join_sql, "'a'")
  # A correlated subquery makes DuckDB hold the whole table in memory.
  expect_no_match(join_sql, "EXISTS")
})

test_that("filter_in_values() removes its view when the caller exits", {
  con <- local_values_table()
  tbl <- dplyr::tbl(con, "t")

  during <- NULL
  caller <- function() {
    out <- filter_in_values(tbl, "code", c("a", "b"), max_inline = 0L) |>
      dplyr::collect()
    during <<- codeminer_value_views(con)
    out
  }
  caller()
  expect_length(during, 1)
  expect_identical(codeminer_value_views(con), character())

  failing_caller <- function() {
    filter_in_values(tbl, "code", c("a", "b"), max_inline = 0L)
    stop("deliberate")
  }
  expect_error(failing_caller(), "deliberate")
  expect_identical(codeminer_value_views(con), character())
})

test_that("filter_in_values() views are private to their connection", {
  path <- withr::local_tempfile(fileext = ".duckdb")
  drv <- duckdb::duckdb(path)
  con1 <- DBI::dbConnect(drv)
  con2 <- DBI::dbConnect(drv)
  withr::defer({
    DBI::dbDisconnect(con2)
    DBI::dbDisconnect(con1, shutdown = TRUE)
  })
  DBI::dbWriteTable(con1, "t", data.frame(code = c("a", "b")))

  caller <- function() {
    out <- filter_in_values(
      dplyr::tbl(con1, "t"),
      "code",
      "a",
      max_inline = 0L
    ) |>
      dplyr::collect()
    list(
      rows = out,
      own = codeminer_value_views(con1),
      other = codeminer_value_views(con2)
    )
  }
  seen <- caller()
  expect_identical(seen$rows$code, "a")
  expect_length(seen$own, 1)
  expect_identical(seen$other, character())
})

test_that("the join path leaves a read-only database file untouched", {
  path <- withr::local_tempfile(fileext = ".duckdb")
  con <- DBI::dbConnect(duckdb::duckdb(path))
  DBI::dbWriteTable(con, "t", data.frame(code = c("a", "b", "c")))
  DBI::dbDisconnect(con, shutdown = TRUE)
  before <- unname(tools::md5sum(path))

  con <- DBI::dbConnect(duckdb::duckdb(path, read_only = TRUE))
  result <- (\() {
    filter_in_values(
      dplyr::tbl(con, "t"),
      "code",
      c("a", "c"),
      max_inline = 0L
    ) |>
      dplyr::collect()
  })()
  DBI::dbDisconnect(con, shutdown = TRUE)

  expect_setequal(result$code, c("a", "c"))
  expect_identical(unname(tools::md5sum(path)), before)
})

# The functions that use it -----------------------------------------------------

test_that("CODES() gives the same result with a join", {
  expect_same_on_both_paths(
    \() CODES("E10", "E11", "not_a_code", type = "ICD-10"),
    "CODES()"
  )
})

test_that("CHILDREN(), PARENTS() and the depth-limited forms give the same result with a join", {
  expect_same_on_both_paths(
    \() CHILDREN("E10", "E11", type = "ICD-10"),
    "CHILDREN()"
  )
  expect_same_on_both_paths(
    \() PARENTS("E10", "E11", type = "ICD-10"),
    "PARENTS()"
  )
  expect_same_on_both_paths(
    \() N_CHILDREN("E10", type = "ICD-10", depth = 1),
    "N_CHILDREN()"
  )
  expect_same_on_both_paths(
    \() N_PARENTS("E10", type = "ICD-10", depth = 1),
    "N_PARENTS()"
  )
  expect_same_on_both_paths(
    \() CHILDREN("E10", "not_a_code", type = "ICD-10"),
    "CHILDREN() with a code that isn't in the table"
  )
})

test_that("DESCRIPTION() gives the same result with a join", {
  expect_same_on_both_paths(
    \() DESCRIPTION("diab", type = "ICD-10"),
    "DESCRIPTION()"
  )
})

test_that("MAP() gives the same result with a join", {
  codes <- CODES("E10", "E11", type = "ICD-10")$code
  expect_same_on_both_paths(
    \() MAP(codes, "not_a_code", from = "ICD-10", to = "Read v3"),
    "MAP()"
  )
})

test_that("get_relationship_tree() gives the same result with a join", {
  as_one_table <- function(tree) {
    rbind(
      data.frame(
        part = "node",
        a = tree$nodes$code,
        b = tree$nodes$term,
        c = as.character(tree$nodes$in_input_set)
      ),
      data.frame(
        part = rep("edge", nrow(tree$edges)),
        a = tree$edges$parent,
        b = tree$edges$child,
        c = rep(NA_character_, nrow(tree$edges))
      )
    )
  }
  expect_same_on_both_paths(
    \() as_one_table(get_relationship_tree("E10", type = "ICD-10")),
    "get_relationship_tree()"
  )
  family <- CHILDREN("E10", "E11", type = "ICD-10")$code
  expect_same_on_both_paths(
    \() {
      as_one_table(get_relationship_tree(
        family,
        type = "ICD-10",
        expand_to_descendants = FALSE
      ))
    },
    "get_relationship_tree() without expansion"
  )
})

# Several processes ---------------------------------------------------------------

test_that("two R processes can use the join path on one database at the same time", {
  skip_on_cran()
  skip_if_not_installed("callr")
  skip_if_not_installed("pkgload")

  db_path <- local_build_temp_dummy_database()
  # Under devtools::test() the package is loaded from source, not installed.
  pkg_path <- if (pkgload::is_dev_package("codeminer")) {
    pkgload::pkg_path()
  } else {
    NULL
  }

  worker <- function(db_path, pkg_path, codes, n) {
    if (is.null(pkg_path)) {
      library(codeminer)
    } else {
      pkgload::load_all(pkg_path, quiet = TRUE)
    }
    # Every code list goes through a temporary view.
    utils::assignInNamespace(
      "filter_in_values_max_inline",
      function() 0L,
      ns = "codeminer"
    )
    suppressMessages(codeminer_connect(main = db_path))
    con <- get(".codeminer_env", asNamespace("codeminer"))$con
    results <- lapply(seq_len(n), function(i) {
      suppressMessages(sort(CHILDREN(codes, type = "ICD-10")$code))
    })
    views <- DBI::dbGetQuery(
      con,
      "SELECT view_name FROM duckdb_views() WHERE view_name LIKE 'codeminer_values_%'"
    )$view_name
    list(results = results, views = views)
  }

  inputs <- list("E10", "E11")
  expected <- purrr::map(inputs, \(codes) {
    suppressMessages(sort(CHILDREN(codes, type = "ICD-10")$code))
  })
  expect_false(identical(expected[[1]], expected[[2]]))

  n <- 15
  processes <- purrr::map(inputs, \(codes) {
    callr::r_bg(worker, args = list(db_path, pkg_path, codes, n))
  })
  purrr::walk(processes, \(p) p$wait(timeout = 120000))
  expect_false(any(purrr::map_lgl(processes, \(p) p$is_alive())))
  out <- purrr::map(processes, \(p) p$get_result())

  purrr::walk2(out, expected, \(o, e) {
    expect_length(o$results, n)
    expect_true(all(purrr::map_lgl(o$results, \(r) identical(r, e))))
    expect_identical(o$views, character())
  })
})
