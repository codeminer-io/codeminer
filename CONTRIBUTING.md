# Contributing to codeminer

Thanks for considering contributing to codeminer!

## Questions, bugs and ideas

- **Ask a question:** check the
  [documentation](https://codeminer-io.github.io/codeminer/) first.
  Still stuck? Post your question as an [issue on
  GitHub](https://github.com/codeminer-io/codeminer/issues/new).
- **Report a bug:** open an
  [issue](https://github.com/codeminer-io/codeminer/issues/new) with a
  minimal reproducible example (ideally made with
  [reprex](https://reprex.tidyverse.org/)), your operating system and
  the output of
  [`sessionInfo()`](https://rdrr.io/r/utils/sessionInfo.html).
- **Propose an idea:** check the [issue
  list](https://github.com/codeminer-io/codeminer/issues) to see whether
  it has been suggested already. If not, open an
  [issue](https://github.com/codeminer-io/codeminer/issues/new)
  explaining how it would work, and keep the scope as narrow as
  possible.

For anything more than a small fix, please open an issue to discuss the
change before starting on a pull request.

## Development setup

Install a [recent version of R](https://www.r-project.org/) (`>= 4.5.0`)
and [`pak`](https://pak.r-lib.org/):

``` r

install.packages("pak")
```

[RStudio](https://posit.co/download/rstudio-desktop/) is recommended but
not required. We format code with
[air](https://posit-dev.github.io/air/), which runs from the command
line or inside your IDE, and lint with [lintr](https://lintr.r-lib.org/)
([editor set-up](https://lintr.r-lib.org/articles/editors.html)).

1.  Clone the repository:
    `git clone https://github.com/codeminer-io/codeminer.git`

2.  Install the development dependencies from a fresh R session in the
    `codeminer` directory:

    ``` r

    pak::local_install_dev_deps()
    ```

3.  Create a branch named `<username>/<my-feature-branch>`:
    `git checkout -b <username>/<my-feature-branch>`

## Making a change

- Use UK English in code, comments and documentation (e.g. “behaviour”,
  “summarise”).
- Add or update tests with [testthat](https://testthat.r-lib.org/) and
  run them with `devtools::test()`.
- If you change roxygen comments, regenerate the documentation with
  `devtools::document()`.
- Format the code with `air format .` and fix any issues
  `lintr::lint_package()` reports.
- Run `devtools::check()` and fix any errors, warnings and notes.
- If your change alters **how data is stored** in a codeminer database,
  bump `current_schema_version()` in `R/schema.R`. The [developer
  guide](https://codeminer-io.github.io/codeminer/articles/developer-guide.html#schema-versioning)
  explains when a bump is needed and when it isn’t.
- Add a bullet to `NEWS.md` for a user-facing change.

Then push your branch and open a [pull
request](https://github.com/codeminer-io/codeminer/pulls) against
`main`.

For more on R package development, see the [R
Packages](https://r-pkgs.org/) book.
