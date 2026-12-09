
<!-- README.md is generated from README.Rmd. Please edit that file -->

# codeminer <a href="https://codeminer-io.github.io/codeminer/"><img src="man/figures/logo.png" align="right" height="139" alt="codeminer website" /></a>

<!-- badges: start -->

[![R-CMD-check](https://github.com/codeminer-io/codeminer/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/codeminer-io/codeminer/actions/workflows/R-CMD-check.yaml)
[![codecov](https://codecov.io/gh/codeminer-io/codeminer/graph/badge.svg?token=AO69EQDLKI)](https://codecov.io/gh/codeminer-io/codeminer)
[![pkgdown](https://github.com/codeminer-io/codeminer/workflows/pkgdown/badge.svg)](https://github.com/codeminer-io/codeminer/actions)
[![Project Status: WIP – Initial development is in progress, but there
has not yet been a stable, usable release suitable for the
public.](https://www.repostatus.org/badges/latest/wip.svg)](https://www.repostatus.org/#wip)
<!-- badges: end -->

codeminer helps you build lists of clinical codes for research with
electronic health records. It keeps the code systems you need (SNOMED
CT, ICD-10, Read codes, OPCS-4, BNF and others) in a local DuckDB
database, and gives you a few functions to search them, walk their
hierarchies and map between them.

You build the database from the sources you need: mainly [NHS
TRUD](https://isd.digital.nhs.uk/trud), which needs a free account, plus
public sources such as the NHS Business Services Authority. For a quick
start with no account, [UK Biobank resource
592](https://biobank.ndph.ox.ac.uk/ukb/refer.cgi?id=592) gives a working
database in one step.

## Installation

You can install the development version from
[GitHub](https://github.com/) with:

``` r
# install.packages("pak")
pak::pak("codeminer-io/codeminer")
```

## Example

To try codeminer, use the small dummy database that comes with it:

``` r
library(codeminer)
create_dummy_database()
#> ✔ Dummy database ready to use!
```

Find Read v3 codes for hypertension:

``` r
htn_read3 <- DESCRIPTION("Hypertension", type = "Read v3")
#> ℹ Using "UKB v4" as the latest lookup version for "Read v3".
htn_read3
#> <codeminer_codelist>: 1 code
#> Code type: "Read v3"
#> # A tibble: 1 × 3
#>   code  description            code_type
#>   <chr> <chr>                  <chr>    
#> 1 XE0Uc Essential hypertension Read v3
```

Map them to ICD-10:

``` r
htn_icd10 <- MAP(htn_read3, from = "Read v3", to = "ICD-10")
#> ℹ Using "UKB v4" as the latest mapping version for "Read v3 > ICD-10".
#> ℹ Using "UKB v4" as the latest lookup version for "ICD-10".
htn_icd10
#> <codeminer_codelist>: 1 code
#> Code type: "ICD-10"
#> # A tibble: 1 × 3
#>   code  description                      code_type
#>   <chr> <chr>                            <chr>    
#> 1 I10   Essential (primary) hypertension ICD-10
```

## Learn more

- [Get
  started](https://codeminer-io.github.io/codeminer/articles/codeminer.html):
  find, explore and map codes.
- [Building a
  database](https://codeminer-io.github.io/codeminer/articles/build-database.html):
  from NHS TRUD and other sources.
- [Configuring versions and
  filters](https://codeminer-io.github.io/codeminer/articles/configure-queries.html):
  only needed to change the defaults.

## 🏗️ Development

Contributions are welcome! See the [contributing
guide](https://github.com/codeminer-io/codeminer/blob/main/.github/CONTRIBUTING.md)
for how to report bugs, propose ideas and set up a development
environment.
