# Get started

codeminer helps you build lists of clinical codes for research with
electronic health records. It keeps the code systems you need (SNOMED
CT, ICD-10, Read codes, OPCS-4, BNF and others) in a local database, and
gives you a few functions to search them, walk their hierarchies and map
between them.

## 1. Get a database

codeminer reads from a [DuckDB](https://duckdb.org/) database that you
build once. The quickest way is from [UK Biobank resource
592](https://biobank.ndph.ox.ac.uk/ukb/refer.cgi?id=592), which needs no
account. It covers ICD-10, ICD-9, OPCS-4, Read v2, Read v3, BNF and
dm+d, with maps between them.

First choose where the database goes, by setting `CODEMINER_DB_PATH` in
a project `.Renviron` file:

    CODEMINER_DB_PATH=/path/to/codeminer.duckdb

Then build it:

``` r

library(codeminer)

build_database()
add_ukb_resource_592()
```

Resource 592 is a snapshot, not a current release. For current releases
of SNOMED CT, ICD-10, Read codes and OPCS-4, add them from NHS
[TRUD](https://isd.digital.nhs.uk/trud), which needs a free account and
API key: see [Building a
database](https://codeminer-io.github.io/codeminer/articles/build-database.md).

This vignette uses a small dummy database, a cut-down version of one
built from resource 592:

``` r

library(codeminer)

create_dummy_database()
#> ✔ Dummy database ready to use!
```

## 2. See what is in it

[`get_codeminer_metadata()`](https://codeminer-io.github.io/codeminer/reference/get_codeminer_metadata.md)
lists the tables. Lookup tables hold each code type’s codes and
descriptions:

``` r

get_codeminer_metadata("lookup") |>
  dplyr::select(code_type, lookup_version)
#>       code_type lookup_version
#> 1           BNF         UKB v4
#> 2          DM+D         UKB v4
#> 3         ICD-9         UKB v4
#> 4        ICD-10         UKB v4
#> 5       Read v2         UKB v4
#> 6 Read v2 drugs         UKB v4
#> 7       Read v3         UKB v4
```

Mapping tables map codes from one type to another:

``` r

get_codeminer_metadata("mapping") |>
  dplyr::select(from_code_type, to_code_type)
#>    from_code_type to_code_type
#> 1           ICD-9       ICD-10
#> 2   Read v2 drugs          BNF
#> 3         Read v2        ICD-9
#> 4         Read v2       ICD-10
#> 5         Read v2       OPCS-4
#> 6         Read v2      Read v3
#> 7         Read v3        ICD-9
#> 8         Read v3       ICD-10
#> 9         Read v3       OPCS-4
#> 10        Read v3      Read v2
```

Relationship tables hold each code type’s hierarchy, which
[`CHILDREN()`](https://codeminer-io.github.io/codeminer/reference/parent_child_retrieval.md)
uses.

## 3. Find codes

Search descriptions with
[`DESCRIPTION()`](https://codeminer-io.github.io/codeminer/reference/DESCRIPTION.md):

``` r

DESCRIPTION("cyst", type = "ICD-10")
#> ℹ Using "UKB v4" as the latest lookup version for "ICD-10".
#> <codeminer_codelist>: 2 codes
#> 
#> Code type: "ICD-10"
#> # A tibble: 2 × 3
#>   code  description          code_type
#>   <chr> <chr>                <chr>    
#> 1 L721  Trichilemmal cyst    ICD-10   
#> 2 N330  Tuberculous cystitis ICD-10
```

Look up particular codes with
[`CODES()`](https://codeminer-io.github.io/codeminer/reference/CODES.md):

``` r

CODES(c("E10", "E11"), type = "ICD-10")
#> <codeminer_codelist>: 2 codes
#> Code type: "ICD-10"
#> 
#> # A tibble: 2 × 3
#>   code  description              code_type
#>   <chr> <chr>                    <chr>    
#> 1 E10   Type 1 diabetes mellitus ICD-10   
#> 2 E11   Type 2 diabetes mellitus ICD-10
```

Find the codes below a code in its hierarchy with
[`CHILDREN()`](https://codeminer-io.github.io/codeminer/reference/parent_child_retrieval.md):

``` r

CHILDREN("E10", type = "ICD-10")
#> ℹ Using "UKB v4" as the latest relationship version for "ICD-10".
#> <codeminer_codelist>: 11 codes
#> 
#> Code type: "ICD-10"
#> # A tibble: 11 × 3
#>    code  description                                                   code_type
#>    <chr> <chr>                                                         <chr>    
#>  1 E10   Type 1 diabetes mellitus                                      ICD-10   
#>  2 E100  Type 1 diabetes mellitus With coma                            ICD-10   
#>  3 E101  Type 1 diabetes mellitus With ketoacidosis                    ICD-10   
#>  4 E102  Type 1 diabetes mellitus With renal complications             ICD-10   
#>  5 E103  Type 1 diabetes mellitus With ophthalmic complications        ICD-10   
#>  6 E104  Type 1 diabetes mellitus With neurological complications      ICD-10   
#>  7 E105  Type 1 diabetes mellitus With peripheral circulatory complic… ICD-10   
#>  8 E106  Type 1 diabetes mellitus With other specified complications   ICD-10   
#>  9 E107  Type 1 diabetes mellitus With multiple complications          ICD-10   
#> 10 E108  Type 1 diabetes mellitus With unspecified complications       ICD-10   
#> 11 E109  Type 1 diabetes mellitus Without complications                ICD-10
```

## 4. Map between code systems

[`MAP()`](https://codeminer-io.github.io/codeminer/reference/MAP.md)
translates codes from one system to another:

``` r

MAP("X40J4", from = "Read v3", to = "ICD-10")
#> ℹ Using "UKB v4" as the latest mapping version for "Read v3 > ICD-10".
#> <codeminer_codelist>: 1 code
#> 
#> Code type: "ICD-10"
#> # A tibble: 1 × 3
#>   code  description                                    code_type
#>   <chr> <chr>                                          <chr>    
#> 1 E109  Type 1 diabetes mellitus Without complications ICD-10
```

Maps are rarely exact, so review them. See
[`vignette("MAP")`](https://codeminer-io.github.io/codeminer/articles/MAP.md).

## 5. Combine searches

The query functions can be combined with `%OR%`, `%AND%` and `%NOT%`:

``` r

# Diabetes codes, except type 1
DESCRIPTION("diabetes", type = "ICD-10") %NOT%
  CHILDREN("E10", type = "ICD-10")
#> <codeminer_codelist>: 48 codes
#> Code type: "ICD-10"
#> 
#> # A tibble: 48 × 3
#>    code  description                                                   code_type
#>    <chr> <chr>                                                         <chr>    
#>  1 E11   Type 2 diabetes mellitus                                      ICD-10   
#>  2 E110  Type 2 diabetes mellitus With coma                            ICD-10   
#>  3 E111  Type 2 diabetes mellitus With ketoacidosis                    ICD-10   
#>  4 E112  Type 2 diabetes mellitus With renal complications             ICD-10   
#>  5 E113  Type 2 diabetes mellitus With ophthalmic complications        ICD-10   
#>  6 E114  Type 2 diabetes mellitus With neurological complications      ICD-10   
#>  7 E115  Type 2 diabetes mellitus With peripheral circulatory complic… ICD-10   
#>  8 E116  Type 2 diabetes mellitus With other specified complications   ICD-10   
#>  9 E117  Type 2 diabetes mellitus With multiple complications          ICD-10   
#> 10 E118  Type 2 diabetes mellitus With unspecified complications       ICD-10   
#> # ℹ 38 more rows
```

## Next steps

Each query uses the latest version of each table, and the filters the
table’s author chose: for example only active SNOMED CT concepts, or
only exact maps. These suit most work. When you need more:

- **Mapping between code systems**
  ([`vignette("MAP")`](https://codeminer-io.github.io/codeminer/articles/MAP.md)):
  maps are rarely exact. How to review them, and decide which to keep.
- **Exploring hierarchies**
  ([`vignette("hierarchies")`](https://codeminer-io.github.io/codeminer/articles/hierarchies.md)):
  the codes above and below a code, and a draft codelist as a tree.
- **Building a database**
  ([`vignette("build-database")`](https://codeminer-io.github.io/codeminer/articles/build-database.md)):
  a full database from NHS TRUD, with current SNOMED CT, ICD-10, Read
  and OPCS-4 releases, and your own tables.
- **Choosing versions and filters**: use an older release, or include
  inactive codes or other maps, choosing them in
  [`codeminer_config_app()`](https://codeminer-io.github.io/codeminer/reference/codeminer_config_app.md)
  or in code
  ([`vignette("configure-queries")`](https://codeminer-io.github.io/codeminer/articles/configure-queries.md)).
  Save them as a settings file to keep results the same as new releases
  arrive, or to share them
  ([`vignette("settings-files")`](https://codeminer-io.github.io/codeminer/articles/settings-files.md)).

For reference:

- **Column filters**
  ([`vignette("col_filters")`](https://codeminer-io.github.io/codeminer/articles/col_filters.md)):
  the full rules for filters, such as which setting wins when several
  are set, and what `NA` means.
- **Developer guide**
  ([`vignette("developer-guide")`](https://codeminer-io.github.io/codeminer/articles/developer-guide.md)):
  how codeminer stores and checks its data, for contributors.
