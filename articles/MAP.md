# Mapping between clinical coding systems

``` r

library(codeminer)
library(dplyr)
#> 
#> Attaching package: 'dplyr'
#> The following objects are masked from 'package:stats':
#> 
#>     filter, lag
#> The following objects are masked from 'package:base':
#> 
#>     intersect, setdiff, setequal, union

create_dummy_database()
#> ✔ Dummy database ready to use!
```

## Basic usage

Use [`MAP()`](https://codeminer-io.github.io/codeminer/reference/MAP.md)
to map a vector of codes from one clinical coding system to another:

``` r

MAP("X40J4", from = "Read v3", to = "ICD-10")
#> ℹ Using "UKB v4" as the latest mapping version for "Read v3 > ICD-10".
#> ℹ Using "UKB v4" as the latest lookup version for "ICD-10".
#> <codeminer_codelist>: 1 code
#> 
#> Code type: "ICD-10"
#> # A tibble: 1 × 3
#>   code  description                                    code_type
#>   <chr> <chr>                                          <chr>    
#> 1 E109  Type 1 diabetes mellitus Without complications ICD-10
```

Use `MAP("all")` to return the entire mapping table:

``` r

MAP("all", from = "Read v3", to = "ICD-10")
#> # A tibble: 5 × 8
#>   from  to    mapping_status refine_flag add_code_flag element_num block_num
#>   <chr> <chr> <chr>          <chr>       <chr>         <chr>       <chr>    
#> 1 X40J4 E109  D              C           P             0           0        
#> 2 C10.. E149  D              C           C             0           0        
#> 3 XaIP9 L721  D              C           C             0           0        
#> 4 XE0e0 N390  D              C           P             0           0        
#> 5 XE0Uc I10   D              C           C             0           0        
#> # ℹ 1 more variable: icd10_dagger_asterisk <chr>
```

## Review your maps

Maps between code systems are not exact, and should be reviewed. Some
mapping tables list several possible targets for a code, with columns
that say what kind of map each one is.[^1] For example, the Read v3 to
ICD-10 table has `mapping_status` and `refine_flag` columns. Here are
its rows for the Read v3 code for sebaceous cyst, `XaIP9`, with no
filters applied (`col_filters = NULL`):

``` r

MAP("all", from = "Read v3", to = "ICD-10", col_filters = NULL) |>
  filter(from == "XaIP9") |>
  select(from, to, mapping_status, refine_flag)
#> # A tibble: 5 × 4
#>   from  to    mapping_status refine_flag
#>   <chr> <chr> <chr>          <chr>      
#> 1 XaIP9 L721  D              C          
#> 2 XaIP9 H028  R              C          
#> 3 XaIP9 N508  R              C          
#> 4 XaIP9 N608  R              C          
#> 5 XaIP9 N948  R              C
```

Unfiltered, `XaIP9` maps to five ICD-10 codes, two of them sex-specific
(`N508`, male genital organs, and `N948`, female genital organs):

``` r

MAP("XaIP9", from = "Read v3", to = "ICD-10", col_filters = NULL)
#> <codeminer_codelist>: 5 codes
#> Code type: "ICD-10"
#> 
#> # A tibble: 5 × 3
#>   code  description                                                    code_type
#>   <chr> <chr>                                                          <chr>    
#> 1 H028  Other specified disorders of eyelid                            ICD-10   
#> 2 L721  Trichilemmal cyst                                              ICD-10   
#> 3 N508  Other specified disorders of male genital organs               ICD-10   
#> 4 N608  Other benign mammary dysplasias                                ICD-10   
#> 5 N948  Other specified conditions associated with female genital org… ICD-10
```

By default,
[`MAP()`](https://codeminer-io.github.io/codeminer/reference/MAP.md)
applies the filters registered for the table. For this table they keep
only certain mapping statuses, so `XaIP9` maps to just one code:

``` r

MAP("XaIP9", from = "Read v3", to = "ICD-10")
#> <codeminer_codelist>: 1 code
#> Code type: "ICD-10"
#> 
#> # A tibble: 1 × 3
#>   code  description       code_type
#>   <chr> <chr>             <chr>    
#> 1 L721  Trichilemmal cyst ICD-10
```

[`get_col_filters()`](https://codeminer-io.github.io/codeminer/reference/get_col_filters.md)
shows the default filters:

``` r

get_col_filters("defaults")$mapping[["Read v3 > ICD-10"]]
#> $mapping_status
#> [1] "E" "G" "D"
#> 
#> $refine_flag
#> [1] "C" "P"
#> 
#> $element_num
#> [1] "0"
#> 
#> $block_num
#> [1] "0"
```

Decide which maps to include for each piece of work. To change the
filters for one call, pass `col_filters`; to change them for a session,
see
[`vignette("configure-queries")`](https://codeminer-io.github.io/codeminer/articles/configure-queries.md).

[^1]: Refer to the accompanying documentation for [UKB resource
    592](https://biobank.ndph.ox.ac.uk/ukb/refer.cgi?id=592) for further
    details.
