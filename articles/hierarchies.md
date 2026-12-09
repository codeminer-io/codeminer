# Exploring hierarchies

``` r

library(codeminer)

create_dummy_database()
#> ✔ Dummy database ready to use!
```

Most code systems are hierarchies: a code has broader codes above it and
narrower ones below. codeminer reads them from the database’s
relationship tables.

## Above and below a code

[`CHILDREN()`](https://codeminer-io.github.io/codeminer/reference/parent_child_retrieval.md)
returns a code and every code below it, and
[`PARENTS()`](https://codeminer-io.github.io/codeminer/reference/parent_child_retrieval.md)
a code and every code above it:

``` r

CHILDREN("E10", type = "ICD-10")
#> ℹ Using "UKB v4" as the latest relationship version for "ICD-10".
#> ℹ Using "UKB v4" as the latest lookup version for "ICD-10".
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
PARENTS("E101", type = "ICD-10")
#> <codeminer_codelist>: 2 codes
#> Code type: "ICD-10"
#> # A tibble: 2 × 3
#>   code  description                                code_type
#>   <chr> <chr>                                      <chr>    
#> 1 E10   Type 1 diabetes mellitus                   ICD-10   
#> 2 E101  Type 1 diabetes mellitus With ketoacidosis ICD-10
```

[`N_CHILDREN()`](https://codeminer-io.github.io/codeminer/reference/parent_child_retrieval.md)
and
[`N_PARENTS()`](https://codeminer-io.github.io/codeminer/reference/parent_child_retrieval.md)
stop after `depth` steps, for example only the codes directly below:

``` r

N_CHILDREN("E10", depth = 1, type = "ICD-10")
#> <codeminer_codelist>: 11 codes
#> Code type: "ICD-10"
#> 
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

## A draft codelist as a tree

A common way to draft a codelist is to pick a few parent codes, for
example for diabetes mellitus, and then check what lies beneath them:
which codes they cover, and whether any should be listed, or left out,
explicitly.

[`get_relationship_tree()`](https://codeminer-io.github.io/codeminer/reference/get_relationship_tree.md)
returns the draft codes and everything below them, as a list of `nodes`
and `edges`:

``` r

draft <- c("E10", "E11", "E13", "E14")
tree <- get_relationship_tree(draft, type = "ICD-10")

tree$nodes
#> # A tibble: 44 × 4
#>    code  term                                              category in_input_set
#>    <chr> <chr>                                             <chr>    <lgl>       
#>  1 E10   Type 1 diabetes mellitus                          NA       TRUE        
#>  2 E100  Type 1 diabetes mellitus With coma                NA       FALSE       
#>  3 E101  Type 1 diabetes mellitus With ketoacidosis        NA       FALSE       
#>  4 E102  Type 1 diabetes mellitus With renal complications NA       FALSE       
#>  5 E103  Type 1 diabetes mellitus With ophthalmic complic… NA       FALSE       
#>  6 E104  Type 1 diabetes mellitus With neurological compl… NA       FALSE       
#>  7 E105  Type 1 diabetes mellitus With peripheral circula… NA       FALSE       
#>  8 E106  Type 1 diabetes mellitus With other specified co… NA       FALSE       
#>  9 E107  Type 1 diabetes mellitus With multiple complicat… NA       FALSE       
#> 10 E108  Type 1 diabetes mellitus With unspecified compli… NA       FALSE       
#> # ℹ 34 more rows
tree$edges
#> # A tibble: 40 × 2
#>    parent child
#>    <chr>  <chr>
#>  1 E10    E100 
#>  2 E10    E101 
#>  3 E10    E102 
#>  4 E10    E103 
#>  5 E10    E104 
#>  6 E10    E105 
#>  7 E10    E106 
#>  8 E10    E107 
#>  9 E10    E108 
#> 10 E10    E109 
#> # ℹ 30 more rows
```

The `in_input_set` column marks the codes in the draft. The others were
found below them:

``` r

tree$nodes |>
  dplyr::filter(!in_input_set)
#> # A tibble: 40 × 4
#>    code  term                                              category in_input_set
#>    <chr> <chr>                                             <chr>    <lgl>       
#>  1 E100  Type 1 diabetes mellitus With coma                NA       FALSE       
#>  2 E101  Type 1 diabetes mellitus With ketoacidosis        NA       FALSE       
#>  3 E102  Type 1 diabetes mellitus With renal complications NA       FALSE       
#>  4 E103  Type 1 diabetes mellitus With ophthalmic complic… NA       FALSE       
#>  5 E104  Type 1 diabetes mellitus With neurological compl… NA       FALSE       
#>  6 E105  Type 1 diabetes mellitus With peripheral circula… NA       FALSE       
#>  7 E106  Type 1 diabetes mellitus With other specified co… NA       FALSE       
#>  8 E107  Type 1 diabetes mellitus With multiple complicat… NA       FALSE       
#>  9 E108  Type 1 diabetes mellitus With unspecified compli… NA       FALSE       
#> 10 E109  Type 1 diabetes mellitus Without complications    NA       FALSE       
#> # ℹ 30 more rows
```

Only parent and child relationships are followed, and every code an edge
mentions appears in `nodes`, so the result can be passed straight to a
tree or graph package such as `data.tree`, `ggraph` or `visNetwork`.

## The draft’s descriptions

[`get_lookup_table()`](https://codeminer-io.github.io/codeminer/reference/get_lookup_table.md)
with `codes` returns the draft’s rows from the lookup table, with their
descriptions:

``` r

get_lookup_table("ICD-10", codes = draft) |> dplyr::collect()
#> # A tibble: 4 × 15
#>   code  description   ICD10_CODE USAGE USAGE_UK MODIFIER_4 MODIFIER_5 QUALIFIERS
#>   <chr> <chr>         <chr>      <chr> <chr>    <chr>      <chr>      <chr>     
#> 1 E10   Type 1 diabe… E10        DEFA… 3        NA         NA         NA        
#> 2 E11   Type 2 diabe… E11        DEFA… 3        NA         NA         NA        
#> 3 E13   Other specif… E13        DEFA… 3        NA         NA         NA        
#> 4 E14   Unspecified … E14        DEFA… 3        NA         NA         NA        
#> # ℹ 7 more variables: GENDER_MASK <chr>, MIN_AGE <chr>, MAX_AGE <chr>,
#> #   TREE_DESCRIPTION <chr>, code_type <chr>, preferred_description <lgl>,
#> #   category <chr>
```
