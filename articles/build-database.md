# Building a database

codeminer reads clinical codes from a local
[DuckDB](https://duckdb.org/) database. You build it once, with the code
systems you need, and rebuild it when new releases come out.

## In short

With an [NHS TRUD](https://isd.digital.nhs.uk/trud) account subscribed
to items 1799, 258, 119, 8, 19 and 9, put the database’s path and your
TRUD API key in a project `.Renviron` file:

    CODEMINER_DB_PATH=/path/to/codeminer.duckdb
    TRUD_API_KEY=your-trud-api-key

Then restart R, and run:

``` r

library(codeminer)

build_database()

# NHS TRUD
add_snomed_ct_uk_monolith()
add_icd10_trud()
add_opcs4_trud()
add_read2_trud()
add_read3_trud()
add_nhs_data_migration()

# No account needed
add_pseudobnf()
add_nhsbsa_bnf_snomed()
```

Without a TRUD account,
[`build_database()`](https://codeminer-io.github.io/codeminer/reference/build_database.md)
then
[`add_ukb_resource_592()`](https://codeminer-io.github.io/codeminer/reference/add_ukb_resource_592.md)
gives a working database in one step. The rest of this article explains
each step.

## Where the database lives

Set `CODEMINER_DB_PATH` to the database’s path, for example in a project
`.Renviron` file (`usethis::edit_r_environ(scope = "project")`):

    CODEMINER_DB_PATH=/path/to/codeminer.duckdb

If it is not set, codeminer uses a default location from
[`rappdirs::user_data_dir()`](https://rappdirs.r-lib.org/reference/user_data_dir.html).
To use another database in a session, call
`codeminer_connect(main = "/path/to/other.duckdb")`.

codeminer connects when you first run a query and manages the connection
for you.
[`codeminer_status()`](https://codeminer-io.github.io/codeminer/reference/codeminer_status.md)
shows the connection, and
[`get_codeminer_metadata()`](https://codeminer-io.github.io/codeminer/reference/get_codeminer_metadata.md)
lists the tables.

## Create an empty database

[`build_database()`](https://codeminer-io.github.io/codeminer/reference/build_database.md)
creates an empty database, with the metadata tables codeminer needs, at
`CODEMINER_DB_PATH`:

``` r

build_database()
```

Then add the code systems you need, from the sources below.

## Sources

Each source has three functions: `get_*()` downloads a release,
`read_*()` reads it into R, and `add_*()` adds it to the database.
`add_*()` downloads the latest release if you do not give it a path, so
it is usually all you need.

### NHS TRUD

[NHS TRUD](https://isd.digital.nhs.uk/trud) publishes the UK’s clinical
terminologies. It needs a free account:

1.  Register on the TRUD website and subscribe to each item you need.
2.  Copy your API key from your TRUD account page, and set it as
    `TRUD_API_KEY` in your `.Renviron`.

| Code system | TRUD item | Function |
|----|----|----|
| SNOMED CT (UK Monolith) | 1799 | [`add_snomed_ct_uk_monolith()`](https://codeminer-io.github.io/codeminer/reference/add_snomed_ct_uk_monolith.md) |
| ICD-10 | 258 | [`add_icd10_trud()`](https://codeminer-io.github.io/codeminer/reference/add_icd10_trud.md) |
| OPCS-4 | 119 | [`add_opcs4_trud()`](https://codeminer-io.github.io/codeminer/reference/add_opcs4_trud.md) |
| Read v2 | 8 | [`add_read2_trud()`](https://codeminer-io.github.io/codeminer/reference/add_read2_trud.md) |
| Read v3 (CTV3) | 19 | [`add_read3_trud()`](https://codeminer-io.github.io/codeminer/reference/add_read3_trud.md) |
| Maps between Read v2, Read v3 and SNOMED CT | 9 | [`add_nhs_data_migration()`](https://codeminer-io.github.io/codeminer/reference/add_nhs_data_migration.md) |

``` r

add_snomed_ct_uk_monolith()
add_icd10_trud()
add_opcs4_trud()
```

SNOMED CT is large, so downloading and adding it takes a while.

### Sources that need no account

| Code system | Source | Function |
|----|----|----|
| BNF | NHS Business Services Authority | [`add_pseudobnf()`](https://codeminer-io.github.io/codeminer/reference/add_pseudobnf.md) |
| BNF to SNOMED CT (dm+d) maps | NHS Business Services Authority | [`add_nhsbsa_bnf_snomed()`](https://codeminer-io.github.io/codeminer/reference/add_nhsbsa_bnf_snomed.md) |
| Phecodes (Denny et al. 2016; Wu et al. 2019) | [PheWAS Catalog](https://phewascatalog.org/) | [`add_phecode()`](https://codeminer-io.github.io/codeminer/reference/add_phecode.md) |
| ICD-10-CM | US National Center for Health Statistics | [`add_icd10cm()`](https://codeminer-io.github.io/codeminer/reference/add_icd10cm.md) |
| Several systems, with maps | [UK Biobank resource 592](https://biobank.ndph.ox.ac.uk/ukb/refer.cgi?id=592) | [`add_ukb_resource_592()`](https://codeminer-io.github.io/codeminer/reference/add_ukb_resource_592.md) |
| UK Biobank data codings | [UK Biobank](https://biobank.ndph.ox.ac.uk/ukb/) | [`add_ukb_codings()`](https://codeminer-io.github.io/codeminer/reference/add_ukb_codings.md) |

[`add_phecode()`](https://codeminer-io.github.io/codeminer/reference/add_phecode.md)
is the exception: give it the files
[`get_phecode()`](https://codeminer-io.github.io/codeminer/reference/get_phecode.md)
downloads:

``` r

phecode <- get_phecode()
add_phecode(
  lkp_path = phecode$lkp,
  icd10_map_path = phecode$icd10_map,
  icd9_map_path = phecode$icd9_map
)
```

UK Biobank resource 592 covers ICD-10, ICD-9, OPCS-4, Read v2, Read v3,
BNF and dm+d, with maps between them. It needs no key, so it is the
quickest way to a working database:

``` r

build_database()
add_ukb_resource_592()
```

It is a snapshot, not a current release. For current versions use TRUD,
and take from resource 592 only the tables TRUD does not provide.

## Single file or folder

`CODEMINER_DB_PATH` can point at a single `.duckdb` file, the default,
or at an existing folder. A folder holds each table as its own file, so
it is easier to inspect, share or sync. Choose the layout when you
build:

``` r

# Single .duckdb file (default)
Sys.setenv(CODEMINER_DB_PATH = "/path/to/codeminer.duckdb")
build_database()

# Folder of per-table .duckdb files: as fast as a single file
dir.create("/path/to/codeminer-folder")
Sys.setenv(CODEMINER_DB_PATH = "/path/to/codeminer-folder")
build_database(format = "duckdb")

# Folder of parquet files: about a third smaller, but slower for
# hierarchy queries such as CHILDREN()
dir.create("/path/to/codeminer-parquet")
Sys.setenv(CODEMINER_DB_PATH = "/path/to/codeminer-parquet")
build_database(format = "parquet")
```

codeminer recognises the layout when it connects.

## Your own tables

The examples below use the dummy database:

``` r

library(codeminer)

create_dummy_database()
#> ✔ Dummy database ready to use!
```

Add your own lookup, mapping and relationship tables with
[`add_lookup_table()`](https://codeminer-io.github.io/codeminer/reference/add_lookup_table.md),
[`add_mapping_table()`](https://codeminer-io.github.io/codeminer/reference/add_mapping_table.md)
and
[`add_relationship_table()`](https://codeminer-io.github.io/codeminer/reference/add_relationship_table.md).
Each takes a data frame and a description of the table from
[`lookup_metadata()`](https://codeminer-io.github.io/codeminer/reference/lookup_metadata.md),
[`mapping_metadata()`](https://codeminer-io.github.io/codeminer/reference/mapping_metadata.md)
or
[`relationship_metadata()`](https://codeminer-io.github.io/codeminer/reference/relationship_metadata.md):

``` r

custom_lookup <- data.frame(
  code = c("CUSTOM1", "CUSTOM2"),
  description = c("Custom code 1", "Custom code 2")
)

add_lookup_table(
  custom_lookup,
  lookup_metadata("custom_codes", lookup_version = "v1")
)
#> ✔ Lookup table custom_codes_v1 added successfully.

CODES("all", type = "custom_codes")
#> ℹ Using "v1" as the latest lookup version for "custom_codes".
#> <codeminer_codelist>: 2 codes
#> 
#> Code type: "custom_codes"
#> # A tibble: 2 × 3
#>   code    description   code_type   
#>   <chr>   <chr>         <chr>       
#> 1 CUSTOM1 Custom code 1 custom_codes
#> 2 CUSTOM2 Custom code 2 custom_codes
```

The metadata can also declare column filters, the rows a query keeps by
default. See
[`vignette("col_filters")`](https://codeminer-io.github.io/codeminer/articles/col_filters.md).

[`get_codeminer_metadata()`](https://codeminer-io.github.io/codeminer/reference/get_codeminer_metadata.md)
lists the tables in the database:

``` r

get_codeminer_metadata("lookup")
#>      lookup_table_name     code_type lookup_version lookup_code_col
#> 1           BNF_UKB v4           BNF         UKB v4        BNF_Code
#> 2          DM+D_UKB v4          DM+D         UKB v4      concept_id
#> 3         ICD-9_UKB v4         ICD-9         UKB v4            ICD9
#> 4        ICD-10_UKB v4        ICD-10         UKB v4        ALT_CODE
#> 5       Read v2_UKB v4       Read v2         UKB v4       read_code
#> 6 Read v2 drugs_UKB v4 Read v2 drugs         UKB v4       read_code
#> 7       Read v3_UKB v4       Read v3         UKB v4       read_code
#> 8      custom_codes_v1  custom_codes             v1            code
#>   lookup_description_col lookup_category_col
#> 1            Description         BNF_Chapter
#> 2                   term                <NA>
#> 3       DESCRIPTION_ICD9                <NA>
#> 4            DESCRIPTION                <NA>
#> 5       term_description                <NA>
#> 6       term_description                <NA>
#> 7       term_description                <NA>
#> 8            description                <NA>
#>                                        lookup_source preferred_description_col
#> 1 https://biobank.ndph.ox.ac.uk/ukb/refer.cgi?id=592                      <NA>
#> 2 https://biobank.ndph.ox.ac.uk/ukb/refer.cgi?id=592                      <NA>
#> 3 https://biobank.ndph.ox.ac.uk/ukb/refer.cgi?id=592                      <NA>
#> 4 https://biobank.ndph.ox.ac.uk/ukb/refer.cgi?id=592                      <NA>
#> 5 https://biobank.ndph.ox.ac.uk/ukb/refer.cgi?id=592                 term_code
#> 6 https://biobank.ndph.ox.ac.uk/ukb/refer.cgi?id=592                      <NA>
#> 7 https://biobank.ndph.ox.ac.uk/ukb/refer.cgi?id=592          description_type
#> 8                                               <NA>                      <NA>
#>   preferred_description_indicator col_filters is_latest
#> 1                            <NA>        <NA>      TRUE
#> 2                            <NA>        <NA>      TRUE
#> 3                            <NA>        <NA>      TRUE
#> 4                            <NA>        <NA>      TRUE
#> 5                              00        <NA>      TRUE
#> 6                            <NA>        <NA>      TRUE
#> 7                               P        <NA>      TRUE
#> 8                            <NA>        <NA>      TRUE
```

[`remove_lookup_table()`](https://codeminer-io.github.io/codeminer/reference/remove_lookup_table.md),
[`remove_mapping_table()`](https://codeminer-io.github.io/codeminer/reference/remove_mapping_table.md)
and
[`remove_relationship_table()`](https://codeminer-io.github.io/codeminer/reference/remove_relationship_table.md)
remove a table and its metadata:

``` r

remove_lookup_table("custom_codes", "v1")
#> ✔ Lookup table custom_codes_v1 removed.
```

## Versions

A database can hold several versions of a table, for example two SNOMED
CT releases. Queries use the latest unless you choose another. See
[`vignette("configure-queries")`](https://codeminer-io.github.io/codeminer/articles/configure-queries.md).

### Adding a release to an existing database

To add a release, call the same `add_*()` function with the new files or
data and the new version. You don’t rebuild the database.

- The release is stored as a new table, with a new row in the metadata.
- Existing tables and their metadata rows are left exactly as they were,
  so a query that names an earlier version returns the same rows as
  before.
- Nothing records which version is the latest. It is worked out from the
  registered versions whenever it is needed, so the new release becomes
  `"latest"` if its version sorts last.
  [`get_codeminer_metadata()`](https://codeminer-io.github.io/codeminer/reference/get_codeminer_metadata.md)
  shows which one that is in its `is_latest` column.
- A session that was already connected when the release was added should
  reconnect before using it.

## Rebuilding

The database records the version of its format. If a new version of
codeminer changes the format, it refuses to open an older database, and
you rebuild it with `build_database(overwrite = TRUE)` and the same
`add_*()` calls. Keep those calls in a script, so a rebuild is one
command.

## References

Denny, Joshua C., Lisa Bastarache, and Dan M. Roden. 2016. “Phenome-Wide
Association Studies as a Tool to Advance Precision Medicine.” *Annual
Review of Genomics and Human Genetics* 17 (August): 353–73.
<https://doi.org/10.1146/annurev-genom-090314-024956>.

Wu, Patrick, Aliya Gifford, Xiangrui Meng, et al. 2019. “Mapping ICD-10
and ICD-10-CM Codes to Phecodes: Workflow Development and Initial
Evaluation.” *JMIR medical informatics* 7 (4): e14325.
<https://doi.org/10.2196/14325>.
