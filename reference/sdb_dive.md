# Retrieve Rich Raw Metadata for a ScienceDB Dataset by DOI

Queries ScienceDB website by DOI (Digital Object Identifier) to retrieve
the complete backend metadata. This includes dataset metrics, raw author
details, file structures, licenses, and internal identifiers. By
default, the metadata are returned as a cleaned data frame. Set
`raw = TRUE` retrieve all metadata fields in list format.

## Usage

``` r
sdb_dive(doi, raw = FALSE)
```

## Arguments

- doi:

  A character string specifying the DOI of a dataset.

- raw:

  Default is false, indicating whether to return raw metadata.

## Value

if `raw = FALSE`, a data frame of cleaned dataset metadata. if
`raw = TRUE`, a nested list containing the full API metadata response.

## Examples

``` r
if (FALSE) { # \dontrun{
doi <- "10.57760/sciencedb.15594"

# Cleaned metadata
info <- sdb_dive(doi)
names(info)

# Raw metadata
raw_info <- sdb_dive(doi, raw = TRUE)
id <- raw_info[[1]]$id
access <- raw_info[[1]]$shareStatus
} # }
```
