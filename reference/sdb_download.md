# Download All Dataset Files to Temporary Directory by DOI

Downloads dataset files to a temporary directory. Users should copy any
files they want to keep to a permanent location before ending R session.

## Usage

``` r
sdb_download(doi)
```

## Arguments

- doi:

  A character string specifying the DOI of a sciencedb dataset.

## Value

The path to the temporary directory with downloaded files. If the
dataset has no listed files, the function displays a message that
returns `NULL` invisibly.

## Details

If ScienceDB labels the dataset as restricted or embargoed, the function
displays a message that notify the users about the status but still
attempts the downloads. If a download raises an error, the function
removes temporary directory and contents, including any files already
downloaded during that call.

## Examples

``` r
if (FALSE) { # \dontrun{
sdb_download(doi = "10.57760/sciencedb.15594")
if (!is.null(download_dir)) {
  list.files(download_dir, full.names = TRUE)
}
} # }
```
