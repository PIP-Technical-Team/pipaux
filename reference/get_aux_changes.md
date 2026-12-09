# Compare auxiliary data files across releases

Compares the contents of auxiliary data files between the current and a
specified previous release, identifying differences in values and rows
for a given measure.

## Usage

``` r
get_aux_changes(measure = "cpi", old_release = NULL, verbose = TRUE)
```

## Arguments

- measure:

  Character. The name of the auxiliary measure to compare (e.g.,
  `"cpi"`, `"gdp"`).

- old_release:

  Character. The identifier of the previous release to compare against
  (e.g., `"20240101_PROD"`). If `NULL`, automatically uses the last
  available release matching the same identity as the current working
  release.

- verbose:

  Logical. If `TRUE`, displays messages in the console. Default is
  `TRUE`.

## Value

A named list containing:

- diff_values:

  A data table of value-level differences across matched rows and
  columns. Columns with `.x` suffix refer to the current release (new
  data); `.y` suffix refers to the previous release (old data). `NULL`
  if no differences found.

- diff_rows:

  A data table of rows added or removed between releases, with
  `change_type` column (`"added"` = in current release only, `"removed"`
  = in previous release only). `NULL` if no row differences found.

Each measure's list also has attributes: `key_cols` (primary key columns
used for comparison), `measure`, `new_path` (current release path),
`old_path` (previous release path), `release`, and `old_release`.

Returns `NULL` for a measure if data cannot be loaded or comparison
fails.

## Details

The release identifiers must follow the format `"YYYYMMDD_identity"`
(e.g., `"20250101_TEST"`).

## Examples

``` r
if (FALSE) { # \dontrun{
get_aux_changes(measure = "cpi", old_release = "20240101_PROD")
} # }
```
