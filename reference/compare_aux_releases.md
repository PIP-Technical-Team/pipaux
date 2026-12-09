# Compare auxiliary data files across releases

Compares the contents of auxiliary data files between the current and a
specified previous release, identifying differences in values and rows
for one or more measures.

## Usage

``` r
compare_aux_releases(
  measure = NULL,
  owner = "PIP-Technical-Team",
  old_release = NULL,
  verbose = FALSE
)
```

## Arguments

- measure:

  Character vector of one or more measures to compare (e.g.,
  `c("cpi", "gdp")`). If `NULL`, all measures available are included.

- owner:

  Character. GitHub owner of the auxiliary data repositories. Defaults
  to `"PIP-Technical-Team"`.

- old_release:

  Character. The identifier of the previous release to compare against
  (e.g., `"20240101_PROD"`). If `NULL`, automatically uses the most
  recent release with the same identity as the current working release.

- verbose:

  Logical. If `TRUE`, displays informative messages in the console.
  Default is `FALSE`.

## Value

A named list with one element per measure. Each element contains:

- diff_values:

  A data table of value-level differences across matched rows and
  columns. Columns with `.x` suffix refer to the current release (new
  data); `.y` suffix refers to the previous release (old data). `NULL`
  if no differences found.

- diff_rows:

  A data table of rows added or removed between releases, with
  `change_type` column (`"added"` = in current release only, `"removed"`
  = in previous release only). `NULL` if no row differences found.

Each measure's list also has attributes:

- key_cols:

  Character vector of primary key columns used for comparison.

- measure:

  Character string of the measure name.

- release:

  Character string of the current release identifier.

- old_release:

  Character string of the previous release identifier.

- new_path:

  Character string path to the current release data.

- old_path:

  Character string path to the previous release data.

Returns `NULL` for a measure if data cannot be loaded or comparison
fails.

## Details

The release identifiers must follow the format `"YYYYMMDD_identity"`
(e.g., `"20250101_TEST"`).

## Examples

``` r
if (FALSE) { # \dontrun{
# Compare multiple measures between releases
compare_aux_releases(
  measure = c("cpi", "gdp"),
  owner = "RossanaTat",
  old_release = "20240101_PROD"
)

# Compare using last available release
compare_aux_releases(
  measure = "cpi",
  owner = "RossanaTat"
)
} # }
```
