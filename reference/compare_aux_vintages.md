# Compare vintage versions across multiple auxiliary data measures

Applies vintage version comparison across multiple auxiliary data
measures. Useful for tracking within-release changes across several
files simultaneously.

## Usage

``` r
compare_aux_vintages(measures = NULL, version = -1, verbose = FALSE)
```

## Arguments

- measures:

  Character vector. Names of auxiliary data measures to compare (e.g.,
  `c("gdp", "pop", "pfw")`). If `NULL` or empty, a warning is issued and
  an empty list is returned.

- version:

  Integer. A negative integer indicating how many versions before the
  latest to compare with. Default is `-1` (compares with the immediately
  previous version). Use `-2` to compare with the version two steps
  back, and so on.

- verbose:

  Logical. If `TRUE`, displays informative messages in the console.
  Default is `FALSE`.

## Value

Invisibly returns a named list with one element per measure. Each
element is a list containing:

- diff_values:

  A data table of value-level differences across matched rows and
  columns. Columns with `.x` suffix refer to the latest version (new
  data); `.y` suffix refers to the earlier version (old data). `NULL` if
  no differences found.

- diff_rows:

  A data table of rows added or removed between versions, with
  `change_type` column (`"added"` = in latest version only, `"removed"`
  = in earlier version only). `NULL` if no row differences found.

Each measure's list also has attributes:

- key_cols:

  Character vector of primary key columns used for comparison.

- measure:

  Character string of the measure name.

- new_version_id:

  Character string of the latest version ID.

- old_version_id:

  Character string of the earlier version ID (`NA_character_` if not
  available).

- new_path:

  Character string path to the latest version snapshot directory.

- old_path:

  Character string path to the earlier version snapshot directory
  (`NA_character_` if not available).

- release:

  Character string of the current release identifier.

Elements are `NULL` for measures where no previous version exists or an
error occurred during comparison.

## Details

Vintage versions are snapshots of data files created at different points
in time within the same release. This function compares the latest
version of each measure against an earlier "vintage" version,
identifying differences in values and rows.

## See also

[`pipload::load_aux_data()`](https://pip-technical-team.github.io/pipload/reference/load_aux_data.html),
[`myrror::myrror()`](https://PIP-Technical-Team.github.io/myrror/reference/myrror.html)

## Examples

``` r
if (FALSE) { # \dontrun{
# Compare multiple measures against their previous versions
compare_aux_vintages(measures = c("cpi", "pop", "gdp"))

# Compare against versions two steps back with verbose output
compare_aux_vintages(
  measures = c("cpi", "gdp"),
  version = -2,
  verbose = TRUE
)
} # }
```
