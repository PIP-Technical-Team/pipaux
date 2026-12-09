# Compare vintage versions of auxiliary data

Compares the most recent (latest) version of an auxiliary data file with
an earlier "vintage" version stored under the same release, identifying
differences in values and rows.

## Usage

``` r
compare_vintage_versions(measure, verbose = FALSE, version = -1)
```

## Arguments

- measure:

  Character. The name of the auxiliary measure to compare (e.g.,
  `"gdp"`, `"pop"`).

- verbose:

  Logical. If `TRUE`, displays informative messages in the console.
  Default is `FALSE`.

- version:

  Integer. A negative integer indicating how many versions before the
  latest to compare with. For example, `-1` (default) compares with the
  version immediately prior; `-2` compares two versions back.

## Value

Invisibly returns a named list containing:

- diff_values:

  A data table of value-level differences. Columns with `.x` suffix
  refer to the latest version (new data); `.y` suffix refers to the
  earlier version (old data). `NULL` if no differences found.

- diff_rows:

  A data table of rows added or removed between versions, with
  `change_type` column (`"added"` = in latest version only, `"removed"`
  = in earlier version only). `NULL` if no row differences found.

The list also has attributes:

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

If no previous version is available, returns a list with `diff_values`
and `diff_rows` set to `NULL`, with version IDs and paths set to
`NA_character_`.

## See also

[`compare_aux_vintages()`](https://pip-technical-team.github.io/pipaux/reference/compare_aux_vintages.md),
[`pipload::load_aux_data()`](https://pip-technical-team.github.io/pipload/reference/load_aux_data.html),
[`myrror::myrror()`](https://PIP-Technical-Team.github.io/myrror/reference/myrror.html)

## Examples

``` r
if (FALSE) { # \dontrun{
# Compare latest vs immediately previous version
compare_vintage_versions("cpi")

# Compare latest vs two versions back with verbose output
compare_vintage_versions("gdp", version = -2, verbose = TRUE)
} # }
```
