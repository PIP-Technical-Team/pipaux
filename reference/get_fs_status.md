# Get file system status for an auxiliary data measure

A non-verbose wrapper around
[`check_status()`](https://pip-technical-team.github.io/pipaux/reference/check_status.md).
Returns the same output with `verbose = FALSE`.

## Usage

``` r
get_fs_status(
  measure,
  repo = paste0("aux_", measure),
  owner = getOption("pipfun.ghowner"),
  include_reason = FALSE
)
```

## Arguments

- measure:

  Character. Name of the auxiliary data measure (e.g., `"cpi"`).

- repo:

  Character. GitHub repository name. Defaults to `"aux_<measure>"`.

- owner:

  Character. GitHub repository owner. Defaults to
  `getOption("pipfun.ghowner")`.

- include_reason:

  Logical. If `TRUE`, includes `gh_reason` and `y_reason` fields in the
  returned list. Default is `FALSE`.

## Value

A named list with `update_gh` and `update_y` (logical or `NA`), and
optionally `gh_reason` and `y_reason` if `include_reason = TRUE`.

## See also

[`check_status()`](https://pip-technical-team.github.io/pipaux/reference/check_status.md)

## Examples

``` r
if (FALSE) { # \dontrun{
get_fs_status("cpi")
} # }
```
