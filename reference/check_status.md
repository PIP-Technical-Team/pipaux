# Check overall status for an auxiliary data measure

Checks both GitHub and Y-drive status for a measure and summarizes
whether updates are needed. If a GitHub update is required, the Y-drive
is also flagged for update (policy: GitHub update implies Y-drive
update).

## Usage

``` r
check_status(
  measure,
  repo = paste0("aux_", measure),
  owner = getOption("pipfun.ghowner"),
  verbose = TRUE,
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

- verbose:

  Logical. If `TRUE`, prints status messages. Default is `TRUE`.

- include_reason:

  Logical. If `TRUE`, includes `gh_reason` and `y_reason` fields in the
  returned list. Default is `FALSE`.

## Value

An invisible named list with:

- update_gh:

  Logical or `NA`. `TRUE` if GitHub needs updating.

- update_y:

  Logical or `NA`. `TRUE` if the Y-drive needs updating.

- gh_reason:

  Character. Included only if `include_reason = TRUE`.

- y_reason:

  Character. Included only if `include_reason = TRUE`.

## Examples

``` r
if (FALSE) { # \dontrun{
check_status("cpi")
} # }
```
