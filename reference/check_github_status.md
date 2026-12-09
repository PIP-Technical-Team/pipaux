# Check GitHub status for an auxiliary data measure

Checks if the release branch for a measure is present and up to date
with DEV on GitHub.

## Usage

``` r
check_github_status(measure, repo, owner, release_branch, verbose = TRUE)
```

## Arguments

- measure:

  Character. Name of the auxiliary data measure (e.g., `"cpi"`).

- repo:

  Character. GitHub repository name.

- owner:

  Character. GitHub repository owner.

- release_branch:

  Character. Name of the release branch to check.

- verbose:

  Logical. If `TRUE`, prints status messages. Default is `TRUE`.

## Value

A named list with:

- update_gh:

  Logical or `NA`. `TRUE` if an update is needed, `FALSE` if up to date,
  `NA` if status could not be determined.

- gh_reason:

  Character. Human-readable explanation of the status.

## Examples

``` r
if (FALSE) { # \dontrun{
check_github_status("cpi", "aux_cpi", "myuser", "20250101_TEST")
} # }
```
