# Execute GitHub and Y-drive updates for a measure

Performs the actual update steps for a measure:

- If `update_gh = TRUE`, syncs the release branch on GitHub from `DEV`
  via
  [`pipfun::sync_release_branch()`](https://pip-technical-team.github.io/pipfun/reference/sync_release_branch.html).

- If `update_y = TRUE`, calls the measure's generator function
  (`aux_<measure>()`) with the appropriate arguments to refresh the
  Y-drive data file.

## Usage

``` r
execute_update(
  measure,
  update_gh,
  update_y,
  release_branch,
  owner,
  repo,
  tag,
  verbose,
  log,
  log_name = NULL
)
```

## Arguments

- measure:

  Character. The measure name.

- update_gh:

  Logical. If `TRUE`, the GitHub release branch is updated.

- update_y:

  Logical. If `TRUE`, the Y-drive data file is regenerated.

- release_branch:

  Character. Name of the release branch to sync to.

- owner:

  Character. GitHub repository owner.

- repo:

  Character. GitHub repository name.

- tag:

  Character. Release tag passed to the generator function.

- verbose:

  Logical. If `TRUE`, prints progress messages.

- log:

  Logical. If `TRUE`, log events are recorded.

- log_name:

  Character or `NULL`. Leave it NULL to make the name be internally
  generated.

## Value

Invisibly returns `NULL`.
