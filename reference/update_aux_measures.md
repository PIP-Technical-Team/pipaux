# Update specified auxiliary data measures

Updates one or more auxiliary data measures and their dependencies, in
dependency order. If `measures` is `NULL`, all measures available under
`owner` are updated. Resolves dependency order by reading the shared
dependency manifest via `read_dependencies()`.

## Usage

``` r
update_aux_measures(
  measures = NULL,
  repo = NULL,
  owner = getOption("pipfun.ghowner"),
  tag = NULL,
  log = TRUE,
  log_overwrite = TRUE,
  verbose = FALSE,
  halt_on_dep_fail = FALSE,
  log_save = FALSE,
  log_name = NULL
)
```

## Arguments

- measures:

  Character vector or `NULL`. Names of measures to update (e.g.,
  `c("cpi", "ppp")`). If `NULL`, all available measures are updated in
  dependency order.

- repo:

  Character or `NULL`. Default repository name. If `NULL`, a repository
  name is derived as `"aux_<measure>"` for each measure.

- owner:

  Character. GitHub repository owner. Defaults to
  `getOption("pipfun.ghowner")`.

- tag:

  Character or `NULL`. Release tag passed to the generator function.
  Defaults to the release branch name if `NULL`.

- log:

  Logical. If `TRUE`, audit log events are recorded. Default is `TRUE`.

- log_overwrite:

  Logical. If `TRUE`, overwrites an existing log with the same name.
  Default is `TRUE`.

- verbose:

  Logical. If `TRUE`, prints progress messages. Default is `FALSE`.

- halt_on_dep_fail:

  Logical. If `TRUE`, stops execution when a dependency update fails.
  Default is `FALSE`.

- log_save:

  Logical. If `TRUE`, persists the final log to the auxiliary metadata
  path via
  [`pipfun::log_save()`](https://pip-technical-team.github.io/pipfun/reference/log_save.html).
  Default is `FALSE`.

- log_name:

  Character or `NULL`. Leave it NULL.

## Value

Invisibly returns `NULL`.

## Examples

``` r
if (FALSE) { # \dontrun{
update_aux_measures()
update_aux_measures(measures = c("cpi", "ppp"), verbose = TRUE)
update_aux_measures(measures = "gdp", log_save = TRUE)
} # }
```
