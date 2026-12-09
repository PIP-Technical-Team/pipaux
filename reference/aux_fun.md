# Update auxiliary data for a measure and its dependencies

Main entry point for updating a single auxiliary data measure. Resolves
the release branch from the working environment, processes upstream
dependencies via
[`process_dependencies()`](https://pip-technical-team.github.io/pipaux/reference/process_dependencies.md),
checks whether updates are needed via
[`get_fs_status()`](https://pip-technical-team.github.io/pipaux/reference/get_fs_status.md),
and calls
[`execute_update()`](https://pip-technical-team.github.io/pipaux/reference/execute_update.md)
if required. Top-level calls initialise and finalise the audit log
automatically.

## Usage

``` r
aux_fun(
  measure,
  repo = NULL,
  owner = getOption("pipfun.ghowner"),
  processed = new.env(parent = emptyenv()),
  tag = NULL,
  log = TRUE,
  log_overwrite = TRUE,
  verbose = FALSE,
  halt_on_dep_fail = FALSE,
  log_name = NULL
)
```

## Arguments

- measure:

  Character. Name of the auxiliary data measure to update (e.g.,
  `"cpi"`, `"ppp"`).

- repo:

  Character or `NULL`. GitHub repository name. Defaults to
  `"aux_<measure>"` if `NULL`.

- owner:

  Character. GitHub repository owner. Defaults to
  `getOption("pipfun.ghowner")`.

- processed:

  Environment. Tracks already-processed measures to avoid cyclic
  dependency updates. Defaults to a fresh empty environment.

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

- log_name:

  Character or `NULL`. Leave it NULL.

## Value

Invisibly returns `NULL`.

## Examples

``` r
if (FALSE) { # \dontrun{
aux_fun(measure = "cpi")
aux_fun(measure = "ppp", verbose = TRUE)
} # }
```
