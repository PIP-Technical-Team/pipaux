# Recursively process dependencies for a measure

Reads the dependency graph and calls
[`aux_fun()`](https://pip-technical-team.github.io/pipaux/reference/aux_fun.md)
for each upstream dependency of `measure` that has not yet been
processed. Tracks processed measures via the `processed` environment to
prevent cyclic re-processing.

## Usage

``` r
process_dependencies(
  measure,
  processed,
  owner,
  tag,
  verbose,
  log,
  log_name = NULL,
  halt_on_dep_fail = FALSE
)
```

## Arguments

- measure:

  Character. The measure whose dependencies should be processed.

- processed:

  Environment. Tracks already-processed measures to avoid cycles.
  Modified in-place.

- owner:

  Character. GitHub repository owner.

- tag:

  Character. Release tag used when updating dependencies.

- verbose:

  Logical. If `TRUE`, prints progress messages.

- log:

  Logical. If `TRUE`, log events are recorded.

- log_name:

  Character or `NULL`. Explicit log name to use. If `NULL`, logging is
  skipped even when `log = TRUE`.

- halt_on_dep_fail:

  Logical. If `TRUE`, stops execution when a dependency update fails. If
  `FALSE`, errors are logged and processing continues.

## Value

Invisibly returns `NULL`. The `processed` environment is modified as a
side effect.
