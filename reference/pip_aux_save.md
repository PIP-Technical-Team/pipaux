# Save data to auxiliary data path

Save data to auxiliary data path

## Usage

``` r
pip_aux_save(x, id, verbose = TRUE, ...)
```

## Arguments

- x:

  Data to be saved

- id:

  Name of the file

- verbose:

  logical: If TRUE, print verbose output. Default is TRUE.

- ...:

  Additional arguments to be passed to
  [`pipload::pip_write()`](https://pip-technical-team.github.io/pipload/reference/pip_write.html)

## Value

Invisibly returns the save result list from
[`pipload::pip_write()`](https://pip-technical-team.github.io/pipload/reference/pip_write.html)
/
[`stamp::st_save()`](https://randrescastaneda.github.io/stamp/reference/st_save.html)
with `path`, `version_id`, and `skipped` (resolving the retained
`version_id` when a save is skipped under content-based versioning).
