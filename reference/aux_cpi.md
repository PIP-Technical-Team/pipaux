# PIP CPI

Load or update PIP CPI data.

## Usage

``` r
aux_cpi(
  action = c("update", "load"),
  owner = getOption("pipfun.ghowner"),
  tag = NULL,
  verbose = FALSE,
  detail = getOption("pipaux.detail.raw"),
  ...
)
```

## Arguments

- action:

  character: Either "load" or "update". Default is "update". If "update"
  data will be updated on the system. If "load" data is loaded in
  memory.

- owner:

  character: Github repo owner. Default is `getOption("pipfun.ghowner")`

- tag:

  character: specific release to be used in the update.

- verbose:

  logical: If TRUE, print verbose output. Default is FALSE.

- detail:

  has an option TRUE/FALSE, default value is pipaux.detail.raw option

- ...:

  Additional arguments passed to
  [`pip_aux_save()`](https://pip-technical-team.github.io/pipaux/reference/pip_aux_save.md)
  when `action = "update"`.

## Value

For `action = "load"`, the loaded `data.table`. For `action = "update"`,
invisibly returns the save-result list from
[`pip_aux_save()`](https://pip-technical-team.github.io/pipaux/reference/pip_aux_save.md)
containing `path`, `version_id`, and `skipped`.
