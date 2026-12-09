# PIP PFW

Load or update PIP Price Framework data.

## Usage

``` r
aux_pfw(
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

  has an option TRUE/FALSE, default value is FALSE

- ...:

  parameters to be passed to the loading functions depending of the
  extension used

## Value

For `action = "load"`, the loaded `data.table`. For `action = "update"`,
invisibly returns the save-result list from
[`pip_aux_save()`](https://pip-technical-team.github.io/pipaux/reference/pip_aux_save.md)
containing `path`, `version_id`, and `skipped`.
