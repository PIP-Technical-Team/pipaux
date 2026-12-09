# PIP PPP

Load or update PPP data.

## Usage

``` r
aux_ppp(
  action = c("update", "load"),
  owner = getOption("pipfun.ghowner"),
  tag = NULL,
  detail = getOption("pipaux.detail.raw"),
  verbose = FALSE,
  ppp_defaults = TRUE,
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

- detail:

  has an option TRUE/FALSE, default value is FALSE

- verbose:

  logical: If TRUE, print verbose output. Default is FALSE.

- ppp_defaults:

  logical: whether to set default PPP

- ...:

  Additional arguments passed to
  [`pip_aux_save()`](https://pip-technical-team.github.io/pipaux/reference/pip_aux_save.md)
  when `action = "update"`.

## Value

For `action = "load"`, the loaded `data.table`. For `action = "update"`,
invisibly returns the save-result list from
[`pip_aux_save()`](https://pip-technical-team.github.io/pipaux/reference/pip_aux_save.md)
containing `path`, `version_id`, and `skipped`.
