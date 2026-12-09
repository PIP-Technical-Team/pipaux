# Censoring data

Load or update censoring data

## Usage

``` r
aux_censoring(
  action = c("update", "load"),
  owner = getOption("pipfun.ghowner"),
  tag = NULL,
  verbose = FALSE,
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

- ...:

  Additional arguments passed to
  [`pip_aux_save()`](https://pip-technical-team.github.io/pipaux/reference/pip_aux_save.md)
  when `action = "update"`.

## Details

If `action = "update"`, the function retrieves the most recent censoring
data files from the GitHub repo and saves them locally in the auxiliary
data directory.

If `action = "load"`, the function reads the previously saved local
version of the censoring data and returns it as a list of data.tables.
