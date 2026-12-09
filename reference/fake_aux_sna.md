# Fake PIP SNA function

Fake PIP SNA function

## Usage

``` r
fake_aux_sna(
  action = c("update", "load"),
  owner = getOption("pipfun.ghowner"),
  maindir = getOption("pipaux.working_dir"),
  branch = paste0(wrk_release$release, "_", wrk_release$identity),
  tag = match.arg(branch),
  from = c("gh", "file", "api")
)
```

## Arguments

- action:

  character: Either "load" or "update". Default is "update". If "update"
  data will be updated on the system. If "load" data is loaded in
  memory.

- owner:

  character: Github repo owner. Default is `getOption("pipfun.ghowner")`

- maindir:

  character: Main directory for the package.

- branch:

  character: either "DEV" or "PROD". Refers to the branch that will be
  used to update either the development server or production.

- tag:

  character: specific release to be used in the update.

- from:

  character: Source to load data from.
