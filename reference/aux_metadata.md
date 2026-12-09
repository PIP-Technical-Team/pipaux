# PIP Survey Metadata

Update or load a dataset with survey metadata.

## Usage

``` r
aux_metadata(
  action = c("update", "load"),
  owner = getOption("pipfun.ghowner"),
  tag = NULL,
  verbose = FALSE,
  detail = getOption("pipaux.detail.raw")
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
