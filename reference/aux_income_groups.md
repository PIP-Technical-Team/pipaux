# PIP series of income group

Update or load a dataset with historical income groups. The raw files
are not available in the PIP-Technical-Team group but in the
Povcalnet-team group.

## Usage

``` r
aux_income_groups(
  action = c("update", "load"),
  verbose = FALSE,
  owner = getOption("pipfun.ghowner"),
  detail = getOption("pipaux.detail.raw")
)
```

## Arguments

- action:

  character: Either "load" or "update". Default is "update". If "update"
  data will be updated on the system. If "load" data is loaded in
  memory.

- verbose:

  logical: If TRUE, print verbose output. Default is FALSE.

- owner:

  character: Github repo owner. Default is `getOption("pipfun.ghowner")`

- detail:

  has an option TRUE/FALSE, default value is FALSE
