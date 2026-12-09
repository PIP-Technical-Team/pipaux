# PIP GDM

Load or update grouped data means dataset from PovcalNet Masterfile. See
details.

## Usage

``` r
aux_gdm(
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

## Details

Survey means cannot be automatically calculated for grouped data, so at
some stage the mean needs to be entered manually. This function reads
from the PCN Masterfile to ensure that PCN and PIP uses the same data
means.

The dependency on the PCN Masterfile should be changed in the future.
