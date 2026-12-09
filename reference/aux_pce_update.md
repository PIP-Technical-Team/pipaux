# Update PCE

Update PCE data using WDI and Special cases.

## Usage

``` r
aux_pce_update(
  owner = getOption("pipfun.ghowner"),
  branch = NULL,
  tag = branch,
  verbose = FALSE,
  detail = getOption("pipaux.detail.raw")
)
```

## Arguments

- owner:

  character: Github repo owner. Default is `getOption("pipfun.ghowner")`

- branch:

  character: either "DEV" or "PROD". Refers to the branch that will be
  used to update either the development server or production.

- tag:

  character: specific release to be used in the update.

- verbose:

  logical: If TRUE, print verbose output. Default is FALSE.

- detail:

  has an option TRUE/FALSE, default value is FALSE
