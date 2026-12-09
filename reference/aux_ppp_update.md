# Update PPP

Update PPP

## Usage

``` r
aux_ppp_update(
  owner = getOption("pipfun.ghowner"),
  branch = NULL,
  tag = NULL,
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
