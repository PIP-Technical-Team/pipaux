# Update PFW

Update PFW

## Usage

``` r
aux_pfw_update(
  owner = getOption("pipfun.ghowner"),
  branch = NULL,
  tag = NULL,
  detail = getOption("pipaux.detail.raw"),
  ...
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

- detail:

  has an option TRUE/FALSE, default value is FALSE

- ...:

  parameters to be passed to the loading functions depending of the
  extension used
