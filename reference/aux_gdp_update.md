# Update GDP

Update GDP data using WDI, Maddison and Special cases.

## Usage

``` r
aux_gdp_update(
  owner = getOption("pipfun.ghowner"),
  branch = NULL,
  tag = branch,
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

- detail:

  has an option TRUE/FALSE, default value is FALSE
