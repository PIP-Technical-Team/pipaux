# Update CPI

Update CPI

## Usage

``` r
aux_cpi_update(
  owner = getOption("pipfun.ghowner"),
  detail = getOption("pipaux.detail.raw"),
  branch = NULL,
  tag = tag
)
```

## Arguments

- owner:

  character: Github repo owner. Default is `getOption("pipfun.ghowner")`

- detail:

  has an option TRUE/FALSE, default value is pipaux.detail.raw option

- tag:

  character: specific release to be used in the update.
