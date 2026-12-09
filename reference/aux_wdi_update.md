# Update National accounts data from WDI

GDP and HFCE data from WDI.

## Usage

``` r
aux_wdi_update(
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

  character, branch in which to find the data, default is NULL, which
  means it will be determined based on the current release and identity

- tag:

  character: specific release to be used in the update.

- detail:

  has an option TRUE/FALSE, default value is FALSE

## Value

data.table with gdp and pce variables

## Examples

``` r
if (FALSE) { # \dontrun{
aux_wdi_update()} # }
```
