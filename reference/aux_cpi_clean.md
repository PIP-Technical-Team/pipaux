# Clean CPI data

Clean CPI data from Datalibweb to meet PIP protocols.

## Usage

``` r
aux_cpi_clean(x, cpivar = getOption("pipaux.cpivar"))
```

## Arguments

- x:

  dataset with CPI data from
  [`aux_cpi_update()`](https://pip-technical-team.github.io/pipaux/reference/aux_cpi_update.md).

- cpivar:

  character: CPI variable to be used as default. Currently it is
  "cpi2011".
