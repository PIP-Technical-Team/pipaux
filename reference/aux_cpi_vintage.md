# Check CPI Vintage

Check CPI Vintage

## Usage

``` r
aux_cpi_vintage(
  msrdir = fs::path(gls$PIP_DATA_DIR, "_aux/", measure),
  dlwdir = Sys.getenv("PIP_DLW_ROOT_DIR"),
  force = FALSE
)
```

## Arguments

- msrdir:

  character: measure directory.

- dlwdir:

  character: Datalibweb directory

- force:

  logical: If TRUE force update of vintage level 1.
