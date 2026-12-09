# List of countries

Load or update dataset with WDI countries. See details.

## Usage

``` r
aux_country_list(
  action = c("update", "load"),
  detail = getOption("pipaux.detail.raw"),
  verbose = FALSE,
  ...
)
```

## Arguments

- action:

  character: Either "load" or "update". Default is "update". If "update"
  data will be updated on the system. If "load" data is loaded in
  memory.

- detail:

  has an option TRUE/FALSE, default value is FALSE

- verbose:

  logical: If TRUE, print verbose output. Default is FALSE.

- ...:

  Additional arguments passed to
  [`pip_aux_save()`](https://pip-technical-team.github.io/pipaux/reference/pip_aux_save.md)
  when `action = "update"`.

## Value

logical if `action = "update"` or data.table if `action = "load"`

## Details

This function creates a combined dataset of countries in WDI and their
respective regional classification by querying
[`wbstats::wb_countries()`](https://rdrr.io/pkg/wbstats/man/wb_end_point_info.html),
as well as reading from the PovcalNet Masterfile to fetch PCN region
codes.

The dependency on the PCN Masterfile should be changed in the future.
