# Chain values

Chain GDP or PCE values.

## Usage

``` r
chain_values(dt, base_var, replacement_var, new_name, by = "country_code")
```

## Arguments

- dt:

  data.table: A table.

- base_var:

  character: Name of base variable, e.g. 'wdi_gdp'.

- replacement_var:

  character: Name of replacement variable, e.g. 'weo_gdp'.

- new_name:

  character: Name of replacement variable, e.g. 'weo_gdp'.

- by:

  character: A vector with columns to split `dt` by. Defaults to
  'country_code'.
