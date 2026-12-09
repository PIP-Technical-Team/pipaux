# Detect if the current call is top-level

Returns `TRUE` if the function is being called from the top-level
environment (interactive session or script), `FALSE` if called from
within another function.

## Usage

``` r
is_top_level()
```

## Value

Logical. `TRUE` if called from the top level, `FALSE` otherwise.
