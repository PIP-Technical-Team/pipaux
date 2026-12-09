# Simulate changes by modifying a measure's artifact and save it using pip_aux_save

Simulate changes by modifying a measure's artifact and save it using
pip_aux_save

## Usage

``` r
simulate_changes(
  measure,
  seed = 123,
  drop = NULL,
  indices = NULL,
  verbose = TRUE
)
```

## Arguments

- measure:

  Character. The name of the measure artifact (e.g. "gdp", "ppp",
  "countries")

- seed:

  An optional seed for reproducibility

- drop:

  Numeric vector of row indices to drop (optional)

- indices:

  Numeric vector of row indices to modify for the measure variable
  (optional)

- verbose:

  Logical. Whether to print messages.

## Value

Invisibly returns the modified data.table
