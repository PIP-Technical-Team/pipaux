# Initialize auxiliary data update log

Creates a new log for tracking auxiliary data updates within a cascade.
If a log already exists in the current cascade, reuses the existing log
instead of creating a new one.

## Usage

``` r
init_aux_log(overwrite = TRUE)
```

## Arguments

- overwrite:

  logical: If `TRUE` (default), overwrites existing log file. If
  `FALSE`, appends to existing log.

## Value

character: Name of the initialized log
