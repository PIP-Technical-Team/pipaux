# Summarize auxiliary data update log

Extracts a `measure` / `status` summary table from a pipaux update log.

## Usage

``` r
aux_log_summary(log_name = aux_log_last_name())
```

## Arguments

- log_name:

  character: Name of the log to retrieve. Defaults to the last auxiliary
  update log.

## Value

A `data.table` with columns `measure` and `status` (`"success"` or
`"error"`).
