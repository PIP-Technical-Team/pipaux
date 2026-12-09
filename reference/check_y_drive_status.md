# Check Y-drive status for an auxiliary data measure

Checks if the local Y-drive version of the auxiliary data is in sync
with GitHub (via SHA comparison) and with the current generator function
code (via code hash comparison).

## Usage

``` r
check_y_drive_status(measure, verbose = TRUE)
```

## Arguments

- measure:

  Character. Name of the auxiliary data measure (e.g., `"cpi"`).

- verbose:

  Logical. If `TRUE`, prints status messages. Default is `TRUE`.

## Value

A named list with:

- update_y:

  Logical. `TRUE` if the Y-drive data is out of sync and needs updating.

- reason:

  Character. Human-readable explanation of the status.

## Examples

``` r
if (FALSE) { # \dontrun{
check_y_drive_status("cpi")
} # }
```
