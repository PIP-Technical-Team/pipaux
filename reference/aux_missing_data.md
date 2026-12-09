# Create table with missing countries

Create table with missing countries

## Usage

``` r
aux_missing_data(
  action = c("update", "load"),
  owner = getOption("pipfun.ghowner"),
  verbose = FALSE,
  tag = NULL
)
```

## Arguments

- action:

  character: Either "load" or "update". Default is "update". If "update"
  data will be updated on the system. If "load" data is loaded in
  memory.

- owner:

  character: Github repo owner. Default is `getOption("pipfun.ghowner")`

- verbose:

  logical: If TRUE, print verbose output. Default is FALSE.

- tag:

  character: specific release to be used in the update.

## Value

if `action = "update"` returns logical. If `action = "load"` returns a
data.table
