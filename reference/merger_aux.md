# Merge auxiliary datasets

Merge auxiliary datasets

## Usage

``` r
merger_aux(
  aux_data1,
  aux_data2,
  merge_type = c("left", "right", "full", "using", "master", "inner"),
  commn_vars = FALSE,
  ...
)
```

## Arguments

- aux_data1:

  auxiliary data one

- aux_data2:

  auxiliary data two

- merge_type:

  merge/ join type, the default is left join, options (left, right,
  full, using, master, inner)

- commn_vars:

  option to keep or retain common variables, default is TRUE

- ...:

  Additional arguments passed to joyn functions.

## Value

data.table with key information
