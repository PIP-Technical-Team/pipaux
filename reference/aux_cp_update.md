# Update Country Profiles

Update a list with country profiles data

## Usage

``` r
aux_cp_update(owner = getOption("pipfun.ghowner"), branch, tag = tag, ...)
```

## Arguments

- owner:

  character: Github repo owner. Default is `getOption("pipfun.ghowner")`

- tag:

  character: specific release to be used in the update.

- ...:

  Additional arguments passed to
  [`pip_aux_save()`](https://pip-technical-team.github.io/pipaux/reference/pip_aux_save.md)
  when `action = "update"`.
