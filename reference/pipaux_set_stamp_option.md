# Forward advanced stamp options

Low-level helper to forward arguments directly to
[`stamp::st_opts()`](https://randrescastaneda.github.io/stamp/reference/st_opts.html)
for advanced configuration. Most users should prefer
[`pipaux_set_versioning()`](https://pip-technical-team.github.io/pipaux/reference/pipaux_set_versioning.md)
for simple mode selection.

## Usage

``` r
pipaux_set_stamp_option(...)
```

## Arguments

- ...:

  Named options passed on to
  [`stamp::st_opts()`](https://randrescastaneda.github.io/stamp/reference/st_opts.html).

## Value

Invisibly returns TRUE on completion.

## Details

Set stamp options (advanced)
