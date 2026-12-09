# Fetch GDP data from WEO

Create a dataset with GDP data from World Economic Outlook.

## Usage

``` r
aux_weo(
  action = c("update", "load"),
  owner = getOption("pipfun.ghowner"),
  tag = NULL,
  verbose = FALSE,
  detail = getOption("pipaux.detail.raw")
)
```

## Arguments

- action:

  character: Either "load" or "update". Default is "update". If "update"
  data will be updated on the system. If "load" data is loaded in
  memory.

- owner:

  character: Github repo owner. Default is `getOption("pipfun.ghowner")`

- tag:

  character: specific release to be used in the update.

- verbose:

  logical: If TRUE, print verbose output. Default is FALSE.

- detail:

  has an option TRUE/FALSE, default value is FALSE

## Details

Note that the most recent version most be downloaded from imf.org and
saved as an .xls file in `<maindir>/_aux/weo/`. The filename should be
in the following structure `WEO_<YYYY-DD-MM>.xls`. Due to potential file
corruption the file must be opened and re-saved before it can be updated
with `aux_weo()`. Hopefully in the future IMF will stop using an `.xls`
file that's not really xls.
