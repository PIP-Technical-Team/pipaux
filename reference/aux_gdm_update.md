# Update GDM

Update GDM data using the PovcalNet Masterfile.

## Usage

``` r
aux_gdm_update(
  owner = getOption("pipfun.ghowner"),
  branch,
  tag = branch,
  detail = getOption("pipaux.detail.raw")
)
```

## Arguments

- owner:

  character: Github repo owner. Default is `getOption("pipfun.ghowner")`

- tag:

  character: specific release to be used in the update.

- detail:

  has an option TRUE/FALSE, default value is FALSE
