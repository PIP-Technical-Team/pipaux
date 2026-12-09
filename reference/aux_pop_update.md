# Update POP

Update POP

## Usage

``` r
aux_pop_update(
  owner = getOption("pipfun.ghowner"),
  branch = NULL,
  tag = branch,
  verbose = FALSE,
  detail = getOption("pipaux.detail.raw")
)
```

## Arguments

- owner:

  character: Github repo owner. Default is `getOption("pipfun.ghowner")`

- branch:

  character: branch name to load data from GH. If NULL, it will be set
  to the current release branch.

- tag:

  character: specific release to be used in the update.

- verbose:

  logical: If TRUE, print verbose output. Default is FALSE.

- detail:

  has an option TRUE/FALSE, default value is FALSE
