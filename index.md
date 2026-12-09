# Manage auxiliary data by release

pipaux · Data pipeline

Load versioned reference inputs and follow the maintenance workflow for
CPI, PPP, population and other tables.

[Start here](#start-here)[Function
reference](https://pip-technical-team.github.io/pipaux/reference/index.md)

## Start here

With access to the PIP data store, select a working release and request
a table using the load action. The example reads CPI data for the
selected release.

``` r

pipfun::setup_working_release(release = release, identity = "TEST")
cpi <- pipaux::aux_cpi(action = "load")
head(cpi)
```

## Guides and reference

### [Load reference tables](https://pip-technical-team.github.io/pipaux/reference/aux_cpi.md)

Start with CPI. The reference also covers PPP and population.

### [Update auxiliary data](https://pip-technical-team.github.io/pipaux/articles/detailed_update_workflow.md)

Follow the update procedure for a release.

### [Release branches](https://pip-technical-team.github.io/pipaux/articles/managing_release_branches.md)

Understand how auxiliary data are versioned.

### [Pipeline presentation](https://pip-technical-team.github.io/pipaux/slides.md)

View the original auxiliary pipeline slide deck.

## Installation

For a coordinated installation, use the [MetaPIP setup
guide](https://pip-technical-team.github.io/metapip/articles/getting-started.html).
