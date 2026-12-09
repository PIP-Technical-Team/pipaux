# Manage auxiliary data by release

pipaux · Data pipeline

Load versioned reference inputs and follow the maintenance workflow for
CPI, PPP, population and other tables.

[Install](#installation)[Start here](#start-here)[Function
reference](https://pip-technical-team.github.io/pipaux/reference/index.md)

A poverty estimate needs the right price, purchasing power and
population inputs for its release. pipaux maintains the versions of
those reference tables. Start with the CPI read below. Use the update
guide when you are maintaining a release.

## Installation

The installer follows the GitHub dependency revisions recorded in
`DESCRIPTION`. Working with release tables also requires access to the
PIP data store.

``` r

if (!requireNamespace("pak", quietly = TRUE)) install.packages("pak")
pak::pak("PIP-Technical-Team/pipaux@PROD", dependencies = NA)
library(pipaux)
```

For coordinated setup and pinned versions, see the [MetaPIP setup
guide](https://pip-technical-team.github.io/metapip/articles/getting-started.html).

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

## Where it fits

pipaux supplies versioned CPI, PPP, population and other auxiliary
inputs used when pipdata prepares surveys and when the platform reports
estimates.

**From inputs to indicators** · Prepare data → Estimate indicators →
Serve results

### Prepare

- [pipaux](https://pip-technical-team.github.io/pipaux/)
- [pipdata](https://pip-technical-team.github.io/pipdata/)
- [pipload](https://pip-technical-team.github.io/pipload/)

### Estimate

- [wbpip](https://pip-technical-team.github.io/wbpip/)
- [pipster](https://pip-technical-team.github.io/pipster/)

### Serve

- [pipapi](https://pip-technical-team.github.io/pipapi/)

### Set up and coordinate

- [metapip](https://pip-technical-team.github.io/metapip/)
- [pipfun](https://pip-technical-team.github.io/pipfun/)
- [pipsystem](https://pip-technical-team.github.io/pipsystem/)

### Test separately

- [pipfaker (in
  progress)](https://pip-technical-team.github.io/pipfaker/)
