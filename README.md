
<!-- README.md is generated from README.Rmd. Please edit that file -->

# pipaux

<!-- badges: start -->

[![R-CMD-check](https://github.com/PIP-Technical-Team/pipaux/workflows/R-CMD-check/badge.svg)](https://github.com/PIP-Technical-Team/pipaux/actions?workflow=R-CMD-check)
[![Codecov test
coverage](https://codecov.io/gh/PIP-Technical-Team/pipaux/branch/master/graph/badge.svg)](https://app.codecov.io/gh/PIP-Technical-Team/pipaux?branch=master)
<!-- badges: end -->

The `pipaux` package updates the auxiliary tables used by PIP and
compares their values within and across releases. The `stamp` package
decides which tables need work and saves them with the versions of their
inputs.

## Installation

You can install the development version from
[GitHub](https://github.com/) with:

``` r
# install.packages("devtools")
devtools::install_github("PIP-Technical-Team/pipaux")
```

``` r
# library(pipaux)
devtools::load_all()
```

## Working release

Choose a release before updating or comparing tables.

``` r
pipfun::setup_working_release(release = "20260202", identity = "TEST")
```

## Preview and update

``` r
aux_pending(c("pfw", "countries"))
result <- update_aux_measures("countries")
result[, .(measure, status, reason)]
pipfun::log_get("pipaux_update_log")
```

The preview lists requested tables that need work or are waiting. It
reads the release as it stands. It makes no changes. An empty result
means all requested tables are current.

An update first brings each release source branch up to date from `DEV`.
It checks the files, functions and other inputs used by each table. For
example, a change to the country list can require a new check of PFW
even when the PFW file is unchanged. A change to an unrelated file has
no effect.

Use `update_aux_measures()` for all tables. Naming a table includes its
inputs. Naming `ppp` includes its list of vintages. The first update of
an older release saves one new version of each requested table and its
inputs.

## Reading the result

Each row reports a table, its status, the reason, a message and the
saved version when available. A table can be built, unchanged after
calculation, skipped because it was current, failed or blocked by a
problem.

A failed read or save can be tried on the next update. A failed data
check needs a correction and an analyst’s review. Tables using a failed
input wait. Other work continues. Set `halt_on_dep_fail = TRUE` to raise
an error at the end if any table failed or is waiting.

``` r
# After correcting the input and reviewing the failure
update_aux_measures("pfw", reviewed = "pfw")
```

## Load and compare

``` r
gdp <- pipload::load_aux_data("gdp")
compare_aux_releases(old_release = "YYYYMMDD_TEST")
compare_aux_vintages(measures = "gdp")
```

See `vignette("detailed_update_workflow", package = "pipaux")` for how
updates handle files, saved tables and failures.
