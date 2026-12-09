# Validate clean cpi data

Validates either the pre-melt wide cleaned CPI schema (with `year` and
`reporting_level` renamed from
[`aux_cpi_clean()`](https://pip-technical-team.github.io/pipaux/reference/aux_cpi_clean.md)
output) or the persisted long CPI schema keyed by `country_code`,
`year`, `survey_acronym`, `reporting_level`, and `cpi_year`. Schema
selection is automatic based on the presence of `cpi_year` and
`cpi_value` and absence of wide `cpi2011`/`cpi2017` columns.

## Usage

``` r
cpi_validate_output(cpi, detail = getOption("pipaux.detail.output"))
```

## Arguments

- cpi:

  clean cpi data (wide pre-melt or persisted long schema)

- detail:

  has an option TRUE/FALSE, default value is FALSE
