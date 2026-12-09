# Resolve repository and owner for a measure

Applies special-case overrides for measures that live in non-standard
repositories or under a different GitHub owner. `"income_groups"` and
`"country_list"` resolve to repo `"Class"`; `"nan"` always resolves to
owner `"PIP-Technical-Team"`.

## Usage

``` r
resolve_measure_repo_owner(measure, repo, owner)
```

## Arguments

- measure:

  Character. The measure name.

- repo:

  Character. Default repository name.

- owner:

  Character. Default owner name.

## Value

A named list with elements `repo` and `owner`.
