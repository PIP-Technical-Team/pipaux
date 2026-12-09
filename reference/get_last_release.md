# Get the most recent previous release of a specific identity

Searches the `aux_data` parent directory for release folders and returns
the latest one prior to `current_release` that matches the specified
identity (e.g., `"PROD"` or `"TEST"`).

## Usage

``` r
get_last_release(aux_data_path, current_release, identity)
```

## Arguments

- aux_data_path:

  Character. Path to the current release's `aux_data` directory. The
  function moves up one level to find sibling release folders.

- current_release:

  Character. Current release string in the format `"YYYYMMDD_identity"`
  (e.g., `"20260202_TEST"`).

- identity:

  Character. The identity suffix to filter releases (e.g., `"PROD"`,
  `"TEST"`). Case-sensitive.

## Value

A character scalar with the most recent matching release prior to
`current_release`. Throws an error if no older matching release is
found.
