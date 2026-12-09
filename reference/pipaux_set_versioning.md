# Set versioning mode

Choose a simple, high-level versioning mode for pipaux.

## Usage

``` r
pipaux_set_versioning(mode = c("content", "timestamp", "off"))
```

## Arguments

- mode:

  Character: one of "content", "timestamp", or "off".

  - "content" (default) Save only when content or code changes.

  - "timestamp" Save on every call.

  - "off" Disable versioning (overwrite current file).

## Value

Invisibly returns the chosen mode (character).

## Details

Set pipaux versioning mode
