# pipaux: Helper wrappers for stamp versioning options

Small helpers to manage `stamp`-based versioning behaviour used by
pipaux. These functions provide a simple, stable API for:

- switching between common versioning modes,

- reading the active mode, and

- resetting stamp options to the pipaux defaults.

They intentionally keep the surface small and forward arguments to
`stamp` so the package can adopt stamp improvements without internal
changes.

## Details

pipaux relies on the `stamp` package to manage auxiliary-data
versioning. The three supported high-level modes are:

- "content": only create a new version when data content or code changes
  (default)

- "timestamp": create a new version on every save

- "off": overwrite the current artifact (no versioning)

Use
[`pipaux_set_stamp_option()`](https://pip-technical-team.github.io/pipaux/reference/pipaux_set_stamp_option.md)
to forward lower-level, advanced options directly to
[`stamp::st_opts()`](https://randrescastaneda.github.io/stamp/reference/st_opts.html)
when you need finer control.

## Examples

``` r
if (FALSE) { # \dontrun{
# set behaviour to create a new version only when content or code changes
pipaux_set_versioning("content")

# set behaviour to always create a new version (useful for debugging)
pipaux_set_versioning("timestamp")

# temporarily disable versioning (overwrites files)
pipaux_set_versioning("off")

# query current mode
pipaux_get_versioning()

# set a lower-level stamp option (advanced)
pipaux_set_stamp_option(force_on_code_change = FALSE)

# reset to pipaux defaults
pipaux_reset_stamp_options()
} # }
```
