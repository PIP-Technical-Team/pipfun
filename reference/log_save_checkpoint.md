# Save a named logging checkpoint

Saves the current named `piplog` with a stage-specific identifier and
checkpoint metadata. The wrapper keeps checkpoint naming consistent
across DLW and pipeline stages while forwarding safe additional
[`log_save()`](https://pip-technical-team.github.io/pipfun/reference/log_save.md)
options.

## Usage

``` r
log_save_checkpoint(
  name = getOption("pipfun.log.default", "default"),
  stage = "dlw",
  alias = NULL,
  metadata = list(),
  code = NULL,
  ...
)
```

## Arguments

- name:

  Name of the in-memory log to save (default: `"default"`).

- stage:

  Checkpoint stage. Must be exactly `"dlw"` or `"pipeline"`.

- alias:

  Optional stamp alias used for persistence. Defaults to the stamp
  package default alias.

- metadata:

  Optional named list of custom checkpoint metadata. The canonical
  `stage` and `checkpoint_time` fields are always supplied by this
  function.

- code:

  Optional code object to include in the checkpoint code hash.

- ...:

  Additional named arguments passed to
  [`log_save()`](https://pip-technical-team.github.io/pipfun/reference/log_save.md)
  and then to
  [`stamp::st_save()`](https://randrescastaneda.github.io/stamp/reference/st_save.html).

## Value

Invisibly returns the result from
[`log_save()`](https://pip-technical-team.github.io/pipfun/reference/log_save.md).
