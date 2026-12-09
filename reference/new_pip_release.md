# Create new release for PIP update

Register or remove release metadata in GitHub without creating or
deleting local data directories. Use
[`setup_working_release()`](https://pip-technical-team.github.io/pipfun/reference/setup_working_release.md)
to initialize the repository folders for a registered release.

CAUTION: Use this functions with care.

## Usage

``` r
new_pip_release(
  release = format(Sys.Date(), "%Y%m%d"),
  identity = getOption("pipfun.identities"),
  verbose = getOption("pipfun.verbose"),
  root_dir = lifecycle::deprecated(),
  working_dir = lifecycle::deprecated(),
  ppps = lifecycle::deprecated(),
  ...
)

remove_pip_release(
  release,
  identity = getOption("pipfun.identities"),
  verbose = getOption("pipfun.verbose"),
  working_dir = lifecycle::deprecated(),
  ppps = lifecycle::deprecated(),
  confirm_remove = getOption("pipfun.confirm_remove"),
  ...
)
```

## Arguments

- release:

  character: release name in the form of "%Y%m%d". Defaults to current
  date.

- identity:

  character. Defaults to the first value of
  `getOption("pipfun.identities")`

- verbose:

  A logical: whether to print detailed messages about the process. The
  default is `TRUE`

- root_dir:

  Deprecated and ignored here. Supply `main_dir` and `root_dir` to
  [`setup_working_release()`](https://pip-technical-team.github.io/pipfun/reference/setup_working_release.md)
  to choose local repository and globals paths.

- working_dir:

  Deprecated and ignored here. Use `main_dir` in
  [`setup_working_release()`](https://pip-technical-team.github.io/pipfun/reference/setup_working_release.md)
  to choose local repository paths.

- ppps:

  Deprecated. Registering a release no longer depends on PPP versions.

- ...:

  Arguments passed on to
  [`get_pip_releases`](https://pip-technical-team.github.io/pipfun/reference/get_pip_releases.md)

  `owner`

  :   character: owner of repo

  `repo`

  :   character: repository name

  `file_path`

  :   character: file or folder path

  `branch`

  :   character: branch where the file or folder is

  `creds`

  :   list. Basically, it is
      [`get_github_creds()`](https://pip-technical-team.github.io/pipfun/reference/get_github_creds.md)

- confirm_remove:

  logical: if `TRUE`, skip the YES/NO confirmation for removing release
  metadata. PROD removals still require the configured password.
  Defaults to `getOption("pipfun.confirm_remove")`.

## Value

Invisibly returns a list with `aux_dir`, `pc_dir`, and `release_info`.
`release_info` contains the metadata returned by
[`save_to_gh()`](https://pip-technical-team.github.io/pipfun/reference/save_to_gh.md).
The retained compatibility fields `aux_dir` and `pc_dir` are `NULL`
because local directories are no longer managed here. If confirmation is
declined, `remove_pip_release()` invisibly returns `FALSE`.

## Examples

``` r
if (FALSE) { # \dontrun{
new_pip_release()
} # }
```
