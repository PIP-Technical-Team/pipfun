# PIP Release Management

``` r

#devtools::load_all(".")
library(pipfun)
```

## Introduction

The World Bank’s Poverty and Inequality Platform (PIP) updates global
poverty data twice a year, typically about a month before the Spring and
Annual Meetings. The
[pipfun](https://pip-technical-team.github.io/pipfun) package allows you
to manage PIP releases directly from your R session, simplifying tasks
related to accessing and managing these updates.

## Basics

The most relevant information for PIP is stored in the *pip_info*
repository of the *PIP-Technical-team* GitHub group. To retrieve all
available releases, run:

``` r

old_release <- get_pip_releases()
old_release
```

[`get_pip_releases()`](https://pip-technical-team.github.io/pipfun/reference/get_pip_releases.md)
fetches the current release table from GitHub and also saves a copy in
the `.pipenv` environment. Use `get_from_pipenv("releases")` to inspect
that copy without another API call.

For the most recent release, simply use:

``` r

get_latest_pip_release()
```

## Creating a New PIP Release

To initiate a new release, use the `new_pip_release` function. Although
all arguments have default values, it is recommended to specify values
explicitly. By default, the release date is set to the current date in
`YYYYMMDD` format (e.g., `format(Sys.Date(), "%Y%m%d")`). If the date
format is incorrect, an error will occur:

``` r

new_pip_release(release = "10-28-2020") # incorrect date format
```

The release identity defaults to the first value of
`getOption("pipfun.identities")`, which is “TEST” in the package
defaults. Use “PROD” for production releases or “INT” for internal
reports. “TEST” releases are intended for experimentation rather than
transparency or replication.

``` r

release_date <- "20241105"
identity     <-  "TEST"

results <- new_pip_release(release = release_date,
                           identity = identity)
release_info <- results$release_info
```

Registration adds a `(release, identity)` row to `releases.csv` on the
`releases` branch of `pip_info`. It does not create local data
directories. The registered release is then available to
[`setup_working_release()`](https://pip-technical-team.github.io/pipfun/reference/setup_working_release.md).
Temporary local folders do not isolate this GitHub metadata change.

### Working Directories

Use
[`setup_working_release()`](https://pip-technical-team.github.io/pipfun/reference/setup_working_release.md)
to create the current repository layout and register stamp aliases
(initializing the `.stamp` root at `main_dir` if needed). In this
example, the repositories are stored in a temporary directory.

``` r

root_dir <- fs::path(tempdir(), "pip-test-root")
main_dir <- fs::path(root_dir, "PIP_ingestion_pipeline_v2")
wr <- setup_working_release(release = release_date,
                            identity = identity,
                            main_dir = main_dir,
                            root_dir = root_dir)
get_pip_folders()
```

`main_dir` selects the repository root, while `root_dir` is passed
through to
[`pip_create_globals()`](https://pip-technical-team.github.io/pipfun/reference/pip_create_globals.md)
for the shared globals. Supplying both as above avoids changing
`PIP_ROOT_DIR`. The deprecated `root_dir` argument of
[`new_pip_release()`](https://pip-technical-team.github.io/pipfun/reference/new_pip_release.md)
is ignored; select local paths in setup instead.

Without an explicit `main_dir`, setup uses
`getOption("pipfun.main_dir")`. Missing or root-less defaults are
resolved from `PIP_ROOT_DIR` and `getOption("pipfun.working_dir")`. The
resolved path is saved back to the option for downstream packages.

### Checking for New Releases

After registering, call
[`get_pip_releases()`](https://pip-technical-team.github.io/pipfun/reference/get_pip_releases.md)
again (it always queries GitHub, so it returns the latest information)
to confirm that the new `(release, identity)` row is present.

``` r

get_pip_releases()
```

## Removing a PIP Release

If you need to remove a release, perhaps due to a mistake, use
[`remove_pip_release()`](https://pip-technical-team.github.io/pipfun/reference/new_pip_release.md).
It removes the matching row from GitHub metadata without deleting local
folders or files. By default, it asks for YES/NO confirmation. Every
PROD removal also requires the configured password;
`confirm_remove = TRUE` skips only the YES/NO prompt.

``` r

removed_release <- 
  remove_pip_release(release     = release_date, 
                     identity    = identity)

# Check that "20241105-TEST" has been removed
(get_pip_releases())
```

## Underlying Functions

Both
[`new_pip_release()`](https://pip-technical-team.github.io/pipfun/reference/new_pip_release.md)
and
[`remove_pip_release()`](https://pip-technical-team.github.io/pipfun/reference/new_pip_release.md)
read the release table using
[`get_pip_releases()`](https://pip-technical-team.github.io/pipfun/reference/get_pip_releases.md)
and persist metadata changes using
[`save_to_gh()`](https://pip-technical-team.github.io/pipfun/reference/save_to_gh.md).
Repository folder setup is handled separately by
[`setup_working_release()`](https://pip-technical-team.github.io/pipfun/reference/setup_working_release.md)
and
[`set_pip_folders()`](https://pip-technical-team.github.io/pipfun/reference/set_pip_folders.md).

Both functions retain the existing result list and return it invisibly.
Continue using `results$release_info` to inspect the metadata returned
by
[`save_to_gh()`](https://pip-technical-team.github.io/pipfun/reference/save_to_gh.md).
The `aux_dir` and `pc_dir` fields remain present as `NULL` because local
folders are no longer managed by these functions. The unused `root_dir`,
`working_dir`, and `ppps` arguments are retained where previously
accepted, but supplying them emits a deprecation warning. If
confirmation is declined,
[`remove_pip_release()`](https://pip-technical-team.github.io/pipfun/reference/new_pip_release.md)
returns `FALSE` invisibly.
