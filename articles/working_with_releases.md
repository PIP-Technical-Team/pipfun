# Working with PIP releases

## Introduction

The PIP workflow is built around the concept of a working release. A
working release defines:

- the release identifier

- the identity (e.g., production, testing)

- the PPP round

- the folder structure on disk

- the registered stamp aliases

- global metadata required by downstream functions

Setting a working release ensures a consistent, reproducible, and
isolated data layout for each release.

All release-related state is stored internally in the package’s private
`.pipenv` environment.

Registering a new release (or removing one) in the GitHub metadata is a
separate step handled by
[`new_pip_release()`](https://pip-technical-team.github.io/pipfun/reference/new_pip_release.md)
and
[`remove_pip_release()`](https://pip-technical-team.github.io/pipfun/reference/new_pip_release.md);
see the *PIP Release Management* vignette. This vignette covers what
happens locally once a release is registered.

## 1. Set up a release

The entry point is the function
[`setup_working_release()`](https://pip-technical-team.github.io/pipfun/reference/setup_working_release.md),
which takes care of all the necessary steps to set up a working release
environment. Its main arguments are:

- `release`: a specific release identifier (e.g., `"20241105"`). If
  `NULL` (default), the latest release for the chosen `identity` is
  used.

- `identity`: must match one of `getOption("pipfun.identities")`. The
  first value is the default.

- `ppp`: must match one of `getOption("pipfun.ppps")`. Defaults to the
  first value (the most recent PPP round).

- `main_dir`: top-level directory where all PIP repositories live (see
  below).

- `alias_include_release`: whether release-specific aliases include the
  release string (see section 3).

- `creds`: optional GitHub credentials.

- `...`: passed to
  [`pip_create_globals()`](https://pip-technical-team.github.io/pipfun/reference/pip_create_globals.md)
  (for instance, `root_dir`).

Invalid values trigger informative errors.

``` r

creds <- get_github_creds()
(wr <- setup_working_release(creds = creds))
```

By default, the working release corresponds to the latest release of the
default identity, using the most recent PPP round.

To work with a specific release that is already registered:

``` r

wr <- setup_working_release(release  = "20241105",
                            identity = "TEST",
                            creds    = creds)
```

If you call
[`setup_working_release()`](https://pip-technical-team.github.io/pipfun/reference/setup_working_release.md)
again, the release is resolved again and the state stored in `.pipenv`
is overwritten. The `force` argument is currently reserved for future
use and has no effect.

### 1.1 Where are the folders created?

`main_dir` selects the root directory of the PIP repositories.

- If you supply `main_dir`, that path is used.

- Otherwise, `getOption("pipfun.main_dir")` is used.

- If that option is missing or root-less, the path is built from the
  `PIP_ROOT_DIR` environment variable and
  `getOption("pipfun.working_dir")`.

- If none of these is available, setup aborts with an error asking you
  to set `PIP_ROOT_DIR`, supply `main_dir`, or set
  `options(pipfun.main_dir = ...)`.

The resolved path is saved back to `options(pipfun.main_dir)` so
downstream packages can use it. The `root_dir` argument, passed through
`...` to
[`pip_create_globals()`](https://pip-technical-team.github.io/pipfun/reference/pip_create_globals.md),
controls the root used for the shared globals. For example, to work in a
temporary location without touching `PIP_ROOT_DIR`:

``` r

root_dir <- fs::path(tempdir(), "pip-test-root")
main_dir <- fs::path(root_dir, "PIP_ingestion_pipeline_v2")

wr <- setup_working_release(release  = "20241105",
                            identity = "TEST",
                            main_dir = main_dir,
                            root_dir = root_dir,
                            creds    = creds)
```

## 2. What happens internally?

[`setup_working_release()`](https://pip-technical-team.github.io/pipfun/reference/setup_working_release.md)
deliberately separates responsibilities:

**Validate inputs and resolve `main_dir`**

`identity` and `ppp` are validated, `resolve_main_dir()` finds the root
directory, and `options(pipfun.main_dir)` is updated.

**Resolve release metadata**

If `release` is `NULL`, `get_latest_pip_release(identity = ...)` is
used. Otherwise,
[`get_pip_releases()`](https://pip-technical-team.github.io/pipfun/reference/get_pip_releases.md) +
[`find_release()`](https://pip-technical-team.github.io/pipfun/reference/find_release.md)
look for the requested `(release, identity)` pair, and abort if it is
not registered.

**Create global metadata**

`pip_create_globals(create_dir = FALSE, ...)`

**Create folders on disk**

[`set_pip_folders()`](https://pip-technical-team.github.io/pipfun/reference/set_pip_folders.md)

**Register aliases**

[`init_pip_aliases()`](https://pip-technical-team.github.io/pipfun/reference/init_pip_aliases.md)

**Persist state**

Objects are stored in `.pipenv`:

`stamp_root`

`wrk_release`

`gls`

`folder_paths`

`pip_aliases`

This separation makes the system easier to test and reason about.

### 2.1 Directory structure

The function
[`set_pip_folders()`](https://pip-technical-team.github.io/pipfun/reference/set_pip_folders.md)
creates and returns the canonical folder layout for a release. It also
initializes the `.stamp` project at `main_dir` if it does not exist yet.

Some folders are release-specific and use the suffix
`<release>_<identity>` (written `<rt>` below), which allows multiple
releases to coexist safely. Others are shared by all releases.

    main_dir/
    |-- aux_repository/
    |   |-- aux_data/<rt>
    |   `-- aux_metadata/<rt>
    |-- dlw_repository/
    |   |-- dlw_data
    |   |-- dlw_inventory
    |   `-- dlw_metadata/<rt>
    `-- pip_repository/
        |-- pip_data/
        |   |-- surveys
        |   |-- master_inventory
        |   `-- surveys_metadata/<rt>
        `-- pip_inventory/<rt>

The returned object (class `pip_folder_paths`) contains:

- `stamp_root`
- `aux_data`
- `aux_metadata`
- `dlw_data`
- `dlw_inventory`
- `dlw_metadata`
- `pip_data` (the `surveys` folder)
- `pip_metadata` (the `surveys_metadata/<rt>` folder)
- `pip_inventory`
- `pip_master_inventory`

You do not need to call
[`set_pip_folders()`](https://pip-technical-team.github.io/pipfun/reference/set_pip_folders.md)
directly; it is called automatically by
[`setup_working_release()`](https://pip-technical-team.github.io/pipfun/reference/setup_working_release.md).

## 3. Stamp aliases

Each folder (except `stamp_root`) is registered as a stamp alias, so
downstream code can reference repositories by short names instead of
full paths.

| Folder key           | Alias      | Release-specific alias |
|----------------------|------------|------------------------|
| aux_data             | aux        | yes                    |
| aux_metadata         | aux_meta   | yes                    |
| dlw_data             | dlw        | no                     |
| dlw_inventory        | dlw_inv    | no                     |
| dlw_metadata         | dlw_meta   | yes                    |
| pip_data             | pip        | no                     |
| pip_metadata         | pip_meta   | yes                    |
| pip_inventory        | pip_inv    | yes                    |
| pip_master_inventory | pip_master | no                     |

If you want release-specific aliases, set
`alias_include_release = TRUE`:

``` r

setup_working_release(release  = "20241105",
                      identity = "TEST",
                      alias_include_release = TRUE)
```

The aliases marked “yes” in the table then get the release appended,
e.g.:

`pip_meta_20241105`

Aliases for shared folders (`dlw`, `dlw_inv`, `pip`, `pip_master`) are
unchanged.

## 4. Accessing the active release

### 4.1 Retrieve working release

``` r

get_wrk_release()
```

This assigns `wrk_release` in the calling environment:

`wrk_release$release`

`wrk_release$identity`

`wrk_release$ppp`

If no release has been set, the function aborts with a clear message.

### 4.2 Retrieve folder paths

``` r

get_pip_folders()
```

This assigns `pip_folders` in your environment (and returns it
invisibly).

To retrieve a specific folder:

``` r

get_pip_folders("aux_data")
```

### 4.3 Retrieve aliases

``` r

get_pip_aliases()
```

This returns the named character vector of aliases invisibly. Unlike
[`get_pip_folders()`](https://pip-technical-team.github.io/pipfun/reference/get_pip_folders.md),
it does not assign the result in your environment, so store it if you
need it: `aliases <- get_pip_aliases()`.

To retrieve the alias of a specific folder (indexed by folder key, not
by alias):

``` r

get_pip_aliases("pip_metadata")
```

## 5. The .pipenv environment

All state is stored in the internal `.pipenv` environment.

Stored objects include:

- `wrk_release`

- `gls`

- `folder_paths`

- `pip_aliases`

- `stamp_root`

- `releases` (the release table saved by
  [`get_pip_releases()`](https://pip-technical-team.github.io/pipfun/reference/get_pip_releases.md))

These are accessed indirectly through helper functions such as:

``` r

get_from_pipenv("wrk_release")
get_from_pipenv("gls")
get_from_pipenv("releases")
```

Users should generally rely on the public accessors instead of
interacting with `.pipenv` directly.

## 6. Recommended workflow

A typical session:

#### 1. Register the release (only if it does not exist yet)

[`new_pip_release()`](https://pip-technical-team.github.io/pipfun/reference/new_pip_release.md)

#### 2. Set the working release

[`setup_working_release()`](https://pip-technical-team.github.io/pipfun/reference/setup_working_release.md)

#### 3. Retrieve release info when needed

[`get_wrk_release()`](https://pip-technical-team.github.io/pipfun/reference/get_wrk_release.md)

#### 4. Access folders or aliases

[`get_pip_folders()`](https://pip-technical-team.github.io/pipfun/reference/get_pip_folders.md)
[`get_pip_aliases()`](https://pip-technical-team.github.io/pipfun/reference/get_pip_aliases.md)

All downstream PIP functions assume that a working release has already
been set.

### Summary

The working release system provides:

- Controlled vintage management

- Explicit folder isolation per release

- Automatic directory creation

- Registered stamp aliases

- Centralized state management via `.pipenv`

This design ensures that PIP workflows remain reproducible, explicit,
and easy to maintain across multiple releases.
