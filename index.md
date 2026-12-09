# Use the shared PIP workflow tools

pipfun · Data pipeline

Find release management, package utilities, GitHub operations and
logging helpers used across PIP repositories.

[Start here](#start-here)[Function
reference](https://pip-technical-team.github.io/pipfun/reference/index.md)

## Start here

Select a release before working with its data. Supply a release
identifier available in your team environment. The function uses the
configured PIP release metadata.

``` r

pipfun::setup_working_release(release = release, identity = "TEST")
```

## Guides and reference

### [Working releases](https://pip-technical-team.github.io/pipfun/articles/working_with_releases.md)

Select and inspect a working release.

### [Release management](https://pip-technical-team.github.io/pipfun/articles/pip_release_management.md)

Follow the release lifecycle.

### [Logging](https://pip-technical-team.github.io/pipfun/articles/log.md)

Record and inspect operations.

### [GitHub operations](https://pip-technical-team.github.io/pipfun/articles/interact_with_Github.md)

Work with files and branches across PIP repositories.

## Installation

For a coordinated installation, use the [MetaPIP setup
guide](https://pip-technical-team.github.io/metapip/articles/getting-started.html).
