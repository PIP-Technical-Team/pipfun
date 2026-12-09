# Use the shared PIP workflow tools

pipfun · Data pipeline

Find release management, package utilities, GitHub operations and
logging helpers used across PIP repositories.

[Install](#installation)[Start here](#start-here)[Function
reference](https://pip-technical-team.github.io/pipfun/reference/index.md)

Use pipfun for operations that recur across packages, such as selecting
a working release, inspecting release metadata and writing structured
logs. Start by selecting a release in your PIP environment. The workflow
guides cover release management and GitHub operations.

## Installation

Use R 4.3 or later. The installer pulls stamp from GitHub. Release
operations also need your team’s PIP configuration.

``` r

if (!requireNamespace("pak", quietly = TRUE)) install.packages("pak")
pak::pak("PIP-Technical-Team/pipfun@PROD", dependencies = NA)
library(pipfun)
```

For coordinated setup and pinned versions, see the [MetaPIP setup
guide](https://pip-technical-team.github.io/metapip/articles/getting-started.html).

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

## Where it fits

pipfun supports work across the pipeline. It supplies shared release and
logging tools used by the packages that prepare and read data.

**From inputs to indicators** · Prepare data → Estimate indicators →
Serve results

### Prepare

- [pipaux](https://pip-technical-team.github.io/pipaux/)
- [pipdata](https://pip-technical-team.github.io/pipdata/)
- [pipload](https://pip-technical-team.github.io/pipload/)

### Estimate

- [wbpip](https://pip-technical-team.github.io/wbpip/)
- [pipster](https://pip-technical-team.github.io/pipster/)

### Serve

- [pipapi](https://pip-technical-team.github.io/pipapi/)

### Set up and coordinate

- [metapip](https://pip-technical-team.github.io/metapip/)
- [pipfun](https://pip-technical-team.github.io/pipfun/)
- [pipsystem](https://pip-technical-team.github.io/pipsystem/)

### Test separately

- [pipfaker (in
  progress)](https://pip-technical-team.github.io/pipfaker/)
