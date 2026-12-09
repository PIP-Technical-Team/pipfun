<div class="pip-hero"><p class="pip-kicker">pipfun · Data pipeline</p><h1>Use the shared PIP workflow tools</h1><p class="pip-intro">Find release management, package utilities, GitHub operations and logging helpers used across PIP repositories.</p><div class="pip-actions"><a href="#installation">Install</a><a href="#start-here">Start here</a><a href="reference/index.html">Function reference</a></div></div>

Use pipfun for operations that recur across packages, such as selecting a working release, inspecting release metadata and writing structured logs. Start by selecting a release in your PIP environment. The workflow guides cover release management and GitHub operations.

## Installation

Use R 4.3 or later. The installer pulls stamp from GitHub. Release operations also need your team’s PIP configuration.

```r
if (!requireNamespace("pak", quietly = TRUE)) install.packages("pak")
pak::pak("PIP-Technical-Team/pipfun@PROD", dependencies = NA)
library(pipfun)
```

For coordinated setup and pinned versions, see the [MetaPIP setup guide](https://pip-technical-team.github.io/metapip/articles/getting-started.html).

## Start here

Select a release before working with its data. Supply a release identifier available in your team environment. The function uses the configured PIP release metadata.

```r
pipfun::setup_working_release(release = release, identity = "TEST")
```

## Guides and reference

<div class="pip-directory">
<div class="pip-card"><h3><a href="articles/working_with_releases.html">Working releases</a></h3><p>Select and inspect a working release.</p></div>
<div class="pip-card"><h3><a href="articles/pip_release_management.html">Release management</a></h3><p>Follow the release lifecycle.</p></div>
<div class="pip-card"><h3><a href="articles/log.html">Logging</a></h3><p>Record and inspect operations.</p></div>
<div class="pip-card"><h3><a href="articles/interact_with_Github.html">GitHub operations</a></h3><p>Work with files and branches across PIP repositories.</p></div>
</div>

## Where it fits

pipfun supports work across the pipeline. It supplies shared release and logging tools used by the packages that prepare and read data.

<nav class="pip-map" aria-label="PIP ecosystem map">
<p class="pip-map-flow"><strong>From inputs to indicators</strong> · Prepare data → Estimate indicators → Serve results</p>
<div class="pip-stages">
<section><h3>Prepare</h3><ul><li><a href="https://pip-technical-team.github.io/pipaux/">pipaux</a></li><li><a href="https://pip-technical-team.github.io/pipdata/">pipdata</a></li><li><a href="https://pip-technical-team.github.io/pipload/">pipload</a></li></ul></section>
<section><h3>Estimate</h3><ul><li><a href="https://pip-technical-team.github.io/wbpip/">wbpip</a></li><li><a href="https://pip-technical-team.github.io/pipster/">pipster</a></li></ul></section>
<section><h3>Serve</h3><ul><li><a href="https://pip-technical-team.github.io/pipapi/">pipapi</a></li></ul></section>
<section><h3>Set up and coordinate</h3><ul><li><a href="https://pip-technical-team.github.io/metapip/">metapip</a></li><li><a href="https://pip-technical-team.github.io/pipfun/" aria-current="page">pipfun</a></li><li><a href="https://pip-technical-team.github.io/pipsystem/">pipsystem</a></li></ul></section>
<section><h3>Test separately</h3><ul><li><a href="https://pip-technical-team.github.io/pipfaker/">pipfaker (in progress)</a></li></ul></section>
</div>
</nav>
