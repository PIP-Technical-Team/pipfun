<div class="pip-hero"><p class="pip-kicker">pipfun · Data pipeline</p><h1>Use the shared PIP workflow tools</h1><p class="pip-intro">Find release management, package utilities, GitHub operations and logging helpers used across PIP repositories.</p><div class="pip-actions"><a href="#start-here">Start here</a><a href="reference/index.html">Function reference</a></div></div>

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

## Installation

For a coordinated installation, use the [MetaPIP setup guide](https://pip-technical-team.github.io/metapip/articles/getting-started.html).
