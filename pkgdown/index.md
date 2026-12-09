<div class="pip-hero"><p class="pip-kicker">pipaux · Data pipeline</p><h1>Manage auxiliary data by release</h1><p class="pip-intro">Load versioned reference inputs and follow the maintenance workflow for CPI, PPP, population and other tables.</p><div class="pip-actions"><a href="#start-here">Start here</a><a href="reference/index.html">Function reference</a></div></div>

## Start here

With access to the PIP data store, select a working release and request a table using the load action. The example reads CPI data for the selected release.

```r
pipfun::setup_working_release(release = release, identity = "TEST")
cpi <- pipaux::aux_cpi(action = "load")
head(cpi)
```

## Guides and reference

<div class="pip-directory">
<div class="pip-card"><h3><a href="reference/aux_cpi.html">Load reference tables</a></h3><p>Start with CPI. The reference also covers PPP and population.</p></div>
<div class="pip-card"><h3><a href="articles/detailed_update_workflow.html">Update auxiliary data</a></h3><p>Follow the update procedure for a release.</p></div>
<div class="pip-card"><h3><a href="articles/managing_release_branches.html">Release branches</a></h3><p>Understand how auxiliary data are versioned.</p></div>
<div class="pip-card"><h3><a href="slides.html">Pipeline presentation</a></h3><p>View the original auxiliary pipeline slide deck.</p></div>
</div>

## Installation

For a coordinated installation, use the [MetaPIP setup guide](https://pip-technical-team.github.io/metapip/articles/getting-started.html).
