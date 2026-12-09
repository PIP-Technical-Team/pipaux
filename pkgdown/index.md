<div class="pip-hero"><p class="pip-kicker">pipaux · Data pipeline</p><h1>Manage auxiliary data by release</h1><p class="pip-intro">Load versioned reference inputs and follow the maintenance workflow for CPI, PPP, population and other tables.</p><div class="pip-actions"><a href="#installation">Install</a><a href="#start-here">Start here</a><a href="reference/index.html">Function reference</a></div></div>

A poverty estimate needs the right price, purchasing power and population inputs for its release. pipaux maintains the versions of those reference tables. Start with the CPI read below. Use the update guide when you are maintaining a release.

## Installation

The installer follows the GitHub dependency revisions recorded in `DESCRIPTION`. Working with release tables also requires access to the PIP data store.

```r
if (!requireNamespace("pak", quietly = TRUE)) install.packages("pak")
pak::pak("PIP-Technical-Team/pipaux@PROD", dependencies = NA)
library(pipaux)
```

For coordinated setup and pinned versions, see the [MetaPIP setup guide](https://pip-technical-team.github.io/metapip/articles/getting-started.html).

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

## Where it fits

pipaux supplies versioned CPI, PPP, population and other auxiliary inputs used when pipdata prepares surveys and when the platform reports estimates.

<nav class="pip-map" aria-label="PIP ecosystem map">
<p class="pip-map-flow"><strong>From inputs to indicators</strong> · Prepare data → Estimate indicators → Serve results</p>
<div class="pip-stages">
<section><h3>Prepare</h3><ul><li><a href="https://pip-technical-team.github.io/pipaux/" aria-current="page">pipaux</a></li><li><a href="https://pip-technical-team.github.io/pipdata/">pipdata</a></li><li><a href="https://pip-technical-team.github.io/pipload/">pipload</a></li></ul></section>
<section><h3>Estimate</h3><ul><li><a href="https://pip-technical-team.github.io/wbpip/">wbpip</a></li><li><a href="https://pip-technical-team.github.io/pipster/">pipster</a></li></ul></section>
<section><h3>Serve</h3><ul><li><a href="https://pip-technical-team.github.io/pipapi/">pipapi</a></li></ul></section>
<section><h3>Set up and coordinate</h3><ul><li><a href="https://pip-technical-team.github.io/metapip/">metapip</a></li><li><a href="https://pip-technical-team.github.io/pipfun/">pipfun</a></li><li><a href="https://pip-technical-team.github.io/pipsystem/">pipsystem</a></li></ul></section>
<section><h3>Test separately</h3><ul><li><a href="https://pip-technical-team.github.io/pipfaker/">pipfaker (in progress)</a></li></ul></section>
</div>
</nav>
