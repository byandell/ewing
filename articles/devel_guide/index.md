# Developer Guide Overview

This document is the main Developer Guide for the
[ewing](https://github.com/byandell-syseth/ewing) package. It serves as
a comprehensive developer onboarding resource detailing the package
architecture, internal state structures, Shiny module systems, and
mathematical coordinate mappings.

This developer guide follows the shared structure in [DocumentSkills:
`devel-guide`](https://github.com/byandell/DocumentSkills/blob/main/skills/devel-guide/SKILL.md)
(similar to the [qtl2shiny Developer
Guide](https://byandell-sysgen.github.io/qtl2shiny/articles/devel_guide/)).
See
[devel_guide.md](https://github.com/byandell-syseth/ewing/blob/master/inst/doc/chats/devel_guide.md)
for the original design prompts.

## Table of Contents

- [1. Data Structures and Folder
  Organization](#id_1-data-structures-and-folder-organization)
  - [The State Object (`community`)](#the-state-object-community)
  - [Input Configurations (Excel & Text
    files)](#input-configurations-excel--text-files)
- [2. Detailed Sub-Guides](#id_2-detailed-sub-guides)
  - [Architecture and Module
    Communication](https://byandell-syseth.github.io/ewing/articles/devel_guide/architecture.md)
  - [Simulation Panels (Parameters &
    Runs)](https://byandell-syseth.github.io/ewing/articles/devel_guide/simulation.md)
  - [Visualization Panels (Distributions, Spatial Grids, &
    Envelopes)](https://byandell-syseth.github.io/ewing/articles/devel_guide/visualization.md)
  - [Utility & Companion
    Applications](https://byandell-syseth.github.io/ewing/articles/devel_guide/utilities.md)
  - [Publishing, CI/CD & Shinylive
    Demos](https://byandell-syseth.github.io/ewing/articles/devel_guide/publish.md)
- [3. Complete File & Module Index](#id_3-complete-file--module-index)

------------------------------------------------------------------------

## 1. Data Structures and Folder Organization

The package source files reside inside `R/` (modular source functions
and Shiny sub-modules) and `inst/` (external metadata, configurations,
and scripts).

### The State Object (`community`)

At the center of any simulation run is a S3 class object of type
`community`, created by
[init.simulation()](https://github.com/byandell-syseth/ewing/blob/master/R/init.simulation.R).
The community structure comprises: - `pop`: A matrix for each species
storing individual attributes. Rows are feature attributes, and columns
map to individuals O(n). - `org`: Organism feature thresholds and
rates. - `temp`: Environmental temperature and degree-day spline
thresholds. - `count`: Historical counts and logs.

### Input Configurations (Excel & Text files)

The default parameters and connectivity tables are stored under
`inst/extdata/` and `data/`: -
[inst/extdata/default/](https://github.com/byandell-syseth/ewing/tree/master/inst/extdata/default):
Core default simulation organism tables (`organism.features.txt`,
`future.host.txt`, `future.parasite.txt`, `host.parasite.txt`,
`substrate.host.txt`, `substrate.parasite.txt`,
`substrate.substrate.txt`, `temperature.base.txt`,
`temperature.par.txt`). -
[default.xlsx](https://github.com/byandell-syseth/ewing/blob/master/data/default.xlsx):
Baseline Excel spreadsheet containing all configuration parameter
sheets. -
[simdata.rda](https://github.com/byandell-syseth/ewing/blob/master/data/simdata.rda):
Pre-computed discrete simulation runs used for envelope testing.

------------------------------------------------------------------------

## 2. Detailed Sub-Guides

Click the links below to explore specific technical areas of the
codebase:

1.  **[Module Architecture &
    Flow](https://byandell-syseth.github.io/ewing/articles/devel_guide/architecture.md)**
    Understand the high-level layout, modular communication using
    reactive interfaces, and the central download router framework.
2.  **[Simulation & Parameters
    Setup](https://byandell-syseth.github.io/ewing/articles/devel_guide/simulation.md)**
    Examine how parameter worksheets are parsed (`R/initParApp.R`) and
    how simulations are stepped forward (`R/simApp.R`).
3.  **[Dynamic
    Visualizations](https://byandell-syseth.github.io/ewing/articles/devel_guide/visualization.md)**
    Trace age class plotting (`R/distPlotApp.R`), spatial triangular
    grids (`R/substrateApp.R`), and confidence envelope bounds
    (`R/envPlotApp.R`).
4.  **[Utility & Companion
    Modules](https://byandell-syseth.github.io/ewing/articles/devel_guide/utilities.md)**
    Explore file exports (`R/downloadApp.R`) and developer test
    applications (`futureApp`, `initApp`). Interactive Leaflet GIS
    exploration is provided by the standalone
    [`hexmap`](https://github.com/byandell/hexmap) package.
5.  **[Publishing, CI/CD & Shinylive
    Demos](https://byandell-syseth.github.io/ewing/articles/devel_guide/publish.md)**
    Learn how the `pkgdown` site, Quarto Shinylive WebAssembly demos
    (`demos/shinylive_helpers.R`), and GitHub Actions workflow are built
    and deployed.

------------------------------------------------------------------------

## 3. Complete File & Module Index

Below is an index of all Shiny app and simulation engine files inside
the `R/` directory, mapped to their design roles:

| Source File | Module Server / Entry Point | UI Hooks | Primary Classification | Description |
|----|----|----|----|----|
| `R/ewingApp.R` | [`ewingServer()`](https://byandell-syseth.github.io/ewing/reference/ewingApp.md) | [`ewingInput()`](https://byandell-syseth.github.io/ewing/reference/ewingApp.md), [`ewingOutput()`](https://byandell-syseth.github.io/ewing/reference/ewingApp.md) | Primary Shiny Entry Point | Orchestrates overall dashboard panels and handles reactive dynamic tabs switching between `nsim = 1` and `nsim > 1` modes. |
| `R/ecosystem_sim.R` | [`init_ecosystem_sim()`](https://byandell-syseth.github.io/ewing/reference/ecosystem_sim.md) | [`ggplot_ecosystem_sim()`](https://byandell-syseth.github.io/ewing/reference/ecosystem_sim.md) | Generalized Engine | Multi-landscape spatial simulation engine, stepping loops, and [`get_site_cache_file()`](https://byandell-syseth.github.io/ewing/reference/get_site_cache_file.md) site cache resolver. |
| `R/ecosystemApp.R` | [`ecosystemServer()`](https://byandell-syseth.github.io/ewing/reference/ecosystemApp.md) | [`ecosystemInput()`](https://byandell-syseth.github.io/ewing/reference/ecosystemApp.md), [`ecosystemOutput()`](https://byandell-syseth.github.io/ewing/reference/ecosystemApp.md) | Generalized App Module | Interactive multi-landscape simulation platform supporting dynamic site asset resolution. |
| `R/isle_royale_sim.R` | [`init_isle_royale_sim()`](https://byandell-syseth.github.io/ewing/reference/isle_royale_sim.md) | [`ggplot_isle_royale_sim()`](https://byandell-syseth.github.io/ewing/reference/isle_royale_sim.md) | Wrapper Shell | Isle Royale backward-compatible wrapper delegating to `ecosystem_sim.R`. |
| `R/IsleRoyaleApp.R` | [`IsleRoyaleServer()`](https://byandell-syseth.github.io/ewing/reference/IsleRoyaleApp.md) | [`IsleRoyaleInput()`](https://byandell-syseth.github.io/ewing/reference/IsleRoyaleApp.md), [`IsleRoyaleOutput()`](https://byandell-syseth.github.io/ewing/reference/IsleRoyaleApp.md) | Wrapper Shell | Isle Royale Shiny app backward-compatible wrapper delegating to `ecosystemApp.R`. |
| `R/initParApp.R` | [`initParServer()`](https://byandell-syseth.github.io/ewing/reference/initParApp.md) | [`initParInput()`](https://byandell-syseth.github.io/ewing/reference/initParApp.md), [`initParOutput()`](https://byandell-syseth.github.io/ewing/reference/initParApp.md) | Configuration/Data Selector | Reads default metadata, manages XLSX uploads, and renders HTML summaries of species attributes. |
| `R/simApp.R` | [`simServer()`](https://byandell-syseth.github.io/ewing/reference/simApp.md) | [`simInput()`](https://byandell-syseth.github.io/ewing/reference/simApp.md), [`simUI()`](https://byandell-syseth.github.io/ewing/reference/simApp.md) | Simulation Orchestrator | Renders control sliders for simulation bounds, tracks the `nsim` toggle, and runs step-wise stochastic iterations. |
| `R/distPlotApp.R` | [`distPlotServer()`](https://byandell-syseth.github.io/ewing/reference/distPlotApp.md) | [`distPlotInput()`](https://byandell-syseth.github.io/ewing/reference/distPlotApp.md), [`distPlotOutput()`](https://byandell-syseth.github.io/ewing/reference/distPlotApp.md) | Graphical Visualizer | Computes and plots age class distribution overlays over runtime steps. |
| `R/substrateApp.R` | [`substrateServer()`](https://byandell-syseth.github.io/ewing/reference/substrateApp.md) | [`substrateInput()`](https://byandell-syseth.github.io/ewing/reference/substrateApp.md), [`substrateOutput()`](https://byandell-syseth.github.io/ewing/reference/substrateApp.md) | Graphical Visualizer | Renders spatial individual mapping on triangular substrates via coordinate translations. |
| `R/envPlotApp.R` | [`envPlotServer()`](https://byandell-syseth.github.io/ewing/reference/envPlotApp.md) | [`envPlotInput()`](https://byandell-syseth.github.io/ewing/reference/envPlotApp.md), [`envPlotOutput()`](https://byandell-syseth.github.io/ewing/reference/envPlotApp.md) | Graphical Visualizer | Plots confidence envelopes of host-parasite numbers for multi-simulation bounds. |
| `R/downloadApp.R` | [`downloadServer()`](https://byandell-syseth.github.io/ewing/reference/downloadApp.md) | [`downloadInput()`](https://byandell-syseth.github.io/ewing/reference/downloadApp.md), `downloadOutput()` | Data Export Utility | Binds to current plot and table outputs, writing cleanly formatted CSV tables and PDF documents with exit lock protections. |
| `R/futureApp.R` | [`futureServer()`](https://byandell-syseth.github.io/ewing/reference/futureApp.md) | [`futureInput()`](https://byandell-syseth.github.io/ewing/reference/futureApp.md), [`futureOutput()`](https://byandell-syseth.github.io/ewing/reference/futureApp.md) | Mini App / Debug Tool | Independent interface evaluating single continuous `future.events` runs directly without iterations. |
| `R/fivePlotApp.R` | [`fivePlotApp()`](https://byandell-syseth.github.io/ewing/reference/fivePlotApp.md) | (Standalone) | Mini App / Explorer Tool | Shiny explorer for 5-parameter curve adjustments with click-to-move interactive baseline splines. |
| `R/fiveShowApp.R` | [`fiveShowApp()`](https://byandell-syseth.github.io/ewing/reference/fiveShowApp.md) | (Standalone) | Mini App / Explorer Tool | Shiny explorer for 5-parameter goal search adjustments with click-to-move interactive baseline splines. |
| `R/fivetimeApp.R` | [`fivetimeApp()`](https://byandell-syseth.github.io/ewing/reference/fivetimeApp.md) | (Standalone) | Mini App / Explorer Tool | Shiny explorer showing parameter sensitivity and multi-parameter binary search target goal curves. |
| `R/initApp.R` | [`initServer()`](https://byandell-syseth.github.io/ewing/reference/initApp.md) | `initInput()`, [`initOutput()`](https://byandell-syseth.github.io/ewing/reference/initApp.md) | Mini App / Debug Tool | Visualizes starting substrate coordinate layouts and species statistics immediately upon initialization. |
| `R/origEwingApp.R` | [`origEwingServer()`](https://byandell-syseth.github.io/ewing/reference/origEwingApp.md) | [`origEwingInput()`](https://byandell-syseth.github.io/ewing/reference/origEwingApp.md), [`origEwingOutput()`](https://byandell-syseth.github.io/ewing/reference/origEwingApp.md) | Legacy Code (Deprecated) | The original monolithic dashboard version preserved for historic regression validation. |
| `R/multApp.R` | [`multServer()`](https://byandell-syseth.github.io/ewing/reference/multApp.md) | [`multInput()`](https://byandell-syseth.github.io/ewing/reference/multApp.md), [`multOutput()`](https://byandell-syseth.github.io/ewing/reference/multApp.md) | Legacy Code (Deprecated) | Original multi-run app wrapper before modularization. |
