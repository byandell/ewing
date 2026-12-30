# Utility & Companion Application Modules

This sub-guide covers the `ewing` data downloader module (`downloadApp`)
and standalone developer/explorer apps (`initApp`, `futureApp`,
`fivePlotApp`, `fiveShowApp`). Generic Shiny patterns used here (safe
`on.exit(dev.off())` download closures and web-safe plot click
replacements for
[`graphics::locator()`](https://rdrr.io/r/graphics/locator.html)) are
documented in [DocumentTools: Shiny Engineering
Patterns](https://byandell.github.io/DocumentTools/shiny/patterns/).

Interactive Leaflet/USGS watershed mapping previously in `leafletApp`
has been extracted to the standalone
[`hexmap`](https://github.com/byandell/hexmap) package (see [Technical
Guide: GIS
Watersheds](https://byandell-syseth.github.io/ewing/articles/tech_guide/gis.md)).

------------------------------------------------------------------------

## 1. Export Data and Plots (`downloadApp`)

Defined in `R/downloadApp.R`, this utility module exports simulation
data tables as CSV and plots as vector PDF, using
`on.exit(grDevices::dev.off(), add = TRUE)` to guarantee device cleanup
on error:

- **Run data CSV**: Extracts time-series counts via `readCount()` for
  single runs (`nsim == 1`) or confidence limits from envelopes for
  multi-runs (`nsim > 1`).
- **Plot PDF**: Saves age distribution and spatial plots (`nsim == 1`)
  or multi-run confidence envelopes (`nsim > 1`).

------------------------------------------------------------------------

## 2. Developer & Explorer Applications

### A. Initialization Inspector (`initApp`)

Defined in `R/initApp.R`: runs
[`init.simulation()`](https://byandell-syseth.github.io/ewing/reference/init.simulation.md),
prints summary statistics via `summary_simobj()`, and renders the
initial substrate layout to verify spatial placement.

### B. Event Horizon Inspector (`futureApp`)

Defined in `R/futureApp.R`: runs
[`future.events()`](https://byandell-syseth.github.io/ewing/reference/future.events.md)
directly on a single starting community to inspect continuous event
horizons, age classes, and substrate coordinates.

### C. Spline Parameter Explorer (`fivePlotApp`)

Defined in `R/fivePlotApp.R`: provides web-safe click-to-move adjustment
of time-temperature spline nodes (replacing console
[`graphics::locator()`](https://rdrr.io/r/graphics/locator.html)),
enforcing monotonicity boundaries, synchronizing plot clicks with
numeric inputs, and updating sensitivity curves via `five.plot()`.

### D. Spline Goal Explorer (`fiveShowApp`)

Defined in `R/fiveShowApp.R`: shares the interactive spline editor UI,
adds a target relative mean input, renders `five.show()` adjustment
curves across all five parameters, and captures binary-search output via
[`utils::capture.output()`](https://rdrr.io/r/utils/capture.output.html).
