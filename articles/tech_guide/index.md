# Technical Guide Overview

The **Technical Guide** serves as the comprehensive internal technical
reference manual for the `ewing` package. While the high-level
[Developer
Guide](https://byandell-syseth.github.io/ewing/articles/devel_guide/)
covers Shiny module composition and dashboard architecture, this guide
details the deep mathematical foundations, state engine physics, spatial
geometry, thermal spline integration, and GIS watershed overlay
algorithms governing the package.

------------------------------------------------------------------------

## Technical Domain Sections

- **[I. Simulation
  Engine](https://byandell-syseth.github.io/ewing/articles/tech_guide/engine.md)**:
  Explains the central `community` simulation state object, organism
  feature matrices, leftist-tree event queue scheduling, competing risk
  stage transitions, and operational execution loops.
- **[II. Substrate
  Geometry](https://byandell-syseth.github.io/ewing/articles/tech_guide/geometry.md)**:
  Technical specification of the tridiagonal coordinate system
  $`(a, b, c)`$, plant substrate topology (`substrate_topology`), unit
  coordinate rescaling ($`[0, W_{sub}]`$), 6-sided hexagonal polygon
  tile overlays (`create_hex_overlay`), and `substrateApp` module
  architecture.
- **[III. Thermal
  Regimes](https://byandell-syseth.github.io/ewing/articles/tech_guide/thermal.md)**:
  Interactive temperature-time spline design (`temp.design`, `tempApp`),
  degree-day integration (`activeTemp`), 5-parameter mean value
  sensitivity (`fivePlotApp`, `fiveShowApp`), and Shinylive WebAssembly
  demos.
- **[IV. GIS
  Watersheds](https://byandell-syseth.github.io/ewing/articles/tech_guide/gis.md)**:
  Interactive geographic feature search and watershed discovery
  utilities (`leafletApp`, `hexmapApp`), spatial projection of
  simulation grids onto USGS HUC12 subwatershed boundaries
  (`watershed_overlay`), and Shinylive WASM / Posit Connect deployment.
- **[V. UI
  Architecture](https://byandell-syseth.github.io/ewing/articles/tech_guide/ui.md)**:
  Architecture for upgrading the Systems Ethology continuous interactive
  graphical interface (`sysetholApp`, `ewingApp`), sidebar de-cluttering
  with `conditionalPanel`, multi-species hex overlay layouts,
  `downloadApp` integration, and engineering prompt history.
