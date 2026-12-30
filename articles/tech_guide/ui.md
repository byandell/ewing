# UI Architecture

This document details the **ewing**-specific user interface architecture
for the Systems Ethology (`sysetholApp`, `ewingApp`) and Isle Royale
(`IsleRoyaleApp`, `ecosystemApp`) platforms.

Generic Shiny engineering patterns applied across these
modules—including `bindCache()` + `bindEvent()` separation,
[`DT::dataTableOutput`](https://rdrr.io/pkg/DT/man/dataTableOutput.html)
inside `renderUI`, `on.exit(dev.off())` download closures,
`conditionalPanel` tab scoping, and `ion.rangeSlider` 0-based index
parsing—are documented in [DocumentTools: Shiny Engineering
Patterns](https://byandell.github.io/DocumentTools/shiny/patterns/). For
serverless Quarto Shinylive bundling (`demos/*.qmd`), see [Publishing,
CI/CD & Shinylive
Demos](https://byandell-syseth.github.io/ewing/articles/devel_guide/publish.md).

------------------------------------------------------------------------

## 1. Core Modularization Decisions

The `ewing` dashboard evolved from a monolithic app (`origEwingApp.R`)
into composable `bslib` modules:

- **Reactive Caching & Rendering**: `simApp.R` caches simulation outputs
  strictly on model inputs (excluding action buttons from
  `bindCache()`), `initParApp.R` / `inputApp.R` decouple
  [`DT::dataTableOutput`](https://rdrr.io/pkg/DT/man/dataTableOutput.html)
  from
  [`DT::renderDataTable`](https://rdrr.io/pkg/DT/man/dataTableOutput.html),
  and `downloadApp.R` guards
  [`grDevices::pdf()`](https://rdrr.io/r/grDevices/pdf.html) with
  `on.exit(grDevices::dev.off(), add = TRUE)`.
- **Standalone `inputApp` Module (`R/inputApp.R`)**: Dynamically
  discovers and renders package parameter tables (`organism.features`,
  `future.*`, `substrate.*`, `temperature.*`) via
  [`discover_dataset_tables()`](https://byandell-syseth.github.io/ewing/reference/inputApp.md),
  excluding spatial `.rds` layers.
- **Composable Wrapper (`R/ewingApp.R`)**: Composes
  [`sysetholInput()`](https://byandell-syseth.github.io/ewing/reference/sysetholApp.md)
  /
  [`sysetholOutput()`](https://byandell-syseth.github.io/ewing/reference/sysetholApp.md)
  /
  [`sysetholServer()`](https://byandell-syseth.github.io/ewing/reference/sysetholApp.md)
  directly and appends `downloadApp` CSV/PDF controls and package
  version metadata:

``` r

ewingServer <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    current_sim <- sysetholServer("sysethol")
    downloadServer("download", sim_data = list(simres = current_sim, nsim = shiny::reactive({ 1 })))
    output$version <- shiny::renderText({
      paste("Ewing package version ", utils::packageVersion("ewing"))
    })
    current_sim
  })
}
```

------------------------------------------------------------------------

## 2. Systems Ethology Platform (`sysetholApp`)

### Geometric Log-Scale Step Size Slider (`R/step_controls.R`)

- [`step_size_slider()`](https://byandell-syseth.github.io/ewing/reference/step_controls.md)
  attaches `data-values="1,2,5,10,20,50,100,200,500,1000,2000"` to
  [`shiny::sliderInput()`](https://rdrr.io/pkg/shiny/man/sliderInput.html).
- [`parse_step_size()`](https://byandell-syseth.github.io/ewing/reference/step_controls.md)
  maps 0-based `ion.rangeSlider` indices to exact step increments; both
  startup and **Reset** read `parse_step_size(input$step_size)`.

### Fine Time-Series Granularity in Dist Plots

- Repeated clicks on **Run Engine** append history continuously
  (`append = TRUE`) so step numbers accumulate from step 0.
- [`ewing_ageclass()`](https://byandell-syseth.github.io/ewing/reference/ewing_ageclass.md)
  preserves per-state time-series vectors during normalization
  ([`max()`](https://rdrr.io/r/base/Extremes.html) scalar guard rather
  than [`ifelse()`](https://rdrr.io/r/base/ifelse.html)) and renders
  species with distinct open shapes (`scale_shape_manual`) and
  `na.rm = TRUE`.

### Sidebar Decluttering & Dynamic Tabs

- [`shiny::conditionalPanel`](https://rdrr.io/pkg/shiny/man/conditionalPanel.html)
  shows **Steps per click** only when `input.nsim == '1'`, and **Total
  Simulation steps** + **Confidence Band Envelope** only when
  `input.nsim != '1'`.
- `sysetholOutput` renders **Dist Plots**, **Substrate Plots**, and
  **Input Data** for `nsim == 1`, adding **Envelope Plots** only when
  `nsim > 1`.
- **Multi-Species Hex Substrate Layouts**: Supports inline **Species to
  Display** checkboxes and **Overlay (1 Map)** vs. **Separate (Adjacent
  Maps)** (`cowplot::plot_grid(ncol = length(spp), align = "h")`).

------------------------------------------------------------------------

## 3. Multi-Landscape Platform (`ecosystemApp` / `IsleRoyaleApp`)

### Output Panels (`IsleRoyaleOutput`)

1.  **Substrate Plot**: Offline `ggplot2` spatial GIS map using local
    `sf` `.rds` layers (`inst/extdata/isle_royale/`) showing habitat
    features, landmarks, hex grid, and active organisms.
2.  **Age Classes**: Side-by-side `cowplot` multi-panel plot
    (`ewing_ageclass(sim)`) with per-species legends.
3.  **Census Benchmarks**: Dual-panel `cowplot` grid pairing spatial
    positions with 40-year historical census trajectories
    (`wolf_moose.csv`).
4.  **Live Demographics**: Dynamic tabular summary of living organisms
    grouped by age class.
5.  **Input Data**: Composes `inputApp` with zero hardcoded table names.

### Tab-Aware Sidebar & Compact CSS

- `conditionalPanel` bound to `input.tabset` displays map toggles
  (`show_habitat`, `show_landmarks`) only on **Substrate Plot**,
  [`ageClassControlInput()`](https://byandell-syseth.github.io/ewing/reference/step_controls.md)
  (*Normalize*, *Include Total*, *Display Units*) only on **Age
  Classes**, and hides plot controls on tabular tabs.
- **Display Units (`R/step_controls.R`)**: `IsleRoyaleApp` toggles
  **`Steps` vs `Days`** (X-axis `"days"`), while `sysetholApp` toggles
  **`Steps` vs `Time`**.
- **Compact Sidebar**: Single-row flex **Run** / **Reset** buttons
  (`display: flex; gap: 8px;`) and tightened `.form-group` /
  `.irs-with-grid` spacing keep the sidebar aligned with main output
  cards without vertical scrolling.
