# Reorganize Ewing Materials

## Prompts

- This repo was moved from `byandell/ewing` to `byandell-syseth/ewing`. Use skill `move-github-repo` to fix up the migration of this repo.
- Critique the `ewing` package/repo:
Vignettes are too verbose; demos should be grouped by theme rather than a simple list; and the pkgdown UI needs a refresh.
I would like input on how best to organize these components to provide a clear picture of the package contents and functionality.
Consider the broader context and key elements listed below when formulating a plan.

### Broader context

- My colleague used Grok to translate this repo into python
- Consider merits of reorganizing this repo into multiple packages
- Assume python version will use modularization approach consistent with python conventions
- Current pkgdown site will be migrated to a new structure, using Quarto websites, with better separation of materials and pages

### Key elements

- vignettes, demos & Pages UI/UX/design
- modularization of R code both simulation and shiny app
- UI/UX for simulation to reveal process of simulation on small scale (step-by-step) and larger scale (over 1000s of steps)
- description of software operations and motivation
- other aspects not mentioned?

## Migrate Repo to `byandell-syseth`

Transferred `ewing` to the `byandell-syseth` organization following [DocumentTools: Move a Repo](https://byandell.github.io/DocumentTools/github/move/) and [DocumentSkills: `move-github-repo`](https://github.com/byandell/DocumentSkills/tree/main/skills/move-github-repo):

- **Package & site identity updated**: `DESCRIPTION` (`URL`, `BugReports`), `_pkgdown.yml`, `demos/_quarto.yml`, `README.md`, `AGENTS.md`, Shiny app footers (`R/ewingApp.R`, `R/multApp.R`, `R/origEwingApp.R`), install scripts (`inst/shinyApp/`), and vignettes (`vignettes/devel_guide/`, `vignettes/tech_guide/`, `inst/doc/README.md`). Verified zero unintended stale references via the scoped `grep` gate; `.github/workflows/pkgdown.yaml` required no edits.
- **GitHub Pages redirect (Option B)**: Added `ewing/index.html` and a path-guarded `/ewing` rule in `404.md` on [`byandell/byandell.github.io` PR #1](https://github.com/byandell/byandell.github.io/pull/1) so `https://byandell.github.io/ewing/*` forwards to `https://byandell-syseth.github.io/ewing/*` while preserving GitHub's native code/git redirect on `github.com/byandell/ewing` (no stub repo created).
- **Org OAuth / SSH**: For IDE HTTPS pushes to `byandell-syseth`, grant the OAuth app in Personal **Settings → Applications → Authorized OAuth Apps** (or Org **OAuth application policy**), or use SSH (`git@github.com:byandell-syseth/ewing.git`). See [DocumentTools: Organization Authorization (OAuth)](https://byandell.github.io/DocumentTools/github/org.html#organization-authorization-oauth).

## Reorganize & Modernize `ewing`

This plan critiques the current `byandell-syseth/ewing` repository and outlines a phased roadmap for reorganizing its code, documentation, interactive demos, and website architecture—aligned with a modular Python port and a migration from `pkgdown` to a unified Quarto website.

### 1. Empirical Critique of the Current Repository

| Area | Current State (Observed) | Core Problem |
| :--- | :--- | :--- |
| **R Codebase & Dependencies** | 76 files (~11,184 LOC) in `R/`, 100+ exported symbols in [NAMESPACE](../../../NAMESPACE), 21+ Shiny app/module files mixed with core simulation code. [DESCRIPTION](../../../DESCRIPTION) puts `shiny`, `bslib`, `DT`, `sf`, `GET`, `cowplot`, `patchwork`, `ggplot2`, and `readxl` in `Imports:` (plus a non-standard `Includes:` field). | Every headless simulation run or WebR/Shinylive bundle drags in the full GIS + Shiny stack. Multiple overlapping apps (`origEwingApp`, `ewingApp`, `multApp`, `simpleApp`, `sysetholApp`, `ecosystemApp`, `IsleRoyaleApp`/`isleRoyaleApp`) and mixed `dot.case` / `snake_case` APIs obscure what is canonical. |
| **Vignettes & Docs** | [vignettes/ewing.Rmd](../../../vignettes/ewing.Rmd) (305 lines) mixes quickstart, engine internals, Excel specs, and scratch notes (`## Redscale thoughts`). [tech_guide/engine.Rmd](../../../vignettes/tech_guide/engine.Rmd) (464 lines) and [tech_guide/geometry.Rmd](../../../vignettes/tech_guide/geometry.Rmd) (321 lines) still contain raw `## Prompts`, `✅ Completed`, and dated `Status Report` logs. [DEVELOPER.md](../../../DEVELOPER.md) duplicates `devel_guide/` and contains broken local `file:///Users/brianyandell/Documents/Research/...` links. | Users and contributors cannot distinguish evergreen conceptual/API docs from historical development transcripts. |
| **Demos & Site UI/UX** | [demos/index.qmd](../../../demos/index.qmd) lists 7 Shinylive apps in a flat grid. The published site splits two separate themes (`pkgdown` Bootstrap 5 at root vs. Quarto `cosmo` at `demos/`), relies on a `docs/guides/index.html` redirect hack, and has no `reference:` grouping in [_pkgdown.yml](../../../_pkgdown.yml). | First-time visitors face an ungrouped wall of demos and an alphabetical dump of 100+ R functions with no visual hierarchy. |
| **Micro vs. Macro Simulation UX** | [R/step_controls.R](../../../R/step_controls.R) offers a logarithmic `Steps per click` slider (`1..2000`), and `sysetholApp` / `ecosystemApp` toggle batch controls via `conditionalPanel`. | Stepping by `1` does not **reveal the event-driven mechanism** (no event queue peek, winning competing risk, or active-individual spotlight). Large runs (1,000s of steps / ensembles) lack a snapshot time-scrubber and clear separation from step-by-step inspection. |
| **GIS & `watershed` Spinoff Overlap** | [R/habitat.R](../../../R/habitat.R) (489 lines) is an older near-duplicate of `byandell-envsys/watershed/R/habitat.R` (which already includes both R and Python implementations). [vignettes/tech_guide/gis.Rmd](../../../vignettes/tech_guide/gis.Rmd) still points to the old `byandell/hexmap` repo; `huc12_hex_overlay.png` (root + `inst/scripts/`) and `DEVELOPER.md`'s `inst/extdata/watershed/` reference are leftover remnants. Meanwhile, [R/ecosystem_sim.R](../../../R/ecosystem_sim.R), [R/ewing_substrate.R](../../../R/ewing_substrate.R), [R/ecosystemApp.R](../../../R/ecosystemApp.R), and `inst/extdata/isle_royale/*.txt` are genuinely `ewing`-specific. | Duplicated GIS code has already drifted from `watershed`, and `R/habitat.R` calls `osmdata` (not in `ewing`'s `DESCRIPTION`). Clear ownership boundaries are needed between watershed/GIS extraction and `ewing` ecological simulation. |
| **Missing Foundations (Not Yet Mentioned)** | **Zero `tests/` directory** (no `testthat` suite). Stray binaries/artifacts committed in repo root (`Rplots.pdf`, 4 large `.png`s, `.Rhistory`, `.DS_Store`, `renv.lock`), rendered HTML + `MathJax.js` in `vignettes/`, and unrelated files in `inst/examples/` (e.g., an NYT Black Holes PDF, `DeployFail.txt`). | Refactoring R or verifying mathematical parity with the Grok-translated Python port is high-risk without deterministic regression tests and a clean repository boundary. |

### 2. Package & Repository Architecture (R + Python Alignment)

#### Should `ewing` be split into multiple packages?

Splitting cleanly separates **simulation math**, **interactive UI**, and **heavy GIS/landscape data**, while mirroring idiomatic Python modularization (`ewing-core`, `ewing-app`, or namespace subpackages). However, splitting repositories *before* internal boundaries and tests exist creates CI and versioning friction.

**Recommended Strategy: Two-Stage Modularization**

1. **Stage 1 (In-Repo Layering & `Suggests:` Decoupling)**: Enforce strict internal module boundaries inside `ewing` and move `shiny`, `bslib`, `DT`, `sf`, and `GET` to `Suggests:` (with `requireNamespace()` guards) so core simulation runs cleanly with minimal dependencies.
2. **Stage 2 (Extract Companion Packages once stable)**:

| Package / Layer | Responsibility | R Dependencies | Python Equivalent |
| :--- | :--- | :--- | :--- |
| **`ewing`** *(Core Engine)* | Leftist-tree event queue, competing-risks stepper, triangular/hex geometry (`tricoord`), thermal/degree-day splines, I/O schemas, S3 summaries & static `ggplot2` plots. | Minimal (`stats`, `splines`, `dplyr`, `ggplot2`, `tibble`, `tidyr`) | `ewing` (`ewing.engine`, `ewing.geometry`, `ewing.thermal`, `ewing.io`, `ewing.viz`) |
| **`ewingApp`** *(Interactive UI)* | Consolidated Shiny platform (`sysetholApp`, `ecosystemApp`) + focused micro-explorers (`tempApp`, `triangleApp`, `hexmoveApp`, `fivePlotApp`, `fiveShowApp`). | `ewing`, `shiny`, `bslib`, `DT`, `cowplot`, `GET` | `ewing-app` (Shiny for Python / Marimo / Panel) |
| **`ewingGIS`** *(Ecological Spatial Layer — optional)* | Species-specific habitat suitability scoring, movement barriers, organism-to-hex spatial projection (`ewing_substrate`), and offline site-bundle loaders. Coordinates with `byandell-envsys/watershed` via a shared bundle schema rather than duplicating HUC/OSM/Leaflet extraction. | `ewing`, `sf` (`Suggests: watershed`) | `ewing-gis` (GeoParquet / GeoJSON + CSV, consuming `watershed` Python outputs) |

#### Coordinating with `byandell-envsys/watershed` vs. `ewingGIS`

An audit against `../../byandell-envsys/watershed` clarifies what belongs where:

- **Overlooked remnants in `ewing` (remove or delegate to `watershed`)**:
  - `R/habitat.R` (`add_watershed_hex_overlay`, `autoplot.watershed_hex_overlay`, `get_habitat_features` with `osmdata` queries) duplicates `watershed/R/habitat.R`, where `watershed` already has newer fixes and a matching Python package (`watershed/grid.py`, `watershed/habitat.py`, `watershed/io.py`).
  - Stale `byandell/hexmap` links in `vignettes/tech_guide/gis.Rmd`, `huc12_hex_overlay.png` (root + `inst/scripts/`), and `DEVELOPER.md`'s reference to `inst/extdata/watershed/`.
- **Genuinely `ewing`-specific (keep in `ewing` / future `ewingGIS`)**:
  - `ecosystem_sim.R`, `isle_royale_sim.R`, `ewing_substrate.R`, `ecosystemApp.R`, `IsleRoyaleApp.R`, `inst/extdata/isle_royale/*.txt`, and `inst/doc/isle_royale/wolf_moose.csv`.
  - Ecological habitat suitability weights (e.g., moose affinity for lakes/bogs/forests) and organism-to-hex movement dynamics.
- **Verdict — Coordinate via a Producer–Consumer Data Contract (Not Heavy Runtime Coupling)**:
  - **Yes, coordinate on the data contract**: Let `byandell-envsys/watershed` act as the **spatial landscape producer** (USGS HUC, NHDPlus, OSM, Leaflet discovery, and generic hexagonal mesh generation in both R and Python), exporting standardized **offline site bundles** (`layer`, `hex_grid` with hex IDs/adjacency, `features`, `landmarks` as `.rds` and/or GeoJSON/GeoParquet + a `site.yml` manifest).
  - **Avoid `Imports: watershed` in `ewing`**: `watershed` depends on heavy live-web GIS packages (`leaflet`, `leaflet.extras`, `nhdplusTools`, `osmdata`, `httr2`, `sf`) that break WebR/Shinylive and bloat headless runs. Instead, keep `ewing` core GIS-free, let `ewing` / `ewingGIS` read offline site bundles with minimal `sf` (optional), and use `Suggests: watershed` only for the authoring workflow that creates new landscape sites.
  - **Role of `ewingGIS`**: Rather than re-implementing watershed/OSM extraction, `ewingGIS` focuses strictly on **ecological GIS**—translating landscape bundles (whether from `watershed` or non-watershed landscapes like orchards/islands) into species-specific habitat suitability weights, movement costs, and spatial population plots.

> [!TIP]
> **Cross-Language Parity Contract**: Define a language-neutral input format (e.g., documented TSV/CSV + a small `ecosystem.yml` manifest, plus the shared `watershed` → `ewing` offline spatial bundle format) and a shared `tests/fixtures/` golden-seed suite (inputs + expected event trace / stage counts) so both the R package and the colleague's Python port can be validated against the exact same specifications.

### 3. Code Modularization Plan (R Simulation & Shiny)

#### A. Simulation Engine (`R/` reorganization by domain prefix)

Group and standardize the 76 files into clear domain families (preserving backward-compatible wrappers where needed, deprecating duplicates):

- **Engine & Queue**: `engine_leftist.R`, `engine_events.R`, `engine_init.R`, `engine_step.R`, `engine_sim.R` (expose a single-step primitive `step_simulation(state, n = 1, trace = TRUE)` that returns both updated state and a structured event trace record for UI inspection and Python parity).
- **Geometry & Substrate**: `geom_tricoord.R`, `geom_substrate.R`, `geom_hex.R`, `geom_habitat.R` (isolate all `sf` calls behind optional GIS helpers).
- **Thermal & Splines**: `thermal_temp.R`, `thermal_spline.R`, `thermal_five.R`.
- **I/O & Ecosystem Registry**: `io_tables.R`, `io_ecosystem.R` (unified loader for `default`, `isle_royale`, and future sites).
- **Analysis & Static Plots**: `analysis_discrete.R`, `analysis_ageclass.R`, `analysis_envelope.R`, `plot_ewing.R`.

#### B. Shiny App Consolidation

Currently 21+ `*App.R` files have heavy overlap:

- **Retire / archive legacy apps**: Move `origEwingApp`, `ewingApp`, `multApp`, `simpleApp`, and duplicate `isleRoyaleApp` (lowercase) into a deprecated/legacy shim or archive once `sysetholApp` + `ecosystemApp` cover all features.
- **Standardize on two tiers of apps**:
  1. **Flagship Platforms**: `sysetholApp()` (host-parasite) and `ecosystemApp()` (GIS predator-prey, with `IsleRoyaleApp()` as a thin preset).
  2. **Focused Concept Explorers**: `triangleApp()`, `hexmoveApp()`, `tempApp()`, `fivePlotApp()`, `fiveShowApp()`—small, single-concept modules ideal for Shinylive/WebR.

### 4. Simulation UI/UX: Revealing Process Across Scales

Redesign the simulation interface around an explicit **Scale Mode** switch rather than overloading one sidebar with conditional sliders:

```mermaid
flowchart LR
    A[Initialize Ecosystem] --> B{Scale Mode}
    B -->|Microscope: 1-20 steps| C[Event Queue Peek & Active Event Card]
    C --> D[Spatial Spotlight: Source -> Target Hex & Neighbors]
    D --> E[Step +1 / +5 / Back History]
    B -->|Telescope: 100-5000+ steps| F[Batch / Ensemble Runner]
    F --> G[Age-Class Trajectories & GET Envelopes]
    G --> H[Keyframe Spatial Time-Scrubber]
```

#### Microscope Mode (Step-by-Step Process Reveal)

- **Event Queue Peek**: Compact table of the top 5 upcoming events in the leftist tree (Individual ID, Species, Stage, Competing Risk, Scheduled Time $t$).
- **Last-Event Explainer**: Plain-language banner explaining the step that just fired (e.g., *"Step 14 ($t = 3.42$ d): Parasite #18 moved hex $(2, -1) \to (3, -1)$; resampled competing risks → next event: Attack at $t = 4.10$ d"*).
- **Spatial Spotlight**: Dim background individuals and highlight the acting individual, its movement vector, and its local interaction hex ring.
- **Step Controls**: `Step +1`, `Step +5`, `Step +20`, plus a lightweight rolling history ring-buffer (last ~25 states) so users can step *backward* to re-inspect an event.

#### Telescope Mode (1,000s of Steps & Multi-Run Envelopes)

- **Batch & Ensemble Controls**: Dedicated panel for total steps (`500–5,000+`) and replicate count (`1, 10, 20, 50, 100`), with clear progress feedback.
- **Keyframe Time-Scrubber**: Record periodic snapshots (`ewing_snapshot` every $k$ steps) so users can scrub a timeline slider across the spatial map and age-class distribution without re-running the engine.
- **Multi-Run Diagnostics**: Stage-structured trajectories, `GET` global rank envelopes, and empirical census overlays (e.g., Isle Royale wolf-moose time series).

### 5. Software Operations, Motivation & Quarto Website Design

#### Migrating from `pkgdown` to a Unified Quarto Website

Make **Quarto** the single top-level website (`_quarto.yml` → `docs/`) for `byandell-syseth.github.io/ewing/`, giving cohesive navigation, theming, search, and native Shinylive support. Keep `pkgdown` **strictly as an embedded/linked R API Reference sub-build** (`docs/reference/`) with grouped `reference:` sections in `_pkgdown.yml` (and later allow Python API docs via `quartodoc` right beside it).

#### Proposed Site Structure & Navigation

```text
Top Navbar: [Home] [Concepts] [Guides] [Demos] [Reference] [Developer] [GitHub]
```

1. **Home (`index.qmd`)**: Crisp 1-page landing page:
   - What `ewing` is (3-sentence motivation + diagram of the competing-risks event loop).
   - 3 entry cards: *Try in Browser (Demos)*, *Learn the Model (Concepts)*, *Install & Run (R & Python)*.
2. **Concepts & Operations (`concepts/`)** — *Short, readable, math-clear pages explaining "why" and "how"*:
   - `motivation.qmd`: Bland Ewing's Systems Ethology / QPE lineage, why individual-based event-driven modeling differs from ODEs/discrete-time loops.
   - `competing-risks.qmd`: Leftist-tree event queue, hazard competition, and step-by-step lifecycle.
   - `geometry-thermal.qmd`: Triangular/hexagonal substrates (`tricoord`) and degree-day thermal clocks (linking directly to the matching interactive demos).
3. **User Guides (`guides/`)** — *Trimmed, task-focused replacements for verbose vignettes*:
   - `quickstart.qmd`: 5-minute install, run, and plot walkthrough (replaces the sprawling `ewing.Rmd`).
   - `ecosystems.qmd`: Configuring organism/substrate tables and adding a new landscape (e.g., Isle Royale, Yellowstone).
   - `ensembles.qmd`: Multi-run simulations, `GET` envelopes, and census calibration.
   - `datasets.qmd`: Curated predator-prey benchmark datasets.
4. **Themed Demos Gallery (`demos/index.qmd`)** — *Grouped into 3 thematic sections (using Quarto listings + category badges)*:
   - **Simulation Platforms**: `sysetholApp` (Host-Parasite), `IsleRoyaleApp` (Spatial Predator-Prey).
   - **Spatial Geometry & Movement**: `triangleApp` (Tridiagonal Substrates), `hexmoveApp` (Hex Movement).
   - **Thermal & Timing Mechanics**: `tempApp` (Temperature & Degree-Days), `fivePlotApp` & `fiveShowApp` (Spline Sensitivity & Target Mean).
5. **Reference (`reference/`)**:
   - R Function Reference (grouped by domain: *Simulation Engine*, *Spatial Geometry*, *Thermal/Splines*, *Analysis & Plots*, *Shiny Apps*).
   - *(Future)* Python API Reference link once the Python port is published.
6. **Developer (`devel/`)**:
   - Evergreen architecture, R ↔ Python parity contract, Shinylive/WebR bundling, and contributing guide—with all raw AI chat logs (`## Prompts`, dated `Status Report`s) moved out of published pages into `inst/doc/chats/`.

### 6. Phased Execution Roadmap

| Phase | Status | Scope | Concrete Deliverables | Verification Gate |
| :--- | :--- | :--- | :--- | :--- |
| **Phase 0: Hygiene & Test Baseline** | **Done** | Clean repo & establish safety net before refactoring. | Removed stray binaries/HTML/NYT PDF and `watershed` remnants (`huc12_hex_overlay.png`, stale `byandell/hexmap` & `inst/extdata/watershed/` refs); fixed `DESCRIPTION` (`Includes:` removed, `R >= 4.1.0`, `testthat`); added `tests/testthat/` golden-seed regression suite. | `devtools::test()` and `R CMD check` (0 errors) passed. |
| **Phase 1: R Modularization & `Suggests:` Split** | **Done** | Decouple core engine from Shiny/GIS without breaking users. | Added `peek_event_queue()` & `step_simulation(..., trace = TRUE)` ([R/step_simulation.R](../../../R/step_simulation.R)) and `check_suggested()` ([R/utils_deps.R](../../../R/utils_deps.R)); moved `shiny`/`bslib`/`DT`/`sf`/`GET`/`watershed` to `Suggests:` (dropped unused `patchwork`); delegated live GIS extraction in [R/habitat.R](../../../R/habitat.R) to `watershed`; deprecated legacy apps for developer reference; grouped `_pkgdown.yml` `reference:`. | Core loads headlessly; `devtools::test()` & `pkgdown::check_pkgdown()` passed. |
| **Phase 2: Quarto Website & Vignette Pruning** | **Done** | Unified site, concise docs, themed demo gallery. | Created root [_quarto.yml](../../../_quarto.yml) & [index.qmd](../../../index.qmd); wrote `concepts/`, `guides/`, and `devel/`; grouped [demos/index.qmd](../../../demos/index.qmd) into 3 themes; pruned raw prompts & status logs from `vignettes/tech_guide/`; aligned `_pkgdown.yml` (`cosmo` + mirrored navbar) and `.github/workflows/pkgdown.yaml` (Option A). | `quarto render` (20/20 pages), `pkgdown::build_reference()` (60 pages), 0 broken internal links across 81 HTML pages. |
| **Phase 3: Micro/Macro Simulation UI/UX** | **Done** | Reveal event-driven process at small & large scales. | Built reusable [R/scale_mode_module.R](../../../R/scale_mode_module.R) (`scaleModeInput/Server`, `eventInspectorOutput/Server`, `snapshotScrubberOutput/Server`, 25-state undo buffer); integrated Microscope & Telescope modes into `sysetholApp` and `ecosystemApp`; updated `demos/shinylive_helpers.R` and added `test-scale-mode.R`. | 69/69 `testthat` checks pass; `sysetholApp()` & `IsleRoyaleApp()` instantiate; both Shinylive demos rendered cleanly. |
| **Phase 4A: Parity Contract & Check Polish** | **Done** | In-repo R ↔ Python parity contract & `R CMD check` warning cleanup. | Added [devel/parity-contract.qmd](../../../devel/parity-contract.qmd) (organism/substrate table schema, `watershed` → `ewing` offline bundle spec, `step_simulation()` event-trace schema) + golden-seed CSV/JSON fixtures in `tests/testthat/fixtures/` + `test-parity-fixtures.R`; cleaned non-ASCII in `R/tempApp.R` and duplicated `.Rd` aliases/undocumented args. | 92/92 `testthat` checks pass; `pkgdown::check_pkgdown()` & `quarto render` clean. |
| **Phase 4B: Multi-Package Repo Split** | **Deferred** | Extract `ewingApp` and `ewingGIS` into sibling repos under `byandell-syseth`. | Spin out `byandell-syseth/ewingApp` and `byandell-syseth/ewingGIS` once live GitHub Pages deployment is verified and the colleague's Python repository layout is available for 1:1 boundary alignment. | Separate repos pass CI and R/Python suites both pass identical golden-seed parity fixtures. |

### 7. Key Decisions Needed Before Starting

1. **Multi-package timing**: Do you prefer **Stage 1 in-repo decoupling first** (recommended, lower risk) before spinning out `ewingApp` / `ewingGIS` repos, or creating separate repos immediately?
2. **Website architecture (Quarto Top-Level + `pkgdown` Reference vs. Pure Quarto)**:
   Both options replace the current `pkgdown`-first layout with a unified Quarto top-level site (`Home`, `Concepts`, `Guides`, themed `Demos`, `Developer`). They differ in how R function reference (`man/*.Rd`) is rendered:

   | Criterion | Option A: Quarto Top-Level + `pkgdown` Reference *(Recommended for `ewing`)* | Option B: Pure Quarto (`altdoc` / `rd2markdown` / `quartodoc`) |
   | :--- | :--- | :--- |
   | **R API Fidelity** | Gold standard: runs `@examples` with plots, auto-links cross-package calls via `downlit`, handles S3 methods and grouped `_pkgdown.yml` `reference:` cleanly. | Lower fidelity for complex `.Rd` files: no `downlit` auto-linking; `.Rd` macros/tables and plotted examples can require workarounds. |
   | **Visual Cohesion & Search** | Matching Bootstrap 5 theme + mirrored navbar makes the transition nearly seamless, but `reference/` has its own search index. | 100% unified theme, navbar, and single site-wide search index across guides, demos, and API docs. |
   | **R + Python Parity** | Quarto hosts shared concepts/guides/demos; `pkgdown` builds R `reference/` and `quartodoc` can sit beside it for Python `reference-py/`. | Native `quartodoc` for Python; R requires maintaining an `altdoc` / `rd2markdown` bridge. |
   | **Maintenance Effort** | Low–moderate: two standard, battle-tested CI steps (`quarto render` + `pkgdown::build_reference()`). | Single `quarto render` step, but higher upkeep for R `.Rd` → `.qmd` conversion edge cases. |

   **Recommendation for `ewing`**: Start with **Option A** because `ewing` currently exports 100+ symbols and 16 S3 methods with plotted examples—preserving `pkgdown` for `reference/` avoids `.Rd` conversion friction while immediately delivering Quarto's themed demo gallery, clean `concepts/`/`guides/`, and future `quartodoc` Python support. If Stage 2 trims core `ewing` down to ~15–20 exports, moving `reference/` to Pure Quarto (`altdoc`) is a straightforward follow-up. *(Generic guidance also recorded in [DocumentTools: `pkgdown`](https://byandell.github.io/DocumentTools/github/pages/pkgdown/#site-architecture-quarto-top-level--pkgdown-vs-pure-quarto)).*
3. **Legacy apps (`origEwingApp`, `ewingApp`, `multApp`, `simpleApp`)**: Should we deprecate and hide them from the main docs/demos while keeping shims, or remove them outright in `ewing` v3.0?
4. **Python port collaboration**: Is the colleague's Python repo already on GitHub (e.g., under `byandell-syseth`), and would you like Phase 0/1 to include a shared JSON/CSV parity test fixture right away?
5. **`watershed` coordination**: Confirm the Producer–Consumer boundary where `byandell-envsys/watershed` owns live HUC/OSM/Leaflet extraction and generic hex-grid export (moving moose-specific suitability weights out of `watershed` into `ewing`/`ewingGIS`), while `ewing` consumes offline site bundles without `Imports: watershed`.

#### Confirmed Decisions (Dec 31, 2026)

- **Q1**: Execute **Phase 0 and Phase 1 now** (in-repo hygiene, golden-seed tests, R modularization, and `Suggests:` decoupling before any multi-repo split).
- **Q2**: Use **Option A** (Quarto top-level website + `pkgdown` scoped to R `reference/`).
- **Q3**: **Deprecate and hide** legacy apps (`origEwingApp`, `ewingApp`, `multApp`, `simpleApp`, `isleRoyaleApp`) from main user docs/demos, while keeping them intact and findable by developers (e.g., via a dedicated Developer/Legacy Reference section).
- **Q4**: Python port is not on GitHub yet; design tests and `step_simulation()` trace output to support future cross-language parity fixtures.
- **Q5**: **Confirmed** Producer–Consumer boundary with `byandell-envsys/watershed`.

### 8. Implementation Summary (Phases 0–4A Completed, Dec 31, 2026)

- **Phase 0 & Phase 1**: Cleaned stray binaries/remnants, fixed `DESCRIPTION`, added `tests/testthat/`, implemented `peek_event_queue()` and `step_simulation(..., trace = TRUE)`, decoupled `shiny`/`bslib`/`DT`/`sf`/`GET`/`watershed` into `Suggests:` with `check_suggested()` guards, delegated live GIS extraction to `byandell-envsys/watershed`, deprecated legacy apps (`origEwingApp`, `ewingApp`, `multApp`, `simpleApp`, `isleRoyaleApp`) while keeping them discoverable in the *Legacy & Archived Apps (Developer Reference)* section of `_pkgdown.yml`.
- **Phase 2**: Promoted Quarto to the top-level website ([_quarto.yml](../../../_quarto.yml), [index.qmd](../../../index.qmd), `concepts/`, `guides/`, `devel/`), grouped [demos/index.qmd](../../../demos/index.qmd) into 3 thematic grids (*Simulation Platforms*, *Spatial Geometry & Movement*, *Thermal & Timing Mechanics*), pruned raw prompts and dated status reports from `vignettes/tech_guide/`, aligned `_pkgdown.yml` (`cosmo` + mirrored navbar) and `.github/workflows/pkgdown.yaml`, and verified all 20 Quarto pages + 60 `pkgdown` reference pages with 0 broken internal links across 81 rendered HTML files.
- **Phase 3**: Built [R/scale_mode_module.R](../../../R/scale_mode_module.R) and integrated Microscope Mode (`+1`/`+5`/`+20`/`Back` undo buffer, Last-Event Explainer, Leftist-Tree Queue Peek, Recent Event Trace) and Telescope Mode (batch/ensemble runner, keyframe Time Scrubber) into `sysetholApp` and `ecosystemApp`, with updated Shinylive WebAssembly demos (`demos/sysetholApp.qmd`, `demos/IsleRoyaleApp.qmd`).
- **Phase 4A**: Authored [devel/parity-contract.qmd](../../../devel/parity-contract.qmd), exported golden-seed CSV/JSON parity fixtures (`tests/testthat/fixtures/parity_{tricoord,queue_seed42,trace_seed42}.csv` + `parity_manifest.json`) verified by `test-parity-fixtures.R`, and cleaned non-ASCII characters in `R/tempApp.R` plus `.Rd` alias/argument warnings across 6 files.
- **Independent Audit & P0 Resolution ([review.md](review.md))**: Following Phase 4A, an independent software-engineering and population-ecology review ([review.md](review.md)) evaluated the reorganization against Bland Ewing's **event-driven competing risks** principle (*events drive future times*, rather than fixed time ticks driving events). This interplay between the execution plan (`reorg.md`) and critical audit (`review.md`) surfaced and resolved three concrete defects before Phase 4B:
  - **P0-1 (Clock-Unit Normalization & Inline Trace Kernel)**: Updated `peek_event_queue()` in [R/step_simulation.R](../../../R/step_simulation.R) to normalize species-specific clocks (`DD` vs. `hr`) onto common calendar time via `getTime()`, moved event tracing directly inside [R/future.events.R](../../../R/future.events.R) (`trace = FALSE`), and fixed an `initCount()` thermal-spline rebuild bug on `append = TRUE` ([R/initCount.R](../../../R/initCount.R#L40)) so incremental stepping (`step(3) + step(2)`) is bit-for-bit identical to `step(5)`.
  - **P0-2 (`future.events()`-Driven `ecosystem_sim` & Local Hex Dispersal)**: Completed the `inst/extdata/isle_royale/` tables (`temperature.*.txt`, `organism.features.txt`, `future.{moose,wolf}.txt`, `moose.wolf.txt`, `substrate.{moose,wolf}.txt`) and refactored [R/ecosystem_sim.R](../../../R/ecosystem_sim.R) so `run_ecosystem_sim()` advances `sim_obj$community` natively via `future.events(..., trace = TRUE)` with local hexagonal-neighbor dispersal (`hex_neighbors`) instead of a separate discrete-time teleportation loop.
  - **P1-1 through P1-4 (Hygiene, Single-Source Docs & Math Spec)**: Retired redundant `vignettes/{devel_guide,tech_guide}/` and `vignettes/datasets.Rmd` (keeping a lean [vignettes/ewing.Rmd](../../../vignettes/ewing.Rmd) quickstart), relocated `data/*.xlsx` → `inst/extdata/workbooks/`, documented all 7 remaining exported functions, added `tests/testthat/test-shinylive-helpers.R` validating all 7 Shinylive demo bundles, and enriched [concepts/competing-risks.qmd](../../../concepts/competing-risks.qmd) and [concepts/geometry-thermal.qmd](../../../concepts/geometry-thermal.qmd) with mathematical formulations.
  - **P2-1 (Deterministic + Stochastic Parity Fixtures)**: Added RNG-free deterministic fixtures (`parity_competing_risks_deterministic.csv`, `parity_thermal_spline.csv`) and a 40-run RNG-independent stochastic ensemble fixture (`parity_ensemble_stats.csv`), updated `parity_manifest.json` (`1.1.0`) and [devel/parity-contract.qmd](../../../devel/parity-contract.qmd), and verified independent-seed Monte Carlo equivalence in `test-parity-fixtures.R`.
  - **Verification**: Expanded `tests/testthat/` with full deterministic + stochastic parity coverage, with `pkgdown::check_pkgdown()` and `quarto render` passing cleanly.
- **Remaining (Phase 4B & P2 Follow-Ups)**: Commit/push Phases 0–4A + P0/P1 fixes, verify the live GitHub Pages deployment at `https://byandell-syseth.github.io/ewing/`, optionally tackle the P2 enhancements in [review.md](review.md) (Microscope Spatial Spotlight overlay, cross-RNG statistical/uniform-replay parity tests, extinction/phase-plane diagnostics), and align with the colleague's Python repository before splitting out `ewingApp` / `ewingGIS`.
