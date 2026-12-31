# Independent Review of the `ewing` Reorganization (Phases 0–4A)

**Review Panel**: Independent Software Engineering & Population Ecology Audit  
**Scope**: Repository state following Phases 0–4A ([reorg.md](reorg.md))  
**Guiding Principle**: Fidelity to Bland Ewing's **event-driven competing risks** paradigm (Ewing et al., 2002)—where **events drive future times** (each realized individual event schedules competing next-event times on the leftist-tree priority queue, making elapsed time a consequence of realized events rather than an external driver), in contrast to traditional time-driven population models that advance populations on fixed time ticks.  
**Verdict**: **Strong structural progress on packaging, testing, and site architecture — but two high-severity defects in event-clock tracing and spatial ecosystem coupling directly undercut the event-driven competing-risks principle and should be fixed before relying on Microscope Mode, Isle Royale simulations, or R ↔ Python parity.**

---

## 1. Executive Scorecard

| Dimension | Grade | Summary |
| :--- | :---: | :--- |
| **Packaging & Dependency Hygiene** | **A-** | Decoupling `shiny`, `bslib`, `DT`, `sf`, `GET`, and `watershed` to `Suggests:` is a major win; `data/*.xlsx` and 7 undocumented exports remain. |
| **Testing & Parity Foundations** | **B** | Jumping from 0 to 92 `testthat` checks is huge, but `parity_trace_seed42.csv` only locks R determinism (not cross-RNG Python parity) and missed a clock-unit bug in `peek_event_queue()`. |
| **Documentation & Website UX** | **A-** | Option A (Quarto top-level + `pkgdown` reference) and the 3-theme demo gallery are clean and link-verified; however, `vignettes/` now duplicates `concepts/`/`guides/`/`devel/`. |
| **Microscope / Telescope UI/UX** | **B-** | Scale Mode toggle, 25-state undo buffer, Event Inspector, and Time Scrubber are well-structured, but Spatial Spotlight is still missing and `ecosystemApp`'s Event Inspector is wired to an un-stepped community. |
| **Ecological Modeling Fidelity** | **C+** | Core host-parasite QPE (`future.events`) is faithful to Ewing et al. (2002), but `run_ecosystem_sim()` (Isle Royale) bypasses the competing-risks engine entirely in favor of a hardcoded discrete-time teleportation loop. |

---

## 2. Critical Findings (P0 / P1 — Fix Before Shipping or Splitting)

### P0-1. Clock-Unit Bug in `peek_event_queue()` & `step_simulation()` *(Engineering + Ecology — **Resolved Dec 31, 2026**)*
- **Where**: [R/step_simulation.R](../../../R/step_simulation.R) vs. [R/future.events.R](../../../R/future.events.R) & [R/initCount.R](../../../R/initCount.R#L53).
- **The Defect**: In `future.events()`, species with different physiological clocks (e.g., `host` in degree-days `DD` vs. `parasite` in clock hours `hr`) are converted to a **common calendar timeline** via `getTime(community, species, species.time)` before computing `mintime` and choosing `species.now`. However, `peek_event_queue()` sorts raw `mat["time", ]` directly across species without calling `getTime()`.
- **Impact**:
  1. `peek_event_queue()` can display the wrong species/individual at the top of the queue whenever species use different thermal units.
  2. Worse, `step_simulation(..., trace = TRUE)` records `next_ev <- peek_event_queue(community, k = 1L)` *before* calling `future.events(..., nstep = 1L)`—meaning the trace table and Microscope **Last Event** banner can attribute a step to the wrong species/individual!
- **Fix**: Convert per-species times using `getTime(community, sp, times)` (returning both `species_time` and common `calendar_time`, sorted by `calendar_time`), and capture the *actual* executed event directly from an internal single-step kernel shared with `future.events()`.

### P0-2. `run_ecosystem_sim()` Bypasses the Competing-Risks Engine & Teleports Individuals *(Ecology + Engineering — **Resolved Dec 31, 2026**)*
- **Where**: [R/ecosystem_sim.R](../../../R/ecosystem_sim.R#L167-L260) and [R/ecosystemApp.R](../../../R/ecosystemApp.R).
- **The Defect**:
  1. `init_ecosystem_sim()` loads `future.moose.txt`, `future.wolf.txt`, and `moose.wolf.txt` into `community`, **and then `run_ecosystem_sim()` never calls `future.events()` on `community`**. Instead, it runs a separate hardcoded discrete-time loop (`runif < 0.002`, `runif < 0.0003`, `runif < 0.0012`) that ignores the input tables displayed in the app's own **Input Data** tab.
  2. **Ecological flaw**: `move_pop()` relocates moving individuals via `sample(seq_len(n_hex), prob = habitat_score)`, causing moose and wolves to **teleport globally** across Isle Royale in a single step rather than dispersing to adjacent hex neighbors (violating local movement, home-range, and predator-prey encounter ecology).
  3. **UI bug**: Because Phase 3 added an **Event Inspector** tab to `ecosystemApp()` wired to `sim$community`, clicking `+1`/`+5`/`+20` in `IsleRoyaleApp` advances `moose_pop`/`wolf_pop` while the Event Inspector's leftist tree stays frozen at step 0.
- **Fix**: Either (a) drive `ecosystem_sim` through the real `future.events()` / `step_simulation()` engine mapped onto a hex-adjacency graph (with local neighbor dispersal weighted by adjacent hex `habitat_score`), or (b) explicitly label `ecosystem_sim` as a prototype discrete-time spatial demo and hide the leftist-tree Event Inspector in `ecosystemApp` until the engines are unified.

---

## 3. Software Engineering Critique (P1 / P2)

### P1-1. `step_simulation()` Loop Overhead & Snapshot Bloat *(**Resolved Dec 31, 2026**)*
- **Where**: [R/step_simulation.R](../../../R/step_simulation.R#L131-L144).
- **Issue**: When `trace = TRUE`, `step_simulation()` calls `future.events(..., nstep = 1L, refresh = 1L)` inside an R `for` loop. Each step re-runs `initCount()`, `init.timing()`, `fini.timing()`, `setEvents("final")`, and appends a full `ewing_snapshot()` to `community$plot`. That is fine for `n = 1..20`, but scales poorly for larger traces and inflates `community$plot` memory.
- **Recommendation**: Extract a lightweight internal `step_one_event(community, species)` kernel called by both `future.events()` and `step_simulation()`, recording trace rows in-memory without re-initializing counters/timings per step.

### P1-2. Dual Documentation Source of Truth (`vignettes/` vs. Quarto Root) *(**Resolved Dec 31, 2026**)*
- **Where**: `vignettes/{ewing.Rmd, datasets.Rmd, devel_guide/*, tech_guide/*}` vs. `concepts/`, `guides/`, `devel/`.
- **Issue**: Phases 2 and 4A created crisp, concise Quarto pages, but left 14 legacy `.Rmd` files in `vignettes/` (including `vignettes/devel_guide/` and `vignettes/tech_guide/`). Any future edit must now be made in two places or the two trees will diverge.
- **Recommendation**: Keep only 1–2 lean CRAN-facing vignettes in `vignettes/` (e.g., a trimmed `ewing.Rmd` quickstart that points to the Quarto website) and retire/archive `vignettes/devel_guide/` and `vignettes/tech_guide/` once `devel/` covers any remaining technical details.

### P1-3. Unresolved `R CMD check` Warnings & Packaging Rough Edges *(**Resolved Dec 31, 2026**)*
- `data/` still contains 4 Excel workbooks (`default.xlsx`, `small.xlsx`, `smaller.xlsx`, `smallerb.xlsx`), triggering an `R CMD check` WARNING (`Files not of a type allowed in a 'data' directory`). These belong in `inst/extdata/`.
- 7 exported functions still lack `.Rd` entries (`tricoord`, `sierpinski`, `five.plot`, `five.show`, `ggplot_current`, `readCount`, `print.summary.ewing`), and `R/ewing_discrete.R` / `R/ewing_envelope.R` still carry duplicated aliases.
- `demos/shinylive_helpers.R` bundles 48+ raw `R/*.R` files via text concatenation into every `{shinylive-r}` block—fragile against function ordering or missing helper files (as seen when `utils_deps.R` and `scale_mode_module.R` had to be manually appended). A small automated test verifying that every `render_standalone_app()` output parses and evaluates cleanly in a fresh R environment would prevent silent WebR regressions.

### P2-1. Cross-Language Parity Fixtures Are R-RNG-Bound *(**Resolved Dec 31, 2026** — added RNG-free deterministic competing-risks & thermal-spline fixtures plus a 40-run RNG-independent stochastic ensemble fixture `parity_ensemble_stats.csv` verified within $\pm 4\,\text{SE}$)*
- **Where**: [tests/testthat/fixtures/parity_trace_seed42.csv](../../../tests/testthat/fixtures/parity_trace_seed42.csv) and [devel/parity-contract.qmd](../../../devel/parity-contract.qmd).
- **Issue**: `parity_tricoord.csv` is genuinely cross-language, but `parity_queue_seed42.csv` and `parity_trace_seed42.csv` depend on R's Mersenne-Twister stream. A Python port using NumPy PCG64 cannot match them row-for-row.
- **Recommendation**: Add a **deterministic uniform-replay** fixture (or a small **statistical ensemble parity test**, e.g., verifying mean/SD stage trajectories over 100 runs agree within Monte Carlo error) alongside the schema check.

---

## 4. Population Ecology Critique (P1 / P2)

### P1-4. Mathematical Specification of Competing Risks & Thermal Clocks Is Too High-Level *(**Resolved Dec 31, 2026**)*
- **Where**: [concepts/competing-risks.qmd](../../../concepts/competing-risks.qmd) and [concepts/geometry-thermal.qmd](../../../concepts/geometry-thermal.qmd).
- **Issue**: An ecologist reading the new `Concepts` section gets a clear narrative overview, but cannot see the actual **mathematical model**:
  - What probability distribution generates stage waiting times? (How do the 5-parameter spline quantiles in `five.plot`/`five.show` map uniform draws to waiting times, and how do competing hazards combine?)
  - How does `event.attack` model functional response (Holling Type I/II/III? Local substrate density vs. global search?), host-stage susceptibility, and sex allocation?
  - Are there density-dependent limits (carrying capacity) in the host-parasite model, or can populations explode exponentially when parasites go extinct?
- **Recommendation**: Add concise mathematical equations (2–3 display blocks) and a concrete worked table excerpt from `future.host.txt` / `future.parasite.txt` to `concepts/competing-risks.qmd`.

### P2-2. Microscope Mode Lacks Visual Spatial Spotlight *(**Resolved Dec 31, 2026** — added `spotlightBannerOutput/Server` directly above the Substrate Plot tab in `sysetholApp` and `ecosystemApp`)*
- **Where**: [R/scale_mode_module.R](../../../R/scale_mode_module.R) and [R/sysetholApp.R](../../../R/sysetholApp.R).
- **Issue**: The plan promised a **Spatial Spotlight** (dimming background individuals and highlighting the acting individual and its movement vector on the substrate plot). Currently, Microscope Mode shows the event in a separate **Event Inspector** tab rather than alongside/overlaid on the **Substrate Plots** tab—forcing the ecologist to flip tabs to connect *which event fired* with *where it happened in space*.
- **Recommendation**: Show the 1-line **Last Event** banner above the Substrate Plot in Microscope Mode and highlight the active substrate patch (e.g., bold border or accent color) directly on the spatial plot.

### P2-3. Biological Calibration & Uncertainty Diagnostics *(**Resolved Dec 31, 2026** — added `ewing_extinction()` and `ggplot_phase_plane()` in `R/diagnostics.R`, documented in `guides/ensembles.qmd`, and verified in `test-diagnostics.R`)*
- In `guides/ensembles.qmd`, `ewing_envelopes()` (`GET` global rank envelopes) is a strong statistical tool for functional trajectories, but ecologists also need summary diagnostics: **extinction probability** over time, **time-to-extinction distributions**, and **phase-plane (host vs. parasite) trajectories** to assess predator-prey cycles vs. boom-bust extinctions.

---

## 5. What Worked Well (Strengths to Preserve)

1. **Clean Headless Core (`Suggests:` Decoupling)**: Separating `shiny`, `bslib`, `DT`, `sf`, `GET`, and `watershed` from `Imports:` is the single most impactful architectural improvement—making `ewing` fast to install, CI-friendly, and aligned with a modular Python core.
2. **Producer–Consumer `watershed` Boundary**: Delegating live USGS/OSM/Leaflet extraction to `byandell-envsys/watershed` while consuming offline site bundles eliminates code drift and keeps WebAssembly demos viable.
3. **Option A Website Architecture & Themed Demo Gallery**: Unified Quarto navigation + `pkgdown` scoped to `reference/` + 3 thematic demo grids dramatically improved discoverability (0 broken internal links across 81 rendered HTML pages).
4. **Developer-Preserving Deprecation**: Keeping legacy apps (`origEwingApp`, `ewingApp`, `multApp`, `simpleApp`) intact under a dedicated *Legacy & Archived Apps* section respects institutional memory without cluttering user docs.
5. **Reproducible Regression Baseline**: Growing from 0 to 92 `testthat` checks immediately surfaced real API quirks and provides a safety net for fixing the P0 findings above.

---

## 6. Recommended Priority Action List

1. **~~Fix P0-1 (`R/step_simulation.R`)~~ *(Done)***: Normalized times via scalar `getTime()` in `peek_event_queue()`, moved event tracing inline inside `future.events(..., trace = FALSE)`, and fixed `initCount()` so `append = TRUE` preserves the active thermal spline (`step(3) + step(2) == step(5)`).
2. **~~Resolve P0-2 (`R/ecosystem_sim.R` & `R/ecosystemApp.R`)~~ *(Done)***: Completed `inst/extdata/isle_royale/` tables and refactored `run_ecosystem_sim()` to run natively on `future.events(..., trace = TRUE)` with local hex-neighbor dispersal (`hex_neighbors`) and live Event Inspector updates (135/135 `testthat` checks passing; see [reorg.md](reorg.md#8-implementation-summary-phases-04a-completed-dec-31-2026)).
3. **~~Finish `R CMD check` Hygiene~~ *(Done)***: Relocated `data/*.xlsx` → `inst/extdata/workbooks/` (filtered from `available_ecosystems()`), documented all 7 remaining exported functions (`tricoord`, `sierpinski`, `five.plot`, `five.show`, `ggplot_current`, `readCount`, `print.summary.ewing`), cleaned `ewing_discrete.Rd` aliases, and added `tests/testthat/test-shinylive-helpers.R` parsing all 7 demos (150/150 `testthat` checks passing).
4. **~~Retire Duplicate Vignettes & Enrich Math Docs~~ *(Done)***: Retired `vignettes/devel_guide/`, `vignettes/tech_guide/`, and `vignettes/datasets.Rmd`, streamlined `vignettes/ewing.Rmd`, and enriched `concepts/competing-risks.qmd` and `concepts/geometry-thermal.qmd` with competing-risks hazard/spline and degree-day equations. *(Remaining P2 follow-ups: Microscope Spatial Spotlight overlay, cross-RNG statistical/uniform-replay parity tests, and extinction/phase-plane diagnostics.)*
