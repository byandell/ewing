# R Function Naming Standardization Plan (Tidyverse `snake_case`)

**Scope**: All R functions, S3 methods, and source filenames in `byandell-syseth/ewing`  
**Style Standard**: [Tidyverse Style Guide — Syntax](https://style.tidyverse.org/syntax.html) (`snake_case` for all function/object names; dots `.` reserved strictly for S3 `generic.class` methods) and [Files](https://style.tidyverse.org/files.html) (lowercase `snake_case` `.R` filenames).

---

## 1. Empirical Inventory of Current Naming Styles (Pre-Rename)

An automated AST audit of all 80 files in `R/` identified **290 top-level objects** (**286 functions** + **4 exported non-function objects**), with **156 `export(...)`** and **16 `S3method(...)`** entries in [NAMESPACE](../../../NAMESPACE):

| Naming Style | Exported Functions | Internal Functions | Registered S3 Methods | Total | Notes |
| :--- | :---: | :---: | :---: | :---: | :--- |
| `snake_case` | 47 | 4 | 0 | **51** | Already compliant (plus 1 exported constant: `step_size_choices`) |
| `single_word` | 2 | 10 | 0 | **12** | Already compliant (`sierpinski`, `tricoord`, `rtri`, `car2tri`, `tri2car`, etc.) |
| `S3_method` | 0 | 0 | 16 | **16** | Compliant `generic.class` — **keep dots** |
| `S3_method` *(mis-exported)* | 2 | 0 | 0 | **2** | `summary.ewing`, `print.summary.ewing` — **keep names, fix to `S3method()`** |
| `dot.case` *(non-S3)* | 9 | 63 | 0 | **72** | Legacy 2002-era engine/helpers — **rename to `snake_case`** |
| `camelCase` | 88 | 39 | 0 | **127** | 87 Shiny apps/modules + `readCount` + 39 internal helpers (+ 3 exported `isleRoyale*` aliases) |
| `PascalCase` | 4 | 0 | 0 | **4** | `IsleRoyaleApp`, `IsleRoyaleInput`, `IsleRoyaleOutput`, `IsleRoyaleServer` |
| `mixed` | 0 | 2 | 0 | **2** | `break.backSpline`, `ramp.backSpline` (`R/temp.R`) |
| **Total** | **152** | **118** | **16** | **286** | *(+ 4 non-function exports = 290 top-level objects)* |

**Source filenames (`R/*.R`)**: Of 80 files, 38 were already `snake_case` or `single_word`, while **42** used `camelCase` (23), `dot.case` (15), or `PascalCase` (4).

---

## 2. S3 Methods vs. Non-S3 `.dot` Functions (Preserve vs. Fix)

### A. True S3 Methods — Keep `generic.class` (18 total)

All 16 registered `S3method()` entries in [NAMESPACE](../../../NAMESPACE) **must retain their dots** so R's `UseMethod()` dispatch continues to work:

- **Arithmetic & combine**: `` `+.tricoord` ``, `` `-.tricoord` ``, `c.ewing`
- **Base `plot` / `print` / `summary`**: `plot.ewing`, `plot.ecosystem_sim`, `plot.isle_royale_sim`, `print.ewing_envelopes`, `summary.ewing_discrete`, `summary.ewing_envelopes`
- **`ggplot2::autoplot`**: `autoplot.ewing`, `autoplot.ewing_ageclass`, `autoplot.ewing_envelope`, `autoplot.ewing_substrate`, `autoplot.substrate`, `autoplot.habitat_hex_overlay`, `autoplot.watershed_hex_overlay`

### B. Mis-Exported S3 Methods — Keep Names, Fix `NAMESPACE` (2 functions)

In [R/summary_ewing.R](../../../R/summary_ewing.R), `summary.ewing` and `print.summary.ewing` previously used `@export summary.ewing` and `@export print.summary.ewing`, causing `roxygen2` to emit `export(...)` instead of `S3method(...)`.

- **Action**: Keep `summary.ewing` and `print.summary.ewing`, change tags to plain `@export` with `@method summary ewing` / `@method print summary.ewing`, and regenerate `NAMESPACE`.

### C. Misleading `.default` Non-S3 Functions — Rename (2 functions)

In [R/triangle.R](../../../R/triangle.R), `car2tri.default(x, y)` and `tri2car.default(aa, bb, cc)` looked like S3 `.default` methods, but neither `car2tri()` nor `tri2car()` calls `UseMethod()`.

- **Action**: Renamed to `car2tri_xy()` and `tri2car_abc()` (updating [R/sierpinski.R](../../../R/sierpinski.R)).

---

## 3. Name Collisions & Semantic Disambiguation

### A. Hard Collisions Under Naive `snake_case` Conversion

| Conflicting Pair | Source File | Naive `snake_case` | Resolution |
| :--- | :--- | :--- | :--- |
| `IsleRoyaleApp` (PascalCase) vs. `isleRoyaleApp` (camelCase), plus `Input`/`Output`/`Server` | [R/isle_royale_app.R](../../../R/isle_royale_app.R) | `isle_royale_app` (and `_input`, `_output`, `_server`) | Canonicalized on `isle_royale_app()` / `isle_royale_{input,output,server}()`; removed duplicate `isleRoyale*` aliases. |
| `getOffspring` (camelCase) vs. `get.offspring` (dot.case) | [R/offspring.R](../../../R/offspring.R) | `get_offspring` | Different semantics: renamed `getOffspring` → **`get_org_offspring()`** (species-level lookup) and `get.offspring` → **`has_individual_offspring()`** (individual `> 0` check). |

### B. Semantic Near-Collisions Clarified (Internal Helpers)

| Legacy Pair | New Clear Names | Reason |
| :--- | :--- | :--- |
| `getOrgAlive` vs. `get.alive` ([R/org.R](../../../R/org.R)) | `get_org_alive` vs. `get_alive_on_substrate` | `get.alive` filters alive individuals on a specific substrate. |
| `getOrgInteract` vs. `get.interact` ([R/org.R](../../../R/org.R)) | `get_org_interact` vs. `get_host_interact` | `get.interact` looks up interaction weights for specific available host IDs. |
| `getOrgFuture` ([R/org.R](../../../R/org.R)) vs. `get.future` ([R/future.R](../../../R/future.R)) | `get_org_future` vs. `sample_future_events` | `getOrgFuture` reads the static `Future` table; `get.future` samples competing-risk waiting times. |

### C. External Package Collisions

Checked against `base`, `stats`, `utils`, `graphics`, `grDevices`, `methods`, and all 20 `Imports`/`Suggests` packages: **0 collisions found**.

---

## 4. Dynamic Dispatch & Parity Traps

- Replaced runtime `get(paste("event", ..., sep = "."))` and `get(paste("host", ..., sep = "."))` in [R/future_events.R](../../../R/future_events.R) and [R/event.R](../../../R/event.R) with explicit `dispatch_event_handler()` and `dispatch_host_handler()` `switch()` helpers.
- Preserved all R ↔ Python parity data contracts (`inst/extdata/*/*.txt` filenames, event/parasite tokens `"attack"`, `"birth"`, `"ecto"`, `"endo"`, `data/` datasets `redscale`/`simdata`, and S3 class names).

---

## 5. Complete Rename Mapping

### Table A — Exported Core, Thermal & Analysis Functions (10 functions)

| Legacy Name | New `snake_case` | Source File |
| :--- | :--- | :--- |
| `init.simulation` | `init_simulation` | `R/init_simulation.R` |
| `init.population` | `init_population` | `R/init_population.R` |
| `future.events` | `future_events` | `R/future_events.R` |
| `event.future` | `event_future` | `R/event_future.R` |
| `future.meanvalue` | `future_meanvalue` | `R/future_meanvalue.R` |
| `readCount` | `read_count` | `R/file_count.R` |
| `temp.design` | `temp_design` | `R/temp_design.R` |
| `temp.plot` | `temp_plot` | `R/temp_plot.R` |
| `five.plot` | `five_plot` | `R/five.R` |
| `five.show` | `five_show` | `R/five.R` |

### Table B — Exported Shiny Apps & Modules (75 active functions renamed; 16 retired legacy apps preserved)

- **Flagship Platforms**: `sysethol_{app,input,output,server,system}`, `ecosystem_{app,input,output,server}`, `isle_royale_{app,input,output,server}`
- **Concept Explorers**: `triangle_app`, `temp_app`, `five_plot_app`, `five_show_app`, `fivetime_app`, `hexmove_app`, `hexmove_{input,output,server}`
- **Scale Mode & Controls**: `scale_mode_{input,server}`, `event_inspector_{output,server}`, `snapshot_scrubber_{output,server}`, `spotlight_banner_{output,server}`, `age_class_control_{input,server}`, `axis_unit_{input,server}`, `substrate_control_{input,server}`
- **Shared Shiny Modules**: `dist_plot_*`, `env_plot_*`, `download_*`, `future_*`, `substrate_*`, `init_*`, `init_par_*`, `sim_*`, `input_app*`, `input_system*`
- **Legacy / Archived Apps (preserved untouched for developer reference)**: `origEwing*`, `ewing*`, `mult*`, `simple*`

### Table C — Internal Engine & Helper Functions (104 functions)

Renamed across `community.R`, `sim.R`, `org.R`, `event.R`, `future.R`, `move.R`, `events.R`, `offspring.R`, `leftist.R`, `ring.R`, `file_count.R`, `init_count.R`, `init_timing.R`, `count_join.R`, `temp.R`, `init_temp.R`, `temp_plot.R`, `spline.R`, `five.R`, `future_meanvalue.R`, `triangle.R`, and `my.R`.

---

## 6. Confirmed Decisions (Dec 31, 2026)

- **Q1**: **Option A** — Full Tidyverse `snake_case` across both core R functions and active Shiny apps/modules (leaving retired legacy apps `origEwingApp`, `ewingApp`, `multApp`, `simpleApp` intact for developer reference).
- **Q2**: **Clean break** — No `.Deprecated()` wrappers in `R/deprecated.R` for renamed functions; removed duplicate `isleRoyale*` aliases in favor of `isle_royale_*`.
- **Q3**: **Normalize `R/*.R` filenames now** (Phase 5) in lockstep with `demos/shinylive_helpers.R`.
- **Q4**: **Confirmed** — `get_org_offspring()` + `has_individual_offspring()`, plus `get_alive_on_substrate()`, `get_host_interact()`, and `sample_future_events()`.

---

## 7. Implementation Summary (Completed Dec 31, 2026)

All 5 phases executed cleanly:

- **Phase 1 (S3 & Dispatch Hygiene)**: Fixed `summary.ewing` and `print.summary.ewing` to proper `S3method()` exports in [NAMESPACE](../../../NAMESPACE); renamed `car2tri.default`/`tri2car.default` → `car2tri_xy`/`tri2car_abc` ([R/triangle.R](../../../R/triangle.R), [R/sierpinski.R](../../../R/sierpinski.R)); replaced runtime `get(paste(..., sep = "."))` lookups in [R/future_events.R](../../../R/future_events.R) and [R/event.R](../../../R/event.R) with explicit `dispatch_event_handler()` and `dispatch_host_handler()` `switch()` helpers.
- **Phase 2 (Internal Functions)**: Renamed all 102 remaining internal `dot.case`, `camelCase`, and `mixed` functions across `R/` and `tests/` (549 AST-exact replacements), resolving the `getOffspring`/`get.offspring` collision → `get_org_offspring()` / `has_individual_offspring()` and applying semantic clarifications (`get_alive_on_substrate`, `get_host_interact`, `sample_future_events`).
- **Phases 3–4 (Exported Core & Active Shiny API)**: Renamed all 10 exported core/thermal/analysis functions and 75 active Shiny app/module functions to `snake_case` (273 AST replacements + 118 roxygen lines + 92 doc/demo/`_pkgdown.yml` lines), removed duplicate `isleRoyale*` aliases in favor of `isle_royale_*`, and preserved the 16 retired legacy developer-reference apps.
- **Phase 5 (`R/*.R` Filenames)**: Normalized all 42 non-`snake_case` `.R` filenames in `R/` to lowercase `snake_case` in lockstep with `demos/shinylive_helpers.R`.
- **Empirical Verification**:
  - **Post-rename AST audit**: **0** `dot.case`, **0** `PascalCase`, **0** `mixed`, **0** internal `camelCase` functions; all **18** dot-named functions are registered `S3method()` entries; only the **16** retired legacy apps remain in `camelCase`; all 80 `R/*.R` files are lowercase `snake_case`/`single_word`.
  - **`devtools::test()`**: **170/170 PASS** (0 failures, 0 warnings).
  - **`devtools::check(args = "--no-manual")`**: **0 errors | 0 warnings | 2 notes** (also resolved pre-existing `.Rd` warnings in `five_plot.Rd`, `temp_design.Rd`, and `ggplot_ewing_envelopes.Rd`).
  - **`pkgdown::check_pkgdown()`**: **No problems found**.
  - **`quarto render`**: **21/21 pages** rendered cleanly (including all 7 Shinylive WebAssembly demos).
  - *(Note: `devtools::check()` cleans `inst/doc/` during vignette building because R reserves `inst/doc/` for built vignettes; restored `inst/doc/` from git and rewrote `inst/doc/chats/case.md` afterward.)*
