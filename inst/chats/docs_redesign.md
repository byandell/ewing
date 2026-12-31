# Documentation Profile Redesign & DocumentTools Sync (Dec 2026)

This log records the prompts, decisions, and outcomes for redesigning the **ewing** `pkgdown` documentation profile, reorganizing `inst/doc/guides/`, porting generic patterns upstream to [DocumentTools](https://byandell.github.io/DocumentTools/), and simplifying `ewing` vignettes.

---

## 1. Prompts & Decisions

1. **Navbar & Guides Consolidation**:
   - Simplified `_pkgdown.yml` top-left navbar from `[intro, reference, demos, articles, news]` to `[demos, guides, news]`, moving **Get started**, **Reference**, and **Predator-Prey Datasets** into the **Guides** dropdown alongside **Developer Guide**, **Technical Guide**, and **All Guides**.
   - **Option A (`articles/` vs. `guides/`)**: Because `pkgdown` (v2.2.1) hardcodes `docs/articles/` across its builder, search index, and sitemap, kept `docs/articles/` natively, renamed the navbar component key to `guides:`, and added a lightweight `docs/guides/index.html` meta-refresh redirect to `../articles/index.html` in `.github/workflows/pkgdown.yaml`.
2. **Disposition of `inst/doc/guides/`**:
   - Promoted `datasets.md` → `vignettes/datasets.Rmd` (under *User Documentation*).
   - Merged `demo_guide.md`, `github_actions.md`, and redundant `install.md` → `vignettes/devel_guide/publish.Rmd`.
   - Moved historical prompt/cleanup logs (`devel_guide.md`, `tech_guide.md`, `hexmap_cleanup.md`) → `inst/doc/chats/`.
   - Removed the emptied `inst/doc/guides/` folder and added `^vignettes/tech_guide$` to `.Rbuildignore`.
3. **Upstream Generic Sharing (`DocumentTools`)**:
   - Ported generic `pkgdown` navbar + `docs/guides/` redirect, `shinylive_helpers.R` WebR conventions, and `knitr` verbatim chunk gotcha to [DocumentTools: pkgdown](https://byandell.github.io/DocumentTools/github/pages/pkgdown/) and [DocumentTools: GitHub Actions](https://byandell.github.io/DocumentTools/github/pages/actions/) (also fixing the stale `inst/doc/demo_guide.md` link).
   - Created [DocumentTools: Shiny Engineering Patterns](https://byandell.github.io/DocumentTools/shiny/patterns/) (`bindCache` + action buttons, `DT::dataTableOutput` inside `renderUI`, `on.exit(dev.off())`, tab-aware `conditionalPanel`, `ion.rangeSlider` 0-based index offset, web-safe plot clicks) and linked `ewing` in `shiny/README.md`.
   - Added dependency decoupling & dual-path `inst/extdata` resolver guidance to [DocumentTools: R Packages](https://byandell.github.io/DocumentTools/R/organize/package/#decoupling-heavy-dependencies--offline-extdata-resolvers).
4. **Simplifying `ewing` Vignettes**:
   - Trimmed generic boilerplate, raw AI chat transcripts, and stale `webr::install()` / `leafletApp` sections from `vignettes/devel_guide/{publish,utilities,index}.Rmd` and `vignettes/tech_guide/{ui,gis}.Rmd`, linking out to canonical `DocumentTools` and [DocumentSkills](https://github.com/byandell/DocumentSkills) pages.

---

## 2. Organization Convention for `inst/doc/chats/`

- Keep **living user, developer, and technical documentation** in `vignettes/` (published via `pkgdown`).
- Keep **one concise topic log per major refactor or design session** in `inst/doc/chats/` (`<topic>.md`) capturing prompts, architectural trade-offs, and historical context without bloating the published site.
- Index all `inst/doc/chats/` logs from [inst/doc/README.md](../README.md) rather than adding nested subdirectory `README.md` stubs.
