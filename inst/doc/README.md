# Ewing Package Documentation

This directory houses repository-only case studies, slide decks, and historical development chat logs for the `ewing` package. Published user, developer, and technical guides live in `vignettes/`.

## Published Guides (`vignettes/`)
- **[Get started (Tutorial Vignette)](../../vignettes/ewing.Rmd)**: End-to-end tutorial on simulation setup, execution, discretization, and envelope plotting (online at [articles/ewing.html](https://byandell-syseth.github.io/ewing/articles/ewing.html)).
- **[Predator-Prey Datasets](../../vignettes/datasets.Rmd)**: Survey of open predator-prey ecological datasets with individual-level age and spatial tracking records (online at [articles/datasets.html](https://byandell-syseth.github.io/ewing/articles/datasets.html)).
- **[Developer Guide](../../vignettes/devel_guide/index.Rmd)**: Modular Shiny dashboard architecture, submodule index, reactive workflows, and Shinylive/CI publishing guide (online at [articles/devel_guide/](https://byandell-syseth.github.io/ewing/articles/devel_guide/)).
- **[Technical Guide](../../vignettes/tech_guide/index.Rmd)**: Internal technical reference manual covering leftist-tree event queue mechanics, triangular coordinate geometry, thermal degree-day integration, and GIS watershed overlays (online at [articles/tech_guide/](https://byandell-syseth.github.io/ewing/articles/tech_guide/)).

## Case Studies & Presentations (`inst/doc/`)
- **[Isle Royale Case Study](isle_royale/isle_royale.md)**: Technical case-study guide and census CSV for the Isle Royale Wolf-Moose predator-prey model.
- **[Peterson (1977) Summary Deck](peterson/peterson-1977.qmd)**: Concise Quarto RevealJS summary of Peterson (1977), *Wolf Ecology and Prey Relationships on Isle Royale*.

## Historical Chat & Refactor Logs (`inst/chats/`)
Topic-scoped prompt and decision logs kept outside `inst/doc/` (so `devtools::check()` does not clean them) and outside the published site. *(Note: Earlier logs below preserve pre-rename `dot.case`/`camelCase` names as historical record; see [case.md](../chats/case.md) for the Dec 2026 `snake_case` standardization mapping.)*
- **[case.md](../chats/case.md)**: Tidyverse `snake_case` naming standardization plan and implementation record (Dec 2026).
- **[reorg.md](../chats/reorg.md)**: Repository reorganization plan and Phases 0–4A implementation summary (Dec 2026).
- **[review.md](../chats/review.md)**: Independent software-engineering and population-ecology audit of Phases 0–4A (Dec 2026).
- **[docs_redesign.md](../chats/docs_redesign.md)**: Navbar & Guides redesign, `inst/doc/guides/` consolidation, upstream `DocumentTools` additions, and vignette simplification (Dec 2026).
- **[devel_guide.md](../chats/devel_guide.md)**: Prompts and migration steps used to create the Developer Guide.
- **[tech_guide.md](../chats/tech_guide.md)**: Prompts and domain decisions used to create the Technical Guide.
- **[hexmap_cleanup.md](../chats/hexmap_cleanup.md)**: Cleanup record removing extracted `leaflet`/`hexmap` code while retaining offline spatial hex overlays.
