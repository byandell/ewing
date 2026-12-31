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

## Design & Audit Logs (`devel/logs/`)
Topic-scoped prompt, audit, and architecture decision logs are published under the **Developer → Design & Audit Logs** section of the Quarto website (`devel/logs/`):
- **[Design & Audit Logs Index](../../devel/logs/index.qmd)** (`case.qmd`, `review.qmd`, `reorg.qmd`, `docs_redesign.qmd`, `devel_guide.qmd`, `tech_guide.qmd`, `hexmap_cleanup.qmd`).
