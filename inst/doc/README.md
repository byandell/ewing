# Ewing Package Documentation

This directory houses foundational user-facing documentation, dataset schemas, developer notes, and technical reference guides for the `ewing` package.

## Ewing Repository Guides (`inst/doc/guides/`)
- **[github_actions.md](guides/github_actions.md)**: CI/CD GitHub Actions workflow setup, automated pkgdown site builds, and Shinylive WebAssembly deployment pipelines.
- **[demo_guide.md](guides/demo_guide.md)**: Meta-documentation detailing the architecture, build pipeline, Jekyll 404 troubleshooting, and navbar navigation for the Shinylive Demos Gallery.
- **[devel_guide.md](guides/devel_guide.md)**: Meta-documentation detailing the creation and migration of the package Developer Guide.
- **[tech_guide.md](guides/tech_guide.md)**: Meta-documentation detailing prompts, architectural decisions, and results for creating the Technical Guide.
- **[hexmap_cleanup.md](guides/hexmap_cleanup.md)**: Cleanup record removing extracted `leaflet`/`hexmap` code while retaining offline spatial hex overlays.
- **[install.md](guides/install.md)**: Summary of the targeted `demos/shinylive_helpers.R` standalone WebAssembly app architecture.

## Generic Guides & Templates (`inst/generic/`)
- **[agents.md](../generic/agents.md)**: AI agent command governance, execution policies, and relationship between project `AGENTS.md` and global `~/.gemini/config/`.
- **[global_agents_template.md](../generic/global_agents_template.md)**: Universal global `AGENTS.md` template spanning R, Python, Quarto documentation, and technical writing.
- **[pdf_slides.md](../generic/pdf_slides.md)**: Generic workflow for summarizing a source PDF into a Quarto RevealJS slide deck with cropped figures and PDF export.
- **[datasets.md](../generic/datasets.md)**: Survey of open predator-prey ecological datasets with individual-level age and spatial tracking records.

## Package Vignettes & Case Studies
- **[Isle Royale Case Study](isle_royale/isle_royale.md)**: Technical case-study guide for the Isle Royale Wolf-Moose predator-prey model.
- **[Peterson (1977) Summary Deck](peterson/peterson-1977.qmd)**: Concise Quarto RevealJS summary of Peterson (1977), *Wolf Ecology and Prey Relationships on Isle Royale*.
- **[Developer Guide](../../vignettes/devel_guide/index.Rmd)**: Modular Shiny dashboard architecture, submodule index, and reactive workflows (rendered online at [articles/devel_guide/](https://byandell.github.io/ewing/articles/devel_guide/)).
- **[Technical Guide](../../vignettes/tech_guide/index.Rmd)**: Internal technical reference manual covering leftist-tree event queue mechanics, triangular coordinate geometry, thermal degree-day integration, and GIS watershed overlays (rendered online at [articles/tech_guide/](https://byandell.github.io/ewing/articles/tech_guide/)).
- **[Tutorial Vignette](../../vignettes/ewing.Rmd)**: End-to-end tutorial on simulation setup, execution, discretization, and envelope plotting.
