# Ewing Repository Guides

This directory contains repository-specific development logs, publishing guides, architecture notes, and dataset references for the **`ewing`** package. For the top-level documentation index, see [inst/doc/README.md](../README.md).

## Documentation & Publishing Guides
- **[demo_guide.md](demo_guide.md)**: Architecture, build pipeline, Jekyll 404 troubleshooting, and navbar integration for the Quarto Shinylive Demos Gallery (`demos/`).
- **[devel_guide.md](devel_guide.md)**: Prompts, design decisions, and migration steps for building the package Developer Guide (`vignettes/devel_guide/`).
- **[tech_guide.md](tech_guide.md)**: Prompts, mathematical specifications, and domain structure for the package Technical Guide (`vignettes/tech_guide/`).
- **[github_actions.md](github_actions.md)**: GitHub Actions CI/CD workflow setup for `pkgdown` documentation and serverless Shinylive deployment to GitHub Pages.

## Architecture & Datasets
- **[datasets.md](datasets.md)**: Survey of open predator-prey ecological datasets with individual-level age and spatial tracking records (Yellowstone, Isle Royale, Serengeti, Kluane, Movebank).
- **[hexmap_cleanup.md](hexmap_cleanup.md)**: Cleanup record removing extracted `leaflet`/`hexmap` code while retaining offline spatial hex overlays.
- **[install.md](install.md)**: Summary of the targeted `demos/shinylive_helpers.R` standalone WebAssembly app architecture.
