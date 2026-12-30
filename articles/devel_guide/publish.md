# Publishing, CI/CD & Shinylive Demos

This guide documents **ewing**-specific paths, URLs, and build commands
for `pkgdown` documentation and serverless Quarto **Shinylive**
WebAssembly demos.

For the underlying generic patterns—including WebR conventions (roxygen
stripping, offline [`dput()`](https://rdrr.io/r/base/dput.html)
embedding, CSS pixel plot heights, un-naming numeric inputs, CSS font
links), `.nojekyll`, and GitHub Actions YAML—see:

- [DocumentTools: Use `pkgdown` to Auto-Build GitHub
  Website](https://byandell.github.io/DocumentTools/github/pages/pkgdown/)
- [DocumentTools: Deploy with GitHub
  Actions](https://byandell.github.io/DocumentTools/github/pages/actions/)
- [DocumentSkills:
  `shiny-gallery`](https://github.com/byandell/DocumentSkills/blob/main/skills/shiny-gallery/SKILL.md)

------------------------------------------------------------------------

## 1. Site Layout & Published URLs

    ewing/
    ├── _pkgdown.yml                # Navbar (Demos | Guides) & article groups
    ├── .github/workflows/
    │   └── pkgdown.yaml            # Automated pkgdown + Quarto Shinylive deploy
    ├── demos/                      # Quarto Shinylive project (output-dir: ../docs/demos)
    │   ├── _quarto.yml             # Gallery navbar linking Home -> ../index.html
    │   ├── shinylive_helpers.R     # Pure-R bundler (render_standalone_app)
    │   ├── index.qmd               # Demos gallery landing page
    │   ├── sysetholApp.qmd         # Systems Ethology platform
    │   ├── IsleRoyaleApp.qmd       # Isle Royale Wolf-Moose platform
    │   └── *App.qmd                # Interactive tools (fivePlot, fiveShow, temp, triangle, hexmove)
    └── docs/                       # Compiled static site (gitignored; deployed to gh-pages)
        ├── .nojekyll               # Disables GitHub Pages Jekyll processing
        ├── articles/               # Compiled Guides (ewing, datasets, devel_guide, tech_guide)
        ├── guides/index.html       # Meta-refresh redirect to ../articles/index.html
        └── demos/                  # Compiled Quarto Shinylive gallery

| Section | Published URL |
|:---|:---|
| **Main Site** | `https://byandell-syseth.github.io/ewing/` |
| **Guides Index** | `https://byandell-syseth.github.io/ewing/articles/` (also `/guides/`) |
| **Reference** | `https://byandell-syseth.github.io/ewing/reference/` |
| **Demos Gallery** | `https://byandell-syseth.github.io/ewing/demos/index.html` |

------------------------------------------------------------------------

## 2. `ewing` WebAssembly Bundling (`demos/shinylive_helpers.R`)

Because `ewing` depends on `sf` and `readxl`, each `demos/*.qmd` page
uses `render_standalone_app()` from `demos/shinylive_helpers.R` inside
an `{r, echo=FALSE, results='asis'}` chunk instead of `webr::install()`:

``` r

source("shinylive_helpers.R")
render_standalone_app("sysetholApp", height = 880)
```

This bundles only the pure-R source files and
[`dput()`](https://rdrr.io/r/base/dput.html)-serialized tables from
`data/` and `inst/extdata/` required by each demo, using pre-installed
webR packages (`shiny`, `bslib`, `ggplot2`, `splines`, `stats`,
`graphics`).

------------------------------------------------------------------------

## 3. Local Build & Preview

``` bash
Rscript -e "pkgdown::build_site_github_pages(new_process = FALSE, install = FALSE)"
mkdir -p docs/demos && (cd demos && quarto render)
mkdir -p docs/guides
printf '<!doctype html><meta http-equiv="refresh" content="0; url=../articles/index.html"><title>Guides</title>\n' > docs/guides/index.html
touch docs/.nojekyll
python3 -m http.server 8000 --directory docs
```
