# Publishing, CI/CD & Shinylive Demos

This guide documents how the **ewing** website, `pkgdown` documentation,
and serverless Quarto **Shinylive** WebAssembly demos are structured,
built locally, and deployed to GitHub Pages.

For universal deployment patterns across repositories, see [Document
Tools: Deploy with GitHub
Actions](https://byandell.github.io/DocumentTools/github/actions.html)
and [Document Tools: Use `pkgdown` to Auto-Build GitHub
Website](https://byandell.github.io/DocumentTools/github/pkgdown.html).

------------------------------------------------------------------------

## 1. Site Architecture & Published URLs

    ewing/
    ├── _pkgdown.yml                # Main pkgdown navbar, Guides menu & article groups
    ├── .github/workflows/
    │   └── pkgdown.yaml            # Automated build & gh-pages deployment
    ├── demos/                      # Quarto Shinylive source project
    │   ├── _quarto.yml             # Website config (output-dir: ../docs/demos)
    │   ├── shinylive_helpers.R     # Standalone WASM bundler (render_standalone_app)
    │   ├── index.qmd               # Demos gallery landing page
    │   ├── sysetholApp.qmd         # Systems Ethology platform
    │   ├── IsleRoyaleApp.qmd       # Isle Royale Wolf-Moose platform
    │   └── *App.qmd                # Interactive tool demos (fivePlot, fiveShow, temp, triangle, hexmove)
    └── docs/                       # Compiled static site (gitignored; deployed to gh-pages)
        ├── .nojekyll               # Disables GitHub Pages Jekyll processing
        ├── index.html              # pkgdown homepage
        ├── articles/               # Compiled Guides (ewing, datasets, devel_guide, tech_guide)
        ├── guides/index.html       # Redirect to ../articles/index.html
        └── demos/                  # Compiled Quarto Shinylive gallery

| Section | Published URL |
|:---|:---|
| **Main Site** | `https://byandell.github.io/ewing/` |
| **Guides Index** | `https://byandell.github.io/ewing/articles/` (also `/guides/`) |
| **Reference** | `https://byandell.github.io/ewing/reference/` |
| **Demos Gallery** | `https://byandell.github.io/ewing/demos/index.html` |

------------------------------------------------------------------------

## 2. Shinylive WebAssembly Pattern (`demos/shinylive_helpers.R`)

Instead of calling `webr::install()` to download heavy compiled
dependencies (`sf`, `readxl`, etc.) in the browser, each `demos/*.qmd`
page uses `render_standalone_app()` from `demos/shinylive_helpers.R`
inside an `{r, echo=FALSE, results='asis'}` chunk:

``` r

source("shinylive_helpers.R")
render_standalone_app("sysetholApp", height = 880)
```

### Key WebAssembly Conventions

1.  **Pure-R Bundling**: Bundle only the R source files needed by each
    app and rely on pre-installed webR packages (`shiny`, `bslib`,
    `ggplot2`, `splines`, `stats`, `graphics`) for fast startup.

2.  **Roxygen Stripping**: Always strip `#'` docstrings with safe
    logical negation before emitting `{shinylive-r}` blocks to avoid
    Pandoc JSON serialization errors:

    ``` r

    lines <- lines[!grepl("^\\s*#'", lines)]
    ```

3.  **Auto-Embedded Data Tables**: Serialize default configuration
    tables (`data/*.txt` and `inst/extdata/`) via
    [`dput()`](https://rdrr.io/r/base/dput.html) directly into
    `.GlobalEnv` so simulations run 100% offline.

4.  **WebR Font & UI Compatibility**:

    - Load Google Fonts via CSS `<link>` tags in `shiny::tags$head()`
      rather than
      [`bslib::font_google()`](https://rstudio.github.io/sass/reference/font_face.html)
      (which requires native `libcurl`).
    - Specify plot heights in pixels (`"400px"`), not inches (`"4in"`).
    - Un-name numeric vectors (`as.numeric(x)[1]`) before passing values
      to `updateNumericInput()` to avoid `[object Object]` JSON
      serialization.

5.  **Dynamic Path Resolution**: Resolve `R/` and `data/` relative to
    either the repository root or `demos/` so rendering works from
    either working directory.

------------------------------------------------------------------------

## 3. Navigation & CI/CD Pipeline

- **Main Navbar (`_pkgdown.yml`)**: Top-left bar shows **Demos** and
  **Guides** (grouping *Get started*, *Reference*, *Predator-Prey
  Datasets*, *Developer Guide*, and *Technical Guide*).
- **Demos Navbar (`demos/_quarto.yml`)**: **Home** links back to
  `https://byandell.github.io/ewing/index.html`.
- **GitHub Actions (`.github/workflows/pkgdown.yaml`)**: On push to
  `main`/`master`, builds `pkgdown`, renders `demos/` with
  `quarto-ext/shinylive`, writes `docs/guides/index.html` redirect and
  `docs/.nojekyll` (preventing Jekyll 404s on `_` assets), and deploys
  `docs/` to `gh-pages`.

------------------------------------------------------------------------

## 4. Local Build & Preview

``` bash
Rscript -e "pkgdown::build_site_github_pages(new_process = FALSE, install = FALSE)"
mkdir -p docs/demos && (cd demos && quarto render)
mkdir -p docs/guides
printf '<meta http-equiv="refresh" content="0; url=../articles/index.html">\n' > docs/guides/index.html
touch docs/.nojekyll
python3 -m http.server 8000 --directory docs
```
