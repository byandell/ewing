# Reorganize Ewing Materials

## Prompts

Critique ewing package:
My initial reaction is that the vignettes are too verbose, the demos should be grouped by theme rather than a simple list; and the pkgdown UI needs a refresh. I would like input on how best to organize these components to provide a clear picture of the package contents and functionality.

## Broader context

- a colleague is examining this code in a new Grok-translated python version
- intent to reorganize this repo into multiple packages
- python version will use modularization approach consistent with python conventions
- current pkgdown site will be migrated to a new structure, using Quarto websites, with better separation of materials and pages

## Key elements

- vignettes, demos & Pages UI/UX/design
- modularization of R code both simulation and shiny app
- UI/UX for simulation to reveal process of simulation on small scale (step-by-step) and larger scale (over 1000s of steps)
- description of software operations and motivation
- others?

## Repository Migration (`byandell/ewing` → `byandell-syseth/ewing`)

Transferred `ewing` to the `byandell-syseth` organization following [DocumentTools: Move a Repo](https://byandell.github.io/DocumentTools/github/move/) and [DocumentSkills: `move-github-repo`](https://github.com/byandell/DocumentSkills/tree/main/skills/move-github-repo):

- **Package & site identity updated**: `DESCRIPTION` (`URL`, `BugReports`), `_pkgdown.yml`, `demos/_quarto.yml`, `README.md`, `AGENTS.md`, Shiny app footers (`R/ewingApp.R`, `R/multApp.R`, `R/origEwingApp.R`), install scripts (`inst/shinyApp/`), and vignettes (`vignettes/devel_guide/`, `vignettes/tech_guide/`, `inst/doc/README.md`). Verified zero unintended stale references via the scoped `grep` gate; `.github/workflows/pkgdown.yaml` required no edits.
- **GitHub Pages redirect (Option B)**: Added `ewing/index.html` and a path-guarded `/ewing` rule in `404.md` on [`byandell/byandell.github.io` PR #1](https://github.com/byandell/byandell.github.io/pull/1) so `https://byandell.github.io/ewing/*` forwards to `https://byandell-syseth.github.io/ewing/*` while preserving GitHub's native code/git redirect on `github.com/byandell/ewing` (no stub repo created).
- **Org OAuth / SSH**: For IDE HTTPS pushes to `byandell-syseth`, grant the OAuth app in Personal **Settings → Applications → Authorized OAuth Apps** (or Org **OAuth application policy**), or use SSH (`git@github.com:byandell-syseth/ewing.git`). See [DocumentTools: Organization Authorization (OAuth)](https://byandell.github.io/DocumentTools/github/org.html#organization-authorization-oauth).
