# Ecological Extinction & Phase-Plane Diagnostics

Computes biological calibration and uncertainty diagnostics for
individual \`ewing\` simulations and \`ewing_discrete\` multi-run
ensembles:

## Usage

``` r
ewing_extinction(sims)

ggplot_phase_plane(sim, species = NULL)
```

## Arguments

- sims:

  An \`ewing_discrete\` ensemble, a single \`ewing\` simulation object,
  or a list of \`ewing\` objects.

- sim:

  An \`ewing\` simulation object or \`ewing_discrete\` ensemble.

- species:

  Optional length-2 character vector of species names to plot on the x-
  and y-axes. Defaults to the first two species present.

## Value

\- \`ewing_extinction()\`: A \[tibble::tibble()\] with columns
\`species\`, \`n_runs\`, \`n_extinct\`, \`extinction_prob\`,
\`median_tte\`, and \`mean_tte\`. - \`ggplot_phase_plane()\`: A
\`ggplot2\` object.

## Details

\- \`ewing_extinction()\`: Calculates per-species extinction probability
and median/mean time-to-extinction across replicate simulations. -
\`ggplot_phase_plane()\`: Plots two-species phase-plane trajectories
(e.g., host vs. parasite abundance over time) with start and end
markers.
