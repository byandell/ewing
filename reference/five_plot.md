# Five-Parameter Waiting-Time Spline Sensitivity Plots

Evaluates and plots how the five waiting-time curve parameters
(\`dispersion\`, \`location\`, \`intensity\`, \`truncation\`,
\`rejection\`) shift expected event times relative to a baseline spline
curve.

## Usage

``` r
five_show(
  fit = spline_meanvalue(),
  goal = 0.9,
  tol = 1e-05,
  legend.flag = 1,
  cex = 0.5,
  ylim = ylims,
  prefix = ""
)

five_plot(
  gencurve = spline_meanvalue(),
  fit = gencurve$fit,
  pick,
  vals,
  ylim = ylims
)
```

## Arguments

- fit:

  Baseline spline mean-value object from `spline_meanvalue()`.

- goal:

  Target relative mean time (e.g. `0.9` for 10 percent reduction).

- tol:

  Numerical convergence tolerance.

- legend.flag:

  Legend placement flag (\`0\` or \`1\`).

- cex:

  Legend character expansion.

- ylim:

  Vertical axis limits.

- prefix:

  Optional plot title prefix.

- gencurve:

  Generated spline curve object.

- pick:

  Parameter name to vary (\`"dispersion"\`, \`"location"\`,
  \`"intensity"\`, \`"truncation"\`, or \`"rejection"\`).

- vals:

  Numeric vector of parameter values to plot.

## Value

Invisibly returns a list of reference and shifted spline curves.
