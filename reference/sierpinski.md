# Plot Sierpinski Gasket on Tridiagonal Coordinates

Renders iterative Sierpinski gaskets using \`ewing\`'s
tridiagonal-to-Cartesian coordinate transformation.

## Usage

``` r
sierpinski(stage = 5, reset = TRUE)
```

## Arguments

- stage:

  Integer number of fractal subdivision stages (default: \`5\`).

- reset:

  Logical; restore graphics parameters on exit (default: \`TRUE\`).

## Value

Invisibly returns the final transformed coordinate list.
