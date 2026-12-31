# Plot Current Spatial Distribution of Individuals

Renders the current spatial positions and life stages of living
individuals for a given species using \`ggplot2\`.

## Usage

``` r
ggplot_current(
  x,
  species,
  col = as.character(future$color[stage]),
  headstuff = c(0, "start"),
  units = get_org_feature(x, species, "units"),
  right = species,
  adj = c(0, 0.5, 1),
  position = paste("pos", letters[1:3], sep = "."),
  pch = as.character(future$pch[stage]),
  cex = 0.5,
  stage = organism["stage", ],
  xlab = "horizontal",
  ylab = "vertical",
  future = get_org_future(x, species, c("color", "pch")),
  facet = TRUE,
  ...
)
```

## Arguments

- x:

  An \`ewing\` simulation object.

- species:

  Character name of species to plot.

- col:

  Color vector mapped to organism stages.

- headstuff:

  Header metadata vector.

- units:

  Time units for the species.

- right:

  Right-hand label (default: \`species\`).

- adj:

  Text alignment adjustments.

- position:

  Character vector of tridiagonal coordinate column names.

- pch:

  Plotting character labels by stage.

- cex:

  Character expansion factor.

- stage:

  Numeric vector of current stage indices.

- xlab:

  Horizontal axis label.

- ylab:

  Vertical axis label.

- future:

  Data frame of stage colors and symbols.

- facet:

  Logical; facet by substrate if \`TRUE\`.

- ...:

  Additional plotting arguments.

## Value

A \`ggplot\` object (or \`NULL\` if no individuals exist).
