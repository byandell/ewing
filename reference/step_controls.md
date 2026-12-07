# Simulation Step Size Slider and Parsing Controls

Centralized utilities for discrete simulation step controls offering
logarithmic step choices (1, 2, 5, 10, 20, 50, 100, 200, 500, 1000,
2000), axis units selection modules (Steps vs Time/Days), and Age
Classes display control modules.

Modular UI input controls for substrate plots supporting species
selection, separate adjacent panels vs single overlay map modes, habitat
layer toggles, and display axis units.

Server module pairing with \`substrateControlInput\` resolving reactive
accessors.

## Usage

``` r
step_size_choices

step_size_slider(inputId, label = "Steps per click:", selected = 50)

parse_step_size(val)

axisUnitInput(id, time_label = "Time", selected = "step")

axisUnitServer(id)

ageClassControlInput(id, time_label = "Time")

ageClassControlServer(id)

substrateControlInput(
  id,
  species = c(Moose = "moose", Wolves = "wolf"),
  selected = as.character(species),
  time_label = "Days",
  show_habitat = TRUE
)

substrateControlServer(id)
```

## Arguments

- inputId:

  Shiny input ID string

- label:

  Slider label string (default: \`"Steps per click:"\`)

- selected:

  Character vector of initially selected species.

- val:

  Input value from slider to parse

- id:

  Module ID string

- time_label:

  Time unit label string for axis display (default: \`"Days"\`).

- species:

  Named vector or character vector of species choices (default:
  \`c("Moose" = "moose", "Wolves" = "wolf")\`).

- show_habitat:

  Logical; whether to include habitat features and landmarks checkboxes
  (default: \`TRUE\`).
