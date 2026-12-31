# Helper to dynamically discover available dataset tables from an input folder or simulation instance

Helper to dynamically discover available dataset tables from an input
folder or simulation instance

## Usage

``` r
discover_dataset_tables(datafile = "", sim = NULL, ecosystem = "default")
```

## Arguments

- datafile:

  Character path to folder or Excel file containing input tables

- sim:

  Simulation instance (\`ewing\` object)

- ecosystem:

  Target ecosystem name (e.g. \`"default"\`, \`"isle_royale"\`) or
  directory path. Defaults to \`"default"\`.
