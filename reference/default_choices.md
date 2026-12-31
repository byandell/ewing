# Default Choices for Input Datasets

Discovers or returns default dataset table names from a given ecosystem
subfolder under \`extdata/\` or a custom directory path.

Scans the package \`extdata/\` directories (\`ewing\` and optional
\`ewingGIS\`) and optional extra directories for available ecosystem
folders.

## Usage

``` r
default_choices(ecosystem = "default")

default_choice(ecosystem = "default")

available_ecosystems(extra_dirs = character(0))
```

## Arguments

- ecosystem:

  Character name of ecosystem directory under \`extdata/\` (e.g.
  \`"default"\`, \`"isle_royale"\`) or an explicit folder path. Defaults
  to \`"default"\`.

- extra_dirs:

  Optional character vector of extra directory paths to scan.

## Value

Character vector of dataset table names with \`"organism.features"\` as
the first element if present.

Character vector of available ecosystem directory names.
