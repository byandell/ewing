# Read Simulation Count Matrices by Species

Extracts species-level step, time, age-class, and substrate count
matrices from an \`ewing\` simulation object or its associated output
file.

## Usage

``` r
read_count(community, species = unique(counts$species))
```

## Arguments

- community:

  An \`ewing\` simulation object.

- species:

  Character vector of species names to extract.

## Value

Named list of numeric matrices (one per species).
