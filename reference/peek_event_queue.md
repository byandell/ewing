# Inspect Upcoming Events in the Simulation Event Queue

Non-destructively peeks at the next \`k\` scheduled events across one or
more species in an \`ewing\` community's leftist-tree event queues,
normalizing species-specific physiological clocks (e.g., degree-days vs.
hours) onto the common calendar timeline via \`getTime()\` so ordering
matches \[future_events()\].

## Usage

``` r
peek_event_queue(community, k = 5L, species = NULL)
```

## Arguments

- community:

  An \`ewing\` simulation object from \[init_simulation()\] or
  \[future_events()\].

- k:

  Maximum number of upcoming events to return (default: \`5L\`).

- species:

  Optional character vector of species names to inspect. Defaults to all
  species in \`community\`.

## Value

A \[tibble::tibble()\] ordered by common calendar \`time\` with columns
\`species\`, \`id\`, \`time\`, \`species_time\`, \`stage\`,
\`event_type\`, and \`substrate\`.
