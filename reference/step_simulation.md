# Advance an Ewing Simulation with Optional Event Tracing

Advances an \`ewing\` simulation by \`n\` event steps using
\[future_events()\]. When \`trace = TRUE\`, records a structured
per-step event trace directly inside the event loop in
\`community\$trace\` (with zero per-step setup overhead, ideal for
Microscope UI inspection and cross-language parity verification).

## Usage

``` r
step_simulation(
  community,
  n = 1L,
  trace = TRUE,
  species = NULL,
  messages = FALSE,
  ...
)
```

## Arguments

- community:

  An \`ewing\` simulation object from \[init_simulation()\] or
  \[future_events()\].

- n:

  Integer number of event steps to advance (default: \`1L\`).

- trace:

  Logical; if \`TRUE\` (default), records a structured event trace table
  in \`community\$trace\` for each executed step.

- species:

  Optional character vector of species names to simulate.

- messages:

  Logical; whether to print console refresh messages (default:
  \`FALSE\`).

- ...:

  Additional arguments passed to \[future_events()\].

## Value

Updated \`ewing\` simulation object. When \`trace = TRUE\`, includes a
\`trace\` \[tibble::tibble()\] with columns \`step\`, \`species\`,
\`id\`, \`time\`, \`species_time\`, \`stage\`, \`event_type\`,
\`substrate\`, and \`alive\`.
