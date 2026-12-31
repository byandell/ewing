# Envelope for Ewing simulations

Wrapper to set up class and attributes of \`ewing_envelope\` object.

## Usage

``` r
ewing_discrete(nsim, verbose = FALSE, ...)

ewing_discrete1(
  siminit = init_simulation(interact = FALSE, messages = FALSE, ...),
  increment = 0.5,
  ...
)

# S3 method for class 'ewing_discrete'
summary(object, ...)

make_ewing_discrete(object)
```

## Arguments

- nsim:

  number of simulations to run

- verbose:

  show \`.\` for each simulation if \`TRUE\`

- ...:

  additional parameters

- siminit:

  initialize simulation

- increment:

  increment for discrete simulation time

- object:

  list of objects from \`ewing_discrete\`
