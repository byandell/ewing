# Ravel count from Ewing simulation models

Ravel counts to produce one comprehensive data frame across species

## Usage

``` r
ewing_ageclass(
  community,
  substrate = TRUE,
  total = TRUE,
  normalize = TRUE,
  ...
)

ggplot_ewing_ageclass(
  object,
  main = NULL,
  title = NULL,
  x_var = c("step", "time"),
  time_unit = NULL,
  ...
)

# S3 method for class 'ewing_ageclass'
autoplot(object, x_var = c("step", "time"), ...)
```

## Arguments

- community:

  object of class `ewing` with population data by species

- substrate:

  include substrate if `TRUE`

- total:

  add total column if `TRUE`

- normalize:

  normalize counts to 1 if `TRUE`

- ...:

  extra parameters not used

- object:

  object of class `ewing_ageclass`

- main:

  plot main title

- title:

  plot title

- x_var:

  Character string (\`"step"\` or \`"time"\`) selecting the horizontal
  axis.

- time_unit:

  Character label for time units on the horizontal axis.

## References

[www.stat.wisc.edu/~yandell/ewing](https://byandell-syseth.github.io/ewing/reference/www.stat.wisc.edu/~yandell/ewing)

## See also

[`init_simulation`](https://byandell-syseth.github.io/ewing/reference/init_simulation.md),
[`future_events`](https://byandell-syseth.github.io/ewing/reference/future_events.md),
[`summary.ewing`](https://byandell-syseth.github.io/ewing/reference/summary.ewing.md)

## Author

Brian S. Yandell, <yandell@stat.wisc.edu>

## Examples

``` r


if (FALSE) { # \dontrun{
ewing_ageclass( community )
} # }

```
