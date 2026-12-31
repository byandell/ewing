# ggplot of Ewing simulation model age classes

GGPlot of various aspects of simulation.

## Usage

``` r
ggplot_ewing(object, step = 0, ageclass = TRUE, substrate = !ageclass, ...)

# S3 method for class 'ewing'
autoplot(object, ...)

# S3 method for class 'ewing'
plot(x, ...)
```

## Arguments

- object:

  object of class `ewing` or `ewing_snapshot`

- step:

  simulation step index for snapshot extraction

- ageclass:

  logical; plot age-class distribution if `TRUE`

- substrate:

  logical; plot substrate distribution if `TRUE`

- ...:

  other plot parameters

- x:

  object of class `ewing` with population data by species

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
ggplot_ewing( community )
} # }

```
