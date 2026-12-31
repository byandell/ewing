# design mean value curves for future events in Ewing simulation models

Uses interactive spline tool to design curves.

## Usage

``` r
future_meanvalue(community, species, event = future$current[1], data)
```

## Arguments

- community:

  object with population data by species

- species:

  name of species

- event:

  name of future event

- data:

  data if available

## References

[www.stat.wisc.edu/~yandell/ewing](https://byandell-syseth.github.io/ewing/reference/www.stat.wisc.edu/~yandell/ewing)

## See also

[`init_simulation`](https://byandell-syseth.github.io/ewing/reference/init_simulation.md),
[`future_events`](https://byandell-syseth.github.io/ewing/reference/future_events.md)

## Author

Brian S. Yandell, <yandell@stat.wisc.edu>

## Examples

``` r


if (FALSE) { # \dontrun{
future_meanvalue( community, "host", "first.instar" )
} # }

```
