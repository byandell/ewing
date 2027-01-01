# Get Started with ewing

`ewing` implements Bland Ewing’s **Quantitative Population Ethology
(QPE)**—an individual-based, event-driven competing-risks simulation
framework where realized individual events drive future times on a
leftist-tree priority queue.

For full conceptual guides, cross-package tutorials, and the
developer/parity guide, visit the Systems Ethology Software Portal at
<https://byandell-syseth.github.io/syseth_code/>. For interactive
browser demos (Shinylive), see
<https://byandell-syseth.github.io/ewingApp/demos/>.

## Quickstart

``` r

library(ewing)

set.seed(42)
sim0 <- init_simulation(count = c(200, 100), messages = FALSE)

# Inspect upcoming scheduled events (common calendar time)
peek_event_queue(sim0, k = 5)

# Step through individual events with a structured trace
sim5 <- step_simulation(sim0, n = 5, trace = TRUE)
sim5$trace

# Run a longer simulation horizon and visualize
simres <- future_events(sim0, nstep = 1000, plotit = FALSE, messages = FALSE)
ggplot_ewing(simres)
ggplot_current(simres, "host")
```

## Interactive Platforms

Interactive Shiny applications live in the companion `ewingApp` package:

``` r

library(ewingApp)

sysethol_app()    # Host-parasite Systems Ethology platform
isle_royale_app() # Isle Royale spatial wolf-moose platform
```

## Reference

B. Ewing, B. S. Yandell, J. F. Barbieri, and R. F. Luck (2002),
*“Event-driven competing risks,”* Ecological Modelling 158: 35–50.
<https://doi.org/10.1016/S0304-3800(02)00218-1>
