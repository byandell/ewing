# Package index

## Simulation Engine & Event Queue

Core event-driven competing-risks engine, leftist-tree queue inspection,
and dataset discovery.

- [`init_simulation()`](https://byandell-syseth.github.io/ewing/reference/init_simulation.md)
  : Initialize simulation run
- [`init_population()`](https://byandell-syseth.github.io/ewing/reference/init_population.md)
  : Initialize Organism Population
- [`future_events()`](https://byandell-syseth.github.io/ewing/reference/future_events.md)
  : realize future events in quantitative population ethology simulation
- [`step_simulation()`](https://byandell-syseth.github.io/ewing/reference/step_simulation.md)
  : Advance an Ewing Simulation with Optional Event Tracing
- [`peek_event_queue()`](https://byandell-syseth.github.io/ewing/reference/peek_event_queue.md)
  : Inspect Upcoming Events in the Simulation Event Queue
- [`event_future()`](https://byandell-syseth.github.io/ewing/reference/event_future.md)
  : process immediate, pending and future events in quantitative
  population ethology simulation
- [`future_meanvalue()`](https://byandell-syseth.github.io/ewing/reference/future_meanvalue.md)
  : design mean value curves for future events in Ewing simulation
  models
- [`read_count()`](https://byandell-syseth.github.io/ewing/reference/read_count.md)
  : Read Simulation Count Matrices by Species
- [`default_choices()`](https://byandell-syseth.github.io/ewing/reference/default_choices.md)
  [`default_choice()`](https://byandell-syseth.github.io/ewing/reference/default_choices.md)
  [`available_ecosystems()`](https://byandell-syseth.github.io/ewing/reference/default_choices.md)
  : Default Choices for Input Datasets
- [`discover_dataset_tables()`](https://byandell-syseth.github.io/ewing/reference/discover_dataset_tables.md)
  : Helper to dynamically discover available dataset tables from an
  input folder or simulation instance
- [`get_site_cache_file()`](https://byandell-syseth.github.io/ewing/reference/get_site_cache_file.md)
  : Resolve Cached Site Datasets

## Spatial Geometry & Substrates

Triangular/hexagonal substrates, coordinate algebra, and topology
builders.

- [`tricoord()`](https://byandell-syseth.github.io/ewing/reference/tricoord.md)
  [`` `+`( ``*`<tricoord>`*`)`](https://byandell-syseth.github.io/ewing/reference/tricoord.md)
  [`` `-`( ``*`<tricoord>`*`)`](https://byandell-syseth.github.io/ewing/reference/tricoord.md)
  : Tridiagonal (Isometric) Coordinate System
- [`sierpinski()`](https://byandell-syseth.github.io/ewing/reference/sierpinski.md)
  : Plot Sierpinski Gasket on Tridiagonal Coordinates
- [`substrate_topology()`](https://byandell-syseth.github.io/ewing/reference/substrate_topology.md)
  : Define Tridiagonal Substrate Topology
- [`create_substrate()`](https://byandell-syseth.github.io/ewing/reference/create_substrate.md)
  : Create Substrate Geometric Object
- [`autoplot(`*`<substrate>`*`)`](https://byandell-syseth.github.io/ewing/reference/autoplot.substrate.md)
  : Plot Visual Substrate Network Layouts
- [`get_substrate_grid()`](https://byandell-syseth.github.io/ewing/reference/get_substrate_grid.md)
  : Generate a Substrate Abstract Grid
- [`ewing_substrate()`](https://byandell-syseth.github.io/ewing/reference/ewing_substrate.md)
  [`ggplot_ewing_substrate()`](https://byandell-syseth.github.io/ewing/reference/ewing_substrate.md)
  [`autoplot(`*`<ewing_substrate>`*`)`](https://byandell-syseth.github.io/ewing/reference/ewing_substrate.md)
  : Ewing Substrate by Species
- [`create_hex_overlay()`](https://byandell-syseth.github.io/ewing/reference/create_hex_overlay.md)
  : Create Hexagonal Grid Overlay Dataframe

## Thermal Regimes & Datasets

Degree-day thermal splines and bundled organism/substrate configuration
tables.

- [`init_temp()`](https://byandell-syseth.github.io/ewing/reference/init_temp.md)
  : Initialize Temperature Regime for Simulation
- [`temp_design()`](https://byandell-syseth.github.io/ewing/reference/temp_design.md)
  [`temp_plot()`](https://byandell-syseth.github.io/ewing/reference/temp_design.md)
  : graphical adjustment of daily high and low temperature
- [`five_show()`](https://byandell-syseth.github.io/ewing/reference/five_plot.md)
  [`five_plot()`](https://byandell-syseth.github.io/ewing/reference/five_plot.md)
  : Five-Parameter Waiting-Time Spline Sensitivity Plots
- [`TemperatureBase`](https://byandell-syseth.github.io/ewing/reference/TemperatureBase.md)
  [`TemperaturePar`](https://byandell-syseth.github.io/ewing/reference/TemperatureBase.md)
  : temperature data tables for simulation
- [`organism.features`](https://byandell-syseth.github.io/ewing/reference/organism.features.md)
  : organism features master table
- [`future.host`](https://byandell-syseth.github.io/ewing/reference/future.host.md)
  [`future.parasite`](https://byandell-syseth.github.io/ewing/reference/future.host.md)
  : future events table for species simulation
- [`host.parasite`](https://byandell-syseth.github.io/ewing/reference/host.parasite.md)
  [`host.comperiella`](https://byandell-syseth.github.io/ewing/reference/host.parasite.md)
  [`host.encarsia`](https://byandell-syseth.github.io/ewing/reference/host.parasite.md)
  : host-parasite interaction table for simulation
- [`substrate.host`](https://byandell-syseth.github.io/ewing/reference/substrate.host.md)
  [`substrate.parasite`](https://byandell-syseth.github.io/ewing/reference/substrate.host.md)
  [`substrate.substrate`](https://byandell-syseth.github.io/ewing/reference/substrate.host.md)
  : substrate data for host-parasite movement
- [`redscale`](https://byandell-syseth.github.io/ewing/reference/redscale.md)
  : Red Scale simulation initiation
- [`simdata`](https://byandell-syseth.github.io/ewing/reference/simdata.md)
  : Simulated Data with Multiple Runs

## Analysis, Diagnostics & Static Plots

Discrete summaries, age-class tallies, global rank envelopes, extinction
diagnostics, and ggplot2 visualizers.

- [`ewing_discrete()`](https://byandell-syseth.github.io/ewing/reference/ewing_discrete.md)
  [`ewing_discrete1()`](https://byandell-syseth.github.io/ewing/reference/ewing_discrete.md)
  [`summary(`*`<ewing_discrete>`*`)`](https://byandell-syseth.github.io/ewing/reference/ewing_discrete.md)
  [`make_ewing_discrete()`](https://byandell-syseth.github.io/ewing/reference/ewing_discrete.md)
  : Envelope for Ewing simulations
- [`ewing_ageclass()`](https://byandell-syseth.github.io/ewing/reference/ewing_ageclass.md)
  [`ggplot_ewing_ageclass()`](https://byandell-syseth.github.io/ewing/reference/ewing_ageclass.md)
  [`autoplot(`*`<ewing_ageclass>`*`)`](https://byandell-syseth.github.io/ewing/reference/ewing_ageclass.md)
  : Ravel count from Ewing simulation models
- [`ewing_envelope()`](https://byandell-syseth.github.io/ewing/reference/ewing_envelope.md)
  [`ewing_envelopes()`](https://byandell-syseth.github.io/ewing/reference/ewing_envelope.md)
  [`summary(`*`<ewing_envelopes>`*`)`](https://byandell-syseth.github.io/ewing/reference/ewing_envelope.md)
  [`print(`*`<ewing_envelopes>`*`)`](https://byandell-syseth.github.io/ewing/reference/ewing_envelope.md)
  : Create Envelope of Ewing Simulations
- [`ewing_snapshot()`](https://byandell-syseth.github.io/ewing/reference/ewing_snapshot.md)
  : Title
- [`ewing_extinction()`](https://byandell-syseth.github.io/ewing/reference/diagnostics.md)
  [`ggplot_phase_plane()`](https://byandell-syseth.github.io/ewing/reference/diagnostics.md)
  : Ecological Extinction & Phase-Plane Diagnostics
- [`summary(`*`<ewing>`*`)`](https://byandell-syseth.github.io/ewing/reference/summary.ewing.md)
  [`print(`*`<summary.ewing>`*`)`](https://byandell-syseth.github.io/ewing/reference/summary.ewing.md)
  : summary of Ewing simulation models
- [`ggplot_ewing()`](https://byandell-syseth.github.io/ewing/reference/ggplot_ewing.md)
  [`autoplot(`*`<ewing>`*`)`](https://byandell-syseth.github.io/ewing/reference/ggplot_ewing.md)
  [`plot(`*`<ewing>`*`)`](https://byandell-syseth.github.io/ewing/reference/ggplot_ewing.md)
  : ggplot of Ewing simulation model age classes
- [`ggplot_current()`](https://byandell-syseth.github.io/ewing/reference/ggplot_current.md)
  : Plot Current Spatial Distribution of Individuals
- [`ggplot_ewing_envelope()`](https://byandell-syseth.github.io/ewing/reference/ggplot_ewing_envelope.md)
  [`autoplot(`*`<ewing_envelope>`*`)`](https://byandell-syseth.github.io/ewing/reference/ggplot_ewing_envelope.md)
  : GGplot of Ewing envelope
- [`ggplot_ewing_envelopes()`](https://byandell-syseth.github.io/ewing/reference/ggplot_ewing_envelopes.md)
  : GGplot of Ewing multiple envelopes GGplot of Ewing multiple
  envelopes

## Internal Companion-Package Accessors

Low-level helpers exported for companion packages (ewingGIS and
ewingApp).

- [`get_organisms()`](https://byandell-syseth.github.io/ewing/reference/ewing_internal.md)
  [`get_species()`](https://byandell-syseth.github.io/ewing/reference/ewing_internal.md)
  [`get_temp()`](https://byandell-syseth.github.io/ewing/reference/ewing_internal.md)
  [`set_temp()`](https://byandell-syseth.github.io/ewing/reference/ewing_internal.md)
  [`get_org_feature()`](https://byandell-syseth.github.io/ewing/reference/ewing_internal.md)
  [`get_org_future()`](https://byandell-syseth.github.io/ewing/reference/ewing_internal.md)
  [`get_org_interact()`](https://byandell-syseth.github.io/ewing/reference/ewing_internal.md)
  [`get_org_names()`](https://byandell-syseth.github.io/ewing/reference/ewing_internal.md)
  [`get_org_data_simple()`](https://byandell-syseth.github.io/ewing/reference/ewing_internal.md)
  [`active_temp()`](https://byandell-syseth.github.io/ewing/reference/ewing_internal.md)
  [`tri2car()`](https://byandell-syseth.github.io/ewing/reference/ewing_internal.md)
  : Internal Engine Accessors (Exported for Companion Packages)
- [`check_suggested()`](https://byandell-syseth.github.io/ewing/reference/check_suggested.md)
  : Internal Suggested Package Guard
- [`plot_null()`](https://byandell-syseth.github.io/ewing/reference/plot_null.md)
  : Empty Placeholder Plot
- [`summary_simobj()`](https://byandell-syseth.github.io/ewing/reference/summary_simobj.md)
  : Compact HTML Summary of a Simulation Object
