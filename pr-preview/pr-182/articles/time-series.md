# Time series, rotations and intercrops

Here, `plot(sim)` returns a named list with one ggplot per simulated
situation (a USM in STICS). The names come from the simulation list.
`"Wheat"` is the name of the sole-crop wheat situation in this dataset.
Use `names(plots)` to see the available situations, then
`plots[["Wheat"]]` to display that one ggplot.

``` r

library(CroPlotR)
example <- croplotr_example()
sim <- example$sim_baseline
obs <- example$obs
plots <- plot(sim)
names(plots)
#> [1] "Pea"                "Wheat"              "Wheat in intercrop"
#> [4] "Pea in intercrop"
plots[["Wheat"]]
```

![](time-series_files/figure-html/unnamed-chunk-1-1.png)

Observations appear as points. Use `var` to choose a variable, or omit
it for a panel per variable.

``` r

plot(sim, obs = obs, var = "leaf_area_index")[["Wheat"]]
```

![](time-series_files/figure-html/unnamed-chunk-2-1.png)

## Show observation uncertainty

Pass a list of standard deviations matching the observation tables. The
bars span ±2 standard deviations at each measurement date. The bundled
values are illustrative.

``` r

plot(sim,
  obs = obs, obs_sd = example$obs_sd,
  var = "aboveground_biomass"
)[["Wheat"]]
```

![](time-series_files/figure-html/unnamed-chunk-3-1.png)

## Overlay quantities in the same units

Aboveground and harvestable-organ biomass are both expressed in t/ha.
The shared axis lets you follow how much of the aboveground biomass is
in harvestable organs.

``` r

plot(sim,
  obs = obs,
  overlap = list(list("aboveground_biomass", "harvested_organ_biomass"))
)[["Wheat"]]
```

![](time-series_files/figure-html/unnamed-chunk-4-1.png)

## Join successive crops

The vertical lines mark the transitions from wheat to bare soil and from
bare soil to maize. The simulation tracks soil water through all three
phases.

``` r

sim_rotation <- example$sim_rotation
plot(sim_rotation,
  var = c("soil_water", "aboveground_biomass"),
  successive = list(list("Wheat", "Bare soil", "Maize"))
)[[1]]
```

![](time-series_files/figure-html/unnamed-chunk-5-1.png)

## Compare runs through time

``` r

sim_alternative <- example$sim_alternative
plot(Baseline = sim, Alternative = sim_alternative, obs = obs)[["Wheat"]]
```

![](time-series_files/figure-html/unnamed-chunk-6-1.png)

## Compare species grown together

Species identifiers in `Plant` associate each observation with its
simulated crop. Use the intercrop data to inspect both species through
the season.

``` r

sim_intercrop <- example$sim_intercrop
obs_intercrop <- example$obs_intercrop
plot(sim_intercrop, obs = obs_intercrop)[[1]]
```

![](time-series_files/figure-html/unnamed-chunk-7-1.png)

See the [intercrop scatter
example](https://sticsrpacks.github.io/CroPlotR/pr-preview/pr-182/articles/model-comparison.html#compare-species-within-an-intercrop)
to compare predictions at the measurement dates.
