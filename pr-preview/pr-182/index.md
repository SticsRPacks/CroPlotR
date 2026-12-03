# CroPlotR

CroPlotR turns crop model outputs and observations into time series,
model comparisons and performance statistics. Bring your own model or
use simulations from a CroptimizR-compatible wrapper.

``` r

# install.packages("pak")
pak::pak("SticsRPacks/CroPlotR")
```

## Follow a crop through the season

The bundled example contains wheat and pea simulations and field
observations. Load them explicitly, then plot wheat biomass over time.
Points mark the measurement dates.

``` r

library(CroPlotR)
example <- croplotr_example()
sim_baseline <- example$sim_baseline
obs <- example$obs

plot(sim_baseline, obs = obs, var = "aboveground_biomass")[["Wheat"]] +
  ggplot2::labs(title = "Wheat growth", y = "Aboveground biomass (t/ha)")
```

![Wheat aboveground biomass through the growing season with observed
biomass at four measurement
dates.](reference/figures/README-wheat-growth-1.png)

## Compare two runs against observations

One call compares predictions for every shared variable for wheat and
pea grown alone and together. The harvested-organ panel pools four
measurements, one per crop and management combination. For illustration,
the alternative run increases baseline predictions by 10%.

``` r

sim_alternative <- example$sim_alternative
plots <- plot(
  Baseline = sim_baseline, Alternative = sim_alternative,
  obs = obs, type = "scatter"
)

plots[[1]] + ggplot2::theme(legend.position = "bottom")
```

![Three panels compare observed and predicted biomass and leaf area
index for the baseline and alternative
runs.](reference/figures/README-compare-runs-1.png)

CroPlotR returns a named list of ggplot objects. Select one to change
its theme, add a title, or draw your own layers.

[Get started with your own
data](https://sticsrpacks.github.io/CroPlotR/pr-preview/pr-182/articles/CroPlotR.html)
· [Explore rotations, intercrops and other
examples](https://sticsrpacks.github.io/CroPlotR/pr-preview/pr-182/articles/index.html)
· [Function
reference](https://sticsrpacks.github.io/CroPlotR/pr-preview/pr-182/reference/index.html)
