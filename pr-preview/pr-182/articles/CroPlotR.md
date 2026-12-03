# Getting started

CroPlotR compares crop model predictions with measurements. Start with
one table of predictions and one of observations. A *situation*
identifies a field, season, treatment, or combination you want to
follow. Give corresponding situations and variables the same names in
both tables.

## Data format

CroPlotR expects a named list of data frames, with one data frame per
situation. Simulation lists have class `cropr_simulation`. Observation
lists use the same situation names and matching variable names.

> **Column names.** Use `Date` for time (`Date` or `POSIXct`). `Plant`
> identifies the species and `Dominance` its role in an intercrop. Use
> lowercase `situation` for the situation identifier in a combined table
> passed to
> [`split_df2sim()`](https://sticsrpacks.github.io/CroPlotR/pr-preview/pr-182/reference/split_df2sim.md).
> Keep `var`, `sit_name`, `version` and `succession_date` for CroPlotR’s
> internal use.

## Bring your own data

A [CroptimizR model
wrapper](https://sticsrpacks.github.io/CroptimizR/articles/Designing_a_model_wrapper.html)
already returns the required simulation format in `result$sim_list`. If
you start with ordinary data frames, use
[`split_df2sim()`](https://sticsrpacks.github.io/CroPlotR/pr-preview/pr-182/reference/split_df2sim.md)
to split each table by situation and prepare it for CroPlotR. This
example builds both inputs by hand.

``` r

library(CroPlotR)

predictions <- data.frame(
  situation = "Field A",
  Date = as.Date("2024-05-01") + 0:4,
  leaf_area_index = c(1.0, 1.2, 1.5, 1.7, 2.0)
)
measurements <- data.frame(
  situation = "Field A",
  Date = as.Date(c("2024-05-02", "2024-05-04")),
  leaf_area_index = c(1.1, 1.8)
)

sim <- split_df2sim(predictions)
obs <- split_df2sim(measurements, add_cropr_attr = FALSE)
plot(sim, obs = obs)[[1]]
```

![](CroPlotR_files/figure-html/unnamed-chunk-1-1.png)

[`split_df2sim()`](https://sticsrpacks.github.io/CroPlotR/pr-preview/pr-182/reference/split_df2sim.md)
splits the rows into one data frame per situation and gives simulations
the `cropr_simulation` class used by
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) and
[`summary()`](https://rdrr.io/r/base/summary.html). Always name the
`obs` argument because additional unnamed arguments are interpreted as
simulation runs.

To work on simulations as a single table, use
[`bind_rows()`](https://sticsrpacks.github.io/CroPlotR/pr-preview/pr-182/reference/bind_rows.md).
After editing, convert the result back with
[`split_df2sim()`](https://sticsrpacks.github.io/CroPlotR/pr-preview/pr-182/reference/split_df2sim.md).

``` r

df <- bind_rows(sim)
sim <- split_df2sim(df)
```

## Explore the bundled examples

``` r

example <- croplotr_example()
names(example)
#> [1] "sim_baseline"    "sim_alternative" "obs"             "obs_sd"         
#> [5] "sim_rotation"    "sim_intercrop"   "obs_intercrop"
names(example$sim_rotation)
#> [1] "Wheat"     "Bare soil" "Maize"
```

The example includes sole-crop wheat and pea, a wheat–pea intercrop and
a wheat–bare soil–maize succession. The simulations and observations
originate from the bundled STICS examples. In the comparison data, each
species in the intercrop has its own situation. The alternative run and
observation standard deviations are illustrative. Plant-specific rows in
the intercrop have `Plant` and `Dominance` columns.

| Variable | Meaning | Unit |
|----|----|----|
| `leaf_area_index` | Leaf area per unit ground area | m²/m² |
| `aboveground_biomass` | Aboveground dry biomass | t/ha |
| `harvested_organ_biomass` | Biomass of harvestable organs | t/ha |
| `soil_water` | Water stored over the measurement depth (rotation example) | mm |

Your own variables can have other names. Use the `var` argument to
select one or more of them.
