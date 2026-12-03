# Model performance statistics

Use [`summary()`](https://rdrr.io/r/base/summary.html) with the same
simulations and observations you would pass to
[`plot()`](https://rdrr.io/r/graphics/plot.default.html). See
[`?predictor_assessment`](https://sticsrpacks.github.io/CroPlotR/pr-preview/pr-182/reference/predictor_assessment.md)
for metric definitions.

``` r

library(CroPlotR)
example <- croplotr_example()
sim_baseline <- example$sim_baseline
sim_alternative <- example$sim_alternative
obs <- example$obs
```

## Choose the scale of the comparison

Compute a metric per situation, then pool the matching
observation–prediction pairs across situations. The small example
contains only one measurement of harvestable-organ biomass per species
and cropping system, so a correlation for that variable within a crop is
undefined.

``` r

summary(sim_baseline, obs = obs, stats = "RMSE", all_situations = FALSE)
#>        group          situation                variable      RMSE
#> 1  Version_1                Pea     aboveground_biomass 1.5300001
#> 2  Version_1                Pea harvested_organ_biomass 0.3877127
#> 3  Version_1                Pea         leaf_area_index 1.1189106
#> 4  Version_1              Wheat     aboveground_biomass 1.0975809
#> 5  Version_1              Wheat harvested_organ_biomass 1.8503950
#> 6  Version_1              Wheat         leaf_area_index 0.6071347
#> 7  Version_1 Wheat in intercrop     aboveground_biomass 0.1877201
#> 8  Version_1 Wheat in intercrop harvested_organ_biomass 0.2153050
#> 9  Version_1 Wheat in intercrop         leaf_area_index 0.3163086
#> 10 Version_1   Pea in intercrop     aboveground_biomass 0.5848809
#> 11 Version_1   Pea in intercrop harvested_organ_biomass 0.3244776
#> 12 Version_1   Pea in intercrop         leaf_area_index 0.2813294
summary(sim_baseline, obs = obs, stats = "RMSE", all_situations = TRUE)
#>       group      situation                variable      RMSE
#> 1 Version_1 all_situations     aboveground_biomass 0.9448386
#> 2 Version_1 all_situations harvested_organ_biomass 0.9651327
#> 3 Version_1 all_situations         leaf_area_index 0.6312408
```

## Compare runs and plot their scores

Name the runs to carry their labels through to the figures. Use `stats`
to choose metrics, or omit it for the full table.

``` r

scores <- summary(
  Baseline = sim_baseline, Alternative = sim_alternative,
  obs = obs, stats = c("R2", "nRMSE"), all_situations = FALSE
)
plot(scores)
```

![](performance_files/figure-html/unnamed-chunk-3-1.png)

``` r

plot(scores, xvar = "situation", title = "Performance by crop")
```

![](performance_files/figure-html/unnamed-chunk-3-2.png)

``` r

pooled <- summary(
  Baseline = sim_baseline, Alternative = sim_alternative,
  obs = obs, stats = c("R2", "nRMSE"), all_situations = TRUE
)
plot(pooled)
```

![](performance_files/figure-html/unnamed-chunk-3-3.png)

## Compare error components and variable profiles

Stack systematic and unsystematic error proportions or display them side
by side. A radar chart shows how one metric varies across the three crop
variables for each run.

``` r

components <- summary(
  Baseline = sim_baseline, Alternative = sim_alternative,
  obs = obs, stats = c("pMSEs", "pMSEu"), all_situations = FALSE
)
plot(components, xvar = "situation", group_bar = "stack")
```

![](performance_files/figure-html/unnamed-chunk-4-1.png)

``` r

plot(components, xvar = "situation", group_bar = "dodge")
```

![](performance_files/figure-html/unnamed-chunk-4-2.png)

``` r

plot(pooled, type = "radar", crit_radar = "nRMSE", title = "Normalised RMSE")
```

![](performance_files/figure-html/unnamed-chunk-4-3.png)
