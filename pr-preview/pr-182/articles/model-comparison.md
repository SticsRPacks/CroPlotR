# Comparing predictions with observations

A scatter plot puts observations on the horizontal axis and predictions
on the vertical axis. The pooled fit includes wheat and pea grown alone
and together. For harvested-organ biomass there is one measurement per
species and cropping system, so the four points describe differences
across situations. Start with all situations together, or set
`all_situations = FALSE` to get a named list with one plot per
situation. Select `[["Legume"]]` to display that situation.

``` r

library(CroPlotR)
example <- croplotr_example()
situation_labels <- c("Legume", "Cereal", "Cereal mix", "Legume mix")
sim <- example$sim_baseline
obs <- example$obs
obs_sd <- example$obs_sd
names(sim) <- names(obs) <- names(obs_sd) <- situation_labels
plot(sim, obs = obs, type = "scatter")[[1]]
```

![](model-comparison_files/figure-html/unnamed-chunk-1-1.png)

``` r

separate <- plot(sim, obs = obs, type = "scatter", all_situations = FALSE)
separate[["Legume"]]
```

![](model-comparison_files/figure-html/unnamed-chunk-1-2.png)

## Compare two runs

Names supplied to
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) appear in the
legend. The alternative run increases baseline predictions by 10% for
illustration.

``` r

sim_alternative <- example$sim_alternative
names(sim_alternative) <- situation_labels
plot(
  Baseline = sim, Alternative = sim_alternative, obs = obs,
  type = "scatter", all_situations = TRUE
)[[1]]
```

![](model-comparison_files/figure-html/unnamed-chunk-2-1.png)

## Inspect residuals

Use `select_scat = "res"` for observed minus simulated values. A
reference variable lets you ask whether errors change with canopy size.
The suffixes `_sim`, `_obs` and `_res` select its simulated, observed or
residual values respectively.

``` r

plot(sim,
  obs = obs, type = "scatter", select_scat = "res",
  all_situations = FALSE
)[["Legume"]]
```

![](model-comparison_files/figure-html/unnamed-chunk-3-1.png)

``` r

plot(sim,
  obs = obs, type = "scatter", select_scat = "res",
  reference_var = "leaf_area_index_sim"
)[[1]]
```

![](model-comparison_files/figure-html/unnamed-chunk-3-2.png)

## Identify situations and groups

Choose text labels or symbols for individual situations. To pool
situations under one symbol, supply a group name for the legend.

``` r

plot(sim, obs = obs, type = "scatter", shape_sit = "txt")[[1]]
```

![](model-comparison_files/figure-html/unnamed-chunk-4-1.png)

``` r

plot(sim, obs = obs, type = "scatter", shape_sit = "symbol")[[1]]
```

![](model-comparison_files/figure-html/unnamed-chunk-4-2.png)

``` r

plot(sim,
  obs = obs, type = "scatter", shape_sit = "group",
  situation_group = list(
    "Sole crops" = list("Cereal", "Legume"),
    "Intercrop" = list("Cereal mix", "Legume mix")
  )
)[[1]]
```

![](model-comparison_files/figure-html/unnamed-chunk-4-3.png)

## Add observation uncertainty

Supply standard deviations in the same structure and units as `obs`. The
bars extend two standard deviations either side of the observation. Here
the standard deviations are illustrative, set to 20% of the measured
values.

``` r

plot(sim, obs = obs, obs_sd = obs_sd, type = "scatter")[[1]]
```

![](model-comparison_files/figure-html/unnamed-chunk-5-1.png)

## Compare species within an intercrop

``` r

plot(example$sim_intercrop, obs = example$obs_intercrop, type = "scatter")[[1]]
```

![](model-comparison_files/figure-html/unnamed-chunk-6-1.png)
