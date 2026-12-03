# Customising and exporting plots

[`plot()`](https://rdrr.io/r/graphics/plot.default.html) returns a named
list of ggplot objects. Select a situation by name or position, then add
a layer or theme.

``` r

library(CroPlotR)
example <- croplotr_example()
sim <- example$sim_baseline
obs <- example$obs
plots <- plot(sim, obs = obs, all_situations = FALSE)
names(plots)
#> [1] "Pea"                "Wheat"              "Wheat in intercrop"
#> [4] "Pea in intercrop"
plots[["Wheat"]] + ggplot2::labs(title = "Wheat growth")
```

![](customise-plots_files/figure-html/unnamed-chunk-1-1.png)

## Combine plots from several situations (USMs)

CroPlotR returns one time-series plot per situation. Select the
situations by name and arrange their plots into one figure. Here, each
row shows a different situation, and each column shows a different
variable.

``` r

situations <- c("Wheat", "Pea")
growth <- plot(
  sim[situations], obs = obs[situations],
  obs_sd = example$obs_sd[situations],
  var = c("aboveground_biomass", "leaf_area_index")
)
gridExtra::grid.arrange(grobs = unname(growth), ncol = 1)
```

![](customise-plots_files/figure-html/combine-situations-1.png)

## Change the theme

``` r

plots[["Wheat"]] + ggplot2::theme_minimal()
```

![](customise-plots_files/figure-html/unnamed-chunk-2-1.png)

## Add performance statistics to a plot

Compute the metrics from the same situation and variable shown in the
scatter plot. The subtitle reports the number of matched observations,
normalised RMSE, model efficiency (EF) and mean simulation bias.

``` r

scores <- summary(sim["Wheat"],
  obs = obs["Wheat"],
  stats = c("n_obs", "nRMSE", "EF", "Bias")
)
biomass <- scores[scores$variable == "aboveground_biomass", ]

plot(sim,
  obs = obs, type = "scatter", var = "aboveground_biomass",
  all_situations = FALSE
)[["Wheat"]] +
  ggplot2::labs(subtitle = sprintf(
    "n = %d | nRMSE = %.1f%% | EF = %.2f | Bias = %+.2f t/ha",
    biomass$n_obs, biomass$nRMSE, biomass$EF, biomass$Bias
  ))
```

![](customise-plots_files/figure-html/unnamed-chunk-3-1.png)

## Mark development stages

For each situation, prepare a table with a `Date` column and a `stage`
column. These dates are illustrative. Use the class of the wrapper’s
time axis for every layer you add. The STICS wrapper used here returns
`POSIXct` times in UTC, so convert the stage dates before drawing the
vertical lines. For a simulation that uses `Date`, keep the stages as
`Date`.

``` r

stage <- c("Emergence", "Flowering", "Maturity")
dev_stages <- list(
  Wheat = data.frame(Date = as.Date(c("2005-11-07", "2006-05-22", "2006-07-12")), stage),
  Pea = data.frame(Date = as.Date(c("2005-11-14", "2006-05-08", "2006-06-26")), stage)
)

for (situation in names(dev_stages)) {
  stages <- dev_stages[[situation]]
  stages$Date <- as.POSIXct(stages$Date, tz = "UTC")
  plots[[situation]] <- plots[[situation]] +
    ggplot2::geom_vline(
      data = stages, ggplot2::aes(xintercept = Date, colour = stage),
      linetype = "dashed"
    )
}
plots[["Wheat"]]
```

![](customise-plots_files/figure-html/unnamed-chunk-4-1.png)

## Extract a variable and combine plots

``` r

scatter <- plot(sim, obs = obs, type = "scatter", all_situations = FALSE)
extract_plot(scatter, situation = "Wheat", var = "aboveground_biomass")
#> $Wheat
```

![](customise-plots_files/figure-html/unnamed-chunk-5-1.png)

``` r

library(patchwork)
trajectory <- plot(sim, obs = obs, var = "leaf_area_index")[["Wheat"]]
agreement <- plot(sim,
  obs = obs, type = "scatter", var = "leaf_area_index",
  all_situations = FALSE
)[["Wheat"]]
trajectory + agreement + plot_layout(ncol = 2)
```

![](customise-plots_files/figure-html/unnamed-chunk-6-1.png)

## Inspect values interactively

``` r

plotly::ggplotly(trajectory)
```

## Save a set of plots

Write one PNG per situation or collect the figures in a single PDF.
Replace [`tempdir()`](https://rdrr.io/r/base/tempfile.html) with your
output directory to keep the files.

``` r

save_plot_png(plots, out_dir = tempdir(), suffix = "_stages")
save_plot_pdf(plots, out_dir = tempdir(), file_name = "development-stages")
#> agg_png 
#>       2
```
