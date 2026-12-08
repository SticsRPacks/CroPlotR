
<!-- README.md is generated from README.Rmd. Please edit that file -->

# CroPlotR

<!-- badges: start -->

[![R build
status](https://github.com/SticsRPacks/CroPlotR/actions/workflows/check-standard.yaml/badge.svg)](https://github.com/SticsRPacks/CroPlotR/actions/workflows/check-standard.yaml)
[![Codecov test
coverage](https://codecov.io/gh/SticsRPacks/CroPlotR/branch/main/graph/badge.svg)](https://app.codecov.io/gh/SticsRPacks/CroPlotR?branch=main)
[![DOI](https://zenodo.org/badge/263962392.svg)](https://zenodo.org/badge/latestdoi/263962392)

<!-- badges: end -->

CroPlotR turns crop model outputs and observations into time series,
model comparisons and performance statistics. CroPlotR takes a named
list of data frames, one per situation. A [CroptimizR model
wrapper](https://sticsrpacks.github.io/CroptimizR/articles/Designing_a_model_wrapper.html)
provides simulations in this format through `result$sim_list`. [Getting
started](https://sticsrpacks.github.io/CroPlotR/articles/CroPlotR.html)
shows how to prepare your own tables.

## Installation

``` r
# install.packages("pak")
pak::pak("SticsRPacks/CroPlotR")
```

## Follow a crop through the season

The bundled example contains wheat and pea simulations and field
observations. Compare simulated biomass and leaf area with observations
for wheat and pea. The bars show ±2 illustrative observation standard
deviations.

``` r
library(CroPlotR)
example <- croplotr_example()
sim_baseline <- example$sim_baseline
obs <- example$obs

situations <- c("Wheat", "Pea")
growth <- plot(
  sim_baseline[situations],
  obs = obs[situations],
  obs_sd = example$obs_sd[situations],
  var = c("aboveground_biomass", "leaf_area_index")
)
```

<img src="man/figures/README-wheat-growth-1.png" alt="Four panels show biomass and leaf area for wheat and pea, with observation error bars." width="100%" />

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

plots[[1]] +
  ggplot2::theme(legend.position = "bottom", legend.direction = "horizontal") +
  ggplot2::guides(colour = ggplot2::guide_legend(nrow = 1))
```

<img src="man/figures/README-compare-runs-1.png" alt="Three panels compare observed and predicted biomass and leaf area index for the baseline and alternative runs." width="100%" />

CroPlotR returns a named list of ggplot objects. Select one to change
its theme, add a title, or draw your own layers.

[Get started with your own
data](https://sticsrpacks.github.io/CroPlotR/articles/CroPlotR.html) ·
[Time series and
rotations](https://sticsrpacks.github.io/CroPlotR/articles/time-series.html)
· [Scatter
plots](https://sticsrpacks.github.io/CroPlotR/articles/model-comparison.html)
· [Performance
statistics](https://sticsrpacks.github.io/CroPlotR/articles/performance.html)
· [Customise and
export](https://sticsrpacks.github.io/CroPlotR/articles/customise-plots.html)
· [Function
reference](https://sticsrpacks.github.io/CroPlotR/reference/index.html)

## Getting help

For questions, bug reports or suggestions, open a [CroPlotR
issue](https://github.com/SticsRPacks/CroPlotR/issues).

## Citation

If you use CroPlotR in a publication or report, run
`citation("CroPlotR")` in R to get the citation for your installed
version.

## Code of conduct

The [SticsRPacks Code of
Conduct](https://github.com/SticsRPacks/.github/blob/HEAD/CODE_OF_CONDUCT.md)
applies to participation in CroPlotR.
