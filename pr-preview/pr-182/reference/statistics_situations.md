# Generic statistics for all situations

Compute statistics for simulations of one or several situations with its
observations, eventually grouped by a model version (or any group
actually).

## Usage

``` r
statistics_situations(
  ...,
  obs = NULL,
  stat = "all",
  all_situations = TRUE,
  all_plants = TRUE,
  verbose = TRUE
)
```

## Arguments

- ...:

  Simulation outputs (each element= model version), each being a named
  list of `data.frame` for each situation. See examples.

- obs:

  A list (each element= situation) of observations `data.frame`s (named
  by situation), or `NULL` (default) to compute only the statistics that
  need no observations (see details).

- stat:

  A character vector of required statistics, "all" for all, or any of
  [`predictor_assessment()`](https://sticsrpacks.github.io/CroPlotR/pr-preview/pr-182/reference/predictor_assessment.md)
  (e.g. `"n"` or `"RMSE"`, or both `c("n", "RMSE")`).

- all_situations:

  Boolean (default = TRUE). If `TRUE`, computes statistics for all
  situations.

- all_plants:

  Boolean (default = TRUE). If `TRUE`, computes statistics for all
  plants (when applicable).

- verbose:

  Boolean. Print information during execution.

## Value

A
[`tibble::as_tibble()`](https://tibble.tidyverse.org/reference/as_tibble.html)
with statistics grouped by group (i.e. model version) and situation

## Details

Without observations (`obs = NULL`), only the statistics that use the
simulated values alone are computed (`mean_sim`, `sd_sim`, `CV_sim`), on
all simulated dates. With observations, they are computed only on the
dates with observations, so both results are not comparable.

## See also

All the functions used to compute the statistics:
[`predictor_assessment()`](https://sticsrpacks.github.io/CroPlotR/pr-preview/pr-182/reference/predictor_assessment.md).
