# Keep the statistics that need no observations

Keep the statistics that need no observations

## Usage

``` r
sim_only_stats(stat, verbose = TRUE)
```

## Arguments

- stat:

  A character vector of statistics, already checked by
  [`check_stat_names()`](https://sticsrpacks.github.io/CroPlotR/pr-preview/pr-182/reference/check_stat_names.md)

- verbose:

  Boolean. Print information during execution.

## Value

The statistics of `stat` whose function has no `obs` argument. If some
statistics required explicitly by the user are dropped, a warning is
raised.
