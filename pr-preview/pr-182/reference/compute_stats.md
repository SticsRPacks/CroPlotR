# Compute the statistics on observed / simulated pairs

Compute the statistics on observed / simulated pairs

## Usage

``` r
compute_stats(pairs, stat, by)
```

## Arguments

- pairs:

  Output of
  [`stats_pairs()`](https://sticsrpacks.github.io/CroPlotR/pr-preview/pr-182/reference/stats_pairs.md)
  or
  [`situation_pairs()`](https://sticsrpacks.github.io/CroPlotR/pr-preview/pr-182/reference/situation_pairs.md)

- stat:

  A character vector of statistics, already checked by
  [`check_stat_names()`](https://sticsrpacks.github.io/CroPlotR/pr-preview/pr-182/reference/check_stat_names.md)

- by:

  The columns of `pairs` used to group the statistics

## Value

A data.frame with the `by` columns and one column per statistic, with
the groups and situations in their order of appearance in `pairs`, and
the description of the statistics as the `description` attribute.
