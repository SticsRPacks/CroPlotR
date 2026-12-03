# Observed / simulated pairs for all groups and situations

Observed / simulated pairs for all groups and situations

## Usage

``` r
stats_pairs(dot_args, obs, verbose = TRUE)
```

## Arguments

- dot_args:

  A named list (each element= group, i.e. model version) of named lists
  (each element= situation) of simulations `data.frame`s

- obs:

  A list (each element= situation) of observations `data.frame`s (named
  by situation)

- verbose:

  Boolean. Print information during execution.

## Value

A data.frame with columns group, situation, Plant, variable, Observed
and Simulated, with one row per observation and group. Situations
without observations are dropped.
