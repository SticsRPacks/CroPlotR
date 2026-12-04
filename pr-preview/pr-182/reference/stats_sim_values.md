# Simulated values for all groups and situations

Simulated values for all groups and situations

## Usage

``` r
stats_sim_values(dot_args, verbose = TRUE)
```

## Arguments

- dot_args:

  A named list (each element= group, i.e. model version) of named lists
  (each element= situation) of simulations `data.frame`s

- verbose:

  Boolean. Print information during execution.

## Value

A data.frame with columns group, situation, Plant, variable and
Simulated, with one row per simulated value (all dates) and group.
