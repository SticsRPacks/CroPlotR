# Observed / simulated pairs for one situation

Observed / simulated pairs for one situation

## Usage

``` r
situation_pairs(sim, obs, verbose = TRUE)
```

## Arguments

- sim:

  A simulation data.frame, possibly with a `version` column

- obs:

  An observation data.frame (variable names must match)

- verbose:

  Boolean. Print information during execution.

## Value

A data.frame with columns (version), Plant, variable, Observed and
Simulated, or `NULL` if there are no common variables between `sim` and
`obs`.
