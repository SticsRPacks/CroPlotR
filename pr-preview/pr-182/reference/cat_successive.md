# Format simulation data and observation data in order to represent some situations as a contiguous sequence

Format simulation data and observation data in a list of data frame(s),
each corresponding to one situation or several contiguous situations
over time

## Usage

``` r
cat_successive(list_sim, obs, successive = NULL, force = FALSE, verbose = TRUE)
```

## Arguments

- list_sim:

  A list (each element= version) of a list (each element= situation) of
  simulations `data.frame`s

- obs:

  A list (each element= situation) of observations `data.frame`s (named
  by situation)

- successive:

  A list of lists containing the situations to be represented as a
  contiguous sequence when `type = "dynamic"` (implies that the
  situations are correctly ordered).

- force:

  Continue if the plot is not possible ? E.g. no observations for
  scatter plots. If `TRUE`, return `NULL`, else return an error
  (default).

- verbose:

  Boolean. Print information during execution.

## Value

A list of two : a list (each element= version) of a list of simulations
`data.frame` and a list of observations `data.frame`
