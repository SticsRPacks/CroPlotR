# Add situation as column

Adds the situation as a column of the `data.frame`, i.e. the name of the
list element also becomes a column of the element.

## Usage

``` r
add_situation_col(dot_args, obs, obs_sd = NULL)
```

## Arguments

- dot_args:

  A list (each element= version) of a list (each element= situation) of
  simulations `data.frame`s

- obs:

  A list (each element= situation) of observations `data.frame`s (named
  by situation)

- obs_sd:

  A list (each element= situation) of `data.frame`s for the standard
  deviation of the observations (named by situation)

## Value

A list of three elements: the updated dot_args, obs and obs_sd.
