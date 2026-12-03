# Format simulation data and observation data in order to consider all situations

Format simulation data and observation data in a list of a single data
frame named "all_situations"

## Usage

``` r
cat_situations(list_sim = NULL, obs = NULL, obs_sd = NULL)
```

## Arguments

- list_sim:

  A list (each element= version) of a list (each element= situation) of
  simulations `data.frame`s

- obs:

  A list (each element= situation) of observations `data.frame`s (named
  by situation)

- obs_sd:

  A list (each element= situation) of `data.frame`s for the standard
  deviation of the observations (named by situation)

## Value

A list of three : a list (each element=version) of a list of a single
simulations `data.frame` named "all_situations", a list of a single
observations `data.frame` named "all_situations", and the same for
obs_sd.
