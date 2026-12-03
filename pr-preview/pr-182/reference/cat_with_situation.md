# Format situations

Format the data into a list of situations, with the situation repeated
as a column name, and the version also as a column name. In the case of
`all_situations==TRUE`, the situations are concatenated together into
one situation called "all_situations" (the data is a list of one
situation). The true situation name is still kept in the column
`sit_name` though.

## Usage

``` r
cat_with_situation(dot_args, obs, obs_sd, all_situations, v_names)
```

## Arguments

- dot_args:

  The dot arguments (the simulations).

- obs:

  The observations.

- obs_sd:

  The standard deviation of the observations.

- all_situations:

  Boolean. Do we need all situations treated separately or as one.

- v_names:

  The version names.

## Value

The categorized situations.
