# Generic formatting

This function performs generic formatting on a data frame based on the
input parameters.

## Usage

``` r
generic_formatting(
  df,
  overlap,
  situation_group,
  type,
  shape_sit,
  has_distinct_situations,
  total_vers,
  variable
)
```

## Arguments

- df:

  A data frame to be formatted (e.g. output from `format_cropr`).

- overlap:

  A logical value indicating whether there is any overlapping variables
  desired in the plot.

- situation_group:

  A character string indicating the situation group.

- type:

  A character string indicating the type of plot (dynamic or scatter).

- shape_sit:

  A logical value indicating whether the shape should be based on the
  situation.

- has_distinct_situations:

  A logical value indicating whether there are several situations to
  plot.

- total_vers:

  An integer indicating the total number of versions.

- variable:

  The variable list (or NULL if all the variables should be plotted) to
  plot

## Value

A long data frame with the formatted data, with columns Date, Plant,
Dominance, sit_name, version, var, Simulated, Observed. Column "Combi"
can also be added if there are three different characteristics to plot.
