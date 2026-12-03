# Detect items cases for scatter plots

This function detects the cases for computing the aesthetics of a plot
based on whether it is a mixture or not, whether it has one or multiple
versions, and whether there are one or several situations to plot into
the same plot.

## Usage

``` r
detect_mixture_version_situations(
  is_mixture,
  one_version,
  has_distinct_situations
)
```

## Arguments

- is_mixture:

  A logical value indicating whether the crop is a mixture or not.

- one_version:

  A logical value indicating whether the plot has one or multiple
  versions (e.g. of the model).

- has_distinct_situations:

  A logical value indicating whether there are one or several situations
  to plot.

## Value

A character string indicating the case for computing the aesthetics of
the plot.
