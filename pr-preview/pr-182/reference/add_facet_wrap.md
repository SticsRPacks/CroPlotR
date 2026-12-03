# Adds a facet wrap to a ggplot and adjusts the legend position accordingly.

Computes the optimal number of columns from the unique values of the
faceting variable, applies `facet_wrap`, then delegates legend placement
to `adjust_legend_position`.

## Usage

``` r
add_facet_wrap(p, var = NULL, scales = "free", legend_labels = NULL)
```

## Arguments

- p:

  A ggplot object to facet.

- var:

  String. Name of the column to facet by. Defaults to NULL.

- scales:

  String. Axis scale sharing across facets: `"free"`, `"free_x"`,
  `"free_y"`, or `"fixed"`. Defaults to `"free"`.

- legend_labels:

  Vector of the labels displayed in the legend, passed to
  `adjust_legend_position`. Defaults to NULL (legend position
  unchanged).

## Value

The input ggplot object with facets and an adjusted legend position.
