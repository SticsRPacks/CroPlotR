# Adjusts the legend position of a ggplot based on label length and layout.

Uses the legend labels to determine whether the legend fits better on
the right or at the bottom. Defaults to "right" and switches to "bottom"
when labels are long or the column count suggests a wide layout.

## Usage

``` r
adjust_legend_position(p, ncol, legend_labels = NULL)
```

## Arguments

- p:

  A ggplot object whose legend position will be adjusted.

- ncol:

  Integer. Number of columns in the faceted layout, used to infer the
  available horizontal space.

- legend_labels:

  Vector of the labels displayed in the legend. If empty or NULL, the
  plot is returned unchanged.

## Value

The input ggplot object with an updated `legend.position` theme.

## Details

Rules for placing the legend at the bottom:

- Any label is 40 characters or longer, or

- The layout has 2 columns and any label is 20 characters or longer, or

- The layout has 3 columns or more.
