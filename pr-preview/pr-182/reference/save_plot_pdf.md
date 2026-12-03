# Save CroPlotR plots

Save the plots to a pdf file

## Usage

``` r
save_plot_pdf(
  plot,
  out_dir,
  file_name = "Graphs",
  title = "Plots",
  file_per_var = FALSE,
  stats = NULL,
  force = FALSE,
  verbose = TRUE,
  path = lifecycle::deprecated(),
  filename = lifecycle::deprecated(),
  main = lifecycle::deprecated()
)
```

## Arguments

- plot:

  A list of ggplots : output of
  [`plot()`](https://rdrr.io/r/graphics/plot.default.html)

- out_dir:

  The path to the directory where to save the plots

- file_name:

  Name of the pdf file

- title:

  Main title of the pdf document

- file_per_var:

  If `TRUE`, produces one file per variable instead of one with all
  variables inside

- stats:

  Output of `statistics_situations`with `all_situations = FALSE`. Needed
  if `file_per_var` is TRUE. It is used to classify situations according
  to the descending RMSE.

- force:

  Continue if the plot is not possible ? If `TRUE`, return `NULL`, else
  return an error (default).

- verbose:

  Logical value for displaying information while running

- path:

  **\[deprecated\]** `path` is no longer supported, use `out_dir`
  instead.

- filename:

  **\[deprecated\]** `filename` is no longer supported, use `file_name`
  instead.

- main:

  **\[deprecated\]** `title` is no longer supported, use `out_dir`
  instead.

## Value

Save the plots in a pdf file in the folder specified by the `path`
