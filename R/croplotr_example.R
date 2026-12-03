#' Load example simulations and observations
#'
#' Read a named list of example objects for the README and vignettes.
#' Each call returns its own copy. The simulations come from the bundled
#' STICS examples and use descriptive variable and situation names.
#'
#' @return A list containing:
#' * `sim_baseline` and `obs`: wheat and pea runs and observations, one situation
#'   per species and cropping system (sole crop or intercrop).
#' * `sim_alternative`: an illustrative run with predictions increased by 10%.
#' * `obs_sd`: illustrative standard deviations equal to 20% of observations.
#' * `sim_rotation`: successive wheat, bare soil and maize simulations.
#' * `sim_intercrop` and `obs_intercrop`: simulations and observations for
#'   wheat and pea grown together.
#'
#' Simulations are `cropr_simulation` objects. Observations are named lists of
#' data frames. Times are stored in the `Date` column as UTC POSIXct values.
#' See `vignette("CroPlotR")` for the variable definitions and units.
#' @examples
#' example <- croplotr_example()
#' names(example$sim_rotation)
#' @export
croplotr_example <- function() {
  readRDS(system.file("extdata", "crop-example.rds",
    package = "CroPlotR",
    mustWork = TRUE
  ))
}
