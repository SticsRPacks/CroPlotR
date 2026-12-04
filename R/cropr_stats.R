#' Summary statistics of simulations
#'
#' @description Summary statistics for one or several situations with
#' observations, eventually grouped
#' by a model version (or any group actually)
#'
#' @param ...  Simulation outputs (each element= model version),
#' each being a named list of `data.frame` for each situation.
#' See examples.
#' @param obs  A list (each element= situation) of observations `data.frame`s
#' (named by situation). If `NULL` (default), only the statistics that need
#' no observations are computed (`mean_sim`, `sd_sim`, `CV_sim`), on all
#' simulated dates (see details).
#' @param stats A character vector of required statistics, "all" for all,
#' or any of [predictor_assessment()].
#' @param all_situations Boolean (default = TRUE). If `TRUE`,
#' computes statistics for all situations.
#' @param verbose Logical value for displaying information while running
#' @param stat `r lifecycle::badge("deprecated")` `stat` is no
#'   longer supported, use `stats` instead.
#' @return A list of statistics `data.frame`s named by situation
#'
#' @details With observations, all statistics are computed only on the dates
#' with observations, so `mean_sim` is the mean of the simulations on these
#' dates. Without observations, `mean_sim`, `sd_sim` and `CV_sim` are computed
#' on all simulated dates: both results are not comparable.
#'
#' @seealso All the functions used to compute the statistics:
#' [predictor_assessment()].
#'
#' @export
#'
#' @examples
#' \dontrun{
#' # Importing an example with three situations with observation:
#' workspace <- system.file(file.path("extdata", "stics_example_1"),
#'   package = "CroPlotR"
#' )
#' situations <- SticsRFiles::get_usms_list(
#'   file =
#'     file.path(workspace, "usms.xml")
#' )
#' sim <- SticsRFiles::get_sim(workspace = workspace, usm = situations)
#' obs <- SticsRFiles::get_obs(workspace = workspace, usm = situations)
#'
#' # All stats for the simulation:
#' summary(sim, obs = obs)
#'
#' # All stats for two groups of simulations:
#' summary(sim1 = sim, sim2 = sim, obs = obs)
#'
#' # Only R2 and nRMSE for one group:
#' summary(sim, obs = obs, stats = c("R2", "nRMSE"))
#'
#' # Without observations, statistics on the simulations only:
#' summary(sim)
#' }
summary.cropr_simulation <- function(
  ...,
  obs = NULL,
  stats = "all",
  all_situations = TRUE,
  verbose = TRUE,
  stat = lifecycle::deprecated()
) {
  if (lifecycle::is_present(stat)) {
    lifecycle::deprecate_warn("0.5.0", "summary(stat)", "summary(stats)")
  } else {
    stat <- stats # to remove when we update inside the function
  }
  statistics_situations(
    ...,
    obs = obs,
    stat = stat,
    all_situations = all_situations,
    verbose = verbose
  )
}

#' Summary statistics of observations
#'
#' @description Summary statistics for one or several situations of
#' observations, eventually grouped by a source of observations (or any group
#' actually). Only the statistics that need no simulations are computed:
#' `n_obs`, `mean_obs`, `sd_obs` and `CV_obs`.
#'
#' @param ...  Observations (each element= group), each being a named list of
#' `data.frame` for each situation. See examples.
#' @param stats A character vector of required statistics, "all" for all,
#' or any of `n_obs`, `mean_obs`, `sd_obs` and `CV_obs`. Other statistics
#' need simulations and are dropped with a warning.
#' @param all_situations Boolean (default = TRUE). If `TRUE`,
#' computes statistics for all situations.
#' @param verbose Logical value for displaying information while running
#' @return A `data.frame` of statistics, with one row per group, situation and
#' variable.
#'
#' @details The statistics are computed on all observed dates. To compare
#' simulations with observations, use [summary.cropr_simulation()] instead,
#' *e.g.* `summary(sim, obs = obs)`.
#'
#' @seealso All the functions used to compute the statistics:
#' [predictor_assessment()].
#'
#' @export
#'
#' @examples
#' \dontrun{
#' # Importing an example with three situations with observation:
#' workspace <- system.file(file.path("extdata", "stics_example_1"),
#'   package = "CroPlotR"
#' )
#' situations <- SticsRFiles::get_usms_list(
#'   file =
#'     file.path(workspace, "usms.xml")
#' )
#' obs <- SticsRFiles::get_obs(workspace = workspace, usm = situations)
#'
#' # All stats for the observations:
#' summary(obs)
#'
#' # Per situation:
#' summary(obs, all_situations = FALSE)
#'
#' # Only the mean, for two groups of observations:
#' summary(obs1 = obs, obs2 = obs, stats = "mean_obs")
#' }
summary.cropr_observation <- function(
  ...,
  stats = "all",
  all_situations = TRUE,
  verbose = TRUE
) {
  statistics_situations(
    ...,
    stat = stats,
    all_situations = all_situations,
    verbose = verbose,
    source = "obs"
  )
}
