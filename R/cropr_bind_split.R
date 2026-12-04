#' Bind simulation or observation list into dataframe
#'
#' @description Bind a list of simulations or observations with different
#'  situations into a single dataframe
#'
#' @param ... Simulation or observation outputs in Cropr format, *i.e.* a named
#' list of `data.frame` for each situation, or any input accepted by
#' [dplyr::bind_rows()].
#' @param .id Name of the column in the new dataframe that identifies the origin
#' of each row. If the first argument is of class `cropr_simulation` or
#' `cropr_observation`, it is set to "situation" by default.
#'
#' @return A single data.frame or tibble binding the rows of all data.frames or
#'  tibbles included in the list
#'
#' @details If the first argument in `...` is of class `cropr_simulation` or
#'  `cropr_observation`, only this argument is used (any other is ignored) and
#'  its list is bound into a single data.frame. Otherwise, it uses the regular
#'  function from `dplyr`. See *e.g.* [`SticsRFiles::get_sim()`] for an
#'  example output format.
#'
#' @note A list of observations without the `cropr_observation` class (*e.g.*
#' a plain named list) goes through [dplyr::bind_rows()], so `.id` must be
#' given explicitly: `bind_rows(obs, .id = "situation")`. Use
#' [split_df2obs()] to get a list with this class.
#'
#' @seealso split_df2sim, split_df2obs
#'
#' @export
#'
#' @import dplyr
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
#'
#' bind_rows(sim)
#' }
bind_rows <- function(..., .id = NULL) {
  dots <- list(...)
  if (inherits(dots[[1]], c("cropr_simulation", "cropr_observation"))) {
    if (is.null(.id)) {
      .id <- "situation"
    }
    cropr_obj <- dots[[1]]
    attr(cropr_obj, "class") <- NULL

    dplyr::bind_rows(cropr_obj, .id = .id)
  } else {
    dplyr::bind_rows(..., .id = .id)
  }
}

#' Bind simulation list into dataframe
#'
#' @description `r lifecycle::badge("deprecated")`
#'
#' @examples
#' \dontrun{
#' bind_rows_sim(sim)
#' # ->
#' bind_rows(sim)
#' }
#'
#' @keywords internal
#'
#' @export
bind_rows_sim <- function(...) {
  lifecycle::deprecate_warn(
    "0.8.0",
    "bind_rows_sim()",
    "bind_rows()"
  )
  bind_rows(...)
}

#' Split a data.frame into a list of data.frames per situation
#'
#' @description Internal helper shared by [split_df2sim()] and
#' [split_df2obs()].
#'
#' @param df A data.frame or tibble with a `situation` column.
#' @param class Class to set on the resulting list, or `NULL` for none.
#'
#' @return A named list of `data.frame`, one per situation, in the order of
#'  first appearance in `df`. Columns that are all `NA` within a situation are
#'  removed.
#'
#' @importFrom tidyselect vars_select_helpers
#' @import dplyr
#' @import tibble
#'
#' @keywords internal
#' @noRd
split_df2cropr <- function(df, class = NULL) {
  res <- split(df, f = df$situation, drop = TRUE, lex.order = TRUE)
  res <- res[unique(df$situation)] # reorder the list as the original one

  # remove columns full of NA
  res <- lapply(res, function(y) {
    y %>%
      select(tidyselect::vars_select_helpers$where(\(x) !all(is.na(x)))) %>%
      select(-"situation") %>%
      remove_rownames()
  })

  if (!is.null(class)) {
    attr(res, "class") <- class
  }

  res
}

#' Split data.frame into Cropr format
#'
#' @description Split a row-binded data.frame (or tibble) into a Cropr format
#' simulation list.
#'
#' @param df  A single data.frame or tibble containing simulation results
#' (as created by [bind_rows()]).
#' MUST include `Date`and `situation` columns.
#'
#' @param add_cropr_attr A logical to indicate if the `cropr_simulation` class
#'  must be added to the resulting variable (optional, default value = TRUE).
#'  For observed data, use [split_df2obs()] instead.
#'
#' @return A named list of `data.frame` for each situation, having the class
#'  `cropr_simulation`.
#'
#' @seealso bind_rows, split_df2obs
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
#'
#' df <- bind_rows(sim)
#' split_df2sim(df)
#' }
split_df2sim <- function(df, add_cropr_attr = TRUE) {
  split_df2cropr(df, if (add_cropr_attr) "cropr_simulation")
}

#' Split data.frame into Cropr observation format
#'
#' @description Split a row-binded data.frame (or tibble) of observations into
#' a Cropr format observation list.
#'
#' @param df A single data.frame or tibble containing observations
#' (as created by [bind_rows()]).
#' MUST include `Date` and `situation` columns.
#'
#' @param add_cropr_attr A logical to indicate if the `cropr_observation` class
#'  must be added to the resulting variable (optional, default value = TRUE).
#'
#' @return A named list of `data.frame` for each situation, having the class
#'  `cropr_observation`. Columns that are all `NA` within a situation are
#'  removed, so each situation keeps only its observed variables.
#'
#' @details The `cropr_observation` class lets [bind_rows()] add the
#'  `situation` column without giving `.id`.
#'
#' @seealso bind_rows, split_df2sim
#'
#' @export
#'
#' @examples
#' \dontrun{
#' workspace <- system.file(file.path("extdata", "stics_example_1"),
#'   package = "CroPlotR"
#' )
#' obs <- SticsRFiles::get_obs(workspace = workspace)
#'
#' df <- bind_rows(obs, .id = "situation")
#' split_df2obs(df)
#' }
split_df2obs <- function(df, add_cropr_attr = TRUE) {
  split_df2cropr(df, if (add_cropr_attr) "cropr_observation")
}
