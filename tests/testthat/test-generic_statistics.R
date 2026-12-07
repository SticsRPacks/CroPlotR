# Loading the inputs (see test-plot to reproduce the data)
load("_inputs/sim_obs.RData")

test_that("format of statistics", {
  df_stats <-
    statistics(
      sim = sim$`IC_Wheat_Pea_2005-2006_N0`,
      obs = obs$`IC_Wheat_Pea_2005-2006_N0`,
      all_situations = FALSE
    )
  expect_true(is.data.frame(df_stats))
  expect_equal(ncol(df_stats), 39)
  expect_equal(nrow(df_stats), 2)
  expect_equal(df_stats$n_obs, c(8, 10))
})

test_that("statistics with no obs return NULL", {
  df_stats <-
    statistics(
      sim = sim$`IC_Wheat_Pea_2005-2006_N0`, obs = NULL,
      all_situations = FALSE
    )
  expect_true(is.null(df_stats))
})

test_that("statistics summary: one group", {
  # when computing statistics for each situation one by one
  df_stats <- summary(stics_1 = sim, obs = obs, all_situations = FALSE)
  expect_true(is.data.frame(df_stats))
  expect_equal(ncol(df_stats), 41)
  expect_equal(nrow(df_stats), 6)
  expect_equal(unique(df_stats$group), "stics_1")
  expect_equal(length(unique(df_stats$situation)), 3)

  # when computing statistics for all situations simultaneously
  df_stats <- summary(stics_1 = sim, obs = obs, all_situations = TRUE)
  expect_true(is.data.frame(df_stats))
  expect_equal(ncol(df_stats), 41)
  expect_equal(nrow(df_stats), 2)
  expect_equal(unique(df_stats$group), "stics_1")
  expect_equal(length(unique(df_stats$situation)), 1)
})


test_that("statistics summary: three groups", {
  # when computing statistics for each situation one by one
  df_stats <- summary(
    stics_1 = sim, stics_2 = sim, stics_3 = sim, obs = obs,
    all_situations = FALSE
  )
  expect_true(is.data.frame(df_stats))
  expect_equal(ncol(df_stats), 41)
  expect_equal(nrow(df_stats), 18)
  expect_equal(unique(df_stats$group), paste0("stics_", 1:3))
  expect_equal(length(unique(df_stats$situation)), 3)

  # when computing statistics for all situations simultaneously
  df_stats <- summary(
    stics_1 = sim, stics_2 = sim, stics_3 = sim, obs = obs,
    all_situations = TRUE
  )
  expect_true(is.data.frame(df_stats))
  expect_equal(ncol(df_stats), 41)
  expect_equal(nrow(df_stats), 6)
  expect_equal(unique(df_stats$group), paste0("stics_", 1:3))
  expect_equal(length(unique(df_stats$situation)), 1)
})

test_that("statistics summary: sole crop with Dominance in one group only", {
  # Only one group has a (single valued) Dominance column for the sole crops,
  # binding the groups must not detect them as mixtures:
  sim_dom <- sim
  sim_dom$`SC_Pea_2005-2006_N0`$Dominance <- "0"
  sim_dom$`SC_Wheat_2005-2006_N0`$Dominance <- "0"

  df_stats <- summary(
    stics_1 = sim, stics_2 = sim_dom, obs = obs,
    all_situations = FALSE
  )
  df_ref <- summary(
    stics_1 = sim, stics_2 = sim, obs = obs,
    all_situations = FALSE
  )
  expect_equal(df_stats, df_ref)
})


test_that("statistics summary: no obs", {
  sim_only <- c("mean_sim", "sd_sim", "CV_sim")

  ## when computing statistics for each situation one by one
  df_stats <- summary(stics_1 = sim, obs = NULL, all_situations = FALSE)
  expect_true(is.data.frame(df_stats))
  expect_s3_class(df_stats, "statistics")
  expect_equal(
    colnames(df_stats),
    c("group", "situation", "variable", sim_only)
  )
  # 3 situations x 2 variables (lai_n, masec_n):
  expect_equal(nrow(df_stats), 6)
  expect_equal(length(unique(df_stats$situation)), 3)

  # obs can be omitted:
  expect_equal(summary(stics_1 = sim, all_situations = FALSE), df_stats)
  expect_no_error(summary(sim))

  # computed on all simulated dates:
  pea <- df_stats[df_stats$situation == "SC_Pea_2005-2006_N0" &
    df_stats$variable == "lai_n", ]
  pea_lai <- sim$`SC_Pea_2005-2006_N0`$lai_n
  expect_equal(pea$mean_sim, mean(pea_lai, na.rm = TRUE))
  expect_equal(pea$sd_sim, sd(pea_lai, na.rm = TRUE))

  df_stats <- summary(
    stics_1 = sim, stics_2 = sim, obs = NULL,
    all_situations = FALSE
  )
  expect_true(is.data.frame(df_stats))
  expect_equal(nrow(df_stats), 12)
  expect_equal(unique(df_stats$group), c("stics_1", "stics_2"))

  # Observations from one USM are missing only:
  obs$`SC_Wheat_2005-2006_N0` <- NULL
  df_stats <- summary(stics_1 = sim, obs = obs, all_situations = FALSE)
  expect_true(is.data.frame(df_stats))
  expect_equal(nrow(df_stats), 4)
  expect_true(all(unique(df_stats$situation) %in%
    c("IC_Wheat_Pea_2005-2006_N0", "SC_Pea_2005-2006_N0")))


  ## when computing statistics for all situations simultaneously
  df_stats <- summary(stics_1 = sim, obs = NULL, all_situations = TRUE)
  expect_true(is.data.frame(df_stats))
  expect_equal(nrow(df_stats), 2)
  expect_equal(unique(df_stats$situation), "all_situations")
  all_lai <- unlist(lapply(unclass(sim), function(x) x$lai_n))
  expect_equal(
    df_stats$mean_sim[df_stats$variable == "lai_n"],
    mean(all_lai, na.rm = TRUE)
  )

  df_stats <- summary(
    stics_1 = sim, stics_2 = sim, obs = NULL,
    all_situations = TRUE
  )
  expect_true(is.data.frame(df_stats))
  expect_equal(nrow(df_stats), 4)

  # Observations from one USM are missing only:
  obs$`SC_Wheat_2005-2006_N0` <- NULL
  df_stats <- summary(stics_1 = sim, obs = obs, all_situations = TRUE)
  expect_true(is.data.frame(df_stats))
  expect_equal(nrow(df_stats), 2)
  expect_equal(unique(df_stats$situation), c("all_situations"))
})

test_that("statistics summary: no obs with explicit stats", {
  # Statistics that need obs are dropped with a warning:
  expect_warning(
    df_stats <- summary(sim, stats = c("mean_sim", "RMSE")),
    "cannot be computed"
  )
  expect_equal(
    colnames(df_stats),
    c("group", "situation", "variable", "mean_sim")
  )
  expect_equal(nrow(df_stats), 2)

  # Only statistics that need obs: empty result
  expect_warning(
    df_stats <- summary(sim, stats = c("RMSE", "R2")),
    "cannot be computed"
  )
  expect_true(is.data.frame(df_stats))
  expect_equal(nrow(df_stats), 0)

  # Asking all statistics gives no warning:
  expect_no_warning(summary(sim, stats = "all", verbose = FALSE))
})

test_that("statistics summary: observations only", {
  obs_only <- c("n_obs", "mean_obs", "sd_obs", "CV_obs")
  obs_c <- obs
  class(obs_c) <- "cropr_observation"

  ## per situation
  df_stats <- summary(obs_c, all_situations = FALSE, verbose = FALSE)
  expect_s3_class(df_stats, "statistics")
  expect_equal(
    colnames(df_stats),
    c("group", "situation", "variable", obs_only)
  )
  expect_equal(unique(df_stats$group), "Version_1")
  expect_equal(unique(df_stats$situation), names(obs))

  # computed on all observed dates:
  pea <- df_stats[df_stats$situation == "SC_Pea_2005-2006_N0" &
    df_stats$variable == "lai_n", ]
  pea_lai <- obs$`SC_Pea_2005-2006_N0`$lai_n
  expect_equal(pea$n_obs, sum(!is.na(pea_lai)))
  expect_equal(pea$mean_obs, mean(pea_lai, na.rm = TRUE))
  expect_equal(pea$sd_obs, sd(pea_lai, na.rm = TRUE))

  ## all situations, two groups
  df_stats <- summary(obs1 = obs_c, obs2 = obs_c, verbose = FALSE)
  expect_equal(unique(df_stats$situation), "all_situations")
  expect_equal(unique(df_stats$group), c("obs1", "obs2"))
  all_lai <- unlist(lapply(obs, function(x) x$lai_n))
  expect_equal(
    df_stats$mean_obs[df_stats$group == "obs1" & df_stats$variable == "lai_n"],
    mean(all_lai, na.rm = TRUE)
  )

  ## statistics that need simulations are dropped with a warning
  expect_warning(
    df_stats <- summary(obs_c, stats = c("mean_obs", "RMSE")),
    "cannot be computed"
  )
  expect_equal(
    colnames(df_stats),
    c("group", "situation", "variable", "mean_obs")
  )
  expect_no_warning(summary(obs_c, stats = "all", verbose = FALSE))

  # works with split_df2obs():
  obs_split <- split_df2obs(bind_rows(obs, .id = "situation"))
  expect_equal(
    summary(obs_split, verbose = FALSE)$mean_obs,
    summary(obs_c, verbose = FALSE)$mean_obs
  )
})

if (as.integer(R.version$major) < 4) {
  # IF R version is lower than 4.0.0, use stringsAsFactors = FALSE to match the
  # reference produced with R >= 4.0.0 with stringsAsFactors = FALSE as default
  options(stringsAsFactors = FALSE)
  on.exit(options(stringsAsFactors = TRUE))
}

test_that("statistical criteria", {
  # Each criterion is stored as a vector in "test_stats.RData"
  df_stats <- summary(stics_1 = sim, obs = obs)
  df_stats[, -c(1:3, ncol(df_stats))] <- round(df_stats[, -c(
    1:3,
    ncol(df_stats)
  )], 5)
  # To update the reference, make the test locally, and use snapshot_accept()
  # Careful, accept only if the new reference is better than the old one and you
  # know what you are doing.
  expect_snapshot_value(df_stats, style = "json2")
})

if (as.integer(R.version$major) < 4) {
  options(stringsAsFactors = TRUE)
}
