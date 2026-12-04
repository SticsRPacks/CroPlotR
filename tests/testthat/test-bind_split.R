# Loading the inputs (see test-plot to reproduce the data)
load("_inputs/sim_obs.RData")

test_that("bind_rows", {
  sim_bind <- bind_rows(sim)
  expect_s3_class(sim_bind, "data.frame")
  expect_equal(nrow(sim_bind), 1240)
  expect_equal(
    sort(unique(sim_bind$situation)),
    c(
      "IC_Wheat_Pea_2005-2006_N0", "SC_Pea_2005-2006_N0",
      "SC_Wheat_2005-2006_N0"
    )
  )
})

test_that("split_df2sim", {
  expect_identical(sim, split_df2sim(bind_rows(sim)))
  # hum for obs results can be in different orders ...
  # (since generally different variables are observed for the different
  # situations and bind_rows gather them ...)
  expect_equal(
    obs$`SC_Pea_2005-2006_N0`,
    split_df2sim(bind_rows(obs, .id = "situation"),
      add_cropr_attr = FALSE
    )$`SC_Pea_2005-2006_N0`[names(obs$`SC_Pea_2005-2006_N0`)]
  )
  expect_equal(
    obs$`SC_Wheat_2005-2006_N0`,
    split_df2sim(bind_rows(obs, .id = "situation"),
      add_cropr_attr = FALSE
    )$`SC_Wheat_2005-2006_N0`[names(obs$`SC_Wheat_2005-2006_N0`)]
  )
  expect_equal(
    obs$`IC_Wheat_Pea_2005-2006_N0`,
    split_df2sim(bind_rows(obs, .id = "situation"),
      add_cropr_attr = FALSE
    )$`IC_Wheat_Pea_2005-2006_N0`[names(obs$`IC_Wheat_Pea_2005-2006_N0`)]
  )
})

# Observations may come with or without the cropr_observation class (e.g.
# depending on the SticsRFiles version), so test both
obs_plain <- unclass(obs)
obs_class <- structure(obs_plain, class = "cropr_observation")
obs_inputs <- list(plain = obs_plain, class = obs_class)

test_that("bind_rows on observations with and without class", {
  ref <- bind_rows(obs_plain, .id = "situation")
  expect_s3_class(ref, "data.frame")
  expect_true("situation" %in% names(ref))
  expect_setequal(unique(ref$situation), names(obs))

  # with an explicit .id, both give the same result
  for (input in names(obs_inputs)) {
    expect_equal(
      bind_rows(obs_inputs[[input]], .id = "situation"), ref,
      info = input
    )
  }

  # without .id, only the classed observations get the situation column
  expect_equal(bind_rows(obs_class), ref)
  expect_false("situation" %in% names(bind_rows(obs_plain)))
})

test_that("split_df2obs on observations with and without class", {
  for (input in names(obs_inputs)) {
    df <- bind_rows(obs_inputs[[input]], .id = "situation")
    obs_split <- split_df2obs(df)

    expect_s3_class(obs_split, "cropr_observation")
    expect_identical(names(obs_split), names(obs), info = input)
    # column order can differ (see above), so compare on the original columns
    for (sit in names(obs)) {
      expect_equal(
        obs_split[[sit]][names(obs[[sit]])], obs_plain[[sit]],
        info = paste(input, sit)
      )
    }

    expect_false(
      inherits(split_df2obs(df, add_cropr_attr = FALSE), "cropr_observation"),
      info = input
    )
  }
})

test_that("bind_rows and split_df2obs round trip", {
  for (input in names(obs_inputs)) {
    obs_split <- split_df2obs(bind_rows(obs_inputs[[input]], .id = "situation"))
    # the result has the class, so no .id is needed to bind it back
    expect_equal(
      bind_rows(obs_split),
      bind_rows(obs_split, .id = "situation"),
      info = input
    )
    expect_identical(
      split_df2obs(bind_rows(obs_split)), obs_split,
      info = input
    )
  }
})
