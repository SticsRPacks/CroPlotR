test_that("a single matched observation renders without a regression", {
  dates <- as.Date("2024-01-01") + 0:2
  sim <- structure(list(Field = data.frame(Date = dates, AZnit_5 = 1:3)),
                   class = "cropr_simulation")
  obs <- list(Field = data.frame(Date = dates[2], AZnit_5 = 2))

  p <- plot(sim, obs = obs, type = "scatter", var = "AZnit(5)")[[1]]
  built <- ggplot2::ggplot_build(p)
  expect_identical(as.character(built$layout$layout$var), "AZnit_5")
  expect_equal(nrow(built$data[[1]]), 1L)
  expect_false(any(vapply(p$layers, function(layer) {
    inherits(layer$stat, "StatSmooth")
  }, logical(1))))
})

test_that("partial observation SDs retain points and draw available bars", {
  dates <- as.Date("2024-01-01") + 0:2
  values <- data.frame(Date = dates, nitrogen = 1:3, biomass = 4:6)
  sim <- structure(list(Field = values), class = "cropr_simulation")
  obs <- list(Field = values)
  obs_sd <- list(Field = data.frame(Date = dates, biomass = c(NA, 0.1, NA)))

  p <- plot(sim, obs = obs, obs_sd = obs_sd, type = "scatter")[[1]]
  built <- ggplot2::ggplot_build(p)
  expect_equal(nrow(built$data[[1]]), 6L)
  bars <- built$data[[length(built$data)]]
  expect_equal(sum(is.finite(bars$xmin) & is.finite(bars$xmax)), 1L)

  p <- plot(sim, obs = obs, obs_sd = obs_sd, type = "scatter",
            var = "nitrogen")[[1]]
  expect_equal(nrow(ggplot2::ggplot_build(p)$data[[1]]), 3L)
})

test_that("extracting a singleton facet drops the empty fit", {
  dates <- as.Date("2024-01-01") + 0:2
  values <- data.frame(Date = dates, nitrogen = 1:3, biomass = 4:6)
  sim <- structure(list(Field = values), class = "cropr_simulation")
  obs <- list(Field = transform(values, nitrogen = c(NA, 2, NA)))

  plots <- plot(sim, obs = obs, type = "scatter")
  nitrogen <- extract_plot(plots, var = "nitrogen")[[1]]
  expect_equal(nrow(ggplot2::ggplot_build(nitrogen)$data[[1]]), 1L)

  out_dir <- tempfile()
  dir.create(out_dir)
  save_plot_pdf(plots, out_dir = out_dir)
  expect_true(file.exists(file.path(out_dir, "Graphs.pdf")))
})
