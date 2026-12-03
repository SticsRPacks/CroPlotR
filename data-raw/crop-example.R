# Run from the package root. The archived bundle contains the original STICS
# imports, the illustrative +10% run and the illustrative observation SDs.
source_data <- new.env()
load("inst/extdata/readme_sim_obs_example.RData", envir = source_data)

variables <- c(
  lai_n = "leaf_area_index", masec_n = "aboveground_biomass",
  mafruit = "harvested_organ_biomass", resmes = "soil_water"
)
situations <- c(
  "SC_Pea_2005-2006_N0" = "Pea", "SC_Wheat_2005-2006_N0" = "Wheat",
  "IC_Wheat_Pea_2005-2006_N0" = "Wheat and pea",
  demo_Wheat1 = "Wheat", demo_BareSoil2 = "Bare soil",
  demo_maize3 = "Maize"
)
plants <- c(ble = "Wheat", poi = "Pea", snu = "Bare soil", mai = "Maize")

prepare <- function(tables) {
  result <- lapply(tables, function(df) {
    selected <- intersect(names(variables), names(df))
    df <- df[c("Date", selected, intersect(c("Plant", "Dominance"), names(df)))]
    names(df)[match(selected, names(df))] <- variables[selected]
    df$Plant <- unname(plants[df$Plant])
    df
  })
  names(result) <- unname(situations[names(tables)])
  class(result) <- class(tables)
  result
}

objects <- c(
  sim_baseline = "sim", sim_alternative = "sim2", obs = "obs",
  obs_sd = "obs_sd", sim_rotation = "sim_rot",
  sim_intercrop = "sim_intercrop", obs_intercrop = "obs_intercrop"
)
example <- lapply(objects, function(name) prepare(source_data[[name]]))
# For comparisons across management systems, each species in the mixture is
# a separate situation with its own matching measurements. Keep the original
# two-species tables for examples that plot the intercrop as one stand.
for (crop in c("Wheat", "Pea")) {
  situation <- paste(crop, "in intercrop")
  select_crop <- function(df) {
    df[df$Plant == crop, setdiff(names(df), "Dominance"), drop = FALSE]
  }
  sim <- select_crop(example$sim_intercrop[[1]])
  obs <- select_crop(example$obs_intercrop[[1]])
  example$sim_baseline[[situation]] <- sim
  example$obs[[situation]] <- obs
  quantities <- c("leaf_area_index", "aboveground_biomass", "harvested_organ_biomass")
  sim[quantities] <- sim[quantities] * 1.1
  obs[quantities] <- obs[quantities] * 0.2
  example$sim_alternative[[situation]] <- sim
  example$obs_sd[[situation]] <- obs
}
saveRDS(example, "inst/extdata/crop-example.rds", version = 2)
