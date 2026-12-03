# Run from the package root. The archived bundle contains the original STICS
# imports, the illustrative +10% run and the illustrative observation SDs.
source_data <- new.env()
load("inst/extdata/readme_sim_obs_example.RData", envir = source_data)

variables <- c(lai_n = "leaf_area_index", masec_n = "aboveground_biomass",
               mafruit = "harvested_organ_biomass", resmes = "soil_water")
situations <- c("SC_Pea_2005-2006_N0" = "Pea", "SC_Wheat_2005-2006_N0" = "Wheat",
                "IC_Wheat_Pea_2005-2006_N0" = "Wheat and pea",
                demo_Wheat1 = "Wheat", demo_BareSoil2 = "Bare soil",
                demo_maize3 = "Maize")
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

objects <- c(sim_baseline = "sim", sim_alternative = "sim2", obs = "obs",
             obs_sd = "obs_sd", sim_rotation = "sim_rot",
             sim_intercrop = "sim_intercrop", obs_intercrop = "obs_intercrop")
example <- lapply(objects, function(name) prepare(source_data[[name]]))
saveRDS(example, "inst/extdata/crop-example.rds", version = 2)
