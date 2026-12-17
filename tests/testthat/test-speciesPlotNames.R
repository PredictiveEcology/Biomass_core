## With sppEquivPlotCol other than "LandR", the colour vector is named with display names
## (e.g. "Black spruce"), so the plotted species column must hold the same names or ggplot
## fills every group grey and drops the legend.
library(data.table)

sppEquiv <- data.table(LandR = c("Pice_mar", "Pinu_ban"),
                       EN_generic_full = c("Black spruce", "Jack pine"))
species <- data.table(speciesCode = c("Pice_mar", "Pinu_ban"), species = c("Pice_mar", "Pinu_ban"))
sbs <- data.table(speciesCode = rep(c("Pice_mar", "Pinu_ban"), each = 2), year = rep(1:2, 2),
                  BiomassBySpecies = c(1, 2, 3, 4))

test_that("plotted species names match the colour vector names", {
  cols <- c("Black spruce" = "#112233", "Jack pine" = "#445566")
  df <- speciesPlotNames(sbs, species, sppEquiv, "EN_generic_full")
  expect_true(all(df$species %in% names(cols)))
  expect_identical(sbs$speciesCode, rep(c("Pice_mar", "Pinu_ban"), each = 2)) ## input unchanged
  expect_false("species" %in% names(sbs))
  ## the fill colours ggplot builds are the ones given, not grey (NA)
  gg <- ggplot2::ggplot_build(speciesBiomassPlot(df, cols = cols, y = "BiomassBySpecies", species = "species"))
  expect_setequal(gg$data[[1]]$fill, unname(cols))
})

test_that("with 'LandR' the names are the species codes", {
  df <- speciesPlotNames(sbs, species, sppEquiv, "LandR")
  expect_identical(df$species, sbs$speciesCode)
})
