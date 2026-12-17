# Extracted from test-speciesLayersDataYear.R:25

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "Biomass.core", path = "..")
attach(test_env, warn.conflicts = FALSE)

# test -------------------------------------------------------------------------
studyArea <- terra::vect("POLYGON ((0 0, 960 0, 960 960, 0 960, 0 0))", crs = "EPSG:3978")
sufficientLight <- data.frame(speciesshadetolerance = 1:5, X0 = 1, X1 = 0, X2 = 0, X3 = 0,
                                X4 = 0, X5 = 0)
sppEquiv <- LandR::sppEquivalencies_CA[LandR %in% c("Pice_mar", "Popu_tre")]
known <- c(names(formals(LandR::prepSpeciesLayers_SCANFI)), "studyArea", "rasterToMatch",
             "studyAreaName")
captured <- new.env()
mockSCANFI <- function(...) {
    captured$args <- list(...)
    stop("prepSpeciesLayers_SCANFI mock reached")
  }
local_mocked_bindings(prepSpeciesLayers_SCANFI = mockSCANFI, .package = "LandR")
local_mocked_bindings(prepSpeciesLayers_SCANFI = mockSCANFI)
