library(testthat)
library(BAMexploreR)
library(terra)

# Test that an invalid version triggers an error
test_that("bam_get_bcr handles case-sensitive and whitespace issues with version input", {
  expect_error(bam_get_bcr(" V4 "), "Invalid version argument. Must be either 'v4' or 'v5'.")
  expect_error(bam_get_bcr("v 4"), "Invalid version argument. Must be either 'v4' or 'v5'.")
  expect_error(bam_get_bcr(version = "invalid_version"), "Invalid version argument. Must be either 'v4' or 'v5'.")
})


# Test that the result of v4 is a list, and contains 'subUnits' and 'map'
test_that("bam_get_bcr works with default parameters (v4)", {
  result <- bam_get_bcr(version = "v4")
  expect_type(result, "character")
})


# Test that the result of v5 is a list, and contains 'subUnits' and 'map'
test_that("bam_get_bcr returns default when extent is not provided", {
  result <- bam_get_bcr(version = "v5")
  expect_type(result, "character")
  expect_true(identical(result, c("can3","can5","can9","can10","can11","can12","can13","can14","can4-0","can4-4","can4-3","can71", "can72","can73",
                                  "can74","can75","can76","can77-0", "can77-1", "usa2","usa5","usa9","usa10","usa11","usa12","usa13","usa14","usa23",
                                  "usa28","usa30","usa4-0",  "usa4-1",  "usa4-2",  "Canada",  "Alaska",  "Lower48"))
  )
  result <- bam_get_bcr(version = "v4")
  expect_true(identical(result, c("can4", "can5", "can9", "can10", "can11", "can12", "can13", "can14",
                                  "can60", "can61", "can70", "can71", "can80", "can81", "can82", "can83", "Canada"))
  )
})


# Test that the function works with user-defined extent (in 'extdata')
test_that("bam_get_bcr works with user-defined extent (v4)", {
  ext <- vect(system.file("extdata", "BAM_BCRNMv4_3978.shp", package = "BAMexploreR"))
  ext <- ext[1]
  result <- bam_get_bcr(version = "v4", ext = ext)
  expect_type(result, "character")
  expect_true(any(result %in% "can4", "can5", "can9", "can10", "can11", "can12", "can13", "can14",
                  "can60", "can61", "can70", "can71", "can80", "can81", "can82", "can83"))
})


# Test that the function cannot works with user-defined extent (in 'extdata') with NULL CRS
test_that("bam_get_bcr returns error with missing CRS in extent", {
  ext <- vect(system.file("extdata", "BAM_BCRNMv4_3978.shp", package = "BAMexploreR"))
  crs(ext) <- ""
  expect_error(bam_get_bcr(version = "v4", ext = ext), "CRS is missing or empty.")
})


# Test that the function shows NULL result on non-valid area
test_that("bam_get_bcr returns empty subUnits when ext has no intersections", {
  non_intersecting_ext <- terra::ext(-3200000, -2800000, 1500000, 1700000)
  non_intersecting_vect <- terra::vect(non_intersecting_ext, crs = crs("EPSG:3978"))
  result <- bam_get_bcr(version = "v4", ext = non_intersecting_vect)
  expect_equal(length(result), 0)
})


# Test that mosaic = FALSE drops the national regions and keeps every subregion
test_that("bam_get_bcr with mosaic = FALSE returns subregions only", {
  national <- c("Canada", "Alaska", "Lower48")
  for (v in c("v4", "v5")) {
    all_bcr <- bam_get_bcr(version = v)
    sub_bcr <- bam_get_bcr(version = v, mosaic = FALSE)
    expect_false(any(sub_bcr %in% national))
    expect_identical(sub_bcr, setdiff(all_bcr, national))
  }

  # Same with an extent: the vignette area intersects can72, can76 and Canada
  aoi <- vect(system.file("extdata", "vignette_poly_3978.shp", package = "BAMexploreR"))
  expect_identical(bam_get_bcr("v5", ext = aoi), c("can72", "can76", "Canada"))
  expect_identical(bam_get_bcr("v5", ext = aoi, mosaic = FALSE), c("can72", "can76"))
})


# Test that the subregions from mosaic = FALSE are accepted by bam_predictor_importance()
test_that("bam_get_bcr(mosaic = FALSE) output works with bam_predictor_importance", {
  aoi <- vect(system.file("extdata", "vignette_poly_3978.shp", package = "BAMexploreR"))
  bcr <- bam_get_bcr("v5", ext = aoi, mosaic = FALSE)
  result <- bam_predictor_importance(species = "OSFL", bcr = bcr, group = "bcr",
                                     version = "v5", plot = FALSE)
  expect_s3_class(result, "data.frame")
  expect_gt(nrow(result), 0)
})




