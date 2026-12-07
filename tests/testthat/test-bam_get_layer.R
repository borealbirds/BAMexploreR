library(testthat)
library(BAMexploreR)
library(terra)


  # Test that function throws error if `destfolder` is missing
  test_that("bam_get_layer throws error if destfolder is missing", {
    expect_error(bam_get_layer(version = "v4", spList = "BAOR"),
                 "You must provide an output path to store downloaded rasters.")
  })

  test_that("message is shown for invalid species", {
    # The invalid species is reported, then the call stops: no species is left
    expect_message(
      expect_error(
        bam_get_layer(version = "v4", spList = "BBBB", destfolder = tempdir()),
        "No layer can be downloaded"
      ),
      "aren't available for processing: BBBB"
    )
  })

  # Test error handling for invalid version
  test_that("bam_get_layer throws error with invalid version", {
    expect_error(bam_get_layer(version = "invalid_version", spList = "BAOR", destfolder = tempdir()),
                 "Model version doesn't exist.")
  })

  # Test the basic functionality with mock data
  test_that("bam_get_layer downloads raster", {
    result <- bam_get_layer(version = "v4", spList = "BAOR", destfolder = tempdir())
    expect_type(result, "list")
    expect_true("BAOR" %in% names(result))
    expect_s4_class(result$BAOR, "SpatRaster")
  })

  ## ext
  # Test ext has projection
  test_that("function stops if ext has no CRS", {
    # Create a simple SpatVect without CRS
    coords <- matrix(c(0, 0, 10000, 0, 10000, 10000, 0, 10000, 0, 0), ncol = 2, byrow = TRUE)

    p <- vect(list(coords), type = "polygons")
    crs(p) <- ""  # Remove CRS

    # Now expect your function to fail
    expect_error(
      bam_get_layer("v4", "BAOR", destfolder = tempdir(), crop_ext = p),  # Replace with your function name
      "CRS of crop_ext is missing or empty."
    )
  })


  test_that("bam_get_layer rejects invalid years", {
    # Invalid years should throw an error
    expect_error(
      bam_get_layer(version = "v5", spList = "BAOR", destfolder = tempdir(), year = 1999),
      "Only 2020 predictions are currently available"
    )
  })

  test_that("bam_get_layer accepts valid years", {
    allowed_years <- "2020"

    for (yr in allowed_years) {
      expect_no_error(  # If using testthat < 3.1.0, use expect_silent()
        bam_get_layer(version = "v5", spList = "BTNW", destfolder = tempdir(), year = yr)
      )
    }
  })

  test_that("bam_get_layer skips species not in bam_spp_list", {
    valid_species <- bam_spp_list(version="v5")

    # Pick a valid species and an invalid one
    good_species <- valid_species[1]
    bad_species <- "FAKE_SPECIES"

    # The invalid species is reported and skipped; the valid one is downloaded
    expect_message(
      result <- bam_get_layer(
        spList = c(good_species, bad_species),
        version = "v5",
        destfolder = tempdir(),
        year = 2020
      ),
      "aren't available for processing: FAKE_SPECIES"
    )
    expect_identical(names(result), good_species)
  })

  test_that("bam_get_layer accepts only valid species", {
    valid_species <- bam_spp_list(version = "v5")[1:3]  # first 3 valid species

    expect_no_error(  # If using older testthat, use expect_silent()
      bam_get_layer(
        version = "v5",
        spList = valid_species,
        destfolder = tempdir(),
        year = 2020
      )
    )
  })
