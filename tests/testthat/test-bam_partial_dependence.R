library(testthat)
library(BAMexploreR)

# -------------------------------------------------
# Test: bam_partial_dependence returns a ggplot for continuous predictors
# -------------------------------------------------
test_that("bam_partial_dependence returns ggplot object for continuous predictor", {
  p <- bam_partial_dependence(
    species = "OVEN",
    bcr = "can12",
    predictor = "SCANFIheight_1km",
    version = "v5",
    colour = "purple"
  )
  expect_s3_class(p, "ggplot")
})

# -------------------------------------------------
# Test: bam_partial_dependence runs silently
# -------------------------------------------------
test_that("bam_partial_dependence runs silently without warnings", {
  expect_silent(
    bam_partial_dependence(
      species = "PUFI",
      bcr = "can10",
      predictor = "ERATavesm_1km",
      version = "v5"
    )
  )
})

# -------------------------------------------------
# Test: bam_partial_dependence errors for invalid inputs
# -------------------------------------------------
test_that("bam_partial_dependence stops for invalid species, BCR, or predictor", {
  expect_warning(
    expect_error(
      bam_partial_dependence(
        species = "NONEXISTENT",
        bcr = "can12",
        predictor = "SCANFIheight_1km"
      )
    ),
    "nonexistent not found in spp_tbl. Returning NA."
  )

  expect_error(
    bam_partial_dependence(
      species = "OVEN",
      bcr = 999,
      predictor = "SCANFIheight_1km"
    )
  )

  expect_error(
    bam_partial_dependence(
      species = "OVEN",
      bcr = "can12",
      predictor = "NONEXISTENT"
    )
  )
})

# -------------------------------------------------
# Test: bam_partial_dependence explains why a curve is missing
# -------------------------------------------------
test_that("bam_partial_dependence explains why a curve is missing", {
  expect_error(
    bam_partial_dependence(
      species = "AMRO",
      bcr = "can12",
      predictor = "SCANFIheight_1km"
    ),
    "not yet available for AMRO"
  )

  expect_error(
    bam_partial_dependence(
      species = "CAWA",
      bcr = "can60",
      predictor = "SCANFIprcD_1km"
    ),
    "'can60' is not a v5 BCR"
  )

  expect_error(
    bam_partial_dependence(
      species = "CAWA",
      bcr = "can9",
      predictor = "SCANFIprcD_1km"
    ),
    "CAWA was not modelled in can9"
  )

  expect_error(
    bam_partial_dependence(
      species = "CAWA",
      bcr = "can72",
      predictor = "NONEXISTENT"
    ),
    "'NONEXISTENT' is not a predictor in the CAWA x can72 model"
  )

  expect_error(
    bam_partial_dependence(
      species = "CAWA",
      bcr = "can72",
      predictor = "mTPI_1km"
    ),
    "No curve is stored for mTPI_1km"
  )
})

test_that("bam_partial_dependence reports that archived models are unsupported", {
  expect_error(
    bam_partial_dependence(
      species = "OVEN",
      bcr = "BCR12",
      predictor = "SCANFIheight_1km",
      version = "v4"
    ),
    "available only for the current models",
    fixed = TRUE
  )
})

# -------------------------------------------------
# Optional: Test color argument propagates
# -------------------------------------------------
test_that("bam_partial_dependence accepts color argument", {
  p <- bam_partial_dependence(
    species = "PISI",
    bcr = "can71",
    predictor = "StandardDormancy_1km",
    colour = "red"
  )
  expect_s3_class(p, "ggplot")
})
