library(tibble)
library(readxl)
library(dplyr)
library(usethis)
###############################################################
### create 1st internal data: URL for version 4/5
###############################################################
# version URL data file
# url:     folder holding the prediction rasters
# results: results workbook; its `species` sheet is the only source of the
#          species metadata (edit it there, never in this package)
cloud_root <- "https://cloud.borealbirds.ca/LandbirdModel"
version.url <- tibble(
  version = c("v4",
              "v5"),
  url = paste0(cloud_root, "/", version, "/predictions"),
  results = paste0(cloud_root, "/", version, "/BAM", toupper(version), "-results.xlsx")
)

###############################################################
### create 2nd internal data: species metadata for available model releases
###############################################################
# spp_tbl is generated from the `species` sheet of the cloud workbooks. After a
# workbook is modified, rerun this script and commit the updated .rda files.

# guild columns, also exported as guild_opt
guild_opt <- c("COSEWIC",
               "Cavity_Birds",
               "Waterfowl",
               "Marine_Birds",
               "Shorebirds",
               "Wetland_Birds",
               "Birds_of_Prey",
               "Forest_Birds",
               "Grassland_Birds",
               "Aerial_Insectivores",
               "Arctic_Birds",
               "Long_Distance_Migrants")

# Download the species sheet of one model release and harmonize column names
read_species <- function(release, required) {
  workbook_url <- version.url$results[version.url$version == release]
  tmp <- tempfile(fileext = ".xlsx")
  on.exit(unlink(tmp))
  download.file(workbook_url, tmp, mode = "wb", quiet = TRUE)

  spp <- read_excel(tmp, sheet = "species", na = c("", "NA")) |>
    rename(any_of(c(speciesCode = "id",
                    scientificName = "scientific",
                    commonName = "english",
                    frenchName = "french",
                    Cavity_Birds = "Cavity"))) |>
    mutate(across(where(is.character), trimws))

  missing_cols <- setdiff(required, names(spp))
  if (length(missing_cols) > 0) {
    stop("The `species` sheet of ", workbook_url, " is missing: ",
         paste(missing_cols, collapse = ", "))
  }
  stopifnot(!anyNA(spp$speciesCode), !anyDuplicated(spp$speciesCode))

  spp |>
    select(all_of(required)) |>
    mutate(across(all_of(guild_opt), as.integer))
}

spp_v4 <- read_species(
  "v4",
  c("speciesCode", "commonName", "scientificName", "order", guild_opt)
) |>
  mutate(frenchName = NA_character_, family = NA_character_, v4 = 1L, v5 = 0L)

spp_v5 <- read_species(
  "v5",
  c("speciesCode", "commonName", "frenchName", "scientificName", "family", guild_opt)
) |>
  mutate(v5 = 1L)

# Version 5 values replace Version 4 values for shared species; Version 4-only
# species are retained. `order` is only provided by the Version 4 workbook.
spp_tbl <- rows_upsert(spp_v4, spp_v5, by = "speciesCode") |>
  mutate(v4 = coalesce(v4, 0L)) |>
  select(speciesCode, commonName, frenchName, scientificName, family, order,
         v4, v5, all_of(guild_opt)) |>
  arrange(speciesCode) |>
  as.data.frame()

use_data(spp_tbl, internal = FALSE, overwrite = TRUE)

###############################################################
### create 3rd internal data: version 4 model covariate importance
###############################################################
load("./data/bam_predictor_importance_v4.rda")
load("./data/bam_predictor_importance_v5.rda")
load("./data/bam_predictor_response_v5.rda")

###############################################################
### create 4th internal data: birdlist matrix indicating species available per BCR
###############################################################
# Read from the cloud, next to the Version 5 results workbook (no local copy)
birdlist <- read.csv(paste0(cloud_root, "/v5/birdlist.csv"))
stopifnot(
  "bcr" %in% names(birdlist),
  !anyDuplicated(birdlist$bcr),
  all(vapply(birdlist[names(birdlist) != "bcr"], is.logical, logical(1))),
  # every Version 5 species must have a column, and vice versa
  setequal(setdiff(names(birdlist), "bcr"), spp_v5$speciesCode)
)

###############################################################
### Generate internal data
###############################################################
use_data(version.url, spp_tbl, bam_predictor_importance_v4, bam_predictor_importance_v5, birdlist, internal = TRUE, overwrite = TRUE)

###############################################################
### Generate external data
###############################################################
use_data(guild_opt, internal = FALSE, overwrite = TRUE)

