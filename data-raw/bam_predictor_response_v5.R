library(dplyr)
library(usethis)

###############################################################
### relabel model regions with their V5.0 release names
###############################################################
# the response curves were extracted from the V5.0 model objects, which carry
# BAM's legacy region ids (e.g. can60); the release renames them (e.g. can71).
# crosswalk: metadata/model_region_crosswalk.csv in https://doi.org/10.5281/zenodo.23373432
crosswalk <- read.csv("./data-raw/model_region_crosswalk.csv")

# this dataset shortens the merged Alaska region usa41423 to usa41
crosswalk$legacy_model_region[crosswalk$legacy_model_region == "usa41423"] <- "usa41"

load("./data/bam_predictor_response_v5.rda")
load("./data/bam_predictor_importance_v5.rda")

# legacy can71 and can72 are also release names, so relabel only once
stopifnot("can60" %in% bam_predictor_response_v5$bcr)

bam_predictor_response_v5 <-
  bam_predictor_response_v5 |>
  left_join(crosswalk, by = c("bcr" = "legacy_model_region")) |>
  mutate(bcr = coalesce(release_model_region, bcr)) |>
  select(-release_model_region)

stopifnot(all(bam_predictor_response_v5$bcr %in% bam_predictor_importance_v5$bcr))

###############################################################
### keep released models only
###############################################################
# the release dropped 139 of the 1,385 species x bcr models, including all of NESP and SPGR
bam_predictor_response_v5 <-
  bam_predictor_response_v5 |>
  semi_join(bam_predictor_importance_v5, by = c("species" = "spp", "bcr"))

use_data(bam_predictor_response_v5, overwrite = TRUE, compress = "xz")
