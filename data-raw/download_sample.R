## =============================================================================
## Download the sample datasets from GBIF
##
## Creates:
##   data/sample/sample_herbarium.csv   historical records (preserved specimens)
##   data/sample/sample_modern.csv      modern records (observations, 2000+)
##   data/sample/name_matching.csv      how each name matched the GBIF taxonomy
##   data/sample/CITATION.txt           download DOIs (GBIF data must be cited)
##
## Before running:
##   - GBIF login in your user .Renviron: GBIF_USER, GBIF_PWD, GBIF_EMAIL
##     (open it with usethis::edit_r_environ(), then restart R)
##   - packages: install.packages(c("rgbif", "data.table", "sf"))
##
## Run steps 0-2 first and check the name-matching table before downloading.
## =============================================================================

library(rgbif)
library(data.table)
library(sf)

## ---- 0. checks and folders --------------------------------------------------
stopifnot("GBIF login missing from .Renviron" =
            nzchar(Sys.getenv("GBIF_USER")) &&
            nzchar(Sys.getenv("GBIF_PWD")) &&
            nzchar(Sys.getenv("GBIF_EMAIL")))

dir.create("data/sample", recursive = TRUE, showWarnings = FALSE)
raw_dir <- "data/private/gbif_raw"          # raw zips stay out of Git
dir.create(raw_dir, recursive = TRUE, showWarnings = FALSE)

## ---- 1. species list --------------------------------------------------------
species <- c("Gentiana bavarica",          # highest HDI
             "Androsace obtusifolia",      # high HDI, smaller dataset
             "Callianthemum anemonoides",  # endemic, very high overlap
             "Potentilla micrantha",       # mid-range HDI
             "Lysimachia thyrsiflora",     # many decades, few cells
             "Armeria arenaria",           # many undated specimens
             "Acacia dealbata",            # very sparse
             "Trisetum argenteum",         # 0% overlap -> HDI = 0
             "Silene hayekiana",           # no modern records -> HDI = NA
             "Artemisia nivalis")          # single cell (degenerate Gini)

## ---- 2. match names to the GBIF taxonomy ------------------------------------
## GBIF downloads by taxon key, not by name, so each name is matched first.
## kingdom = Plantae avoids matching to an animal with the same name.
matches <- name_backbone_checklist(data.frame(name = species, kingdom = "Plantae"))
setDT(matches)

show_cols <- intersect(c("verbatim_name", "scientificName", "rank", "status",
                         "matchType", "confidence", "usageKey", "acceptedUsageKey"),
                       names(matches))
print(matches[, ..show_cols])

## Look at the table before continuing:
## - matchType should be EXACT for every species
## - status SYNONYM means GBIF files the name under another accepted name
## - rank should be SPECIES
if (any(matches$matchType != "EXACT") || any(matches$rank != "SPECIES"))
  warning("Some names did not match exactly at species level: check the table above.")

## for synonyms, use the accepted name's key
keys <- matches$usageKey
if ("acceptedUsageKey" %in% names(matches))
  keys <- fifelse(is.na(matches$acceptedUsageKey), matches$usageKey,
                  matches$acceptedUsageKey)
stopifnot("A species has no GBIF key" = !anyNA(keys))

fwrite(matches, "data/sample/name_matching.csv")

## ---- 3. study area ----------------------------------------------------------
## Option A (used here): a rectangle around your own study-area polygon.
## GBIF only needs the rectangle; the exact polygon is used for clipping later.
## The path is relative to the project folder (Shiny/hdi-shiny):
## "../" means one folder up, so it works on any computer with the same layout.
perim_file <- "../alpineconventionperimeter/Alpine_Convention_Perimeter_2018_v2/Alpine_Convention_Perimeter_2018_v2.shp"

perim <- st_read(perim_file, quiet = TRUE)
bb    <- st_bbox(st_transform(perim, 4326))      # corners in GPS coordinates

## round outwards to 2 decimals so the rectangle never cuts the polygon
bb <- c(floor(bb[c("xmin", "ymin")] * 100) / 100,
        ceiling(bb[c("xmax", "ymax")] * 100) / 100)

## corners listed counter-clockwise, as GBIF requires
area_wkt <- sprintf("POLYGON((%1$s %2$s, %3$s %2$s, %3$s %4$s, %1$s %4$s, %1$s %2$s))",
                    bb["xmin"], bb["ymin"], bb["xmax"], bb["ymax"])
print(area_wkt)

## Option B: no polygon? Comment out the lines of Option A above, and in step 4
## replace pred_within(area_wkt) with the country line (Alpine countries here).

## ---- 4. request the two downloads -------------------------------------------
## Historical: preserved specimens (herbarium sheets), all years.
## Undated specimens are kept: the HDI uses them for intensity and space.
dl_herb <- occ_download(
  pred_in("taxonKey", keys),
  pred("basisOfRecord", "PRESERVED_SPECIMEN"),
  pred("hasCoordinate", TRUE),
  pred("hasGeospatialIssue", FALSE),
  pred("occurrenceStatus", "PRESENT"),
  pred_within(area_wkt),
  # pred_in("country", c("AT", "CH", "DE", "FR", "IT", "LI", "MC", "SI")),
  format = "SIMPLE_CSV")

## Modern: observations from 2000 onwards.
## Check basisOfRecord and the year filter against the paper's download
## (DOI 10.15468/dl.mvd7qu) and change them if needed.
dl_mod <- occ_download(
  pred_in("taxonKey", keys),
  pred_in("basisOfRecord", c("HUMAN_OBSERVATION", "OBSERVATION")),
  pred("hasCoordinate", TRUE),
  pred("hasGeospatialIssue", FALSE),
  pred("occurrenceStatus", "PRESENT"),
  pred_gte("year", 2000),
  pred_within(area_wkt),
  # pred_in("country", c("AT", "CH", "DE", "FR", "IT", "LI", "MC", "SI")),
  format = "SIMPLE_CSV")

## GBIF prepares the files in a queue: usually a few minutes
occ_download_wait(dl_herb)
occ_download_wait(dl_mod)

## ---- 5. fetch, keep the useful columns, save --------------------------------
cols <- c("gbifID", "species", "decimalLatitude", "decimalLongitude", "year",
          "coordinateUncertaintyInMeters", "countryCode", "basisOfRecord",
          "institutionCode", "catalogNumber", "license")

get_clean <- function(dl) {
  d <- occ_download_import(occ_download_get(dl, path = raw_dir, overwrite = TRUE))
  setDT(d)
  d[, intersect(cols, names(d)), with = FALSE]
}

herb <- get_clean(dl_herb)
mod  <- get_clean(dl_mod)

fwrite(herb, "data/sample/sample_herbarium.csv")
fwrite(mod,  "data/sample/sample_modern.csv")

## ---- 6. citation: GBIF data must be cited with the download DOIs ------------
writeLines(c(gbif_citation(occ_download_meta(dl_herb))$download,
             gbif_citation(occ_download_meta(dl_mod))$download),
           "data/sample/CITATION.txt")

## ---- 7. quick check ---------------------------------------------------------
cat("\nHerbarium records per species:\n")
print(herb[, .N, by = species][order(-N)])
cat("\nModern records per species:\n")
print(mod[, .N, by = species][order(-N)])

## species with no records (Silene hayekiana should have no modern ones)
cat("\nNo herbarium records:", setdiff(matches$canonicalName, herb$species), "\n")
cat("No modern records:   ", setdiff(matches$canonicalName, mod$species), "\n")
