## =============================================================================
## Getting records from GBIF inside the app
##
## Two ways:
##   1. a GBIF download key: the user made a download on GBIF.org with their own
##      account; finished downloads are public, so no login is needed here.
##   2. a quick search: the app asks GBIF directly (no account needed), limited
##      to 100,000 records per species and query.
## =============================================================================

## columns the app keeps from GBIF records
GBIF_COLS <- c("gbifID", "species", "decimalLatitude", "decimalLongitude", "year",
               "coordinateUncertaintyInMeters", "countryCode", "basisOfRecord",
               "institutionCode", "catalogNumber", "license")

## what counts as a herbarium record and as a modern record
GBIF_BASIS <- list(
  herb = "PRESERVED_SPECIMEN",
  mod  = c("HUMAN_OBSERVATION", "OBSERVATION")
)

GBIF_QUICK_LIMIT <- 100000      # most records a quick search can fetch
GBIF_MAX_MB      <- 500         # warn above this download size

## ---- 1. download key ------------------------------------------------------------

## find a download key in whatever the user pasted: the key itself, or a
## gbif.org download link that contains it
parse_gbif_key <- function(x) {
  key <- regmatches(x, regexpr("[0-9]{7}-[0-9]{15}", x))
  if (length(key) == 0)
    stop("No GBIF download key found in '", x, "'. A key looks like ",
         "0001863-261110092616502 and is shown on your download page on GBIF.org.")
  key
}

## fetch a finished GBIF download and return its records and citation
##   keep_basis  only keep these basisOfRecord values (NULL keeps everything)
gbif_from_key <- function(key, keep_basis = NULL) {
  meta <- tryCatch(rgbif::occ_download_meta(key),
                   error = function(e) stop("GBIF does not know the download key ",
                                            key, ". Please check it."))
  if (!identical(meta$status, "SUCCEEDED"))
    stop("The GBIF download ", key, " is not ready (status: ", meta$status,
         "). Try again when GBIF has finished preparing it.")
  if (!identical(meta$request$format, "SIMPLE_CSV"))
    stop("The GBIF download ", key, " is in the '", meta$request$format,
         "' format. Please make the download on GBIF.org in the 'Simple' format.")
  size_mb <- meta$size / 1024^2
  if (size_mb > GBIF_MAX_MB)
    stop(sprintf(paste("The GBIF download %s is %.0f MB, too large for the app.",
                       "Please narrow it down (fewer species, a smaller area),",
                       "or run the app on your own computer."), key, size_mb))

  dir <- file.path(tempdir(), "gbif")
  dir.create(dir, showWarnings = FALSE)
  zip <- rgbif::occ_download_get(key, path = dir, overwrite = TRUE)
  d <- suppressWarnings(rgbif::occ_download_import(zip, select = GBIF_COLS))
  d <- data.table::as.data.table(d)

  if (!is.null(keep_basis) && "basisOfRecord" %in% names(d))
    d <- d[basisOfRecord %in% keep_basis]

  ## the citation in the format GBIF asks for, e.g.
  ## GBIF.org (11 November 2026) GBIF Occurrence Download https://doi.org/10.15468/dl.zjvyha
  doi <- sub("^doi:", "", meta$doi)
  made <- as.POSIXlt(as.Date(meta$created))
  date <- paste(made$mday, month.name[made$mon + 1], made$year + 1900)  # always in English
  citation <- sprintf("GBIF.org (%s) GBIF Occurrence Download https://doi.org/%s",
                      date, doi)

  list(data = d,
       citation = citation,
       note = sprintf("GBIF download %s: %s records", key,
                      format(nrow(d), big.mark = ",")))
}

## ---- 2. quick search ------------------------------------------------------------

## species names from the text box: one per line or separated by commas
parse_species_list <- function(x) {
  s <- trimws(unlist(strsplit(x, "[\n,;]")))
  unique(s[nzchar(s)])
}

## two-letter country codes from the text box, e.g. "IT, AT, CH"
parse_countries <- function(x) {
  if (is.null(x) || !nzchar(trimws(x))) return(character(0))
  cc <- toupper(trimws(unlist(strsplit(x, "[ ,;]+"))))
  cc <- cc[nzchar(cc)]
  bad <- cc[!grepl("^[A-Z]{2}$", cc)]
  if (length(bad))
    stop("These are not two-letter country codes: ", paste(bad, collapse = ", "),
         ". Use codes such as IT, AT, CH, FR.")
  unique(cc)
}

## match species names to GBIF's taxonomy (simple version: exact species matches)
gbif_match_names <- function(species) {
  m <- rgbif::name_backbone_checklist(data.frame(name = species, kingdom = "Plantae"))
  m <- data.table::as.data.table(m)
  ok <- !is.na(m$usageKey) & m$rank %in% "SPECIES" & m$matchType %in% "EXACT"
  key <- m$usageKey
  if ("acceptedUsageKey" %in% names(m))
    key <- data.table::fifelse(is.na(m$acceptedUsageKey), m$usageKey, m$acceptedUsageKey)
  list(keys = stats::setNames(key[ok], species[ok]),
       unmatched = species[!ok])
}

## rectangle around the study-area polygon, written the way GBIF wants it
bbox_wkt <- function(poly) {
  bb <- sf::st_bbox(poly)
  bb <- c(floor(bb[c("xmin", "ymin")] * 100) / 100,
          ceiling(bb[c("xmax", "ymax")] * 100) / 100)
  sprintf("POLYGON((%1$s %2$s, %3$s %2$s, %3$s %4$s, %1$s %4$s, %1$s %2$s))",
          bb["xmin"], bb["ymin"], bb["xmax"], bb["ymax"])
}

## one search: one species, one country (or none), one basisOfRecord
gbif_query <- function(key, country, basis, geometry, years, limit) {
  args <- list(taxonKey = key, basisOfRecord = basis, hasCoordinate = TRUE,
               hasGeospatialIssue = FALSE, occurrenceStatus = "PRESENT",
               limit = limit)
  if (!is.na(country))   args$country  <- country
  if (!is.null(geometry)) args$geometry <- geometry
  if (!is.null(years))   args$year     <- paste(years, collapse = ",")
  do.call(rgbif::occ_data, args)
}

## quick search for one dataset (herbarium or modern)
##   keys      named GBIF keys from gbif_match_names()
##   which     "herb" or "mod"
##   countries two-letter codes (may be empty if a polygon is given)
##   poly      study-area polygon or NULL
##   years     c(from, to) or NULL (herbarium: NULL, so undated specimens stay)
gbif_search <- function(keys, which, countries, poly = NULL, years = NULL,
                        progress = function(msg) NULL) {
  geometry <- if (!is.null(poly)) bbox_wkt(poly) else NULL
  if (length(countries) == 0) countries <- NA_character_
  combos <- expand.grid(sp = names(keys), country = countries,
                        basis = GBIF_BASIS[[which]], stringsAsFactors = FALSE)

  ## 1. count first, so we can stop before a huge search
  progress("counting records on GBIF")
  combos$n <- vapply(seq_len(nrow(combos)), function(i) {
    r <- gbif_query(keys[[combos$sp[i]]], combos$country[i], combos$basis[i],
                    geometry, years, limit = 0)
    as.numeric(r$meta$count)
  }, numeric(1))

  too_many <- combos[combos$n > GBIF_QUICK_LIMIT, ]
  if (nrow(too_many))
    stop(sprintf(paste(
      "Your search returns %s records for %s, more than the %s a quick search",
      "can fetch. Please create a download on GBIF.org and paste its key instead."),
      format(max(too_many$n), big.mark = ","), too_many$sp[which.max(too_many$n)],
      format(GBIF_QUICK_LIMIT, big.mark = ",", scientific = FALSE)))

  ## 2. fetch the records
  todo <- combos[combos$n > 0, ]
  out <- lapply(seq_len(nrow(todo)), function(i) {
    progress(sprintf("fetching %s (%s records)", todo$sp[i],
                     format(todo$n[i], big.mark = ",")))
    r <- gbif_query(keys[[todo$sp[i]]], todo$country[i], todo$basis[i],
                    geometry, years, limit = todo$n[i])
    if (is.null(r$data)) return(NULL)
    d <- data.table::as.data.table(r$data)
    d[, intersect(GBIF_COLS, names(d)), with = FALSE]
  })
  d <- data.table::rbindlist(out, fill = TRUE)
  if (nrow(d) == 0)
    d <- data.table::data.table(species = character(), decimalLatitude = numeric(),
                                decimalLongitude = numeric(), year = integer())
  ## the same record can come back twice (e.g. two overlapping countries)
  if ("gbifID" %in% names(d)) d <- unique(d, by = "gbifID")

  list(data = d,
       citation = NULL,
       note = sprintf("GBIF quick search: %s records", format(nrow(d), big.mark = ",")))
}
