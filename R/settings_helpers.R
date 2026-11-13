## =============================================================================
## Helpers for the app settings: projection choice and settings checks
## =============================================================================

## ---- projection presets -------------------------------------------------------
## Each region is a Lambert Azimuthal Equal Area projection centred on the region,
## so every grid cell has the same area. Europe uses the official EPSG:3035.
PROJ_REGIONS <- list(
  "Europe (EPSG:3035)"             = "EPSG:3035",
  "North America"                  = c(lat = 45,  lon = -100),
  "Central America and Caribbean"  = c(lat = 15,  lon = -80),
  "South America"                  = c(lat = -20, lon = -60),
  "Africa"                         = c(lat = 5,   lon = 20),
  "West Asia"                      = c(lat = 32,  lon = 45),
  "Central Asia"                   = c(lat = 43,  lon = 68),
  "South Asia"                     = c(lat = 22,  lon = 80),
  "East Asia"                      = c(lat = 35,  lon = 110),
  "Southeast Asia"                 = c(lat = 5,   lon = 115),
  "Oceania"                        = c(lat = -28, lon = 140)
)

## choices shown in the dropdown
PROJ_CHOICES <- c("Automatic (centred on my data)" = "auto",
                  setNames(names(PROJ_REGIONS), names(PROJ_REGIONS)),
                  "Custom EPSG code" = "custom")

## a Lambert Azimuthal Equal Area projection centred on a point
laea <- function(lat, lon) {
  sprintf("+proj=laea +lat_0=%.4f +lon_0=%.4f +x_0=0 +y_0=0 +datum=WGS84 +units=m +no_defs",
          lat, lon)
}

## turn the user's choice into a projection the functions can use
##   choice  value from the dropdown
##   custom  EPSG code typed by the user (only used when choice = "custom")
##   lat,lon coordinates of all records (only used when choice = "auto")
make_crs <- function(choice, custom = NULL, lat = NULL, lon = NULL) {
  if (choice == "auto") {
    ## the middle of the data: medians are not pulled by a few far-away records
    return(laea(median(lat, na.rm = TRUE), median(lon, na.rm = TRUE)))
  }
  if (choice == "custom") {
    code <- gsub("\\D", "", custom)              # keep only the digits
    crs  <- paste0("EPSG:", code)
    ok   <- nzchar(code) &&
      !is.na(suppressWarnings(tryCatch(sf::st_crs(crs), error = function(e) NA)))
    if (!ok) stop("'", custom, "' is not a valid EPSG code.")
    return(crs)
  }
  p <- PROJ_REGIONS[[choice]]
  if (is.character(p)) p else laea(p[["lat"]], p[["lon"]])
}

## a short, readable name for the projection, to show above the results
describe_crs <- function(choice, crs) {
  if (choice == "auto") {
    lat <- as.numeric(sub(".*\\+lat_0=([-0-9.]+).*", "\\1", crs))
    lon <- as.numeric(sub(".*\\+lon_0=([-0-9.]+).*", "\\1", crs))
    return(sprintf("equal-area, centred on your data (%.1f°%s, %.1f°%s)",
                   abs(lat), ifelse(lat >= 0, "N", "S"),
                   abs(lon), ifelse(lon >= 0, "E", "W")))
  }
  if (choice == "custom") return(crs)
  if (startsWith(choice, "Europe")) return(choice)
  paste0("equal-area, centred on ", choice)
}

## ---- settings check -----------------------------------------------------------
## Returns a list of friendly messages; an empty list means all settings are fine.
check_settings <- function(grid_km, bin_yr, herb_window, mod_window) {
  msg <- character(0)
  if (anyNA(c(grid_km, bin_yr, herb_window, mod_window)))
    return("Please fill in all the settings.")

  if (grid_km <= 0) msg <- c(msg, "Grid size must be larger than 0 km.")
  if (bin_yr  <= 0) msg <- c(msg, "Decade width must be larger than 0 years.")

  if (herb_window[1] >= herb_window[2])
    msg <- c(msg, "Herbarium period: the start year must be before the end year.")
  if (mod_window[1] >= mod_window[2])
    msg <- c(msg, "Modern period: the start year must be before the end year.")

  span <- herb_window[2] - herb_window[1] + 1
  if (bin_yr > 0 && span > 0 && span %% bin_yr != 0) {
    ## suggest the nearest end years that would work
    n      <- span %/% bin_yr
    lower  <- herb_window[1] + n * bin_yr - 1
    upper  <- herb_window[1] + (n + 1) * bin_yr - 1
    msg <- c(msg, sprintf(
      paste("The herbarium period (%d-%d) is %d years long, which cannot be split",
            "into equal bins of %d years. Try ending the period in %d or %d,",
            "or choose another bin width."),
      herb_window[1], herb_window[2], span, bin_yr, lower, upper))
  }
  msg
}
