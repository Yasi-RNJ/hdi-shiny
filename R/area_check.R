## =============================================================================
## Do the herbarium and modern datasets cover the same area?
##
## For each dataset, the app draws the outline around all its records (the
## convex hull), then counts how many records of the OTHER dataset fall inside
## it. If the two datasets cover the same territory, both shares are close to
## 100%. A low share means one dataset reaches areas the other does not, which
## lowers the overlap scores for reasons unrelated to the species.
## =============================================================================

AREA_THRESHOLD <- 0.90   # warn when less than 90% of records fall inside

## outline (convex hull) around a set of coordinates, as an sf polygon
records_hull <- function(lon, lat) {
  ok  <- !is.na(lon) & !is.na(lat)
  xy  <- unique(cbind(round(lon[ok], 2), round(lat[ok], 2)))
  if (nrow(xy) < 3) return(NULL)
  idx <- grDevices::chull(xy)
  if (length(idx) < 3) return(NULL)            # all points on one line
  ring <- xy[c(idx, idx[1]), , drop = FALSE]
  sf::st_sfc(sf::st_polygon(list(ring)), crs = 4326)
}

## share of records (lon, lat) that fall inside a polygon
share_inside <- function(lon, lat, poly) {
  ok <- !is.na(lon) & !is.na(lat)
  if (!any(ok) || is.null(poly)) return(NA_real_)
  ## test each distinct location once, then weight by its number of records
  key <- data.table::data.table(lon = round(lon[ok], 2), lat = round(lat[ok], 2))
  key <- key[, .N, by = .(lon, lat)]
  pts <- sf::st_as_sf(key, coords = c("lon", "lat"), crs = 4326)
  inside <- lengths(suppressMessages(sf::st_intersects(pts, poly))) > 0
  sum(key$N[inside]) / sum(key$N)
}

## compare the two datasets; returns the two shares and a message (or NULL)
check_same_area <- function(herb, mod, threshold = AREA_THRESHOLD) {
  num <- function(x) suppressWarnings(as.numeric(x))
  h_lon <- num(herb$decimalLongitude); h_lat <- num(herb$decimalLatitude)
  m_lon <- num(mod$decimalLongitude);  m_lat <- num(mod$decimalLatitude)

  ## planar outlines in degrees are precise enough for a warning
  old <- suppressMessages(sf::sf_use_s2(FALSE))
  on.exit(suppressMessages(sf::sf_use_s2(old)))

  herb_in_mod <- share_inside(h_lon, h_lat, records_hull(m_lon, m_lat))
  mod_in_herb <- share_inside(m_lon, m_lat, records_hull(h_lon, h_lat))

  msg <- NULL
  if (isTRUE(herb_in_mod < threshold) || isTRUE(mod_in_herb < threshold)) {
    msg <- sprintf(paste(
      "The two datasets seem to cover different areas:",
      "%s of the herbarium records lie within the area covered by the modern records,",
      "and %s of the modern records within the area covered by the herbarium records.",
      "Overlap scores may be lower for reasons unrelated to the species.",
      "Check that both files cover the same region, or upload a study-area polygon."),
      scales_pct(herb_in_mod), scales_pct(mod_in_herb))
  }
  list(herb_in_mod = herb_in_mod, mod_in_herb = mod_in_herb, message = msg)
}

scales_pct <- function(x) if (is.na(x)) "an unknown share" else sprintf("%.0f%%", 100 * x)
