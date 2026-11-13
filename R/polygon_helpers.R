## =============================================================================
## Study-area polygon: reading the user's file and clipping records to it
## =============================================================================

## formats the upload button accepts
POLY_FORMATS <- c(".zip", ".gpkg", ".geojson", ".json", ".kml")

## ---- read the polygon -----------------------------------------------------------
##   path  where Shiny saved the upload
##   name  the original file name (used to recognise the format)
## Returns one (multi)polygon in WGS84 (EPSG:4326).
read_polygon <- function(path, name) {
  ext <- tolower(tools::file_ext(name))

  if (ext == "zip") {
    ## a shapefile is several files (.shp, .shx, .dbf, .prj) packed in a zip
    dir <- tempfile("poly_")
    utils::unzip(path, exdir = dir)
    shp <- list.files(dir, pattern = "\\.shp$", recursive = TRUE,
                      full.names = TRUE, ignore.case = TRUE)
    if (length(shp) == 0)
      stop("The zip file does not contain a shapefile (.shp).")
    if (length(shp) > 1)
      stop("The zip file contains more than one shapefile. Please upload only one.")
    path <- shp
  } else if (!paste0(".", ext) %in% POLY_FORMATS) {
    stop("Unsupported file type '.", ext, "'. Use a zipped shapefile, ",
         "GeoPackage (.gpkg), GeoJSON or KML.")
  }

  poly <- tryCatch(sf::st_read(path, quiet = TRUE),
                   error = function(e) stop("The polygon file could not be read."))

  if (is.na(sf::st_crs(poly)))
    stop("The polygon has no coordinate system. For a shapefile, ",
         "make sure the .prj file is inside the zip.")

  types <- unique(as.character(sf::st_geometry_type(poly)))
  if (!all(types %in% c("POLYGON", "MULTIPOLYGON")))
    stop("The file must contain polygons (it contains: ",
         paste(types, collapse = ", "), ").")

  ## one shape in GPS coordinates, with any geometry errors repaired
  poly <- sf::st_transform(poly, 4326)
  poly <- sf::st_make_valid(poly)
  sf::st_union(poly)
}

## ---- clip records to the polygon -------------------------------------------------
## Keeps only records whose coordinates fall inside the polygon.
## Records without coordinates are dropped (the HDI cannot use them anyway).
## Returns list(data = clipped table, n_before, n_after).
clip_records <- function(dt, poly) {
  dt <- data.table::as.data.table(dt)
  n_before <- nrow(dt)

  lat <- suppressWarnings(as.numeric(dt$decimalLatitude))
  lon <- suppressWarnings(as.numeric(dt$decimalLongitude))
  keep <- !is.na(lat) & !is.na(lon)

  ## quick first pass: the rectangle around the polygon
  bb <- sf::st_bbox(poly)
  keep <- keep & lon >= bb["xmin"] & lon <= bb["xmax"] &
                 lat >= bb["ymin"] & lat <= bb["ymax"]

  ## exact test only for the records inside the rectangle
  idx <- which(keep)
  if (length(idx)) {
    pts <- sf::st_as_sf(data.frame(lon = lon[idx], lat = lat[idx]),
                        coords = c("lon", "lat"), crs = 4326)
    inside <- lengths(sf::st_intersects(pts, poly)) > 0
    keep[idx[!inside]] <- FALSE
  }

  list(data = dt[keep], n_before = n_before, n_after = sum(keep))
}
