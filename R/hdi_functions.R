## =============================================================================
## Herbarium Density Index (HDI): core functions
##
## Taken from HDI_Ranjbaran_et_al_2026.Rmd (HDI-Alps repository), with one
## change: every setting is now a function argument instead of a global
## variable, so the same code runs in the paper's pipeline and in the app.
## The calculations themselves are unchanged.
##
## Functions:
##   gini()          corrected Gini coefficient over occupied units
##   add_cells()     projects coordinates and assigns each record a grid cell
##   build_metrics() the six inputs, the four dimensions and the HDI
##
## Needs: data.table, sf
## =============================================================================

library(data.table)

## ---- default settings (the values used in the paper) -------------------------
HDI_DEFAULTS <- list(
  crs          = "EPSG:3035",       # ETRS89 Lambert Azimuthal Equal Area (Europe)
  grid_km      = 10,                # grid cell size in km
  bin_yr       = 10,                # width of the time bins in years
  herb_window  = c(1740, 2019),     # years of the herbarium series
  mod_window   = c(2000, 2019),     # years of the modern series
  gini_n1      = 0,                 # Gini for a single occupied unit
  gini_correct = TRUE               # divide G by its attainable maximum (n-1)/n
)


## ---- Gini coefficient with small-sample correction ---------------------------
## A sample Gini cannot reach 1: with n units the maximum is (n-1)/n.
## With correct = TRUE the value is divided by that maximum, so it runs 0-1
## whatever the number of occupied units.
gini <- function(x, n1 = HDI_DEFAULTS$gini_n1, correct = HDI_DEFAULTS$gini_correct) {
  x <- x[!is.na(x)]
  n <- length(x)
  if (n == 0L) return(NA_real_)
  if (n == 1L) return(n1)             # one occupied unit: trivially even
  s <- sum(x)
  if (s <= 0) return(NA_real_)
  x <- sort(x)
  g <- sum((2 * seq_len(n) - n - 1) * x) / (n * s)
  if (correct) g <- min(g * n / (n - 1), 1)
  g
}


## ---- Projection and grid assignment ------------------------------------------
## Coordinates (decimal degrees, WGS84) are projected to an equal-area system,
## then each record gets a cell id "gx_gy". Large tables are projected in chunks.
##   dt      data.table with decimalLongitude and decimalLatitude
##   grid_km cell size in km
##   crs     equal-area projection, e.g. "EPSG:3035" or a PROJ string
add_cells <- function(dt, grid_km = HDI_DEFAULTS$grid_km,
                      crs = HDI_DEFAULTS$crs, chunk = 2e6) {
  cell_m <- grid_km * 1000
  n  <- nrow(dt)
  gx <- integer(n); gy <- integer(n)
  for (i in seq(1L, n, by = chunk)) {
    j  <- min(i + chunk - 1L, n)
    xy <- sf::sf_project(
      from = "EPSG:4326", to = crs,
      pts  = as.matrix(dt[i:j, .(decimalLongitude, decimalLatitude)]))
    gx[i:j] <- as.integer(floor(xy[, 1] / cell_m))
    gy[i:j] <- as.integer(floor(xy[, 2] / cell_m))
  }
  dt[, cell := paste(gx, gy, sep = "_")]
  dt[]
}


## ---- Basic cleaning of an occurrence table -----------------------------------
## Trims species names, makes coordinates and year numeric, and drops records
## without coordinates. Used for both the herbarium and the modern table.
clean_records <- function(dt) {
  dt <- as.data.table(dt)
  needed <- c("species", "decimalLatitude", "decimalLongitude", "year")
  missing <- setdiff(needed, names(dt))
  if (length(missing))
    stop("missing column(s): ", paste(missing, collapse = ", "))
  dt[, species := trimws(species)]
  for (v in c("decimalLatitude", "decimalLongitude", "year"))
    set(dt, j = v, value = suppressWarnings(as.numeric(dt[[v]])))
  dt[!is.na(decimalLatitude) & !is.na(decimalLongitude) & nzchar(species)]
}


## ---- The six inputs and the index --------------------------------------------
##   hh_in, mm_in  herbarium and modern records (species, decimalLatitude,
##                 decimalLongitude, year)
##   species_list  species to score; default: every species in either table
## Undated herbarium specimens (or dated outside herb_window) are kept: they
## count for intensity and space, not for time.
build_metrics <- function(hh_in, mm_in,
                          grid_km      = HDI_DEFAULTS$grid_km,
                          bin_yr       = HDI_DEFAULTS$bin_yr,
                          herb_window  = HDI_DEFAULTS$herb_window,
                          mod_window   = HDI_DEFAULTS$mod_window,
                          crs          = HDI_DEFAULTS$crs,
                          gini_n1      = HDI_DEFAULTS$gini_n1,
                          gini_correct = HDI_DEFAULTS$gini_correct,
                          species_list = NULL) {

  hh <- clean_records(hh_in)
  mm <- clean_records(mm_in)

  ## modern records: only those inside the modern window
  mm <- mm[!is.na(year) & year >= mod_window[1] & year <= mod_window[2]]

  if (is.null(species_list))
    species_list <- sort(unique(c(hh$species, mm$species)))
  hh <- hh[species %in% species_list]
  mm <- mm[species %in% species_list]

  ## dated = has a year inside the herbarium window
  hh[, dated := !is.na(year) & year >= herb_window[1] & year <= herb_window[2]]

  hh <- add_cells(hh, grid_km, crs)
  mm <- add_cells(mm, grid_km, crs)

  span   <- herb_window[2] - herb_window[1] + 1
  n_bins <- span / bin_yr
  if (abs(n_bins - round(n_bins)) > 1e-9)
    stop(sprintf("bin width %d does not divide the %d-year window evenly",
                 bin_yr, span))
  n_bins <- as.integer(round(n_bins))

  ## bins anchored to the window start, not to round calendar years
  hh[dated == TRUE,
     tbin := herb_window[1] + floor((year - herb_window[1]) / bin_yr) * bin_yr]

  ## intensity and space: all sheets. Sheets summed per cell BEFORE the Gini.
  per_cell <- hh[, .(sheets = .N), by = .(species, cell)]
  sp_spat  <- per_cell[, .(n_cells = .N,
                           spatial_gini = gini(sheets, gini_n1, gini_correct)),
                       by = species]
  sp_int   <- hh[, .(n_sheets = .N), by = species]

  ## time: dated sheets, occupied bins only
  per_bin <- hh[dated == TRUE, .(sheets = .N), by = .(species, tbin)]
  sp_temp <- per_bin[, .(n_bins_occupied = .N, n_sheets_dated = sum(sheets),
                         temporal_gini = gini(sheets, gini_n1, gini_correct)),
                     by = species]

  ## modern side and overlap
  mcells <- unique(mm[, .(species, cell)])
  hcells <- unique(hh[, .(species, cell)])
  sp_mod <- mm[, .(n_modern = .N), by = species]

  ov <- merge(mcells[, .(n_cells_modern = .N), by = species],
              hcells[, .(n_cells_herb   = .N), by = species],
              by = "species", all = TRUE)
  inter <- merge(mcells, hcells, by = c("species", "cell"))[
    , .(n_cells_shared = .N), by = species]
  ov <- merge(ov, inter, by = "species", all.x = TRUE)
  for (v in c("n_cells_shared", "n_cells_modern", "n_cells_herb"))
    ov[is.na(get(v)), (v) := 0L]

  ## denominator = modern cells: how much of the present distribution has a
  ## historical baseline. Undefined (NA), not zero, with no modern records.
  ov[, overlap_pct := fifelse(n_cells_modern > 0,
                              100 * n_cells_shared / n_cells_modern, NA_real_)]
  ov[, `:=`(cells_retained = n_cells_shared,
            cells_lost     = n_cells_herb   - n_cells_shared,
            cells_gained   = n_cells_modern - n_cells_shared)]

  out <- Reduce(function(a, b) merge(a, b, by = "species", all.x = TRUE),
                list(data.table(species = species_list),
                     sp_int, sp_spat, sp_temp, sp_mod, ov))

  for (v in c("n_sheets", "n_cells", "n_bins_occupied", "n_sheets_dated",
              "n_modern", "n_cells_modern", "n_cells_herb", "n_cells_shared",
              "cells_retained", "cells_lost", "cells_gained"))
    out[is.na(get(v)), (v) := 0L]

  ## evenness replaces the Gini, so that higher is better on all six inputs
  out[, spatial_evenness  := 1 - spatial_gini]
  out[, temporal_evenness := 1 - temporal_gini]
  out[, `:=`(n_bins_possible = n_bins, bin_yr = bin_yr, grid_km = grid_km)]

  ## ---- normalisation --------------------------------------------------------
  ## log(1+x) for the skewed inputs, then division by the maximum IN THIS
  ## DATASET: scores are relative to the species analysed together.
  out[, intensity := log1p(n_sheets) / log1p(max(n_sheets, na.rm = TRUE))]
  out[, breadth   := log1p(n_cells)  / log1p(max(n_cells,  na.rm = TRUE))]
  out[, coverage  := pmin(n_bins_occupied / n_bins, 1)]
  out[, overlap   := log1p(overlap_pct) / log1p(100)]

  ## ---- pairing, then aggregation ---------------------------------------------
  out[, spatial  := sqrt(breadth  * spatial_evenness)]
  out[, temporal := sqrt(coverage * temporal_evenness)]
  out[, HDI      := 100 * (intensity * spatial * temporal * overlap)^(1/4)]

  out[, HDI_rank   := frank(-HDI, na.last = "keep")]
  out[, HDI_pctile := round(100 * (1 - (HDI_rank - 1) / sum(!is.na(HDI))), 2)]

  out[, reliability := fifelse(
    n_sheets == 0,                             "no_herbarium_records",
    fifelse(is.na(overlap_pct),                "no_modern_records",
    fifelse(n_cells < 2 | n_bins_occupied < 2, "degenerate_gini",
    fifelse(n_sheets < 5,                      "very_sparse", "ok"))))]
  out[]
}
