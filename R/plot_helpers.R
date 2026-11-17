## =============================================================================
## Plots: when were the herbarium specimens collected, and where are the
## herbarium and modern records?
##
## Colours come from the Okabe-Ito palette, which stays distinguishable for the
## common kinds of colour blindness. Every colour also has a text label.
## =============================================================================

PLOT_COLOURS <- c(
  "Herbarium only" = "#E69F00",   # orange
  "Modern only"    = "#56B4E9",   # sky blue
  "Both"           = "#009E73"    # bluish green
)
RIDGE_COLOUR <- "#2F7D52"         # forest green, matching the app

## ---- the data behind the plots ----------------------------------------------------
## Uses the same cleaning, time windows and grid as build_metrics(), so the plots
## show exactly what the HDI measured.
build_plot_data <- function(hh_in, mm_in, grid_km, herb_window, mod_window, crs) {
  hh <- clean_records(hh_in)
  mm <- clean_records(mm_in)
  mm <- mm[!is.na(year) & year >= mod_window[1] & year <= mod_window[2]]

  ## years of the dated herbarium specimens (for the ridge plot)
  years <- hh[!is.na(year) & year >= herb_window[1] & year <= herb_window[2],
              .(species, year)]

  ## grid cells: herbarium only, modern only, or both (for the map)
  hh <- add_cells(hh, grid_km, crs)
  mm <- add_cells(mm, grid_km, crs)
  hc <- hh[, .(n_herb = .N), by = .(species, cell)]
  mc <- mm[, .(n_mod  = .N), by = .(species, cell)]
  cells <- merge(hc, mc, by = c("species", "cell"), all = TRUE)
  cells[is.na(n_herb), n_herb := 0L]
  cells[is.na(n_mod),  n_mod  := 0L]
  cells[, status := factor(data.table::fifelse(
    n_herb > 0 & n_mod > 0, "Both",
    data.table::fifelse(n_herb > 0, "Herbarium only", "Modern only")),
    levels = names(PLOT_COLOURS))]

  ## cell centres in projected metres, from the "gx_gy" cell id
  cell_m <- grid_km * 1000
  g <- data.table::tstrsplit(cells$cell, "_", fixed = TRUE)
  cells[, x := (as.numeric(g[[1]]) + 0.5) * cell_m]
  cells[, y := (as.numeric(g[[2]]) + 0.5) * cell_m]

  list(years = years, cells = cells, cell_m = cell_m, crs = crs)
}

## ---- ridge plot ---------------------------------------------------------------------
##   sel  which species to show, from top to bottom
plot_ridges <- function(pd, sel, herb_window) {
  keep <- species_keep(pd$years, sel)
  yr <- pd$years[species %in% keep]
  if (nrow(yr) == 0) stop("None of the selected species has enough dated specimens ",
                          "(at least two different years) for this plot.")

  n <- yr[, .N, by = species]
  lab <- stats::setNames(sprintf("%s  (n = %s)", n$species,
                                 format(n$N, big.mark = ",")), n$species)
  order <- rev(intersect(sel, n$species))       # first species at the top
  yr[, label := factor(lab[species], levels = lab[order])]

  ggplot2::ggplot(yr, ggplot2::aes(x = year, y = label)) +
    ggridges::geom_density_ridges(fill = RIDGE_COLOUR, colour = "white",
                                  alpha = 0.85, scale = 1.3,
                                  rel_min_height = 0.005, linewidth = 0.4) +
    ggplot2::scale_x_continuous(limits = herb_window, expand = c(0, 0)) +
    ggplot2::scale_y_discrete(expand = ggplot2::expansion(add = c(0.2, 1.4))) +
    ggplot2::labs(x = "Year of collection", y = NULL,
                  title = "When were the herbarium specimens collected?",
                  subtitle = "Dated specimens only; n = number of dated specimens") +
    plot_theme() +
    ggplot2::theme(axis.text.y = ggplot2::element_text(face = "italic", vjust = 0),
                   panel.grid.major.y = ggplot2::element_blank())
}

## species with at least two different years (a density needs some spread)
species_keep <- function(years, sel) {
  ok <- years[species %in% sel, .(k = data.table::uniqueN(year)), by = species]
  ok[k >= 2, species]
}

## ---- map of grid cells ----------------------------------------------------------------
##   sp     one species
##   poly   the study-area polygon, or NULL
##   info   one row of the results table for this species (for the subtitle)
plot_cells_map <- function(pd, sp, poly = NULL, info = NULL) {
  cells <- pd$cells[species == sp]
  if (nrow(cells) == 0) stop("No records of ", sp, " to map.")
  half <- pd$cell_m / 2

  ## map extent: the study area if there is one, otherwise all records
  if (!is.null(poly)) {
    bb <- sf::st_bbox(sf::st_transform(poly, pd$crs))
  } else {
    all <- pd$cells
    bb <- c(xmin = min(all$x) - half, ymin = min(all$y) - half,
            xmax = max(all$x) + half, ymax = max(all$y) + half)
  }
  pad <- 0.03 * max(bb["xmax"] - bb["xmin"], bb["ymax"] - bb["ymin"])

  sub <- NULL
  if (!is.null(info))
    sub <- sprintf("HDI %s  |  overlap %s%% of modern cells  |  %d km grid",
                   ifelse(is.na(info$HDI), "not available", round(info$HDI, 1)),
                   ifelse(is.na(info$overlap_pct), "-", round(info$overlap_pct, 1)),
                   round(pd$cell_m / 1000))

  p <- ggplot2::ggplot()
  borders <- country_borders()
  if (!is.null(borders))
    p <- p + ggplot2::geom_sf(data = borders, fill = "grey96", colour = "grey75",
                              linewidth = 0.25)
  p <- p +
    ggplot2::geom_tile(data = cells, ggplot2::aes(x = x, y = y, fill = status),
                       width = pd$cell_m, height = pd$cell_m)
  if (!is.null(poly))
    p <- p + ggplot2::geom_sf(data = poly, fill = NA, colour = "grey30",
                              linewidth = 0.4, linetype = "22")
  xlim <- c(bb[["xmin"]] - pad, bb[["xmax"]] + pad)
  ylim <- c(bb[["ymin"]] - pad, bb[["ymax"]] + pad)

  p + map_scale_and_north(xlim, ylim, pd$cells) +
    ggplot2::scale_fill_manual(values = PLOT_COLOURS, drop = FALSE, name = NULL,
                               labels = c("Herbarium only" = "Herbarium only",
                                          "Modern only"    = "Modern only",
                                          "Both"           = "Both (overlap)")) +
    ggplot2::coord_sf(crs = pd$crs, default_crs = NULL,
                      xlim = xlim, ylim = ylim, expand = FALSE) +
    ggplot2::labs(x = NULL, y = NULL, title = sp, subtitle = sub) +
    plot_theme() +
    ggplot2::theme(plot.title = ggplot2::element_text(face = "bold.italic"),
                   legend.position = "bottom",
                   panel.grid.major = ggplot2::element_line(colour = "grey90",
                                                            linewidth = 0.2))
}

## ---- collecting-effort map ----------------------------------------------------------
## All herbarium specimens of all species together, per grid cell: where have
## collectors been active? Cells with modern records but no specimens are shown
## in grey: places where the species occur today but nobody collected them.
plot_effort_map <- function(pd, poly = NULL) {
  per_cell <- pd$cells[, .(n_herb = sum(n_herb), n_mod = sum(n_mod),
                           n_sp = data.table::uniqueN(species[n_herb > 0])),
                       by = .(cell, x, y)]
  herb <- per_cell[n_herb > 0]
  gaps <- per_cell[n_herb == 0 & n_mod > 0]
  if (nrow(herb) == 0) stop("No herbarium specimens to map.")
  half <- pd$cell_m / 2

  ## map extent: the study area if there is one, otherwise all records
  if (!is.null(poly)) {
    bb <- sf::st_bbox(sf::st_transform(poly, pd$crs))
  } else {
    bb <- c(xmin = min(per_cell$x) - half, ymin = min(per_cell$y) - half,
            xmax = max(per_cell$x) + half, ymax = max(per_cell$y) + half)
  }
  pad  <- 0.03 * max(bb["xmax"] - bb["xmin"], bb["ymax"] - bb["ymin"])
  xlim <- c(bb[["xmin"]] - pad, bb[["xmax"]] + pad)
  ylim <- c(bb[["ymin"]] - pad, bb[["ymax"]] + pad)

  sub <- sprintf("All species together: %s specimens in %s cells",
                 format(sum(herb$n_herb), big.mark = ","),
                 format(nrow(herb), big.mark = ","))
  cap <- sprintf("Grey: %s cells with modern records but no herbarium specimens",
                 format(nrow(gaps), big.mark = ","))

  p <- ggplot2::ggplot()
  borders <- country_borders()
  if (!is.null(borders))
    p <- p + ggplot2::geom_sf(data = borders, fill = "grey96", colour = "grey75",
                              linewidth = 0.25)
  if (nrow(gaps))
    p <- p + ggplot2::geom_tile(data = gaps, ggplot2::aes(x = x, y = y),
                                fill = "grey70", width = pd$cell_m, height = pd$cell_m)
  p <- p +
    ggplot2::geom_tile(data = herb, ggplot2::aes(x = x, y = y, fill = n_herb),
                       width = pd$cell_m, height = pd$cell_m)
  if (!is.null(poly))
    p <- p + ggplot2::geom_sf(data = poly, fill = NA, colour = "grey30",
                              linewidth = 0.4, linetype = "22")
  p + map_scale_and_north(xlim, ylim, per_cell) +
    ## viridis: ordered from dark to light, readable with colour blindness
    ggplot2::scale_fill_viridis_c(name = "Specimens\nper cell", trans = "log10",
                                  option = "viridis", direction = -1,
                                  labels = function(b) format(b, big.mark = ",",
                                                              scientific = FALSE)) +
    ggplot2::coord_sf(crs = pd$crs, default_crs = NULL,
                      xlim = xlim, ylim = ylim, expand = FALSE) +
    ggplot2::labs(x = NULL, y = NULL,
                  title = "Where have herbarium specimens been collected?",
                  subtitle = sub, caption = cap) +
    plot_theme() +
    ggplot2::theme(legend.position = "right",
                   plot.caption = ggplot2::element_text(colour = "grey35", hjust = 0),
                   plot.caption.position = "plot",
                   panel.grid.major = ggplot2::element_line(colour = "grey90",
                                                            linewidth = 0.2))
}

## scale bar and north arrow, together in one small block
## The map uses an equal-area projection in metres, so distances along the
## bar are true at the centre of the map; north points up.
## The block goes into the map corner with the fewest grid cells, so it does
## not hide data. 'cells' are the cell centres of all species (x, y).
map_scale_and_north <- function(xlim, ylim, cells = NULL) {
  W <- diff(xlim); H <- diff(ylim)

  ## a round length of about a fifth of the map width
  nice <- c(1, 2, 5, 10, 20, 25, 50, 100, 200, 250, 500, 1000, 2000)
  len_km <- max(nice[nice * 1000 <= 0.2 * W], nice[1])
  len <- len_km * 1000

  ## size of the whole block (bar + arrow + labels + margins)
  bw <- len + 0.11 * W
  bh <- 0.13 * H
  m  <- 0.02                                       # distance from the map edge

  corners <- list(
    br = c(xlim[2] - m * W - bw, ylim[1] + m * H),
    bl = c(xlim[1] + m * W,      ylim[1] + m * H),
    tr = c(xlim[2] - m * W - bw, ylim[2] - m * H - bh),
    tl = c(xlim[1] + m * W,      ylim[2] - m * H - bh))
  pick <- "br"
  if (!is.null(cells) && nrow(cells)) {
    n <- vapply(corners, function(c0) sum(cells$x >= c0[1] & cells$x <= c0[1] + bw &
                                          cells$y >= c0[2] & cells$y <= c0[2] + bh),
                numeric(1))
    pick <- names(which.min(n))
  }
  bx <- corners[[pick]][1]; by <- corners[[pick]][2]

  x0 <- bx + 0.02 * W                 # bar start
  y0 <- by + 0.045 * H                # bar bottom
  h  <- 0.012 * H                     # bar thickness
  ax <- x0 + len + 0.05 * W           # arrow position, right of the bar

  list(
    ## light box behind, so the block stays readable
    ggplot2::annotate("rect", xmin = bx, xmax = bx + bw, ymin = by, ymax = by + bh,
                      fill = "white", alpha = 0.85, colour = NA),
    ## the bar: two halves, dark and white
    ggplot2::annotate("rect", xmin = x0, xmax = x0 + len / 2, ymin = y0, ymax = y0 + h,
                      fill = "grey15", colour = "grey15", linewidth = 0.3),
    ggplot2::annotate("rect", xmin = x0 + len / 2, xmax = x0 + len, ymin = y0,
                      ymax = y0 + h, fill = "white", colour = "grey15", linewidth = 0.3),
    ggplot2::annotate("text", x = c(x0, x0 + len), y = y0 - 0.008 * H,
                      label = c("0", paste(len_km, "km")),
                      vjust = 1, size = 2.8, colour = "grey15"),
    ## north arrow
    ggplot2::annotate("segment", x = ax, xend = ax, y = y0, yend = y0 + 0.055 * H,
                      colour = "grey15", linewidth = 0.6,
                      arrow = grid::arrow(length = grid::unit(0.16, "cm"), type = "closed")),
    ggplot2::annotate("text", x = ax, y = y0 + 0.062 * H, label = "N",
                      vjust = 0, size = 3.2, fontface = "bold", colour = "grey15")
  )
}

## country borders for the background, if the 'maps' package is installed
country_borders <- function() {
  if (!requireNamespace("maps", quietly = TRUE)) return(NULL)
  w <- sf::st_as_sf(maps::map("world", plot = FALSE, fill = TRUE))
  suppressWarnings(sf::st_make_valid(w))
}

## ---- saving a plot ------------------------------------------------------------------------
##   type  "png" (300 dpi, for slides) or "pdf" (vector, sharp at any size)
save_plot <- function(file, plot, width, height, type = c("png", "pdf")) {
  type <- match.arg(type)
  if (type == "pdf") {
    ## cairo keeps special characters (e.g. the degree sign) intact, if available
    dev <- if (capabilities("cairo")) grDevices::cairo_pdf else "pdf"
    ggplot2::ggsave(file, plot, width = width, height = height, device = dev)
  } else {
    ggplot2::ggsave(file, plot, width = width, height = height, dpi = 300,
                    device = "png", bg = "white")
  }
}

## ---- shared look ------------------------------------------------------------------------
plot_theme <- function() {
  ggplot2::theme_minimal(base_size = 13) +
    ggplot2::theme(plot.title = ggplot2::element_text(face = "bold", size = 14),
                   plot.subtitle = ggplot2::element_text(colour = "grey35"),
                   panel.grid.minor = ggplot2::element_blank(),
                   plot.title.position = "plot")
}
