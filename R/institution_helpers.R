## =============================================================================
## Which institutions hold the most herbarium specimens of the selected species?
##
## Counts the herbarium records the HDI used (after clipping to the study area
## and after the name check), by their institutionCode. Full institution names
## can be looked up in GBIF's registry of collections (GRSciColl, which includes
## Index Herbariorum).
## =============================================================================

## ---- the table ---------------------------------------------------------------------
##   herb      herbarium records used for the HDI
##   sel       selected species
##   together  TRUE: all selected species together; FALSE: one block per species
##   top       how many institutions to show (per species, or in total)
institution_table <- function(herb, sel, together = FALSE, top = 10) {
  if (!"institutionCode" %in% names(herb))
    stop("The herbarium data have no 'institutionCode' column, so the institutions ",
         "cannot be listed. GBIF data always have it; for your own file, add it ",
         "(see 'How to prepare your data').")

  h <- data.table::as.data.table(herb)[species %in% sel]
  if (nrow(h) == 0) stop("No herbarium records for the selected species.")
  h[, code := trimws(as.character(institutionCode))]
  h[is.na(code) | !nzchar(code), code := "(no code)"]
  h[, yr := suppressWarnings(as.integer(year))]

  by <- if (together) "code" else c("species", "code")
  tab <- h[, .(Specimens = .N,
               Dated     = sum(!is.na(yr)),
               First     = if (any(!is.na(yr))) min(yr, na.rm = TRUE) else NA_integer_,
               Last      = if (any(!is.na(yr))) max(yr, na.rm = TRUE) else NA_integer_,
               `No. of species` = data.table::uniqueN(species)),
           by = by]

  ## share of all specimens (of that species, or of all selected species)
  if (together) {
    tab[, `Share %` := round(100 * Specimens / sum(Specimens), 1)]
    tab <- tab[order(-Specimens)][seq_len(min(.N, top))]
  } else {
    tab[, `Share %` := round(100 * Specimens / sum(Specimens), 1), by = species]
    tab[, `No. of species` := NULL]
    tab <- tab[order(match(species, sel), -Specimens)]
    tab <- tab[, .SD[seq_len(min(.N, top))], by = species]
  }
  tab[, Years := data.table::fifelse(is.na(First), "-", paste0(First, "-", Last))]
  tab[, c("First", "Last") := NULL]
  data.table::setnames(tab, "code", "Code")
  if (!together) data.table::setnames(tab, "species", "Species")
  tab[]
}

## ---- full names from GBIF's registry of collections ------------------------------------
## Results are kept for the session, so each code is looked up only once.
inst_cache <- new.env()

lookup_institution_names <- function(codes) {
  codes <- unique(codes[codes != "(no code)"])
  todo  <- setdiff(codes, ls(inst_cache))
  for (cd in todo) {
    url <- paste0("https://api.gbif.org/v1/grscicoll/lookup?institutionCode=",
                  utils::URLencode(cd, reserved = TRUE))
    res <- tryCatch(suppressWarnings(jsonlite::fromJSON(url)), error = function(e) NULL)
    if (is.null(res)) next              # GBIF not reachable: try again next time
    m   <- res$institutionMatch
    nm  <- if (!is.null(m$entity$name) && !identical(m$matchType, "NONE")) {
      ctry <- m$entity$address$country %||% m$entity$mailingAddress$country
      if (!is.null(ctry)) sprintf("%s (%s)", m$entity$name, ctry) else m$entity$name
    } else ""
    assign(cd, nm, envir = inst_cache)
  }
  vapply(codes, function(cd) if (exists(cd, envir = inst_cache, inherits = FALSE))
    get(cd, envir = inst_cache) else "", character(1))
}

`%||%` <- function(a, b) if (is.null(a)) b else a

## add a 'Name' column next to the codes
add_institution_names <- function(tab) {
  nm <- lookup_institution_names(tab$Code)
  tab[, Name := ifelse(Code %in% names(nm), nm[Code], "")]
  first <- intersect(c("Species", "Code", "Name"), names(tab))   # name right after the code
  data.table::setcolorder(tab, c(first, setdiff(names(tab), first)))
  tab[]
}
