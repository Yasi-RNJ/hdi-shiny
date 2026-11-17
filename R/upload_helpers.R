## =============================================================================
## Reading the user's own CSV files, forgiving common formatting differences
##
##   - separated by commas, semicolons or tabs (detected automatically)
##   - decimal commas in the coordinates (46,5 instead of 46.5), as written by
##     Excel with Italian or Dutch settings
## =============================================================================

UPLOAD_FORMATS <- c(".csv", ".txt")

##   path  where Shiny saved the upload
##   name  the original file name (used in messages)
## Returns list(data, note): note says what was converted, or NULL.
read_upload <- function(path, name) {
  ## fread finds the separator (comma, semicolon or tab) by itself
  d <- tryCatch(data.table::fread(path, encoding = "UTF-8"),
                error = function(e) stop("The file '", name, "' could not be read. ",
                                         "Please save it as a CSV file."))

  ## decimal commas in the coordinates: 46,5 -> 46.5
  fixed <- character(0)
  for (v in intersect(c("decimalLatitude", "decimalLongitude"), names(d))) {
    x <- d[[v]]
    if (is.character(x) && any(grepl("^\\s*-?[0-9]+,[0-9]+\\s*$", x))) {
      data.table::set(d, j = v, value = suppressWarnings(
        as.numeric(sub(",", ".", trimws(x), fixed = TRUE))))
      fixed <- c(fixed, v)
    }
  }

  note <- NULL
  if (length(fixed))
    note <- sprintf("In '%s', decimal commas in %s were read as decimal points (e.g. 46,5 as 46.5).",
                    name, paste(fixed, collapse = " and "))
  list(data = d, note = note)
}
