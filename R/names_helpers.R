## =============================================================================
## Species names: match them to GBIF's taxonomy, let the user check the result,
## then use the same name for the same species in both datasets.
##
## Why: if the herbarium file uses an old name and the modern file the current
## one, the HDI treats them as two species and their overlap becomes zero.
## =============================================================================

SYNONYM_STATUS <- c("SYNONYM", "HETEROTYPIC_SYNONYM", "HOMOTYPIC_SYNONYM",
                    "PROPARTE_SYNONYM")
INFRA_RANKS    <- c("SUBSPECIES", "VARIETY", "FORM")

## colours for the Result column (light, with the label written in each cell,
## so the meaning never depends on colour alone)
NAME_COLOURS <- c("matched" = "#DDEFE3", "changed" = "#FBEBC8", "not found" = "#F6D5D1")

## ---- match the names ------------------------------------------------------------
##   names          species names found in the data
##   merge_synonyms use the accepted name for synonyms
##   merge_infra    merge subspecies, varieties and forms into their species
## Returns one row per name, with the name the app will use.
match_species_names <- function(names, merge_synonyms = TRUE, merge_infra = TRUE) {
  names <- sort(unique(trimws(names[!is.na(names) & nzchar(trimws(names))])))
  if (length(names) == 0) stop("The data contain no species names.")

  m <- tryCatch(
    rgbif::name_backbone_checklist(data.frame(name = names, kingdom = "Plantae")),
    error = function(e) stop("Could not reach GBIF to check the species names. ",
                             "Try again, or choose 'Use my names as they are' ",
                             "in the settings."))
  m <- data.table::as.data.table(m)
  col <- function(x) if (x %in% names(m)) as.character(m[[x]]) else rep(NA_character_, nrow(m))

  rank      <- col("rank")
  status    <- col("status")
  match     <- col("matchType")
  canonical <- col("canonicalName")
  species   <- col("species")          # the (accepted) species of the match
  sci       <- col("scientificName")

  found <- !is.na(col("usageKey")) & match %in% c("EXACT", "FUZZY") &
           rank %in% c("SPECIES", INFRA_RANKS)
  syn   <- status %in% SYNONYM_STATUS
  infra <- rank %in% INFRA_RANKS

  use    <- names                       # default: keep the user's name
  reason <- character(length(names))

  for (i in seq_along(names)) {
    if (!found[i]) {
      reason[i] <- if (!is.na(rank[i]) && match[i] == "HIGHERRANK")
        sprintf("Only matched to the %s level (%s)", tolower(rank[i]), canonical[i])
      else "Not found on GBIF"
      next
    }
    target <- canonical[i]
    why    <- character(0)
    if (match[i] == "FUZZY") why <- c(why, "spelling corrected")
    if (syn[i] && merge_synonyms && !is.na(species[i])) {
      target <- species[i]
      why    <- c(why, "synonym, replaced by the accepted name")
    } else if (syn[i]) {
      why <- c(why, "synonym, kept (merging synonyms is switched off)")
    }
    if (infra[i] && merge_infra && !is.na(species[i]) && !syn[i]) {
      target <- species[i]
      why    <- c(why, sprintf("%s merged into its species", tolower(rank[i])))
    }
    if (identical(status[i], "DOUBTFUL")) why <- c(why, "GBIF marks this name as doubtful")
    if (length(why) == 0 && target != names[i]) why <- "written as in GBIF"
    use[i]    <- target
    reason[i] <- paste(why, collapse = "; ")
  }

  result <- ifelse(!found, "not found", ifelse(use != names, "changed", "matched"))

  out <- data.table::data.table(
    `Your name`     = names,
    `GBIF match`    = ifelse(found, sci, ""),
    Result          = result,
    Reason          = reason,
    `Use this name` = use)
  out <- add_merge_notes(out)
  ## rows to check first: not found, then changed, then matched
  out[order(match(Result, c("not found", "changed", "matched")), `Your name`)]
}

## add a note when several of the user's names end up as the same species
add_merge_notes <- function(map) {
  map <- data.table::copy(map)
  groups <- split(map$`Your name`, map$`Use this name`)
  for (g in groups[lengths(groups) > 1]) {
    for (nm in g) {
      i <- which(map$`Your name` == nm)
      note <- paste("counted together with", paste(setdiff(g, nm), collapse = ", "))
      map$Reason[i] <- if (nzchar(map$Reason[i])) paste0(map$Reason[i], "; ", note) else note
    }
  }
  map
}

## ---- use the names ----------------------------------------------------------------
## Replaces each species name by the name chosen in the table.
## Species whose 'Use this name' was left empty are removed.
apply_names <- function(dt, map) {
  if (is.null(map)) return(dt)
  dt <- data.table::as.data.table(dt)
  lookup <- stats::setNames(trimws(map$`Use this name`), map$`Your name`)
  sp <- trimws(as.character(dt$species))
  new <- ifelse(sp %in% names(lookup), lookup[sp], sp)
  dt[, species := new]
  dt[!is.na(species) & nzchar(species)]
}

## short summary for above the results
names_summary <- function(map) {
  n <- table(factor(map$Result, levels = names(NAME_COLOURS)))
  sprintf("Species names: %d matched, %d changed, %d not found on GBIF (kept as given).",
          n[["matched"]], n[["changed"]], n[["not found"]])
}
