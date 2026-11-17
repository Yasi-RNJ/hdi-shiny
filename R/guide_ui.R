## =============================================================================
## "How to prepare your data" page
## =============================================================================

guide_ui <- function() {
  tagList(
    h3("How to prepare your data"),
    p("The app needs two files: one with ", strong("herbarium (historical) records"),
      " and one with ", strong("modern records"), ". Both are tables with one row",
      " per specimen or observation, saved as CSV."),
    p("Downloads from GBIF in the ", strong("Simple"), " format already have the right",
      " columns, so they can be uploaded as they are."),

    h4("Required columns"),
    tags$table(
      class = "table table-condensed", style = "width: auto;",
      tags$thead(tags$tr(tags$th("Column"), tags$th("What it contains"),
                         tags$th("Example"))),
      tags$tbody(
        tags$tr(tags$td(code("species")),
                tags$td("Species name (genus and species epithet)"),
                tags$td("Gentiana bavarica")),
        tags$tr(tags$td(code("decimalLatitude")),
                tags$td("Latitude in decimal degrees (WGS84), from -90 to 90"),
                tags$td("46.4521")),
        tags$tr(tags$td(code("decimalLongitude")),
                tags$td("Longitude in decimal degrees (WGS84), from -180 to 180"),
                tags$td("11.2037")),
        tags$tr(tags$td(code("year")),
                tags$td("Year of collection or observation"),
                tags$td("1887"))
      )
    ),
    p("Column names must be written exactly like this (they follow the Darwin Core",
      " standard used by GBIF). Other columns are allowed and are ignored."),

    h4("Optional columns"),
    tags$ul(
      tags$li(code("institutionCode"), ": the herbarium holding the specimen",
              " (e.g. PAD, K, W). Needed for the list of institutions holding the",
              " most specimens.")
    ),

    h4("Rules"),
    tags$ul(
      tags$li(strong("Same species names in both files."), " If the herbarium file",
              " uses an old name and the modern file the current one, the app treats",
              " them as two species and the overlap becomes zero."),
      tags$li(strong("Same study area in both files."), " If one file covers a larger",
              " area than the other, the overlap is lower for reasons that have",
              " nothing to do with the species."),
      tags$li(strong("Undated herbarium specimens are welcome."), " Leave ", code("year"),
              " empty. They count for intensity and space, but not for time."),
      tags$li(strong("Modern records need a year."), " Records without a year, or outside",
              " the modern period in the settings, are left out."),
      tags$li(strong("Records without coordinates are left out.")),
      tags$li(strong("Coordinates in decimal degrees,"), " not degrees-minutes-seconds:",
              " write 46.5, not 46°30'.")
    ),

    h4("Common problems"),
    tags$ul(
      tags$li(strong("Latitude and longitude swapped."), " In Europe, latitude is",
              " roughly 35 to 70 and longitude roughly -10 to 40."),
      tags$li(strong("Decimal commas in coordinates."), " Excel with Italian or Dutch",
              " settings writes 46,5 instead of 46.5. The app needs a full stop",
              " as the decimal mark, so write coordinates as 46.5."),
      tags$li(strong("Placeholder coordinates"), " such as 0, 0 or the centre of a",
              " country. Remove them before uploading."),
      tags$li(strong("Spelling differences"), " in species names, such as extra spaces",
              " or author names in the ", code("species"), " column. Use only the",
              " genus and species epithet.")
    ),

    h4("Example files"),
    p("The sample data (10 Alpine species from GBIF) show the expected format:"),
    downloadButton("dl_example_herb", "Example herbarium file"),
    downloadButton("dl_example_mod",  "Example modern file"),
    br(), br(),
    p(em("Sample data from GBIF.org; see data/sample/CITATION.txt for the download DOIs."))
  )
}
