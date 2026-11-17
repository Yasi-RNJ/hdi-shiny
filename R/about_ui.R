## =============================================================================
## "About the HDI" page: what the index measures and how to read it
## =============================================================================

about_ui <- function() {
  tagList(
    h3("About the HDI"),

    h4("Where the idea came from"),
    p("The HDI started with a practical problem. We were planning a genomic",
      "comparison between past and present populations of alpine plants, using DNA",
      "from herbarium specimens alongside samples from living populations. Before",
      "any lab work, we had to decide which species to study, and that turned out",
      "to be far from simple."),
    p("For most species, we did not know how many specimens existed, which",
      "collections held them, or where and when they had been collected. A species",
      "could look well represented in a herbarium and still be a poor choice: its",
      "sheets might all come from one valley, or one decade, or from places where",
      "the species no longer grows. Finding out meant digging through collection",
      "after collection, species by species."),
    p("The HDI grew out of that struggle. It turns the scattered information in",
      "herbarium records into one comparable score per species, so that choosing",
      "species for a past-present study becomes a comparison of numbers rather",
      "than a guess. The method is described in", paste0(PAPER_REF, ".")),

    h4("What it measures"),
    p("The Herbarium Density Index (HDI) summarises how well herbarium collections",
      "document a species through space and time, and how well they match where",
      "the species is found today. It runs from 0 to 100: higher means the species",
      "has many specimens, spread widely and evenly over its area and over time,",
      "in the places where it still occurs."),

    h4("Six inputs"),
    p("All inputs are calculated on the grid of square cells and the time bins",
      "chosen in the settings."),
    tags$table(
      class = "table table-condensed", style = "width: auto;",
      tags$thead(tags$tr(tags$th("Input"), tags$th("What it measures"))),
      tags$tbody(
        tags$tr(tags$td(strong("Number of specimens")),
                tags$td("All herbarium sheets of the species, dated or not.")),
        tags$tr(tags$td(strong("Number of cells")),
                tags$td("Grid cells with at least one herbarium sheet.")),
        tags$tr(tags$td(strong("Spatial evenness")),
                tags$td("Whether the sheets are spread evenly over those cells,",
                        "or concentrated in a few.")),
        tags$tr(tags$td(strong("Temporal coverage")),
                tags$td("Share of the time bins in the herbarium period that have",
                        "at least one dated sheet.")),
        tags$tr(tags$td(strong("Temporal evenness")),
                tags$td("Whether the dated sheets are spread evenly over those",
                        "bins, or concentrated in a few periods.")),
        tags$tr(tags$td(strong("Overlap")),
                tags$td("Share of the cells with modern records that also have",
                        "herbarium sheets: how much of today's distribution has",
                        "a historical baseline."))
      )
    ),
    p("Evenness is 1 minus the Gini coefficient of the sheets per cell (or per",
      "time bin), corrected for the number of occupied cells or bins, so that it",
      "runs from 0 (all sheets in one place) to 1 (perfectly even)."),

    h4("Four dimensions"),
    tags$ul(
      tags$li(strong("Intensity:"), " the number of specimens."),
      tags$li(strong("Space:"), " the number of cells combined with spatial evenness."),
      tags$li(strong("Time:"), " temporal coverage combined with temporal evenness."),
      tags$li(strong("Overlap"), " with the modern distribution.")
    ),
    p("Counts that span very different sizes (specimens, cells, overlap) are put",
      "on a logarithmic scale first. Each pair of inputs is combined with a",
      "geometric mean, and the HDI is 100 times the geometric mean of the four",
      "dimensions."),

    h4("How to read a score"),
    tags$ul(
      tags$li(strong("Scores are relative."), " Specimens and cells are scaled",
              " against the best-documented species in the same analysis. A",
              " species' HDI therefore depends on which other species are analysed",
              " with it: compare scores within one run, not between runs."),
      tags$li(strong("A weak dimension pulls the score down strongly."), " Because",
              " the dimensions are multiplied, a species with no overlap gets an HDI",
              " of 0, however many specimens it has."),
      tags$li(strong("Undated specimens count"), " for intensity and space, but not",
              " for time."),
      tags$li(strong("Settings matter."), " Grid size, time bins, projection and",
              " study area all change the inputs. Report them together with the",
              " scores.")
    ),

    h4("Reliability"),
    p("The reliability column flags scores to use with care:"),
    tags$ul(
      tags$li(strong("very sparse:"), " fewer than 5 herbarium sheets."),
      tags$li(strong("degenerate gini:"), " sheets in a single cell or a single time",
              " bin, so evenness cannot be measured."),
      tags$li(strong("no modern records:"), " overlap, and therefore the HDI, cannot",
              " be calculated."),
      tags$li(strong("no herbarium records:"), " the species occurs only in the",
              " modern data.")
    ),

    h4("Reference"),
    p("The method is described in", paste0(PAPER_REF, "."), "The full citation",
      "will be added here once the paper is published.")
  )
}

## the paper: update this once it is published (title, journal, DOI)
PAPER_REF <- "Ranjbaran et al. (in review)"
