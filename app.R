## =============================================================================
## Herbarium Density Index (HDI) app: first version
##
## Upload a herbarium file and a modern file (or use the sample data),
## calculate the HDI with the paper's default settings, and see the table.
## =============================================================================

library(shiny)
library(data.table)
library(DT)

source("R/hdi_functions.R")

## allow uploads up to 500 MB (Shiny's default is 5 MB)
options(shiny.maxRequestSize = 500 * 1024^2)

## ---- user interface ---------------------------------------------------------
ui <- fluidPage(
  titlePanel("Herbarium Density Index (HDI)"),

  sidebarLayout(
    sidebarPanel(
      h4("1. Data"),
      checkboxInput("use_sample", "Use the sample data (10 Alpine species)",
                    value = TRUE),

      conditionalPanel(
        condition = "!input.use_sample",
        fileInput("herb_file", "Herbarium records (CSV)", accept = ".csv"),
        fileInput("mod_file",  "Modern records (CSV)",    accept = ".csv"),
        helpText("Required columns: species, decimalLatitude,",
                 "decimalLongitude, year.")
      ),

      h4("2. Calculate"),
      actionButton("run", "Calculate HDI", class = "btn-primary")
    ),

    mainPanel(
      textOutput("status"),
      br(),
      DTOutput("results")
    )
  )
)

## ---- server -----------------------------------------------------------------
server <- function(input, output, session) {

  ## read the two datasets: sample files or the user's uploads
  read_data <- function() {
    if (input$use_sample) {
      list(herb = fread("data/sample/sample_herbarium.csv"),
           mod  = fread("data/sample/sample_modern.csv"))
    } else {
      validate(
        need(input$herb_file, "Please upload the herbarium file."),
        need(input$mod_file,  "Please upload the modern file.")
      )
      list(herb = fread(input$herb_file$datapath),
           mod  = fread(input$mod_file$datapath))
    }
  }

  ## run only when the button is clicked
  results <- eventReactive(input$run, {
    d <- read_data()
    withProgress(message = "Calculating HDI...", {
      tryCatch(
        build_metrics(d$herb, d$mod),
        error = function(e) {
          showNotification(conditionMessage(e), type = "error", duration = NULL)
          NULL
        })
    })
  })

  output$status <- renderText({
    req(results())
    sprintf("%d species scored.", sum(!is.na(results()$HDI)))
  })

  output$results <- renderDT({
    req(results())
    tab <- results()[order(HDI_rank),
                     .(species, HDI = round(HDI, 1), rank = HDI_rank,
                       sheets = n_sheets, cells = n_cells,
                       decades = n_bins_occupied, modern = n_modern,
                       `overlap %` = round(overlap_pct, 1), reliability)]
    datatable(tab, rownames = FALSE, options = list(pageLength = 25))
  })
}

shinyApp(ui, server)
