## =============================================================================
## Herbarium Density Index (HDI) app
##
## Upload a herbarium file and a modern file (or use the sample data),
## choose the settings, calculate the HDI and see the table.
## =============================================================================

library(shiny)
library(data.table)
library(DT)

source("R/hdi_functions.R")
source("R/settings_helpers.R")
source("R/guide_ui.R")

## allow uploads up to 500 MB (Shiny's default is 5 MB)
options(shiny.maxRequestSize = 500 * 1024^2)

## ---- user interface ---------------------------------------------------------
ui <- fluidPage(
  titlePanel("Herbarium Density Index (HDI)"),

  sidebarLayout(
    sidebarPanel(
      ## -- 1. data
      h4("1. Data"),
      checkboxInput("use_sample", "Use the sample data (10 Alpine species)",
                    value = TRUE),
      conditionalPanel(
        condition = "!input.use_sample",
        fileInput("herb_file", "Herbarium records (CSV)", accept = ".csv"),
        fileInput("mod_file",  "Modern records (CSV)",    accept = ".csv"),
        helpText("Required columns: species, decimalLatitude,",
                 "decimalLongitude, year. See the tab",
                 "'How to prepare your data'.")
      ),

      ## -- 2. settings
      h4("2. Settings"),
      selectInput("proj", "Projection", choices = PROJ_CHOICES, selected = "auto"),
      conditionalPanel(
        condition = "input.proj == 'custom'",
        textInput("proj_custom", "EPSG code", placeholder = "e.g. 3035")
      ),
      actionLink("proj_help", "Which projection should I choose?"),
      br(), br(),

      numericInput("grid_km", "Grid cell size (km)", value = HDI_DEFAULTS$grid_km,
                   min = 1, step = 1),
      numericInput("bin_yr", "Time bin width (years)", value = HDI_DEFAULTS$bin_yr,
                   min = 1, step = 1),

      tags$label("Herbarium period"),
      fluidRow(
        column(6, numericInput("herb_start", "from", HDI_DEFAULTS$herb_window[1], step = 1)),
        column(6, numericInput("herb_end",   "to",   HDI_DEFAULTS$herb_window[2], step = 1))
      ),
      tags$label("Modern period"),
      fluidRow(
        column(6, numericInput("mod_start", "from", HDI_DEFAULTS$mod_window[1], step = 1)),
        column(6, numericInput("mod_end",   "to",   HDI_DEFAULTS$mod_window[2], step = 1))
      ),
      helpText("Defaults are the settings used in Ranjbaran et al."),

      ## friendly messages about the settings appear here
      uiOutput("settings_msg"),

      ## -- 3. calculate
      h4("3. Calculate"),
      actionButton("run", "Calculate HDI", class = "btn-primary")
    ),

    mainPanel(
      tabsetPanel(
        tabPanel("Results",
                 br(),
                 textOutput("status"),
                 br(),
                 DTOutput("results")),
        tabPanel("How to prepare your data",
                 guide_ui())
      )
    )
  )
)

## ---- server -----------------------------------------------------------------
server <- function(input, output, session) {

  ## -- the settings, collected in one place
  settings <- reactive(list(
    grid_km     = input$grid_km,
    bin_yr      = input$bin_yr,
    herb_window = c(input$herb_start, input$herb_end),
    mod_window  = c(input$mod_start,  input$mod_end)
  ))

  settings_problems <- reactive({
    s <- settings()
    check_settings(s$grid_km, s$bin_yr, s$herb_window, s$mod_window)
  })

  ## show problems under the settings, as soon as the user types them
  output$settings_msg <- renderUI({
    msg <- settings_problems()
    if (length(msg) == 0) return(NULL)
    div(class = "alert alert-warning", style = "padding: 8px; font-size: 90%;",
        lapply(msg, function(m) p(m, style = "margin: 0 0 4px 0;")))
  })

  ## the Calculate button only works when the settings are fine
  observe({
    if (length(settings_problems()) > 0) {
      session$sendCustomMessage("disable_run", TRUE)
    } else {
      session$sendCustomMessage("disable_run", FALSE)
    }
  })

  ## -- projection guide
  observeEvent(input$proj_help, {
    showModal(modalDialog(
      title = "Which projection should I choose?",
      p("The HDI counts specimens per grid cell, so every cell must cover the",
        "same area. An equal-area projection centred close to your study area",
        "keeps the cells equal and the distortion small."),
      tags$ul(
        tags$li(strong("Automatic:"), " centred on the middle of your records.",
                " A good choice in most cases."),
        tags$li(strong("A region:"), " centred on that region. Use it when you want",
                " the same grid for several analyses in the same region."),
        tags$li(strong("Europe (EPSG:3035):"), " the official European equal-area",
                " projection, used in Ranjbaran et al. Choose it to reproduce the paper."),
        tags$li(strong("Custom EPSG code:"), " any projection you know. It should be",
                " an equal-area projection, otherwise cells will differ in size.")
      ),
      p("Study areas larger than a continent will have some distortion with any",
        "single projection."),
      easyClose = TRUE, footer = modalButton("Close")
    ))
  })

  ## -- example files on the guide page
  output$dl_example_herb <- downloadHandler(
    filename = "example_herbarium.csv",
    content  = function(file) file.copy("data/sample/sample_herbarium.csv", file)
  )
  output$dl_example_mod <- downloadHandler(
    filename = "example_modern.csv",
    content  = function(file) file.copy("data/sample/sample_modern.csv", file)
  )

  ## -- read the two datasets: sample files or the user's uploads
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

  ## -- calculate, only when the button is clicked
  results <- eventReactive(input$run, {
    validate(need(length(settings_problems()) == 0, "Please check the settings."))
    d <- read_data()
    s <- settings()

    withProgress(message = "Calculating HDI...", {
      tryCatch({
        crs <- make_crs(input$proj, input$proj_custom,
                        lat = c(d$herb$decimalLatitude,  d$mod$decimalLatitude),
                        lon = c(d$herb$decimalLongitude, d$mod$decimalLongitude))
        res <- build_metrics(d$herb, d$mod,
                             grid_km = s$grid_km, bin_yr = s$bin_yr,
                             herb_window = s$herb_window, mod_window = s$mod_window,
                             crs = crs)
        list(table = res, crs = crs)
      },
      error = function(e) {
        showNotification(conditionMessage(e), type = "error", duration = NULL)
        NULL
      })
    })
  })

  output$status <- renderText({
    req(results())
    sprintf("%d species scored. Projection: %s",
            sum(!is.na(results()$table$HDI)), results()$crs)
  })

  output$results <- renderDT({
    req(results())
    tab <- results()$table[order(HDI_rank),
                           .(species, HDI = round(HDI, 1), rank = HDI_rank,
                             sheets = n_sheets, cells = n_cells,
                             bins = n_bins_occupied, modern = n_modern,
                             `overlap %` = round(overlap_pct, 1), reliability)]
    datatable(tab, rownames = FALSE, options = list(pageLength = 25))
  })
}

## small piece of JavaScript to switch the Calculate button on and off
js <- tags$script(HTML(
  "Shiny.addCustomMessageHandler('disable_run', function(off) {
     document.getElementById('run').disabled = off;
   });"))

shinyApp(tagList(js, ui), server)
