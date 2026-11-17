## =============================================================================
## Herbarium Density Index (HDI) app
##
## Get herbarium and modern records (sample data, your own files or GBIF),
## choose the settings, calculate the HDI and see the table.
## =============================================================================

library(shiny)
library(data.table)
library(DT)

source("R/hdi_functions.R")
source("R/settings_helpers.R")
source("R/guide_ui.R")
source("R/polygon_helpers.R")
source("R/area_check.R")
source("R/gbif_helpers.R")
source("R/names_helpers.R")
source("R/plot_helpers.R")
source("R/institution_helpers.R")
source("R/upload_helpers.R")
source("R/about_ui.R")

## allow uploads up to 500 MB (Shiny's default is 5 MB)
options(shiny.maxRequestSize = 500 * 1024^2)

## where each dataset can come from
DATA_SOURCES <- c("Sample data (10 Alpine species)" = "sample",
                  "Upload a file"                   = "upload",
                  "GBIF download key"               = "gbif_key",
                  "Search GBIF"                     = "gbif_search")

## the input controls for one dataset ("herb" or "mod")
data_source_ui <- function(which, label, basis_label) {
  tagList(
    radioButtons(paste0(which, "_src"), label, choices = DATA_SOURCES,
                 selected = "sample"),
    conditionalPanel(
      condition = sprintf("input.%s_src == 'upload'", which),
      fileInput(paste0(which, "_file"), NULL, accept = UPLOAD_FORMATS)
    ),
    conditionalPanel(
      condition = sprintf("input.%s_src == 'gbif_key'", which),
      textInput(paste0(which, "_key"), NULL,
                placeholder = "e.g. 0001863-261110092616502 or the download link"),
      checkboxInput(paste0(which, "_basis"), basis_label, value = TRUE)
    )
  )
}

## ---- user interface ---------------------------------------------------------
## ---- look of the app -----------------------------------------------------------
## Colours and fonts in one place, so they are easy to change later.
## The rest of the styling (sidebar, tables, footer) is in www/styles.css.
APP_THEME <- bslib::bs_theme(
  version      = 5,
  bg           = "#FFFFFF",
  fg           = "#1B2A23",
  primary      = "#2F8F5B",
  ## Google fonts, with ordinary system fonts as a fallback when offline
  base_font    = bslib::font_collection(bslib::font_google("Manrope", local = FALSE),
                                        "system-ui", "-apple-system", "Helvetica",
                                        "Arial", "sans-serif"),
  heading_font = bslib::font_collection(bslib::font_google("Manrope", local = FALSE),
                                        "system-ui", "-apple-system", "Helvetica",
                                        "Arial", "sans-serif"),
  code_font    = bslib::font_collection(bslib::font_google("IBM Plex Mono", local = FALSE),
                                        "Menlo", "Consolas", "monospace"),
  "font-size-base" = "0.95rem"
)
SIDEBAR_BG <- "#1E3A2F"     # dark forest green

## the line at the bottom of the page: update it once the paper is published
FOOTER_TEXT <- paste(
  "Herbarium Density Index (HDI), developed by Ranjbaran et al.",
  "The paper describing the method is in review; the full citation will appear",
  "here once it is published.")

## ---- user interface -----------------------------------------------------------------
ui <- bslib::page_sidebar(
  theme = APP_THEME,
  window_title = "Herbarium Density Index (HDI)",

  sidebar = bslib::sidebar(
    width = 330, bg = SIDEBAR_BG, open = "always", class = "app-sidebar",

    bslib::accordion(
      id = "side_sections", open = "Data", multiple = TRUE,

      ## -- data
      bslib::accordion_panel(
        "Data",
        data_source_ui("herb", "Herbarium records",
                       "Keep only preserved specimens (herbarium sheets)"),
        data_source_ui("mod", "Modern records",
                       "Keep only observations"),
        conditionalPanel(
          condition = "input.herb_src == 'upload' || input.mod_src == 'upload'",
          helpText("Files need the columns species, decimalLatitude,",
                   "decimalLongitude and year. See the tab",
                   "'How to prepare your data'.")
        ),
        conditionalPanel(
          condition = "input.herb_src == 'gbif_key' || input.mod_src == 'gbif_key'",
          helpText("Make the download on GBIF.org in the 'Simple' format, then paste",
                   "its key or link. One download with both specimens and",
                   "observations can be used for both datasets.")
        ),
        conditionalPanel(
          condition = "input.herb_src == 'gbif_search' || input.mod_src == 'gbif_search'",
          textAreaInput("gbif_species", "Species to search on GBIF",
                        placeholder = "e.g.\nGentiana bavarica\nPrimula auricula",
                        rows = 4),
          helpText("One name per line, or separated by commas or semicolons."),
          textInput("gbif_countries", "Countries (two-letter codes)",
                    placeholder = "e.g. IT, AT, CH"),
          helpText("Separated by commas, semicolons or spaces.",
                   "Give at least one country or upload a study-area polygon.",
                   "A quick search fetches at most 100,000 records per species;",
                   "for more, use a GBIF download key. Quick searches have no DOI:",
                   "to publish, use a GBIF download.")
        )
      ),

      ## -- study area
      bslib::accordion_panel(
        "Study area",
        fileInput("poly_file", "Polygon of the study area (optional)",
                  accept = POLY_FORMATS),
        helpText("Zipped shapefile (.zip with .shp, .shx, .dbf and .prj),",
                 "GeoPackage, GeoJSON or KML. Records outside the polygon are",
                 "removed from both datasets before the HDI is calculated."),
        uiOutput("poly_info")
      ),

      ## -- settings
      bslib::accordion_panel(
        "Settings",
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

        tags$label("Herbarium period", class = "control-label"),
        fluidRow(
          column(6, numericInput("herb_start", "from", HDI_DEFAULTS$herb_window[1], step = 1)),
          column(6, numericInput("herb_end",   "to",   HDI_DEFAULTS$herb_window[2], step = 1))
        ),
        tags$label("Modern period", class = "control-label"),
        fluidRow(
          column(6, numericInput("mod_start", "from", HDI_DEFAULTS$mod_window[1], step = 1)),
          column(6, numericInput("mod_end",   "to",   HDI_DEFAULTS$mod_window[2], step = 1))
        ),
        helpText("Defaults are the settings used in Ranjbaran et al."),

        radioButtons("names_mode", "Species names",
                     choices = c("Check them against GBIF's taxonomy (recommended)" = "gbif",
                                 "Use my names as they are" = "asis"),
                     selected = "gbif"),
        conditionalPanel(
          condition = "input.names_mode == 'gbif'",
          checkboxInput("merge_syn", "Merge synonyms under the accepted name", TRUE),
          checkboxInput("merge_infra", "Merge subspecies and varieties into the species", TRUE),
          helpText("Before calculating, a table shows how each name was matched,",
                   "so you can check and change it.")
        )
      )
    ),

    ## friendly messages about the settings appear here
    uiOutput("settings_msg"),
    actionButton("run", "Calculate HDI", class = "btn-primary btn-run"),

    ## small piece of JavaScript to switch the Calculate button on and off
    tags$script(HTML(
      "Shiny.addCustomMessageHandler('disable_run', function(off) {
         document.getElementById('run').disabled = off;
       });"))
  ),

  ## -- main area
  tags$head(tags$link(rel = "stylesheet", href = "styles.css")),
  div(class = "app-header",
      h1("Herbarium Density Index (HDI)"),
      p(class = "app-subtitle",
        "How well do herbarium collections document a species through space and time?")),

  bslib::navset_underline(
    id = "main_tabs",
    bslib::nav_panel("Results",
      uiOutput("summary_boxes"),
      uiOutput("status"),
      uiOutput("dl_results_ui"),
      DTOutput("results")),

    bslib::nav_panel("Plots",
      uiOutput("plots_hint"),
      h4("Herbarium specimens through time"),
      selectizeInput("ridge_species", "Species (in the order shown)",
                     choices = NULL, multiple = TRUE, width = "100%",
                     options = list(plugins = list("remove_button"))),
      helpText("Click in the empty space of the box to add a species",
               "(type to search); × removes it. New species are added",
               "at the bottom."),
      uiOutput("ridge_ui"),
      div(class = "dl-row",
          downloadButton("dl_ridge_png", "Download PNG"),
          downloadButton("dl_ridge_pdf", "Download PDF")),
      hr(),
      h4("Where are the herbarium and modern records?"),
      selectInput("map_species", "Species", choices = NULL, width = "50%"),
      plotOutput("map_plot", height = "560px"),
      div(class = "dl-row",
          downloadButton("dl_map_png", "Download PNG"),
          downloadButton("dl_map_pdf", "Download PDF")),
      hr(),
      h4("Collecting effort: all species together"),
      helpText("Specimens of all species in the analysis, per grid cell. Grey cells",
               "have modern records but no herbarium specimens: possible gaps in",
               "collecting."),
      plotOutput("effort_plot", height = "560px"),
      div(class = "dl-row",
          downloadButton("dl_effort_png", "Download PNG"),
          downloadButton("dl_effort_pdf", "Download PDF"))),

    bslib::nav_panel("Institutions",
      p("Which herbaria hold the most specimens of these species? Counts",
        "use the herbarium records of the HDI calculation (inside the",
        "study area, after the name check), by their institution code."),
      selectizeInput("inst_species", "Species", choices = NULL,
                     multiple = TRUE, width = "100%",
                     options = list(plugins = list("remove_button"))),
      fluidRow(
        column(5, radioButtons("inst_mode", NULL,
                               c("For each species" = "each",
                                 "All selected species together" = "together"))),
        column(3, numericInput("inst_top", "Show the top", 10, min = 1, step = 1)),
        column(4, checkboxInput("inst_names",
                                "Look up full institution names on GBIF", TRUE))
      ),
      DTOutput("inst_table"),
      div(class = "dl-row", downloadButton("dl_inst", "Download this table (CSV)"))),

    bslib::nav_panel("About the HDI", about_ui()),
    bslib::nav_panel("How to prepare your data", guide_ui())
  ),

  div(class = "app-footer", FOOTER_TEXT)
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
      p("The app lays a grid of square cells over a flat map and counts specimens",
        "per cell. For the counts to be fair, every cell must cover the same area",
        "on the ground. The projection (the way the round Earth is drawn flat)",
        "decides this. The first three options below all keep the cells equal in",
        "area; they only differ in where the map is centred."),
      tags$ul(
        tags$li(strong("Automatic"), " (recommended): the map is centred on the middle",
                " of your records. Best for a single analysis."),
        tags$li(strong("A region"), " (e.g. Southeast Asia): the map is centred on a",
                " fixed point in that region, so the grid is always the same. Choose",
                " it when you want to compare several analyses of the same region,",
                " for example different plant groups. With Automatic, the centre",
                " moves with each dataset, and so do the cell borders."),
        tags$li(strong("Europe (EPSG:3035)"), ": the official European equal-area",
                " projection, used in Ranjbaran et al. Choose it to reproduce the",
                " results of the paper."),
        tags$li(strong("Custom EPSG code"), ": for users who know which projection",
                " they want. Use an equal-area projection; otherwise cells far from",
                " the centre cover a different area.")
      ),
      p("For study areas larger than a continent, every flat map distorts shapes",
        "somewhat, even when the areas stay equal."),
      easyClose = TRUE, footer = modalButton("Close")
    ))
  })

  ## -- study-area polygon: read it as soon as it is uploaded
  poly <- reactiveVal(NULL)

  observeEvent(input$poly_file, {
    p <- tryCatch(read_polygon(input$poly_file$datapath, input$poly_file$name),
                  error = function(e) {
                    showNotification(conditionMessage(e), type = "error",
                                     duration = NULL)
                    NULL
                  })
    poly(p)
    if (!is.null(p)) updateCheckboxInput(session, "use_poly", value = TRUE)
  })

  output$poly_info <- renderUI({
    req(poly())
    bb <- round(sf::st_bbox(poly()), 2)
    tagList(
      checkboxInput("use_poly", "Clip the records to this polygon", value = TRUE),
      helpText(sprintf("Polygon loaded: longitude %s to %s, latitude %s to %s.",
                       bb["xmin"], bb["xmax"], bb["ymin"], bb["ymax"]))
    )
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

  ## -- get one dataset ("herb" or "mod") from wherever the user chose
  ## GBIF downloads are kept for the session, so recalculating is quick
  gbif_cache <- new.env()

  get_dataset <- function(which, s, progress) {
    label <- if (which == "herb") "herbarium" else "modern"
    src   <- input[[paste0(which, "_src")]]

    if (src == "sample") {
      return(list(data = fread(sprintf("data/sample/sample_%s.csv", label)),
                  note = "sample data (10 Alpine species)",
                  citation = sample_citation(which)))
    }

    if (src == "upload") {
      f <- input[[paste0(which, "_file")]]
      if (is.null(f)) stop("Please upload the ", label, " file.")
      r <- read_upload(f$datapath, f$name)
      return(list(data = r$data, fix_note = r$note))
    }

    if (src == "gbif_key") {
      key   <- parse_gbif_key(input[[paste0(which, "_key")]])
      basis <- if (isTRUE(input[[paste0(which, "_basis")]])) GBIF_BASIS[[which]] else NULL
      id    <- paste(key, paste(basis, collapse = "+"))
      if (is.null(gbif_cache[[id]])) {
        progress(sprintf("downloading GBIF download %s", key))
        gbif_cache[[id]] <- gbif_from_key(key, keep_basis = basis)
      }
      return(gbif_cache[[id]])
    }

    ## quick search
    species <- parse_species_list(input$gbif_species)
    if (length(species) == 0) stop("Please list the species to search on GBIF.")
    countries <- parse_countries(input$gbif_countries)
    use_poly  <- !is.null(poly()) && isTRUE(input$use_poly)
    if (length(countries) == 0 && !use_poly)
      stop("For a GBIF search, give at least one country or upload a study-area polygon.")

    progress("matching species names on GBIF")
    m <- gbif_match_names(species)
    if (length(m$keys) == 0)
      stop("None of the species names were found on GBIF. Please check the spelling.")

    years <- if (which == "mod") s$mod_window else NULL
    res <- gbif_search(m$keys, which, countries,
                       poly = if (use_poly) poly() else NULL,
                       years = years, progress = progress)
    if (length(m$unmatched))
      res$note <- paste0(res$note, ". Not found on GBIF: ",
                         paste(m$unmatched, collapse = ", "))
    res
  }

  ## errors are shown as a red message that stays until closed
  notify <- function(e) {
    showNotification(conditionMessage(e), type = "error", duration = NULL)
    NULL
  }

  ## -- step 1: get the two datasets and clip them to the study area
  prepare_data <- function(s, progress) {
    hd <- get_dataset("herb", s, progress)
    md <- get_dataset("mod",  s, progress)
    d  <- list(herb = hd$data, mod = md$data)
    sources <- list(
      notes     = c(if (!is.null(hd$note)) paste("Herbarium:", hd$note),
                    if (!is.null(md$note)) paste("Modern:", md$note)),
      citations = unique(c(hd$citation, md$citation)),
      no_doi    = "gbif_search" %in% c(input$herb_src, input$mod_src))

    clip_msg <- NULL
    if (!is.null(poly()) && isTRUE(input$use_poly)) {
      progress("clipping to the study area")
      ch <- clip_records(d$herb, poly())
      cm <- clip_records(d$mod,  poly())
      d  <- list(herb = ch$data, mod = cm$data)
      clip_msg <- sprintf(
        "Study area: %s of %s herbarium records and %s of %s modern records are inside the polygon.",
        format(ch$n_after, big.mark = ","), format(ch$n_before, big.mark = ","),
        format(cm$n_after, big.mark = ","), format(cm$n_before, big.mark = ","))
      if (ch$n_after == 0 || cm$n_after == 0)
        stop("No records are left inside the polygon. ",
             "Check that the polygon covers the same area as your data.")
    }
    list(d = d, sources = sources, clip_msg = clip_msg, s = s,
         fix_notes = c(hd$fix_note, md$fix_note))
  }

  ## -- step 3: calculate the HDI (step 2, the names, is in between)
  results <- reactiveVal(NULL)

  run_calc <- function(p, map) {
    s <- p$s
    withProgress(message = "Calculating HDI...", {
      res <- tryCatch({
        d <- lapply(p$d, apply_names, map = map)

        setProgress(0.2, detail = "comparing the areas of the two datasets")
        area <- check_same_area(d$herb, d$mod)

        setProgress(0.4, detail = "calculating")
        crs <- make_crs(input$proj, input$proj_custom,
                        lat = c(d$herb$decimalLatitude,  d$mod$decimalLatitude),
                        lon = c(d$herb$decimalLongitude, d$mod$decimalLongitude))
        tab <- build_metrics(d$herb, d$mod,
                             grid_km = s$grid_km, bin_yr = s$bin_yr,
                             herb_window = s$herb_window, mod_window = s$mod_window,
                             crs = crs)

        setProgress(0.8, detail = "preparing the plots")
        pd <- build_plot_data(d$herb, d$mod, s$grid_km, s$herb_window,
                              s$mod_window, crs)

        list(table = tab, plot_data = pd, herb_window = s$herb_window, herb = d$herb,
             poly = if (!is.null(poly()) && isTRUE(input$use_poly)) poly(),
             crs = crs, clip_msg = p$clip_msg, area_msg = area$message,
             fix_notes = p$fix_notes,
             crs_label = describe_crs(input$proj, crs), sources = p$sources,
             names_msg = if (!is.null(map)) names_summary(map), name_map = map)
      }, error = notify)
    })
    results(res)
  }

  ## -- the Calculate button
  pending  <- reactiveVal(NULL)      # prepared data, waiting for the name check
  name_map <- reactiveVal(NULL)      # the name table, as the user edits it
  names_v  <- reactiveVal(0)         # redraw the name table for each new check

  observeEvent(input$run, {
    if (length(settings_problems()) > 0) return()
    s <- settings()

    p <- withProgress(message = "Preparing the data...", tryCatch(
      prepare_data(s, function(msg) setProgress(detail = msg)), error = notify))
    if (is.null(p)) return()

    if (input$names_mode == "asis") return(run_calc(p, NULL))

    m <- withProgress(message = "Checking the species names on GBIF...", tryCatch(
      match_species_names(c(p$d$herb$species, p$d$mod$species),
                          merge_synonyms = input$merge_syn,
                          merge_infra    = input$merge_infra),
      error = notify))
    if (is.null(m)) return()

    pending(p); name_map(m); names_v(names_v() + 1)
    showModal(names_modal(m))
  })

  ## -- step 2: the name table
  output$names_table <- renderDT({
    names_v()
    m <- isolate(name_map())
    req(m)
    datatable(m, rownames = FALSE, selection = "none",
              editable = list(target = "cell", disable = list(columns = 0:3)),
              options = list(pageLength = 10, ordering = FALSE)) |>
      formatStyle("Result", backgroundColor = styleEqual(names(NAME_COLOURS),
                                                         unname(NAME_COLOURS))) |>
      formatStyle("Use this name", fontWeight = "bold")
  })

  ## the user changed a name in the table
  observeEvent(input$names_table_cell_edit, {
    e <- input$names_table_cell_edit
    m <- data.table::copy(name_map())
    m$`Use this name`[e$row] <- trimws(e$value)
    name_map(m)
  })

  output$dl_names <- downloadHandler(
    filename = "species_name_matching.csv",
    content  = function(file) fwrite(name_map(), file)
  )

  observeEvent(input$names_ok, {
    removeModal()
    run_calc(pending(), name_map())
  })

  output$status <- renderUI({
    req(results())
    tagList(
      p(sprintf("Projection: %s.", results()$crs_label)),
      if (!is.null(results()$clip_msg)) p(results()$clip_msg),
      lapply(results()$fix_notes, p),
      if (!is.null(results()$names_msg)) p(results()$names_msg),
      if (!is.null(results()$area_msg))
        div(class = "alert alert-warning", style = "padding: 10px;",
            strong("Check the study area. "), results()$area_msg),
      gbif_sources_ui(results()$sources)
    )
  })

  ## -- plots
  output$plots_hint <- renderUI({
    if (is.null(results()))
      p(em("Calculate the HDI first; the plots appear here afterwards."))
  })

  ## fill the species choices after each calculation (best HDI first)
  observeEvent(results(), {
    tab <- results()$table[order(HDI_rank, na.last = TRUE)]
    sp  <- tab$species
    top <- head(tab[!is.na(HDI), species], 10)
    updateSelectizeInput(session, "ridge_species", choices = sp, selected = top,
                         server = TRUE)
    updateSelectInput(session, "map_species", choices = sp, selected = sp[1])
    updateSelectizeInput(session, "inst_species", choices = sp,
                         selected = head(top, 5), server = TRUE)
  })

  ## -- institutions
  inst_tab <- reactive({
    req(results(), length(input$inst_species) > 0, input$inst_top >= 1)
    tab <- tryCatch(
      institution_table(results()$herb, input$inst_species,
                        together = input$inst_mode == "together",
                        top = input$inst_top),
      error = function(e) validate(need(FALSE, conditionMessage(e))))
    if (isTRUE(input$inst_names))
      tab <- withProgress(message = "Looking up institution names on GBIF...",
                          add_institution_names(tab))
    tab
  })

  output$inst_table <- renderDT({
    datatable(inst_tab(), rownames = FALSE, selection = "none",
              options = list(pageLength = 25, ordering = FALSE))
  })

  output$dl_inst <- downloadHandler(
    filename = function() sprintf("hdi_institutions_%s.csv", Sys.Date()),
    content  = function(file) fwrite(inst_tab(), file)
  )

  ## the ridge plot grows with the number of species
  output$ridge_ui <- renderUI({
    n <- max(length(input$ridge_species), 1)
    plotOutput("ridge_plot", height = paste0(140 + 55 * n, "px"))
  })

  ## each plot is made once and used both on screen and for the downloads
  ridge_obj <- reactive({
    req(results(), length(input$ridge_species) > 0)
    tryCatch(plot_ridges(results()$plot_data, input$ridge_species,
                         results()$herb_window),
             error = function(e) validate(need(FALSE, conditionMessage(e))))
  })

  map_obj <- reactive({
    req(results(), input$map_species)
    info <- results()$table[species == input$map_species]
    tryCatch(plot_cells_map(results()$plot_data, input$map_species,
                            poly = results()$poly, info = info),
             error = function(e) validate(need(FALSE, conditionMessage(e))))
  })

  effort_obj <- reactive({
    req(results())
    tryCatch(plot_effort_map(results()$plot_data, poly = results()$poly),
             error = function(e) validate(need(FALSE, conditionMessage(e))))
  })

  output$effort_plot <- renderPlot(effort_obj(), res = 96)
  output$ridge_plot <- renderPlot(ridge_obj(), res = 96)
  output$map_plot   <- renderPlot(map_obj(),   res = 96)

  ## -- downloads: PNG for slides (300 dpi), PDF for papers (sharp at any size)
  ridge_height <- function() 1.6 + 0.5 * length(input$ridge_species)   # inches
  map_file <- function(ext) {
    sprintf("hdi_map_%s.%s", gsub("[^A-Za-z0-9]+", "_", input$map_species), ext)
  }

  output$dl_ridge_png <- downloadHandler(
    filename = "hdi_specimens_through_time.png",
    content  = function(file) save_plot(file, ridge_obj(), 8, ridge_height(), "png"))
  output$dl_ridge_pdf <- downloadHandler(
    filename = "hdi_specimens_through_time.pdf",
    content  = function(file) save_plot(file, ridge_obj(), 8, ridge_height(), "pdf"))
  output$dl_map_png <- downloadHandler(
    filename = function() map_file("png"),
    content  = function(file) save_plot(file, map_obj(), 8, 7, "png"))
  output$dl_effort_png <- downloadHandler(
    filename = "hdi_collecting_effort.png",
    content  = function(file) save_plot(file, effort_obj(), 8.5, 7, "png"))
  output$dl_effort_pdf <- downloadHandler(
    filename = "hdi_collecting_effort.pdf",
    content  = function(file) save_plot(file, effort_obj(), 8.5, 7, "pdf"))
  output$dl_map_pdf <- downloadHandler(
    filename = function() map_file("pdf"),
    content  = function(file) save_plot(file, map_obj(), 8, 7, "pdf"))

  ## -- download the full results table (all columns, not only those shown)
  output$dl_results_ui <- renderUI({
    req(results())
    downloadButton("dl_results", "Download the full results (CSV)")
  })
  output$dl_results <- downloadHandler(
    filename = function() sprintf("hdi_results_%s.csv", Sys.Date()),
    content  = function(file) fwrite(results()$table[order(HDI_rank, na.last = TRUE)], file)
  )

  ## three summary numbers above the table
  output$summary_boxes <- renderUI({
    req(results())
    t <- results()$table
    stat <- function(label, value) div(class = "stat", div(class = "stat-label", label),
                                       div(class = "stat-value", value))
    div(class = "stat-row",
        stat("species scored", sum(!is.na(t$HDI))),
        stat("median HDI", if (any(!is.na(t$HDI))) round(median(t$HDI, na.rm = TRUE), 1) else "-"),
        stat("reliable scores", sum(t$reliability == "ok", na.rm = TRUE)))
  })

  output$results <- renderDT({
    req(results())
    tab <- results()$table[order(HDI_rank, na.last = TRUE),
                           .(species, HDI = round(HDI, 1), rank = HDI_rank,
                             sheets = n_sheets, cells = n_cells,
                             bins = n_bins_occupied, modern = n_modern,
                             `overlap %` = round(overlap_pct, 1), reliability)]
    ## reliability as a small coloured dot plus words (the words carry the meaning)
    tab[, reliability := sprintf('<span class="rel-dot rel-%s"></span>%s',
                                 ifelse(reliability == "ok", "ok", "other"),
                                 gsub("_", " ", reliability))]
    datatable(tab, rownames = FALSE, escape = FALSE, selection = "none",
              class = "compact hover",
              options = list(pageLength = 25, dom = "ftip",
                             columnDefs = list(
                               list(className = "sp", targets = 0),
                               list(className = "num dt-right", targets = 1:7))))
  })
}

## the window that shows how the species names were matched
names_modal <- function(m) {
  n <- table(factor(m$Result, levels = names(NAME_COLOURS)))
  modalDialog(
    title = "Check the species names",
    size = "l",
    p(sprintf("Matched exactly: %d. Changed: %d. Not found: %d.",
              n[["matched"]], n[["changed"]], n[["not found"]])),
    p(HTML(paste(
      "Please look at the rows marked <b>changed</b> and <b>not found</b> (shown first).",
      "To change a name, double-click it in the column <i>Use this name</i>.",
      "Names that are not found are kept as you gave them.",
      "Leave a name empty to remove that species from the analysis."))),
    DTOutput("names_table"),
    footer = tagList(
      downloadButton("dl_names", "Download this table"),
      modalButton("Cancel"),
      actionButton("names_ok", "Continue with these names", class = "btn-primary")
    )
  )
}

## the "Data from GBIF" box above the results: what was fetched and how to cite it
gbif_sources_ui <- function(src) {
  if (length(src$notes) == 0 && length(src$citations) == 0) return(NULL)
  div(class = "alert alert-info", style = "padding: 10px;",
      strong("Data from GBIF"),
      tags$ul(style = "margin: 4px 0;", lapply(src$notes, tags$li)),
      if (length(src$citations))
        tagList(p(style = "margin: 6px 0 2px 0;", "Please cite:"),
                lapply(src$citations, function(x) p(style = "margin: 0;", x))),
      if (src$no_doi)
        p(style = "margin: 6px 0 0 0;", em(
          "Records from a quick search have no DOI. For a publication, make a",
          "download on GBIF.org and use its key, or register a derived dataset on GBIF.")))
}

shinyApp(ui, server)
