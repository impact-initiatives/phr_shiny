#' monitoring_spatial_check UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
#'
#' @importFrom shiny NS tagList
mod_monitoring_spatial_check_ui <- function(id) {
  ns <- NS(id)
  tagList(

    # --- Hidden file input + JS trigger ---
    tags$script(HTML(
      sprintf("
        Shiny.addCustomMessageHandler('%s_triggerFileDialog', function(msg) {
          document.getElementById('%s').querySelector('input[type=file]').click();
        });
      ", ns("filedialog"), ns("external_points_file"))
    )),

    fluidRow(
      column(
        width = 3,
        selectInput(ns("lon_col"), "Longitude column", choices = NULL),
        selectInput(ns("lat_col"), "Latitude column", choices = NULL)
      ),
      column(
        width = 3,
        selectInput(ns("label_col"), "Label column", choices = NULL),
        selectInput(ns("color_col"), "Color column", choices = NULL)
      ),
      column(
        width = 6,
        div(
          style = "text-align:right; margin-top:25px;",
          actionButton(ns("add_external_points"), "Add External Points (CSV)", icon = icon("file-upload"))
        ),
        # Hidden fileInput (JS will click it)
        tags$div(style = "display:none;",
                 fileInput(ns("external_points_file"), "Upload CSV File", accept = ".csv"))
      )
    ),

    leaflet::leafletOutput(ns("map"), height = "600px")
  )
}

#' monitoring_spatial_check Server Functions
#'
#' @noRd
mod_monitoring_spatial_check_server <- function(id){
  moduleServer(id, function(input, output, session){
    ns <- session$ns

    # ---- Dummy data directly inside server ----
    set.seed(123)
    n <- 50
    center_lat <- 46.2044
    center_lng <- 6.1432
    dummy_data <- data.frame(
      id = 1:n,
      longitude = center_lng + runif(n, -0.012, 0.012),
      latitude = center_lat + runif(n, -0.012, 0.012),
      cluster = sample(paste("Cluster", LETTERS[1:5]), n, replace = TRUE),
      interviewer = sample(c("Alice", "Bob", "Carlos", "Dana"), n, replace = TRUE),
      households = sample(1:10, n, replace = TRUE)
    )

    # Reactive data store for external points
    external_points <- reactiveVal(NULL)

    # =====================================================
    # --- Trigger file dialog when button is clicked ---
    # =====================================================
    observeEvent(input$add_external_points, {
      iphra_try({

        
        # ────────────────────────────────────────────────
        # --- Validation ---
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("User initiated external CSV selection dialog."),
          origin = iphra_txt("Monitoring: External Points Upload")
        )
        }, step = "mod_monitoring_spatial_check_server/observeEvent_add_external_points/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # --- Core Logic ---
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          session$sendCustomMessage(
          type = ns("filedialog"),
          message = list()
        )
        }, step = "mod_monitoring_spatial_check_server/observeEvent_add_external_points/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # --- Result Handling ---
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("File selection dialog triggered successfully."),
          origin = iphra_txt("Monitoring: External Points Upload")
        )
        }, step = "mod_monitoring_spatial_check_server/observeEvent_add_external_points/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Monitoring: External Points Upload"),
      hint = iphra_txt("Ensure UI JavaScript handler for file dialog is registered correctly.")
      )
    })

    # =====================================================
    # --- Process uploaded CSV file (after selection) ---
    # =====================================================
    observeEvent(input$external_points_file, {
      iphra_try({

        
        # ────────────────────────────────────────────────
        # --- Validation ---
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          file <- input$external_points_file
        if (is.null(file)) {
          iphra_message(
            iphra_txt("No file detected in upload input."),
            origin = iphra_txt("Monitoring: External Points Upload")
          )
          return(NULL)
        }

        iphra_message(
          iphra_txt(paste("Reading external point file:", file$name)),
          origin = iphra_txt("Monitoring: External Points Upload")
        )
        }, step = "mod_monitoring_spatial_check_server/observeEvent_external_points_file/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # --- Core Logic ---
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          new_points <- utils::read.csv(file$datapath, stringsAsFactors = FALSE)

        if (!all(c("longitude", "latitude") %in% names(new_points))) {
          iphra_message(
            iphra_txt("Uploaded CSV missing required columns 'longitude' and/or 'latitude'."),
            origin = iphra_txt("Monitoring: External Points Upload")
          )
          return(NULL)
        }

        external_points(new_points)

        iphra_message(
          iphra_txt(paste0("External CSV loaded successfully with ", nrow(new_points), " records.")),
          origin = iphra_txt("Monitoring: External Points Upload")
        )
        }, step = "mod_monitoring_spatial_check_server/observeEvent_external_points_file/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # --- Result Handling ---
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          iphra_message(
          iphra_txt("External point dataset stored and ready for mapping."),
          origin = iphra_txt("Monitoring: External Points Upload")
        )

        # Placeholder for future linkage:
        # session$userData$project$datasets$external_points <- reactiveVal(new_points)
        }, step = "mod_monitoring_spatial_check_server/observeEvent_external_points_file/Result Handling")
        if (iphra_failed(result)) return(result)

},
      on_error = "warn",
      origin = iphra_txt("Monitoring: External Points Upload"),
      hint = iphra_txt("Ensure CSV file is valid and contains proper longitude/latitude columns.")
      )
    })

    # =====================================================
    # --- Render Leaflet map (with optional external points) ---
    # =====================================================
    output$map <- leaflet::renderLeaflet({
      req(input$lon_col, input$lat_col)

      lng <- dummy_data[[input$lon_col]]
      lat <- dummy_data[[input$lat_col]]
      lbl <- dummy_data[[input$label_col]]
      colvar <- dummy_data[[input$color_col]]

      map <- leaflet::leaflet(dummy_data) |>
        leaflet::addTiles() |>
        leaflet::addCircleMarkers(
          lng = lng,
          lat = lat,
          popup = paste(lbl),
          color = factor(colvar),
          radius = 6,
          stroke = TRUE,
          fillOpacity = 0.7
        )

      if (!is.null(external_points())) {
        ext <- external_points()
        map <- map |>
          leaflet::addCircleMarkers(
            data = ext,
            lng = ~longitude,
            lat = ~latitude,
            color = "red",
            radius = 5,
            stroke = TRUE,
            fillOpacity = 0.6,
            popup = ~paste("External point")
          )
      }

      map
    })

    # =====================================================
    # --- Dropdown population observer (existing) ---
    # =====================================================
    observe({
      iphra_try({
        iphra_message(
          iphra_txt("Initializing dropdown population for coordinate and labeling columns."),
          origin = iphra_txt("Monitoring: Dropdown Initialization")
        )
        cols <- names(dummy_data)
        if (is.null(cols) || length(cols) == 0) return(NULL)
        updateSelectInput(session, "lon_col", choices = cols, selected = "longitude")
        updateSelectInput(session, "lat_col", choices = cols, selected = "latitude")
        updateSelectInput(session, "label_col", choices = cols, selected = "id")
        updateSelectInput(session, "color_col", choices = cols, selected = "cluster")
        iphra_message(
          iphra_txt("Dropdown initialization process completed successfully."),
          origin = iphra_txt("Monitoring: Dropdown Initialization")
        )
      },
      on_error = "warn",
      origin = iphra_txt("Monitoring: Dropdown Initialization"),
      hint = iphra_txt("Check that dummy_data is available or dataset columns exist.")
      )
    })
  })
}

## To be copied in the UI
# mod_monitoring_spatial_check_ui("monitoring_spatial_check_1")

## To be copied in the server
# mod_monitoring_spatial_check_server("monitoring_spatial_check_1")
