#' monitoring_tracking UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
#'
#' @importFrom shiny NS tagList
mod_monitoring_tracking_ui <- function(id) {
  ns <- NS(id)
  tagList(
    # -------------------------------------------------
    # Top section: Chart and controls
    # -------------------------------------------------
    fluidRow(
      column(
        width = 12,
        shinydashboard::box(
          width = 12,
          title = iphra_txt("Interviews completed per day"),
          status = "primary",
          solidHeader = TRUE,
          collapsible = FALSE,
          # --- Controls row ---
          fluidRow(
            column(width = 3,
                   selectInput(ns("viz_type"), iphra_txt("Visualization Type"),
                               choices = c(iphra_txt("Bar Chart"), iphra_txt("Line Chart"), iphra_txt("Cumulative Line")),
                               selected = iphra_txt("Bar Chart"))
            ),
            column(width = 4,
                   sliderInput(ns("date_filter"),
                               iphra_txt("Date Range"),
                               min = Sys.Date() - 30,
                               max = Sys.Date(),
                               value = c(Sys.Date() - 14, Sys.Date()),
                               timeFormat = "%b %d")
            ),
            column(width = 3,
                   selectInput(ns("disaggregation"), iphra_txt("Disaggregation"),
                               choices = c(iphra_txt("Overall"), iphra_txt("Cluster"), iphra_txt("Enumerator"), iphra_txt("Strata")),
                               selected = iphra_txt("Overall"))
            ),
            column(width = 2,
                   actionButton(ns("update_graph"), iphra_txt("Update Graph"), icon = icon("refresh"))
            )
          ),
          plotOutput(ns("daily_bar"), height = "260px")
        )
      )
    ),

    # -------------------------------------------------
    # Bottom section: Summary + Tabset for Cluster/Site
    # -------------------------------------------------
    fluidRow(
      # --- Left: Summary table ---
      column(
        width = 6,
        shinydashboard::box(
          width = 12,
          title = iphra_txt("Summary"),
          status = "info",
          solidHeader = TRUE,
          tableOutput(ns("summary_table"))
        )
      ),

      # --- Right: Tabset for Clusters, Enumerators, etc. ---
      column(
        width = 6,
        shinydashboard::box(
          width = 12,
          title = iphra_txt("Field Monitoring Details"),
          status = "info",
          solidHeader = TRUE,
          tabsetPanel(
            tabPanel(iphra_txt("Clusters / Sites"), DT::dataTableOutput(ns("cluster_table"))),
            tabPanel(iphra_txt("Enumerators"), DT::dataTableOutput(ns("enum_table"))),
            tabPanel(iphra_txt("Cluster/Site by Enumerator"), DT::dataTableOutput(ns("cluster_enum_table")))
          ),
          br(),
          fluidRow(
            column(width = 6,
                   tags$b(paste0(iphra_txt("Avg household size"), ":")), textOutput(ns("avg_hh_size"), inline = TRUE), br(),
                   tags$b(paste0(iphra_txt("Total people"), ":")), textOutput(ns("total_people"), inline = TRUE)
            ),
            column(width = 6,
                   tags$b(paste0(iphra_txt("Total U5"), ":")), textOutput(ns("total_u5"), inline = TRUE), br(),
                   tags$b(paste0(iphra_txt("% U5 of population"), ":")), textOutput(ns("pct_u5"), inline = TRUE)
            )
          )
        )
      )
    )
  )
}

#' monitoring_tracking Server Functions
#'
#' @noRd
mod_monitoring_tracking_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    library(dplyr)
    library(ggplot2)
    library(tidyr)

    # ------------------------------------------------------------
    # 1. Dummy fallback main dataset
    # ------------------------------------------------------------
    set.seed(123)
    days <- seq.Date(Sys.Date() - 13, Sys.Date(), by = "day")

    dummy_main_df <- data.frame(
      date = rep(days, each = 8),
      cluster_id = rep(paste0("Cluster_", 1:8), length(days)),
      enumerator = sample(paste0("Enum_", 1:6), length(days) * 8, replace = TRUE),
      strata = sample(c("Strata_A", "Strata_B"), length(days) * 8, replace = TRUE),
      interviews = sample(0:8, length(days) * 8, replace = TRUE),
      hh_size = round(runif(length(days) * 8, 4, 6), 1),
      u5 = sample(0:3, length(days) * 8, replace = TRUE)
    )

    # ------------------------------------------------------------
    # 2. Unified reactive main dataset (session linkage commented for now)
    # ------------------------------------------------------------
    main_data <- reactive({
      # -------------------------------------------------------------------
      # Future linkage example (to be implemented later):
      #
      # session$userData$project$datasets$main <- reactiveVal(NULL)
      # if (!is.null(session$userData$project$datasets$main()) &&
      #     nrow(session$userData$project$datasets$main()) > 0) {
      #   session$userData$project$datasets$main()
      # } else {
      #   dummy_main_df
      # }
      # -------------------------------------------------------------------

      # Currently: always use dummy dataset as reactive source
      dummy_main_df
    })

    # ------------------------------------------------------------
    # 3. Derived datasets (auto-update if main_data changes)
    # ------------------------------------------------------------
    clusters_df <- reactive({
      main_data() %>%
        group_by(cluster_id, strata) %>%
        summarise(
          completed_hh = sum(interviews > 0),
          avg_hh_size = round(mean(hh_size, na.rm = TRUE), 2),
          people = round(sum(hh_size, na.rm = TRUE)),
          u5 = sum(u5, na.rm = TRUE),
          .groups = "drop"
        ) %>%
        mutate(
          target_hh = 30,
          pct_complete = round(100 * completed_hh / target_hh, 1)
        )
    })

    enum_df <- reactive({
      main_data() %>%
        group_by(enumerator) %>%
        summarise(
          interviews_done = sum(interviews),
          avg_duration_min = round(runif(1, 20, 40), 1), # dummy placeholder
          .groups = "drop"
        )
    })

    cluster_enum_df <- reactive({
      main_data() %>%
        group_by(cluster_id, enumerator) %>%
        summarise(interviews_done = sum(interviews), .groups = "drop")
    })

    # ------------------------------------------------------------
    # 4. Summary Table (overall + strata breakdown)
    # ------------------------------------------------------------
    summary_tbl <- reactive({
      df <- clusters_df()

      total_target <- sum(df$target_hh)
      total_completed <- sum(df$completed_hh)
      pct_sample_achieved <- round(100 * total_completed / total_target, 1)
      nonresponse_rate_val <- round(runif(1, 5, 15), 1) # placeholder

      overall_summary <- data.frame(
        Metric = c(
          "Target households (total)",
          "Households completed",
          "Percent sample achieved",
          "Non-response rate"
        ),
        Overall = c(
          total_target,
          total_completed,
          paste0(pct_sample_achieved, "%"),
          paste0(nonresponse_rate_val, "%")
        )
      )

      strata_summary <- df %>%
        group_by(strata) %>%
        summarise(
          Target = sum(target_hh),
          Completed = sum(completed_hh),
          Achieved = paste0(round(100 * sum(completed_hh) / sum(target_hh), 1), "%"),
          .groups = "drop"
        ) %>%
        tidyr::pivot_wider(names_from = strata, values_from = c(Target, Completed, Achieved))

      cbind(overall_summary, strata_summary)
    })

    output$summary_table <- renderTable({
      summary_tbl()
    }, striped = TRUE, hover = FALSE, spacing = "s")

    # ------------------------------------------------------------
    # 5. Chart logic (reactive to Update button / disaggregation)
    # ------------------------------------------------------------
    filtered_data <- reactive({
      main_data() %>%
        filter(date >= input$date_filter[1], date <= input$date_filter[2])
    })

    disaggregated_data <- reactive({
      data <- filtered_data()
      if (input$disaggregation == "Cluster") {
        data %>% group_by(cluster_id, date) %>%
          summarise(interviews = sum(interviews), .groups = "drop")
      } else if (input$disaggregation == "Enumerator") {
        data %>% group_by(enumerator, date) %>%
          summarise(interviews = sum(interviews), .groups = "drop")
      } else if (input$disaggregation == "Strata") {
        data %>% group_by(strata, date) %>%
          summarise(interviews = sum(interviews), .groups = "drop")
      } else {
        data %>% group_by(date) %>%
          summarise(interviews = sum(interviews), .groups = "drop")
      }
    })

    observeEvent(
      list(input$update_graph, input$disaggregation, main_data()),
      {
        iphra_try({

          # =====================================================
          
        # ────────────────────────────────────────────────
        # --- Validation ---
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # =====================================================
          iphra_message(
            iphra_txt("Starting visualization update for Monitoring Tracking module."),
            origin = iphra_txt("Monitoring: Visualization Update")
          )

          df <- disaggregated_data()

          if (is.null(df) || nrow(df) == 0) {
            iphra_message(
              iphra_txt("No data available for visualization. Skipping plot rendering."),
              origin = iphra_txt("Monitoring: Visualization Update")
            )
            return(NULL)
          }

          iphra_message(
            iphra_txt("Data validated successfully for plotting."),
            origin = iphra_txt("Monitoring: Visualization Update")
          )

          # =====================================================
        }, step = "mod_monitoring_tracking_server/unknown/Validation")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # --- Core Logic ---
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # =====================================================
          output$daily_bar <- renderPlot({

            if (input$viz_type == "Line Chart") {

              ggplot(df, aes(x = date, y = interviews, group = 1)) +
                geom_line(color = "#2b8cbe", size = 1.2) +
                geom_point() +
                labs(x = NULL, y = "Interviews Completed") +
                theme_minimal()

            } else if (input$viz_type == "Cumulative Line") {

              df$cumulative <- ave(df$interviews, df[[input$disaggregation]], FUN = cumsum)

              ggplot(df, aes(x = date, y = cumulative, group = 1)) +
                geom_line(color = "#238b45", size = 1.2) +
                geom_point() +
                labs(x = NULL, y = "Cumulative Interviews") +
                theme_minimal()

            } else {

              ggplot(df, aes(x = date, y = interviews)) +
                geom_col(fill = "#2b8cbe") +
                geom_text(aes(label = interviews), vjust = -0.3, size = 3) +
                scale_x_date(date_labels = "%b %d") +
                labs(x = NULL, y = "Interviews Completed") +
                theme_minimal()

            }
          })

          iphra_message(
            iphra_txt(paste0("Visualization type '", input$viz_type, "' rendered successfully.")),
            origin = iphra_txt("Monitoring: Visualization Update")
          )

          # =====================================================
        }, step = "mod_monitoring_tracking_server/unknown/Core Logic")
        if (iphra_failed(result)) return(result)

        # ────────────────────────────────────────────────
        # --- Result Handling ---
        # ────────────────────────────────────────────────
        result <- iphra_try_step({
          # =====================================================
          iphra_message(
            iphra_txt("Visualization update process completed successfully."),
            origin = iphra_txt("Monitoring: Visualization Update")
          )
        }, step = "mod_monitoring_tracking_server/unknown/Result Handling")
        if (iphra_failed(result)) return(result)

},
        on_error = "warn",
        origin = iphra_txt("Monitoring: Visualization Update"),
        hint = iphra_txt("Check that main dataset and disaggregated data are valid before rendering the graph.")
        )
      },
      ignoreInit = TRUE
    )

    # ------------------------------------------------------------
    # 6. Field Monitoring Details (reactive to main_data)
    # ------------------------------------------------------------
    output$cluster_table <- DT::renderDataTable({
      req(clusters_df())
      DT::datatable(clusters_df(), options = list(pageLength = 5), rownames = FALSE)
    })

    output$enum_table <- DT::renderDataTable({
      req(enum_df())
      DT::datatable(enum_df(), options = list(pageLength = 5), rownames = FALSE)
    })

    output$cluster_enum_table <- DT::renderDataTable({
      req(cluster_enum_df())
      DT::datatable(cluster_enum_df(), options = list(pageLength = 5), rownames = FALSE)
    })

    # ------------------------------------------------------------
    # 7. Aggregate stats (auto-update with clusters_df)
    # ------------------------------------------------------------
    output$avg_hh_size <- renderText({
      round(mean(clusters_df()$avg_hh_size), 2)
    })
    output$total_people <- renderText({
      sum(clusters_df()$people)
    })
    output$total_u5 <- renderText({
      sum(clusters_df()$u5)
    })
    output$pct_u5 <- renderText({
      df <- clusters_df()
      paste0(round(100 * sum(df$u5) / sum(df$people), 1), "%")
    })

    # ------------------------------------------------------------
    # 8. Return exposed reactives (for other modules)
    # ------------------------------------------------------------
    return(list(
      main_data = main_data,
      clusters_df = clusters_df,
      enum_df = enum_df,
      cluster_enum_df = cluster_enum_df,
      disaggregated_data = disaggregated_data
    ))
  })
}

## To be copied in the UI
# mod_monitoring_tracking_ui("monitoring_tracking_1")

## To be copied in the server
# mod_monitoring_tracking_server("monitoring_tracking_1")
