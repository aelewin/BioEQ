# Anomaly Detection UI Module
# Shiny module providing the multi-tab interface for fraud / anomaly detection.

anomaly_detection_ui <- function(id) {
  ns <- NS(id)

  tagList(
    div(
      class = "anomaly-header",
      style = "padding: 12px 18px; margin-bottom: 14px; background: linear-gradient(135deg, #1e3a5f 0%, #2c5282 100%); border-radius: 8px; color: white;",
      h3(icon("triangle-exclamation"), " Anomaly Detection",
         style = "margin: 0; font-weight: 700;"),
      p("Pairwise profile comparison and trend analysis to flag potentially anomalous BE data.",
        style = "margin: 4px 0 0 0; font-size: 13px; color: #e2e8f0;")
    ),

    tabsetPanel(
      id = ns("ad_tabs"), type = "tabs",

      # ----------------------------------------------------------------------
      # Tab 1: Data Selection
      # ----------------------------------------------------------------------
      tabPanel(
        tags$span(icon("database"), " Data Selection"),
        br(),
        fluidRow(
          box(
            title = NULL, status = "primary", solidHeader = FALSE,
            width = 12,
            radioButtons(
              ns("data_source"),
              label = NULL,
              choices = list(
                "Use currently uploaded dataset" = "shared",
                "Upload dataset" = "upload"
              ),
              selected = "shared"
            ),
            conditionalPanel(
              condition = sprintf("input['%s'] == 'upload'", ns("data_source")),
              fileInput(ns("ad_file"), "Concentration-time file",
                        accept = c(".csv", ".tsv", ".txt", ".xlsx", ".xls")),
              uiOutput(ns("trt_designation_ui")),
              helpText("Required columns: Subject, Time, Concentration. ",
                       "Optional: Treatment, Period, Sequence.")
            ),
            checkboxInput(ns("exclude_blq"),
                          "Exclude 0 points from analysis",
                          value = TRUE),
            hr(),
            uiOutput(ns("data_status")),
            uiOutput(ns("profile_summary"))
          )
        ),
        fluidRow(
          box(
            title = "Data Preview", status = "warning", solidHeader = TRUE,
            width = 12,
            DT::dataTableOutput(ns("profile_preview"))
          )
        )
      ),

      # ----------------------------------------------------------------------
      # Tab 2: Pairwise Comparison
      # ----------------------------------------------------------------------
      tabPanel(
        tags$span(icon("table-cells"), " Pairwise Comparison"),
        br(),
        tags$style(HTML(sprintf("
          #%s .form-group { margin-bottom: 4px; }
          #%s .radio, #%s .checkbox { margin-top: 2px; margin-bottom: 2px; }
          #%s table.dataTable td, #%s table.dataTable th { font-size: 12px; white-space: nowrap; padding: 4px 8px; }
          #%s .shiny-input-container:not(.shiny-input-container-inline) { width: 100%%; }
          .tab-pane:has(#%s) .box-body { padding: 12px 16px; }
          .tab-pane:has(#%s) .box { margin-bottom: 12px; }
          .tab-pane:has(#%s) .box-body .no-top-pad { margin-top: 0; }
          #%s .dataTables_wrapper { margin-top: 0 !important; padding-top: 0 !important; }",
          ns("pair_settings"), ns("pair_settings"), ns("pair_settings"),
          ns("pair_table"), ns("pair_table"), ns("pair_settings"),
          ns("pair_settings"), ns("pair_settings"), ns("pair_settings"), ns("pair_table")))),
        fluidRow(
          box(
            title = NULL, status = "primary", solidHeader = FALSE, width = 12,
            div(
              id = ns("pair_settings"),
              tags$div(
                style = "display: flex; align-items: center; gap: 6px;",
                tags$label("Comparison type", style = "font-weight: 600; margin: 0;"),
                actionLink(ns("pair_help"), label = NULL,
                           icon  = icon("circle-question"),
                           style = "color: #2c5282; font-size: 16px;",
                           title = "Comparison definitions")
              ),
              radioButtons(ns("pair_analysis"), label = NULL, inline = TRUE,
                           choices = list(
                             "Duplicate"         = "duplicate",
                             "Dilution"          = "dilution",
                             "Over-spike"        = "overspike",
                             "Reordered samples" = "reordered"),
                           selected = "duplicate"),
              fluidRow(
                column(4,
                       sliderInput(ns("top_n_pairs"), "Show top N pairs:",
                                   min = 10, max = 200, value = 10, step = 10, ticks = FALSE)),
                column(8,
                       conditionalPanel(
                         condition = sprintf("input['%s'] == 'duplicate'", ns("pair_analysis")),
                         radioButtons(ns("pair_type"), label = "Pair type",
                                      choices = list("Between subjects" = "between",
                                                     "Same subject"     = "same",
                                                     "Both"             = "both"),
                                      selected = "between", inline = TRUE)),
                       conditionalPanel(
                         condition = sprintf("input['%s'] == 'dilution'", ns("pair_analysis")),
                         div(style = "max-width: 260px;",
                             numericInput(ns("max_factor"), "Max. factor (Profile 2 / Profile 1)",
                                          value = 0.90, min = 0.01, max = 1, step = 0.05))),
                       conditionalPanel(
                         condition = sprintf("input['%s'] == 'overspike'", ns("pair_analysis")),
                         div(style = "max-width: 260px;",
                             numericInput(ns("min_factor"), "Min. factor (Profile 2 / Profile 1)",
                                          value = 1.10, min = 1, max = 100, step = 0.05))))
              )
            )
          )
        ),
        fluidRow(
          box(
            title = NULL, status = "primary", solidHeader = FALSE, width = 12,
            div(class = "no-top-pad", DT::dataTableOutput(ns("pair_table"))),
            div(
              style = "display: flex; align-items: center; gap: 14px; margin: 8px 0 0 0; border-top: 1px solid #e2e8f0; padding-top: 6px;",
              tags$strong("Profile overlay", style = "font-size: 13px;"),
              div(style = "margin-bottom: -10px;",
                  radioButtons(ns("overlay_axis"), label = NULL,
                               choices = list("By time" = "time", "By sample #" = "sample"),
                               selected = "time", inline = TRUE))
            ),
            plotly::plotlyOutput(ns("pair_overlay"), height = "340px")
          )
        )
      ),

      # ----------------------------------------------------------------------
      # Tab: Trend Analysis (cumulative BE evolution)
      # ----------------------------------------------------------------------
      tabPanel(
        tags$span(icon("chart-line"), " Trend Analysis"),
        br(),
        fluidRow(
          box(
            title = "Cumulative BE Evolution", status = "primary",
            solidHeader = TRUE, width = 4,
            selectInput(ns("trend_parameter"), "PK parameter",
                        choices = c("Cmax", "AUC0t"), selected = "Cmax"),
            radioButtons(ns("trend_order_mode"), "Subject ordering",
                         choices = list(
                           "Subject ID (ascending)" = "id",
                           "Custom order" = "custom"
                         ),
                         selected = "id"),
            conditionalPanel(
              condition = sprintf("input['%s'] == 'custom'", ns("trend_order_mode")),
              textInput(ns("trend_custom_order"),
                        "Comma-separated subject IDs",
                        value = "",
                        placeholder = "e.g. 1, 5, 3, 2, 8...")
            ),
            sliderInput(ns("trend_be_lower"), "BE lower limit (%)",
                        min = 70, max = 90, value = 80, step = 1),
            sliderInput(ns("trend_be_upper"), "BE upper limit (%)",
                        min = 110, max = 143, value = 125, step = 1)
          ),
          box(
            title = "Cumulative T/R Ratio Plot", status = "info",
            solidHeader = TRUE, width = 8,
            plotly::plotlyOutput(ns("trend_plot"), height = "500px"),
            helpText("Blue line: cumulative point estimate. Black lines: 90% CI. Red dashed: BE limits.")
          )
        ),

        # ------------------------------------------------------------------
        # Subgroup ABE
        # ------------------------------------------------------------------
        fluidRow(
          box(
            title = "Subgroup / Exclusion ABE", status = "primary",
            solidHeader = TRUE, width = 12,
            fluidRow(
              column(4,
                radioButtons(ns("subgroup_mode"), "Mode",
                             choices = list(
                               "Exclude subjects" = "exclude",
                               "Compare custom subgroups"               = "subgroups"
                             ),
                             selected = "exclude"),
                conditionalPanel(
                  condition = sprintf("input['%s'] == 'exclude'", ns("subgroup_mode")),
                  uiOutput(ns("sg_exclude_ui")),
                  helpText("ABE will be run on all subjects not excluded.")
                ),
                conditionalPanel(
                  condition = sprintf("input['%s'] == 'subgroups'", ns("subgroup_mode")),
                  numericInput(ns("sg_n_groups"), "Number of subgroups",
                               value = 2, min = 1, max = 6, step = 1),
                  uiOutput(ns("sg_groups_ui"))
                ),
                hr(),
                selectInput(ns("sg_parameter"), "PK parameter",
                            choices = c("Cmax", "AUC0t"), selected = "Cmax"),
                sliderInput(ns("sg_be_lower"), "BE lower limit (%)",
                            min = 70, max = 90, value = 80, step = 1),
                sliderInput(ns("sg_be_upper"), "BE upper limit (%)",
                            min = 110, max = 143, value = 125, step = 1),
                actionButton(ns("run_subgroup_abe"), "Run ABE",
                             icon = icon("play"), class = "btn-primary btn-block")
              ),
              column(8,
                DT::dataTableOutput(ns("sg_results_table"))
              )
            )
          )
        )
      ),

      # ----------------------------------------------------------------------
      # Tab 6: ISPR Comparison (scaffold)
      # ----------------------------------------------------------------------
      tabPanel(
        tags$span(icon("rotate-right"), " ISPR Comparison"),
        br(),
        fluidRow(
          box(
            title = "Incurred Subject Period Re-analysis", status = "primary",
            solidHeader = TRUE, width = 12,
            h4("Coming Soon"),
            p("Architectural support for re-analysed subset comparison, allowing the full pairwise battery to be re-run on a re-analysed subset and overlaid against original score distributions."),
            tags$ul(
              tags$li("Upload original + re-analysed concentration vectors"),
              tags$li("Score-distribution overlay with empirical thresholds"),
              tags$li("Confirmatory check for patterns 1b (composite) and 1c (time-shifted)")
            )
          )
        )
      ),

      # ----------------------------------------------------------------------
      # Tab: Export
      # ----------------------------------------------------------------------
      tabPanel(
        tags$span(icon("download"), " Export"),
        br(),
        fluidRow(
          box(
            title = "Download Pairwise Results", status = "primary",
            solidHeader = TRUE, width = 12,
            p("Export all scored pairs from the most recent run: pair type and the scores and fitted values for every comparison type (duplicate, dilution / over-spike, reordered samples)."),
            p(tags$em("Note: scores are diagnostic indicators only. High scores warrant review of the underlying profiles \u2014 they are not, on their own, evidence of duplication or fabrication. Simple PK profiles can legitimately resemble one another."),
              style = "color: #4a5568; font-size: 13px;"),
            downloadButton(ns("download_results"),
                           "Download Full Pairwise Table (CSV)",
                           class = "btn-primary")
          )
        )
      )
    )
  )
}
