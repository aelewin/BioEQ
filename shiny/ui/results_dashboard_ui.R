# Results Dashboard UI Module
# Comprehensive results presentation with summary cards, tabbed interface, and export

results_dashboard_ui <- function(id) {
  ns <- NS(id)
  
  fluidPage(
    # Custom CSS for enhanced styling with Navy Blue Theme
    tags$head(
      tags$style(HTML("
        /* Results Dashboard - Navy Blue Theme Styling */
        .summary-card {
          background: linear-gradient(135deg, var(--white) 0%, var(--neutral-100) 100%);
          border-radius: 16px;
          box-shadow: 0 8px 25px rgba(30, 58, 95, 0.1);
          padding: 25px;
          margin-bottom: 25px;
          border-left: 5px solid var(--blue-accent);
          transition: all 0.3s ease;
        }
        
        .summary-card:hover {
          transform: translateY(-3px);
          box-shadow: 0 15px 35px rgba(30, 58, 95, 0.2);
        }
        
        .summary-card.success {
          border-left-color: var(--success);
          background: linear-gradient(135deg, #f0fff4 0%, #e6fffa 100%);
        }
        
        .summary-card.warning {
          border-left-color: var(--orange-accent);
          background: linear-gradient(135deg, #fffbf0 0%, #fef5e7 100%);
        }
        
        .summary-card.danger {
          border-left-color: var(--danger);
          background: linear-gradient(135deg, #fef2f2 0%, #fed7d7 100%);
        }
        
        .summary-card.navy {
          border-left-color: var(--navy-primary);
          background: linear-gradient(135deg, #f0f9ff 0%, #e0f2fe 100%);
        }
        
        .metric-value {
          font-size: 28px;
          font-weight: 800;
          color: var(--navy-primary);
          margin: 8px 0;
          text-shadow: 0 2px 4px rgba(30, 58, 95, 0.1);
        }
        
        .metric-label {
          font-size: 13px;
          color: var(--neutral-600);
          text-transform: uppercase;
          letter-spacing: 1px;
          font-weight: 600;
        }
        
        .be-status {
          padding: 10px 20px;
          border-radius: 25px;
          font-weight: 700;
          display: inline-block;
          margin-top: 12px;
          font-size: 14px;
          box-shadow: 0 4px 15px rgba(0,0,0,0.1);
          transition: all 0.3s ease;
        }
        
        .be-status:hover {
          transform: translateY(-1px);
          box-shadow: 0 6px 20px rgba(0,0,0,0.15);
        }
        
        .be-status.pass {
          background: linear-gradient(135deg, var(--success) 0%, #48bb78 100%);
          color: var(--white);
        }
        
        .be-status.fail {
          background: linear-gradient(135deg, var(--danger) 0%, #fc8181 100%);
          color: var(--white);
        }
        
        .be-status.inconclusive {
          background: linear-gradient(135deg, var(--orange-accent) 0%, var(--warning) 100%);
          color: var(--white);
        }
        
        .interpretation-box {
          background: linear-gradient(135deg, var(--neutral-100) 0%, var(--white) 100%);
          border: 2px solid var(--neutral-200);
          border-radius: 12px;
          padding: 20px;
          margin-top: 20px;
          box-shadow: 0 4px 15px rgba(30, 58, 95, 0.05);
        }
        
        .interpretation-box h5 {
          color: var(--navy-primary);
          font-weight: 700;
          margin-bottom: 15px;
          display: flex;
          align-items: center;
          gap: 8px;
        }
        
        .interpretation-box h6 {
          color: var(--navy-secondary);
          font-weight: 600;
          margin-bottom: 10px;
        }
        
        .export-section {
          background: linear-gradient(135deg, var(--white) 0%, var(--neutral-100) 100%);
          border: 2px solid var(--neutral-200);
          border-radius: 16px;
          padding: 25px;
          margin-top: 25px;
          box-shadow: 0 8px 25px rgba(30, 58, 95, 0.1);
        }
        
        .page-header h1 {
          color: var(--navy-primary);
          font-weight: 800;
          margin-bottom: 8px;
          display: flex;
          align-items: center;
          gap: 12px;
        }
        
        .page-header p {
          color: var(--neutral-600);
          font-size: 18px;
          font-weight: 500;
          margin-bottom: 35px;
        }
        
        /* Results-specific tab styling */
        .results-tabs .nav-tabs {
          border-bottom: 3px solid var(--neutral-200);
          background: linear-gradient(135deg, var(--neutral-100) 0%, var(--white) 100%);
          border-radius: 12px 12px 0 0;
          padding: 0 10px;
        }
        
        .results-tabs .nav-tabs > li > a {
          color: var(--neutral-600);
          font-weight: 600;
          font-size: 15px;
          padding: 15px 25px;
          margin: 5px;
          border-radius: 8px;
          transition: all 0.3s ease;
        }
        
        .results-tabs .nav-tabs > li.active > a {
          background: linear-gradient(135deg, var(--navy-primary) 0%, var(--navy-secondary) 100%);
          color: var(--white);
          border-bottom: 3px solid var(--orange-accent);
          transform: translateY(-2px);
          box-shadow: 0 6px 20px rgba(30, 58, 95, 0.3);
        }
        
        .results-tabs .nav-tabs > li > a:hover {
          background: var(--neutral-200);
          color: var(--navy-primary);
          transform: translateY(-1px);
        }
        
        /* PK Comparison Layout Styles */
        .pk-comparison-left-panel, .pk-comparison-right-panel {
          padding: 0 10px;
        }
        
        .pk-comparison-left-panel .panel,
        .pk-comparison-right-panel .panel {
          border: 1px solid var(--neutral-200);
          border-radius: 12px;
          box-shadow: 0 4px 15px rgba(30, 58, 95, 0.1);
          margin-bottom: 0;
        }
        
        .pk-comparison-left-panel .panel-heading,
        .pk-comparison-right-panel .panel-heading {
          background: linear-gradient(135deg, var(--navy-primary) 0%, var(--navy-secondary) 100%);
          color: var(--white);
          border-radius: 12px 12px 0 0;
          padding: 15px 20px;
          border: none;
        }
        
        .pk-comparison-left-panel .panel-body,
        .pk-comparison-right-panel .panel-body {
          padding: 20px;
          background: var(--white);
          border-radius: 0 0 12px 12px;
        }
        
        .pk-comparison-left-panel .panel-title,
        .pk-comparison-right-panel .panel-title {
          font-size: 16px;
          font-weight: 600;
          margin: 0;
        }
        
        .pk-comparison-section h5,
        .stats-subsection h6 {
          color: var(--navy-primary);
          font-weight: 600;
          margin-bottom: 15px;
          border-bottom: 2px solid var(--neutral-200);
          padding-bottom: 8px;
        }
        
        .stats-subsection {
          margin-bottom: 20px;
        }
        
        .stats-subsection:last-child {
          margin-bottom: 0;
        }
        
        /* DataTable container styling for PK comparison */
        .pk-comparison-right-panel .dataTables_wrapper {
          overflow: visible;
          margin: 0;
          width: 100%;
        }
        
        .pk-comparison-right-panel .dataTable {
          width: 100% !important;
          margin: 0 !important;
          table-layout: fixed !important;
        }
        
        .pk-comparison-right-panel .dataTable th,
        .pk-comparison-right-panel .dataTable td {
          padding: 8px 4px !important;
          font-size: 13px !important;
          border-right: 1px solid #dee2e6 !important;
        }
        
        .pk-comparison-right-panel .dataTable th:last-child,
        .pk-comparison-right-panel .dataTable td:last-child {
          border-right: none !important;
        }
        
        .pk-comparison-right-panel .dataTables_scrollHead,
        .pk-comparison-right-panel .dataTables_scrollBody {
          overflow: visible;
        }
      "))
    ),
    
    # ---- Header --------------------------------------------------------
    div(
      class = "results-header",
      style = "padding: 12px 18px; margin-bottom: 14px; background: linear-gradient(135deg, #1e3a5f 0%, #2c5282 100%); border-radius: 8px; color: white;",
      h3(icon("chart-bar"), " Results",
         style = "margin: 0; font-weight: 700;"),
      p("Bioequivalence evaluation, NCA summary statistics, T/R comparison, and ANOVA results.",
        style = "margin: 4px 0 0 0; font-size: 13px; color: #e2e8f0;")
    ),

    # Alert section for important messages
    conditionalPanel(
      condition = "output.show_alert",
      ns = ns,
      fluidRow(
        column(12,
          uiOutput(ns("alert_message"))
        )
      )
    ),
    
    # Summary cards section with enhanced styling
    fluidRow(
      column(12,
        h3("", style = "color: var(--navy-secondary); margin-bottom: 25px; font-weight: 700; display: none;"),
        uiOutput(ns("summary_cards"))
      )
    ),
    
    # Main results tabbed interface
    fluidRow(
      column(12,
        tabsetPanel(
          id = ns("results_tabs"),
          type = "tabs",
          
          # Summary Tab - Simplified for ICH M13
          tabPanel(tags$span(icon("clipboard-list"), " BE Evaluation"),
            value = "overview",
            br(),
            fluidRow(
              column(12,
                div(class = "summary-card",
                  h4("Bioequivalence Results & Conclusion"),
                  uiOutput(ns("be_conclusions"))
                )
              )
            ),
            uiOutput(ns("outlier_summary")),
            br(),
            fluidRow(
              column(12,
                div(class = "summary-card",
                  h4("Missing Data Summary"),
                  uiOutput(ns("missing_data_summary"))
                )
              )
            ),
            br(),
            fluidRow(
              column(12,
                div(class = "summary-card",
                  h4("Carryover Assessment Summary"),
                  uiOutput(ns("carryover_summary"))
                )
              )
            )
          ),

          # BE Comparison Tab — Test/Reference ratios (individual + overall),
          # normal and log scale.
          # NCA Results Tab — individual subject PK results (was Subject Data)
          tabPanel(tags$span(icon("users"), " NCA Results"),
            value = "subject_data",
            br(),
            fluidRow(
              column(12,
                h4("Individual Subject Pharmacokinetic Results"),
                
                # Comprehensive column selection UI
                wellPanel(
                  h4("Select Columns to Display"),
                  fluidRow(
                    column(2,
                      h5("Subject Information", style = "text-align: center;"),
                      checkboxGroupInput(
                        ns("subject_info_cols"),
                        label = NULL,
                        choices = c(
                          "Subject" = "Subject",
                          "Treatment" = "Treatment",
                          "Period" = "Period",
                          "Sequence" = "Sequence",
                          "Dose" = "dose"
                        ),
                        selected = character(0)
                      )
                    ),
                    column(4,
                      h5("PK Parameters", style = "text-align: center;"),
                      uiOutput(ns("pk_cols_ui"))
                    ),
                    column(3,
                      h5("Terminal Phase Diagnostics", style = "text-align: center;"),
                      checkboxGroupInput(
                        ns("lambda_z_cols"),
                        label = NULL,
                        choices = c(
                          "λz Coefficient" = "lambda_z",
                          "λz R\u00b2" = "lambda_z_r_squared",
                          "λz P-value" = "lambda_z_p_value",
                          "λz Points Used" = "lambda_z_points",
                          "λz Method" = "lambda_z_method"
                        ),
                        selected = character(0)
                      )
                    ),
                    column(3,
                      h5("Log-Transformed Parameters", style = "text-align: center;"),
                      uiOutput(ns("log_pk_cols_ui"))
                    )
                  ),
                  fluidRow(
                    column(12,
                      br(),
                      actionButton(ns("reset_default_cols"), "Default Selections", class = "btn-sm btn-info"),
                      actionButton(ns("select_all_cols"), "Select All", class = "btn-sm btn-primary"),
                      actionButton(ns("deselect_all_cols"), "Clear All", class = "btn-sm btn-warning")
                    )
                  )
                ),
                
                DT::dataTableOutput(ns("individual_subject_table"))
              )
            )
          ),

          # T vs R Tab
          tabPanel(tags$span(icon("balance-scale"), " Individual T vs R"),
            value = "be_analysis",
            br(),
            fluidRow(
              column(12,
                wellPanel(
                  style = "padding: 15px; margin-bottom: 20px;",
                  fluidRow(
                    column(4,
                      tags$label("PK Parameter:",
                                 style = "font-weight: 600;"),
                      uiOutput(ns("be_comp_parameter_ui"))
                    ),
                    column(4,
                      tags$label("Scale:",
                                 style = "font-weight: 600;"),
                      radioButtons(ns("be_comp_scale"),
                                   label = NULL,
                                   choices = list("Normal" = "normal",
                                                  "ln" = "log"),
                                   selected = "normal",
                                   inline = TRUE)
                    ),
                    column(4,
                      div(style = "margin-top: 22px;",
                        actionButton(ns("refresh_be_comp"),
                                     icon = icon("refresh"),
                                     "Refresh",
                                     class = "btn-sm btn-primary")
                      )
                    )
                  )
                )
              )
            ),
            fluidRow(
              column(12,
                div(class = "summary-card",
                  h5("Overall T/R Summary"),
                  uiOutput(ns("be_comp_overall_summary"))
                )
              )
            ),
            fluidRow(
              column(12,
                div(class = "summary-card",
                  h5("Individual T/R Ratios"),
                  DT::dataTableOutput(ns("be_comp_individual_table"))
                )
              )
            )
          ),

          # Descriptive Statistics Tab — one descriptive table per group,
          # grouped by whichever breakdown the user selects.
          tabPanel(tags$span(icon("calculator"), " Descriptive Statistics"),
            value = "pk_comparison",
            br(),
            fluidRow(
              column(12,
                h4("Descriptive Statistics"),
                p("Arithmetic descriptive statistics for each PK parameter, ",
                  "shown as a separate table per group."),
                fluidRow(
                  column(4,
                    tags$label("Group by:", style = "font-weight: 600;"),
                    uiOutput(ns("summary_stats_group_by_ui"))
                  )
                ),
                br(),
                uiOutput(ns("summary_stats_tables"))
              )
            )
          ),

          # ANOVA Results Tab
          tabPanel(tags$span(icon("table"), " ANOVA Results"),
            value = "anova_results",
            br(),
            fluidRow(
              column(12,
                h4("Analysis of Variance Results"),
                
                # Parameter Selection
                fluidRow(
                  column(6,
                    h5("Select PK Parameter"),
                    uiOutput(ns("anova_parameter_select_ui"))
                  ),
                  column(6,
                    div(style = "margin-top: 25px;",
                      actionButton(
                        ns("refresh_anova"),
                        "🔄 Refresh Display",
                        class = "btn btn-outline-primary"
                      )
                    )
                  )
                ),
                
                hr(),
                
                # ANOVA Output Display
                div(id = ns("anova_output_container"),
                  uiOutput(ns("anova_display"))
                )
              )
            )
          )
        ) # close tabsetPanel
    ) # close column
    ), # close fluidRow
    
    # Footer with analysis timestamp - updated styling
    hr(style = "border-color: var(--neutral-300); margin: 35px 0 25px 0;"),
    fluidRow(
      column(12,
        p(paste("Analysis completed on:", Sys.time()), 
          style = "text-align: center; color: var(--neutral-500); font-size: 13px; margin-top: 20px; font-weight: 500;")
      )
    ),
    
    # Debug information panel (hidden by default)
    conditionalPanel(
      condition = "false",  # Change to "true" to enable debug mode
      fluidRow(
        column(12,
          hr(),
          h5("Debug Information"),
          verbatimTextOutput(ns("debug_info"))
        )
      )
    )
  )
}
