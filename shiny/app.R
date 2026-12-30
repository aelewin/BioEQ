# BioEQ Shiny Web Application
# Main application entry point

# ---------------------------------------------------------------------------
# Robust path resolution
# ---------------------------------------------------------------------------
# All source() calls below historically used paths relative to the working
# directory (e.g. "../R/bioeq_main.R"), which only resolves correctly when
# the working directory is exactly the shiny/ folder. Different launch paths
# (RStudio "Run App", "Source", or runApp() invoked from a different cwd)
# can break those relative paths and force users to copy R/ files into shiny/.
#
# The block below detects the real location of THIS file (app.R) using
# sys.frames(), walks up to locate the BioEQ project root (the directory
# containing R/bioeq_main.R), and normalizes the working directory to the
# shiny/ folder so that all downstream relative paths in server/UI modules
# continue to work unchanged.
.bioeq_find_paths <- function() {
  # 1. Try to find this file's path from the call stack
  this_file <- tryCatch({
    frames <- sys.frames()
    ofiles <- vapply(frames, function(f) {
      x <- f$ofile
      if (is.null(x)) NA_character_ else as.character(x)
    }, character(1))
    ofiles <- ofiles[!is.na(ofiles) & nzchar(ofiles)]
    if (length(ofiles)) normalizePath(ofiles[length(ofiles)], mustWork = FALSE)
    else NA_character_
  }, error = function(e) NA_character_)

  # 2. Build candidate starting directories
  candidates <- character(0)
  if (!is.na(this_file) && nzchar(this_file)) {
    candidates <- c(candidates, dirname(this_file))
  }
  candidates <- c(candidates, getwd())

  # 3. From each candidate, walk up looking for R/bioeq_main.R
  for (start in candidates) {
    d <- start
    for (i in 1:8) {
      if (file.exists(file.path(d, "R", "bioeq_main.R"))) {
        return(list(
          root  = normalizePath(d, mustWork = TRUE),
          shiny = normalizePath(file.path(d, "shiny"), mustWork = FALSE)
        ))
      }
      parent <- dirname(d)
      if (parent == d) break
      d <- parent
    }
  }
  stop(
    "BioEQ: could not locate the project root. Expected to find R/bioeq_main.R\n",
    "  starting from this file or working directory: ", getwd(), "\n",
    "  Please launch the app from the BioEQ project root, e.g.\n",
    "    setwd(\"/path/to/BioEQ\"); shiny::runApp(\"shiny\")"
  )
}
.bioeq_paths <- .bioeq_find_paths()
.BIOEQ_ROOT  <- .bioeq_paths$root
.BIOEQ_R_DIR <- file.path(.BIOEQ_ROOT, "R")
.SHINY_DIR   <- .bioeq_paths$shiny

# Normalize working directory to shiny/ so existing relative paths in
# downstream server/UI files (e.g. "../R/...", "ui/...", "utils/...") all
# resolve correctly regardless of how the app was launched.
if (dir.exists(.SHINY_DIR)) {
  setwd(.SHINY_DIR)
}

# Load required libraries
library(shiny)
library(shinydashboard)
library(DT)
library(readr)
library(dplyr)
library(readxl)
library(bslib)

# Load optional libraries with error handling
shinyjs_available <- FALSE
tryCatch({
  library(shinyjs)
  shinyjs_available <<- TRUE
}, error = function(e) {
  message("shinyjs not available - some features may be limited")
})

# Load other optional packages
tryCatch({
  library(digest)
}, error = function(e) {
  message("digest not available - caching may be limited")
})

tryCatch({
  library(shinycssloaders)
}, error = function(e) {
  message("shinycssloaders not available - loading spinners may not work")
})

# Load report generation packages
tryCatch({
  library(rmarkdown)
  library(knitr)
}, error = function(e) {
  message("rmarkdown/knitr not available - report generation may be limited")
})

tryCatch({
  library(officer)
  library(flextable)
}, error = function(e) {
  message("officer/flextable not available - Word report generation not available")
})

tryCatch({
  library(zip)
}, error = function(e) {
  message("zip package not available - package creation may be limited")
})

tryCatch({
  library(plotly)
}, error = function(e) {
  message("plotly not available - interactive plots may be limited")
})

tryCatch({
  library(PowerTOST)
}, error = function(e) {
  message("PowerTOST not available - sample size estimation module will not work")
})

tryCatch({
  library(htmlwidgets)
}, error = function(e) {
  message("htmlwidgets not available - plot export may be limited")
})

tryCatch({
  library(digest)
}, error = function(e) {
  message("digest not available - plot caching may be limited")
})

# Optional: DTW for time-flexible pairwise comparison in Anomaly Detection
tryCatch({
  library(dtw)
}, error = function(e) {
  message("dtw not available - DTW pairwise comparison will fall back to RMSE")
})

# Source the existing BioEQ R functions (absolute paths from .BIOEQ_R_DIR)
# NOTE: We source into globalenv() so functions defined in these files are
# visible everywhere (server modules, etc.). Sourcing with local=TRUE inside a
# helper function would trap definitions in the helper's local frame and they
# would disappear as soon as the helper returns.
.source_R <- function(fname) sys.source(file.path(.BIOEQ_R_DIR, fname), envir = globalenv())
.source_R("bioeq_main.R")
.source_R("nca_functions.R")
.source_R("nca_pknca.R")            # PKNCA-backed NCA engine
.source_R("be_analysis.R")
.source_R("rsabe_analysis.R")        # RSABE analysis (FDA linearized + ncTOST)
.source_R("simple_anova.R")              # Simple ANOVA using lm()
.source_R("utils.R")
.source_R("missing_data_handling.R")     # Missing data for NCA
.source_R("carryover_detection.R")
.source_R("plotting.R")                  # Enhanced plotting functions with Shiny support
.source_R("cumulative_be_analysis.R")    # Cumulative bioequivalence analysis
.source_R("validation_runner.R")         # Black-box validation engine
.source_R("anomaly_detection.R")         # Fraud / anomaly detection analytics
.source_R("randomization.R")             # Randomization engine
.source_R("analysis_summary.R")          # Console summary report + phase-line helper

# Console diagnostics are routed through bioeq_log(..., "DEBUG") (R/bioeq_main.R)
# and hidden at the default log_level ("INFO") - see bioeq_debug_on()/
# bioeq_debug_off(). Set BIOEQ_LOG_LEVEL=DEBUG in the environment before
# launching to bring them back without touching code, e.g. for a support
# session: `BIOEQ_LOG_LEVEL=DEBUG R -e "shiny::runApp('shiny')"`.
if (nzchar(Sys.getenv("BIOEQ_LOG_LEVEL"))) {
  set_bioeq_config("log_level", toupper(Sys.getenv("BIOEQ_LOG_LEVEL")))
}

# Source report generation utilities
source("utils/sas_style_report.R", local = TRUE)
source("utils/sample_size_report.R", local = TRUE)

# Source UI and server components
source("ui/main_ui.R", local = TRUE)
source("ui/exports_reports_ui.R", local = TRUE)
source("ui/results_dashboard_ui.R", local = TRUE)
source("ui/plots_ui.R", local = TRUE)
source("ui/validation_ui.R", local = TRUE)
source("ui/anomaly_detection_ui.R", local = TRUE)
source("ui/randomization_ui.R",     local = TRUE)
source("server/main_server.R", local = TRUE)
source("server/results_dashboard_server.R", local = TRUE)
source("server/plots_server.R", local = TRUE)
source("server/validation_server.R", local = TRUE)
source("server/anomaly_detection_server.R", local = TRUE)
source("server/randomization_server.R",     local = TRUE)

# Define utility operators and functions
`%||%` <- function(a, b) if (is.null(a)) b else a

# Serve the repo-root docs/ statically so the root README's relative image
# links (docs/images/*.gif) resolve when the README is rendered inline on
# the Help & Support tab (includeMarkdown() renders the markdown but does
# not rewrite relative asset paths for Shiny's web server). Handles both
# launch conventions: cwd == repo root (shiny::runApp("shiny")) or
# cwd == shiny/ (running app.R directly from inside shiny/).
.bioeq_docs_dir <- if (dir.exists("docs")) "docs" else file.path("..", "docs")
if (dir.exists(.bioeq_docs_dir)) shiny::addResourcePath("docs", .bioeq_docs_dir)

# Root project README, shown inline on the Help & Support tab. shiny::runApp()
# changes the working directory to the app dir (shiny/) while serving, which
# also has its own (dev-oriented) README.md - check the repo-root one first,
# since that's the actual project overview this is meant to show.
.bioeq_readme_path <- if (file.exists(file.path("..", "README.md"))) {
  file.path("..", "README.md")
} else {
  "README.md"
}

# Define UI
ui <- dashboardPage(
  skin = "blue",
  
  # Header
  dashboardHeader(
    title = span(
      icon("prescription-bottle", style = "margin-right: 8px;"),
      "BioEQ"
    ),
    titleWidth = 280
  ),
  
  # Sidebar
  dashboardSidebar(
    width = 280,
    div(
      style = "text-align: center; padding: 15px 15px 12px 15px; border-bottom: 2px solid rgba(255,255,255,0.1);",
      p("Bioequivalence Analysis Platform",
        style = "color: #e2e8f0; font-size: 13px; margin: 0; font-weight: 500;")
    ),
    sidebarMenu(
      id = "sidebar",
      menuItem("Data Upload", tabName = "upload", icon = icon("upload")),
      menuItem("Analysis Setup", tabName = "setup", icon = icon("cogs")),
      menuItem("Results", tabName = "results", icon = icon("chart-bar")),
      menuItem("Plots", tabName = "plots", icon = icon("chart-line")),
      menuItem("Exports & Reports", tabName = "exports", icon = icon("download")),
      menuItem("Validation", tabName = "validation", icon = icon("check-circle")),
      br(),
      menuItem("Anomaly Detection", tabName = "anomaly_detection", icon = icon("triangle-exclamation")),
      br(),
      menuItem("Sample Size", tabName = "sample_size", icon = icon("calculator")),
      menuItem("Randomization", tabName = "randomization", icon = icon("shuffle")),
      br(),
      menuItem("Help & Support", tabName = "help", icon = icon("question-circle"))
    ),
    div(
      style = "position: fixed; bottom: 15px; left: 15px; right: 15px; text-align: center; 
               border-top: 1px solid rgba(255,255,255,0.1); padding-top: 15px;",
      p(paste0("Version ", get_bioeq_config("bioeq_version") %||% "1.0.0"), style = "color: #a0aec0; font-size: 11px; margin: 5px 0; font-weight: 500;"),
      p("© 2025 BioEQ Team", style = "color: #a0aec0; font-size: 11px; margin: 0; font-weight: 500;")
    )
  ),
  
  # Body
  dashboardBody(
    # Initialize shinyjs if available
    if (shinyjs_available) shinyjs::useShinyjs(),
    
    # Initialize tooltips and help system
    tags$script(HTML("
      $(document).ready(function(){
        // Initialize Bootstrap tooltips with improved configuration
        $('[data-toggle=\"tooltip\"]').tooltip({
          container: 'body',
          html: true,
          trigger: 'hover focus',
          delay: { show: 300, hide: 100 }
        });
        
        // Custom tooltip functionality for legacy tooltips
        $('.tooltip-wrapper').hover(function() {
          $(this).find('.tooltip-text').fadeIn(200);
        }, function() {
          $(this).find('.tooltip-text').fadeOut(200);
        });
        
        // Re-initialize tooltips when content changes
        $(document).on('shiny:inputchanged shiny:value shiny:bound', function() {
          setTimeout(function() {
            $('[data-toggle=\"tooltip\"]').tooltip('dispose').tooltip({
              container: 'body',
              html: true,
              trigger: 'hover focus',
              delay: { show: 300, hide: 100 }
            });
          }, 100);
        });
        
        // Handle help icon clicks for modals
        $(document).on('click', '.help-icon', function() {
          var helpId = $(this).attr('id');
          if (helpId && helpId.startsWith('help_')) {
            var inputId = helpId.replace('help_', '') + '_help';
            Shiny.setInputValue(inputId, Math.random());
          }
        });
        
        // Handle custom scroll to top message
        Shiny.addCustomMessageHandler('scrollToTop', function(message) {
          $('html, body').animate({
            scrollTop: 0
          }, 300);
        });
        
        // Handle button group updates for plots
        Shiny.addCustomMessageHandler('updateButtonGroup', function(data) {
          $('#' + data.active).addClass('active').removeClass('btn-outline-primary').addClass('btn-primary');
          $('#' + data.inactive).removeClass('active').removeClass('btn-primary').addClass('btn-outline-primary');
        });
        
        // Handle class additions/removals for plot selection
        Shiny.addCustomMessageHandler('addClass', function(data) {
          $('#' + data.id).addClass(data.class);
        });
        
        Shiny.addCustomMessageHandler('removeClass', function(data) {
          $('#' + data.id).removeClass(data.class);
        });
        
        // Handle custom JS injection
        Shiny.addCustomMessageHandler('addCustomJS', function(data) {
          eval(data.script);
        });
      });
    ")),
    
    # Custom CSS for responsive design
    tags$head(
      tags$title("BioEQ"),
      # Force the browser tab title even after shinydashboard overwrites it
      # with a serialized version of the dashboardHeader `title` HTML.
      tags$script(HTML("document.title = 'BioEQ';")),
      tags$link(rel = "icon", href = "data:image/svg+xml,<svg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 100 100'><text y='.9em' font-size='90'>🧪</text></svg>"),
      tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
      tags$link(rel = "stylesheet", type = "text/css", href = "custom.css"),
      tags$style(HTML("
        /* Modern Professional Navy Blue Theme */
        :root {
          --navy-primary: #1e3a5f;
          --navy-secondary: #2c5282;
          --navy-light: #4a90c2;
          --blue-accent: #3182ce;
          --light-blue: #63b3ed;
          --orange-accent: #ed8936;
          --neutral-100: #f7fafc;
          --neutral-200: #edf2f7;
          --neutral-300: #e2e8f0;
          --neutral-400: #cbd5e0;
          --neutral-500: #a0aec0;
          --neutral-600: #718096;
          --neutral-700: #4a5568;
          --neutral-800: #2d3748;
          --neutral-900: #1a202c;
          --success: #38a169;
          --warning: #d69e2e;
          --danger: #e53e3e;
          --white: #ffffff;
        }
        
        /* Base body styling */
        body {
          font-family: 'Inter', 'Segoe UI', Tahoma, Geneva, Verdana, sans-serif;
          background: linear-gradient(135deg, var(--neutral-100) 0%, var(--neutral-200) 100%);
          color: var(--neutral-800);
          line-height: 1.6;
        }
        
        /* Header styling - Navy Blue Theme */
        .main-header .navbar {
          margin-left: 280px;
          background: linear-gradient(135deg, var(--navy-primary) 0%, var(--navy-secondary) 100%);
          border-bottom: 3px solid var(--orange-accent);
          box-shadow: 0 2px 10px rgba(30, 58, 95, 0.2);
        }
        
        .main-header .navbar-brand {
          font-weight: 700;
          font-size: 20px;
          color: var(--white) !important;
          text-shadow: 0 2px 4px rgba(0,0,0,0.3);
        }
        
        .main-header .navbar-nav > li > a {
          color: var(--white) !important;
          transition: all 0.3s ease;
        }
        
        .main-header .navbar-nav > li > a:hover {
          background-color: rgba(255,255,255,0.1) !important;
          color: var(--orange-accent) !important;
        }
        
        /* Sidebar styling - Professional Navy */
        .main-sidebar {
          background: linear-gradient(180deg, var(--navy-primary) 0%, var(--navy-secondary) 100%);
          box-shadow: 2px 0 10px rgba(30, 58, 95, 0.2);
        }
        
        .sidebar-menu > li > a {
          color: var(--neutral-200) !important;
          border-left: 3px solid transparent;
          transition: all 0.3s ease;
          font-weight: 500;
        }
        
        .sidebar-menu > li.active > a {
          background: linear-gradient(90deg, var(--blue-accent), var(--light-blue)) !important;
          border-left: 3px solid var(--orange-accent) !important;
          color: var(--white) !important;
          box-shadow: inset 0 2px 10px rgba(0,0,0,0.1);
        }
        
        .sidebar-menu > li > a:hover {
          background: linear-gradient(90deg, var(--navy-secondary), var(--navy-light)) !important;
          border-left: 3px solid var(--orange-accent) !important;
          color: var(--white) !important;
          transform: translateX(3px);
        }
        
        .sidebar-menu > li > a > .badge {
          background: var(--orange-accent) !important;
          color: var(--white) !important;
          font-weight: 600;
          border-radius: 12px;
        }
        
        /* Content wrapper - Clean background */
        .content-wrapper {
          background: linear-gradient(135deg, var(--neutral-100) 0%, var(--neutral-200) 50%, var(--neutral-100) 100%);
          min-height: 100vh;
          padding: 20px;
        }
        
        /* Box styling - Modern cards */
        .box {
          background: var(--white);
          border-radius: 16px;
          box-shadow: 0 4px 20px rgba(30, 58, 95, 0.08);
          border: 1px solid var(--neutral-200);
          margin-bottom: 25px;
          transition: all 0.3s ease;
          overflow: hidden;
        }
        
        .box:hover {
          transform: translateY(-4px);
          box-shadow: 0 12px 35px rgba(30, 58, 95, 0.15);
          border-color: var(--blue-accent);
        }
        
        .box-header {
          background: linear-gradient(135deg, var(--neutral-100) 0%, var(--white) 100%);
          border-bottom: 2px solid var(--neutral-200);
          padding: 20px 25px;
          border-radius: 16px 16px 0 0;
        }
        
        .box-header.with-border {
          border-bottom: 2px solid var(--blue-accent);
        }
        
        .box-title {
          font-weight: 700;
          font-size: 18px;
          color: var(--navy-primary);
          display: flex;
          align-items: center;
          gap: 10px;
        }
        
        .box-title i {
          color: var(--blue-accent);
        }
        
        /* Status-specific box headers */
        .box-header.box-header-primary {
          background: linear-gradient(135deg, var(--blue-accent) 0%, var(--light-blue) 100%);
          color: var(--white);
        }
        
        .box-header.box-header-primary .box-title {
          color: var(--white);
        }
        
        .box-header.box-header-success {
          background: linear-gradient(135deg, var(--success) 0%, #48bb78 100%);
          color: var(--white);
        }
        
        .box-header.box-header-success .box-title {
          color: var(--white);
        }
        
        .box-header.box-header-warning {
          background: linear-gradient(135deg, var(--orange-accent) 0%, var(--warning) 100%);
          color: var(--white);
        }
        
        .box-header.box-header-warning .box-title {
          color: var(--white);
        }
        
        .box-header.box-header-info {
          background: linear-gradient(135deg, var(--light-blue) 0%, #90cdf4 100%);
          color: var(--white);
        }
        
        .box-header.box-header-info .box-title {
          color: var(--white);
        }
        
        /* Tab styling - Navy theme */
        .nav-tabs-custom {
          background: var(--white);
          border-radius: 12px;
          overflow: hidden;
          box-shadow: 0 2px 10px rgba(30, 58, 95, 0.08);
        }
        
        .nav-tabs-custom > .nav-tabs {
          background: var(--neutral-100);
          border-bottom: none;
          margin: 0;
        }
        
        .nav-tabs-custom > .nav-tabs > li {
          margin-bottom: 0;
        }
        
        .nav-tabs-custom > .nav-tabs > li > a {
          color: var(--neutral-600);
          font-weight: 600;
          border: none;
          border-radius: 0;
          transition: all 0.3s ease;
          padding: 15px 20px;
        }
        
        .nav-tabs-custom > .nav-tabs > li.active > a {
          background: linear-gradient(135deg, var(--navy-primary) 0%, var(--navy-secondary) 100%);
          color: var(--white);
          border-bottom: 3px solid var(--orange-accent);
        }
        
        .nav-tabs-custom > .nav-tabs > li > a:hover {
          background: var(--neutral-200);
          color: var(--navy-primary);
        }
        
        /* Button styling - Modern navy theme */
        .btn {
          font-weight: 600;
          border-radius: 10px;
          padding: 12px 24px;
          transition: all 0.3s ease;
          border: none;
          text-transform: none;
          letter-spacing: 0.025em;
        }
        
        .btn-primary {
          background: linear-gradient(135deg, var(--navy-primary) 0%, var(--navy-secondary) 100%);
          color: var(--white);
          box-shadow: 0 4px 15px rgba(30, 58, 95, 0.3);
        }
        
        .btn-primary:hover {
          background: linear-gradient(135deg, var(--navy-secondary) 0%, var(--blue-accent) 100%);
          transform: translateY(-2px);
          box-shadow: 0 8px 25px rgba(30, 58, 95, 0.4);
        }
        
        .btn-success {
          background: linear-gradient(135deg, var(--success) 0%, #48bb78 100%);
          color: var(--white);
          box-shadow: 0 4px 15px rgba(56, 161, 105, 0.3);
        }
        
        .btn-success:hover {
          background: linear-gradient(135deg, #48bb78 0%, #68d391 100%);
          transform: translateY(-2px);
          box-shadow: 0 8px 25px rgba(56, 161, 105, 0.4);
        }
        
        .btn-warning {
          background: linear-gradient(135deg, var(--orange-accent) 0%, var(--warning) 100%);
          color: var(--white);
          box-shadow: 0 4px 15px rgba(237, 137, 54, 0.3);
        }
        
        .btn-warning:hover {
          background: linear-gradient(135deg, var(--warning) 0%, #f6ad55 100%);
          transform: translateY(-2px);
          box-shadow: 0 8px 25px rgba(237, 137, 54, 0.4);
        }
        
        .btn-info {
          background: linear-gradient(135deg, var(--blue-accent) 0%, var(--light-blue) 100%);
          color: var(--white);
          box-shadow: 0 4px 15px rgba(49, 130, 206, 0.3);
        }
        
        .btn-info:hover {
          background: linear-gradient(135deg, var(--light-blue) 0%, #90cdf4 100%);
          transform: translateY(-2px);
          box-shadow: 0 8px 25px rgba(49, 130, 206, 0.4);
        }
        
        .btn-outline-primary {
          border: 2px solid var(--navy-primary);
          color: var(--navy-primary);
          background: transparent;
        }
        
        .btn-outline-primary:hover {
          background: var(--navy-primary);
          color: var(--white);
          transform: translateY(-2px);
        }
        
        /* Form controls - Modern styling */
        .form-control {
          border: 2px solid var(--neutral-300);
          border-radius: 8px;
          padding: 12px 15px;
          font-size: 14px;
          transition: all 0.3s ease;
          background: var(--white);
        }
        
        .form-control:focus {
          border-color: var(--blue-accent);
          box-shadow: 0 0 0 3px rgba(49, 130, 206, 0.1);
          outline: none;
        }
        
        .form-group label {
          font-weight: 600;
          color: var(--neutral-700);
          margin-bottom: 8px;
        }
        
        /* DataTable styling */
        .dataTables_wrapper {
          padding: 20px;
        }
        
        .dataTables_wrapper .dataTables_filter input {
          border: 2px solid var(--neutral-300);
          border-radius: 8px;
          padding: 8px 12px;
        }
        
        .dataTables_wrapper .dataTables_filter input:focus {
          border-color: var(--blue-accent);
          outline: none;
        }
        
        table.dataTable {
          border-collapse: separate;
          border-spacing: 0;
          border-radius: 12px;
          overflow: hidden;
          box-shadow: 0 4px 20px rgba(30, 58, 95, 0.08);
        }
        
        table.dataTable thead th {
          background: linear-gradient(135deg, var(--navy-primary) 0%, var(--navy-secondary) 100%);
          color: var(--white);
          font-weight: 700;
          padding: 15px 12px;
          border: none;
        }
        
        table.dataTable tbody tr {
          background: var(--white);
          transition: all 0.2s ease;
        }
        
        table.dataTable tbody tr:nth-child(even) {
          background: var(--neutral-100);
        }
        
        table.dataTable tbody tr:hover {
          background: rgba(49, 130, 206, 0.05);
          transform: scale(1.01);
        }
        
        table.dataTable tbody td {
          padding: 12px;
          border-bottom: 1px solid var(--neutral-200);
        }
        
        /* Progress indicators */
        .progress-indicator {
          display: flex;
          justify-content: center;
          align-items: center;
          margin: 30px 0;
          gap: 20px;
        }
        
        .progress-step {
          width: 50px;
          height: 50px;
          border-radius: 50%;
          background: var(--neutral-300);
          color: var(--neutral-600);
          display: flex;
          align-items: center;
          justify-content: center;
          font-weight: 700;
          font-size: 18px;
          position: relative;
          transition: all 0.3s ease;
          box-shadow: 0 4px 15px rgba(0,0,0,0.1);
        }
        
        .progress-step.active {
          background: linear-gradient(135deg, var(--blue-accent) 0%, var(--light-blue) 100%);
          color: var(--white);
          transform: scale(1.1);
          box-shadow: 0 8px 25px rgba(49, 130, 206, 0.3);
        }
        
        .progress-step.completed {
          background: linear-gradient(135deg, var(--success) 0%, #48bb78 100%);
          color: var(--white);
          box-shadow: 0 8px 25px rgba(56, 161, 105, 0.3);
        }
        
        .progress-step:not(:last-child)::after {
          content: '';
          position: absolute;
          top: 50%;
          left: 100%;
          width: 30px;
          height: 3px;
          background: var(--neutral-300);
          transform: translateY(-50%);
          transition: all 0.3s ease;
        }
        
        .progress-step.completed:not(:last-child)::after,
        .progress-step.active:not(:last-child)::after {
          background: linear-gradient(90deg, var(--blue-accent), var(--light-blue));
        }
        
        /* Alert styling */
        .alert {
          border-radius: 12px;
          border: none;
          padding: 20px 25px;
          margin-bottom: 20px;
          box-shadow: 0 4px 15px rgba(0,0,0,0.1);
        }
        
        .alert-success {
          background: linear-gradient(135deg, #f0fff4 0%, #c6f6d5 100%);
          color: var(--success);
          border-left: 4px solid var(--success);
        }
        
        .alert-warning {
          background: linear-gradient(135deg, #fffbf0 0%, #fed7aa 100%);
          color: var(--orange-accent);
          border-left: 4px solid var(--orange-accent);
        }
        
        .alert-info {
          background: linear-gradient(135deg, #f0f9ff 0%, #bfdbfe 100%);
          color: var(--blue-accent);
          border-left: 4px solid var(--blue-accent);
        }
        
        .alert-danger {
          background: linear-gradient(135deg, #fef2f2 0%, #fecaca 100%);
          color: var(--danger);
          border-left: 4px solid var(--danger);
        }
        
        /* Tooltip styling */
        .tooltip-inner {
          background: var(--navy-primary);
          color: var(--white);
          border-radius: 8px;
          font-size: 13px;
          font-weight: 500;
          max-width: 300px;
          box-shadow: 0 4px 20px rgba(30, 58, 95, 0.3);
        }
        
        .bs-tooltip-top .arrow::before {
          border-top-color: var(--navy-primary);
        }
        
        .bs-tooltip-bottom .arrow::before {
          border-bottom-color: var(--navy-primary);
        }
        
        /* Modal styling */
        .modal-content {
          border-radius: 16px;
          border: none;
          box-shadow: 0 20px 50px rgba(30, 58, 95, 0.3);
        }
        
        .modal-header {
          background: linear-gradient(135deg, var(--navy-primary) 0%, var(--navy-secondary) 100%);
          color: var(--white);
          border-radius: 16px 16px 0 0;
          border-bottom: none;
          padding: 20px 25px;
        }
        
        .modal-title {
          font-weight: 700;
          font-size: 20px;
        }
        
        .modal-body {
          padding: 25px;
        }
        
        /* Custom scrollbar */
        ::-webkit-scrollbar {
          width: 8px;
        }
        
        ::-webkit-scrollbar-track {
          background: var(--neutral-200);
        }
        
        ::-webkit-scrollbar-thumb {
          background: linear-gradient(var(--navy-primary), var(--navy-secondary));
          border-radius: 4px;
        }
        
        ::-webkit-scrollbar-thumb:hover {
          background: linear-gradient(var(--navy-secondary), var(--blue-accent));
        }
        
        /* Responsive design */
        @media (max-width: 768px) {
          .main-header .navbar {
            margin-left: 0 !important;
          }
          .content-wrapper {
            margin-left: 0 !important;
            padding: 10px;
          }
          .main-sidebar {
            transform: translateX(-100%);
            transition: transform 0.3s ease-in-out;
          }
          .sidebar-open .main-sidebar {
            transform: translateX(0);
          }
          .box {
            margin: 10px 5px;
          }
          .progress-indicator {
            gap: 10px;
          }
          .progress-step {
            width: 40px;
            height: 40px;
            font-size: 16px;
          }
          .progress-step:not(:last-child)::after {
            width: 20px;
          }
        }
        
        /* Print styles */
        @media print {
          .main-sidebar,
          .main-header {
            display: none !important;
          }
          .content-wrapper {
            margin: 0 !important;
            background: white !important;
          }
          .box {
            box-shadow: none !important;
            border: 1px solid #ccc !important;
          }
        }
      "))
    ),
    

    
    tabItems(
      # Data Upload Tab
      tabItem(
        tabName = "upload",
        source("ui/data_upload_ui.R", local = TRUE)$value
      ),
      
      # Analysis Setup Tab
      tabItem(
        tabName = "setup",
        source("ui/analysis_setup_ui.R", local = TRUE)$value
      ),
      

      
      # Results Tab
      tabItem(
        tabName = "results",
        results_dashboard_ui("results_dashboard")
      ),
      
      # Plots Tab
      tabItem(
        tabName = "plots",
        plots_ui("plots_dashboard")
      ),
      
      # Exports & Reports Tab
      tabItem(
        tabName = "exports",
        source("ui/exports_reports_ui.R", local = TRUE)$value
      ),
      
      # Anomaly Detection Tab
      tabItem(
        tabName = "anomaly_detection",
        anomaly_detection_ui("anomaly_detection")
      ),

      # Randomization Tab
      tabItem(
        tabName = "randomization",
        randomization_ui("randomization")
      ),
      
      # Validation Tab (black-box validation module)
      tabItem(
        tabName = "validation",
        validation_ui()
      ),
      
      # Sample Size Tab
      tabItem(
        tabName = "sample_size",
        source("ui/sample_size_ui.R", local = TRUE)$value
      ),
      
      # Help Tab
      tabItem(
        tabName = "help",

        # Title banner - same gradient-header pattern as every other module,
        # icon matching the sidebar's "Help & Support" menuItem icon.
        div(
          class = "help-header",
          style = "padding: 12px 18px; margin-bottom: 14px; background: linear-gradient(135deg, #1e3a5f 0%, #2c5282 100%); border-radius: 8px; color: white;",
          h3(icon("question-circle"), " Help & Support",
             style = "margin: 0; font-weight: 700;"),
          p("Getting-started guidance, data templates, and where to go for support.",
            style = "margin: 4px 0 0 0; font-size: 13px; color: #e2e8f0;")
        ),

        # Quick Links - one horizontal row across the top.
        fluidRow(
          box(
            title = "Quick Links",
            status = "warning",
            solidHeader = TRUE,
            width = 12,
            div(style = "display: flex; flex-wrap: wrap; gap: 10px; margin-bottom: 10px;",
              tags$span(class = "btn btn-default disabled",
                        style = "flex: 1 1 180px; pointer-events: none; opacity: 0.65;",
                        icon("book"), " User Manual ", tags$small("(Coming Soon)")),
              tags$a(href = "mailto:support@bioeq.com",
                     class = "btn btn-warning", style = "flex: 1 1 180px;",
                     icon("envelope"), " Contact Support")
            ),
            # CSV templates as a fixed 2-column grid, separate from the flex
            # row above - always exactly 2 columns side by side, regardless
            # of window width (a flex-wrap layout here would collapse to 1
            # column on narrow viewports instead of staying 2-up).
            div(style = "display: grid; grid-template-columns: 1fr 1fr; gap: 10px;",
              downloadButton("download_template", "CSV Template (Concentration-Time)",
                              class = "btn btn-outline-primary",
                              style = "width: 100%; white-space: normal;"),
              downloadButton("download_pk_template", "CSV Template (PK Parameters)",
                              class = "btn btn-outline-primary",
                              style = "width: 100%; white-space: normal;")
            )
          )
        ),

        # Tutorials - self-guided SOP-style practice workflows, separate from
        # both the CSV templates above (empty, structure-only) and the
        # Validation module's reference datasets (used to prove BioEQ's math
        # matches published software, not for practice). Housed under
        # docs/tutorials/, served via the "docs" resource path set up above.
        #
        # Each guide button downloads a self-contained copy of that tutorial's
        # HTML with every screenshot inlined as a base64 data URI (see the
        # embed script used to generate it) - a real file download (not
        # in-app navigation) that still opens correctly on its own, with no
        # dependency on a screenshots/ folder traveling alongside it. If a
        # tutorial's source HTML is edited, regenerate its standalone bundle
        # before shipping.
        fluidRow(
          box(
            title = "Tutorials",
            status = "info",
            solidHeader = TRUE,
            width = 12,
            p("Self-guided practice workflows with a step-by-step guide.",
              style = "color: #5b6270; font-size: 13px; margin-bottom: 10px;"),
            # Fixed 2-column grid (guide | dataset), one row per tutorial -
            # same rationale as the CSV Templates grid above: stays exactly
            # 2 columns regardless of window width, instead of a flex-wrap
            # layout where the guide/dataset pairing shifts unpredictably
            # as items reflow.
            div(style = "display: grid; grid-template-columns: 2fr 1fr; gap: 10px 14px; align-items: center;",
              tags$a(href = "docs/tutorials/tutorial_1_2x2_crossover/BioEQ_Tutorial_1_2x2_Crossover_Guide.html",
                     download = "BioEQ_Tutorial_1_2x2_Crossover_Guide.html",
                     class = "btn btn-info", style = "width: 100%; white-space: normal;",
                     icon("graduation-cap"), " Tutorial 1: 2x2 Crossover Guide"),
              tags$a(href = "docs/tutorials/tutorial_1_2x2_crossover/BioEQ_Tutorial1_2x2_Crossover_Data.csv",
                     download = "BioEQ_Tutorial1_2x2_Crossover_Data.csv",
                     class = "btn btn-outline-info", style = "width: 100%; white-space: normal;",
                     icon("download"), " Tutorial 1 Dataset (CSV)"),
              tags$a(href = "docs/tutorials/tutorial_2_parallel/BioEQ_Tutorial_2_Parallel_Guide.html",
                     download = "BioEQ_Tutorial_2_Parallel_Guide.html",
                     class = "btn btn-info", style = "width: 100%; white-space: normal;",
                     icon("graduation-cap"), " Tutorial 2: Parallel Design Guide"),
              tags$a(href = "docs/tutorials/tutorial_2_parallel/BioEQ_Tutorial2_Parallel_Data.csv",
                     download = "BioEQ_Tutorial2_Parallel_Data.csv",
                     class = "btn btn-outline-info", style = "width: 100%; white-space: normal;",
                     icon("download"), " Tutorial 2 Dataset (CSV)"),
              tags$a(href = "docs/tutorials/tutorial_3_missing_data/BioEQ_Tutorial_3_Missing_Data_Guide.html",
                     download = "BioEQ_Tutorial_3_Missing_Data_Guide.html",
                     class = "btn btn-info", style = "width: 100%; white-space: normal;",
                     icon("graduation-cap"), " Tutorial 3: Missing Data Guide"),
              tags$a(href = "docs/tutorials/tutorial_3_missing_data/BioEQ_Tutorial3_2x2_MissingData.csv",
                     download = "BioEQ_Tutorial3_2x2_MissingData.csv",
                     class = "btn btn-outline-info", style = "width: 100%; white-space: normal;",
                     icon("download"), " Tutorial 3 Dataset (CSV)"),
              tags$a(href = "docs/tutorials/tutorial_4_carryover/BioEQ_Tutorial_4_Carryover_Guide.html",
                     download = "BioEQ_Tutorial_4_Carryover_Guide.html",
                     class = "btn btn-info", style = "width: 100%; white-space: normal;",
                     icon("graduation-cap"), " Tutorial 4: Carryover Guide"),
              tags$a(href = "docs/tutorials/tutorial_4_carryover/BioEQ_Tutorial4_Carryover_Data.csv",
                     download = "BioEQ_Tutorial4_Carryover_Data.csv",
                     class = "btn btn-outline-info", style = "width: 100%; white-space: normal;",
                     icon("download"), " Tutorial 4 Dataset (CSV)")
            )
          )
        ),

        # README, from "## Data Format" onward only - a user reading this has
        # already loaded the app, so the install/launch/overview sections
        # above that point in the source README don't apply here.
        fluidRow(
          box(
            title = "Application Information",
            status = "primary",
            solidHeader = TRUE,
            width = 12,
            if (file.exists(.bioeq_readme_path)) {
              readme_lines <- readLines(.bioeq_readme_path, warn = FALSE)
              start_idx <- which(grepl("^##\\s+Data Format", readme_lines))[1]
              readme_lines <- if (!is.na(start_idx)) {
                readme_lines[start_idx:length(readme_lines)]
              } else {
                # Heading not found (README restructured) - show the whole
                # thing rather than silently show nothing.
                readme_lines
              }
              # Drop the "License", "Authors", and "Documentation" sections
              # (repo-facing boilerplate, not useful once a user is already
              # in the app) - each runs from its "##" heading to the next
              # "##" heading or end of file.
              heading_idx <- which(grepl("^##\\s", readme_lines))
              drop <- logical(length(readme_lines))
              for (h in heading_idx) {
                if (grepl("^##\\s+(License|Authors|Documentation)\\s*$", readme_lines[h])) {
                  next_h <- heading_idx[heading_idx > h]
                  end <- if (length(next_h) > 0) min(next_h) - 1 else length(readme_lines)
                  drop[h:end] <- TRUE
                }
              }
              div(class = "app-info-readme", shiny::markdown(readme_lines[!drop]))
            } else {
              p(class = "text-muted", "README.md not found.")
            }
          )
        )
      )
    )
  )
)

# Define server
server <- function(input, output, session) {
  
  # Reactive values to store application state
  values <- reactiveValues(
    uploaded_data = NULL,
    study_design = NULL,
    nca_results = NULL,
    anova_results = NULL,
    be_results = NULL,
    be_inputs = NULL,
    analysis_config = NULL,
    data_type = NULL,
    data_summary = NULL,
    validation_result = NULL,
    columns_mapped = FALSE,
    current_step = 1,
    analysis_complete = FALSE,
    carryover_results = NULL,
    missing_data_log = NULL
  )
  
  # Progress tracking
  observe({
    current_tab <- input$sidebar
    if (!is.null(current_tab)) {
      if (current_tab == "upload") {
        values$current_step <- 1
      } else if (current_tab == "setup") {
        values$current_step <- 2
      } else if (current_tab == "results") {
        values$current_step <- 3
      } else if (current_tab == "plots") {
        values$current_step <- 4
      } else if (current_tab == "exports") {
        values$current_step <- 5
      }
    }
  })
  
  # Dynamic progress indicator
  output$progress_indicator <- renderUI({
    step1_class <- if(values$current_step >= 1) "progress-step active" else "progress-step"
    step2_class <- if(values$current_step >= 2) "progress-step active" else "progress-step" 
    step3_class <- if(values$current_step >= 3) "progress-step active" else "progress-step"
    step4_class <- if(values$current_step >= 4) "progress-step active" else "progress-step"
    step5_class <- if(values$current_step >= 5) "progress-step active" else "progress-step"
    
    if (!is.null(values$uploaded_data)) step1_class <- "progress-step completed"
    if (values$analysis_complete) {
      step3_class <- "progress-step completed"
      step4_class <- "progress-step completed"
    }
    
    div(class = "progress-indicator",
      div(class = step1_class, "1"),
      div(class = step2_class, "2"),
      div(class = step3_class, "3"),
      div(class = step4_class, "4"),
      div(class = step5_class, "5")
    )
  })
  
  # Navigation helpers
  observeEvent(input$go_to_setup, {
    req(values$uploaded_data)
    updateTabItems(session, "sidebar", "setup")
    
    # Ensure page scrolls to top when navigating to setup
    session$sendCustomMessage("scrollToTop", "")
    
    showNotification("Proceeding to analysis setup", type = "message")
  })
  
  observeEvent(input$go_to_results, {
    req(values$uploaded_data)
    updateTabItems(session, "sidebar", "results") 
    showNotification("Viewing analysis results", type = "message")
  })
  
  observeEvent(input$go_to_plots, {
    req(values$uploaded_data)
    updateTabItems(session, "sidebar", "plots") 
    showNotification("Viewing interactive plots", type = "message")
  })
  
  observeEvent(input$go_to_exports, {
    req(values$uploaded_data)
    updateTabItems(session, "sidebar", "exports") 
    showNotification("Accessing exports and reports", type = "message")
  })
  
  observeEvent(input$back_to_upload, {
    updateTabItems(session, "sidebar", "upload")
  })
  
  observeEvent(input$back_to_setup, {
    updateTabItems(session, "sidebar", "setup")
  })
  
  # Source server modules with proper environment access.
  # Use the server function's environment so reactives defined in those
  # files (e.g. ss_result) are visible to subsequent module wiring.
  source("server/data_upload_server.R",     local = environment())
  source("server/analysis_setup_server.R",  local = environment())
  source("server/sample_size_server.R",     local = environment())
  
  # Initialize results dashboard module
  results_dashboard_server("results_dashboard", 
                          be_results = reactive(values$be_results),
                          nca_results = reactive(values$nca_results),
                          analysis_config = reactive(values$analysis_config),
                          carryover_results = reactive(values$carryover_results),
                          missing_data_log = reactive(values$missing_data_log))
  
  # Initialize plots dashboard module
  plots_server("plots_dashboard",
               be_results = reactive(values$be_results),
               nca_results = reactive(values$nca_results),
               analysis_config = reactive(values$analysis_config),
               uploaded_data = reactive(values$uploaded_data),
               validation_result = reactive(values$validation_result))

  # Initialize anomaly detection module (uses uploaded data when available)
  anomaly_detection_server("anomaly_detection",
                            uploaded_data = reactive(values$uploaded_data),
                            be_inputs = reactive(values$be_inputs))

  # Initialize randomization module (autofills from sample_size if available)
  randomization_server("randomization",
                       ss_result = if (exists("ss_result")) ss_result else NULL)
  
  # =======================================================================
  # EXPORTS & REPORTS SERVER LOGIC
  # =======================================================================
  
  # Gate: show exports when at least NCA or BE results are available
  output$export_data_available <- reactive({
    !is.null(values$nca_results) || !is.null(values$be_results)
  })
  outputOptions(output, "export_data_available", suspendWhenHidden = FALSE)
  
  # Also keep results_available for legacy compatibility with results dashboard
  output$results_available <- reactive({
    !is.null(values$be_results) && !is.null(values$nca_results)
  })
  outputOptions(output, "results_available", suspendWhenHidden = FALSE)
  
  # Helper: write CSV with optional metadata header
  write_export_csv <- function(df, file, metadata_lines = NULL) {
    include_meta <- isTRUE(input$export_include_metadata) && !is.null(metadata_lines)
    if (include_meta) {
      meta_text <- paste0("# ", metadata_lines)
      con <- file(file, "w")
      writeLines(meta_text, con)
      writeLines("", con)  # blank separator line
      close(con)
      # Append CSV data
      write.table(df, file, sep = ",", row.names = FALSE, col.names = TRUE,
                  append = TRUE, quote = TRUE)
    } else {
      write.csv(df, file, row.names = FALSE)
    }
  }
  
  # Helper: standard metadata lines
  build_metadata <- function(export_type) {
    design <- values$be_results$design %||% values$analysis_config$detected_design %||% "Unknown"
    n_subj <- values$be_results$n_subjects %||% "Unknown"
    alpha <- values$analysis_config$alpha_level %||% 0.05
    c(
      paste0("BioEQ Export: ", export_type),
      paste0("Generated: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
      paste0("Study Design: ", design),
      paste0("N Subjects: ", n_subj),
      paste0("Alpha: ", alpha),
      paste0("Confidence Level: ", round((1 - alpha * 2) * 100), "%")
    )
  }
  
  # ── 1. NCA Subject-Level Data ──
  output$download_nca_subject_data <- downloadHandler(
    filename = function() paste0("nca_subject_data_", Sys.Date(), ".csv"),
    content = function(file) {
      req(values$nca_results)
      nca <- values$nca_results
      df <- if (is.data.frame(nca)) nca else nca$subject_data %||% nca$parameters
      req(df)
      meta <- build_metadata("NCA Subject-Level Data")
      auc_method <- values$nca_results$auc_method %||% "Unknown"
      lz_method <- values$nca_results$lambda_z_method %||% "Unknown"
      meta <- c(meta, paste0("AUC Method: ", auc_method), paste0("Lambda_z Method: ", lz_method))
      write_export_csv(df, file, meta)
      showNotification("NCA subject-level data exported.", type = "message")
    }
  )
  
  # ── 2. NCA Summary Statistics ──
  output$download_nca_summary <- downloadHandler(
    filename = function() paste0("nca_summary_", Sys.Date(), ".csv"),
    content = function(file) {
      req(values$nca_results)
      nca <- values$nca_results
      
      # Use pre-computed summary if available
      summary_df <- nca$summary
      
      # Fallback: compute from subject_data
      if (is.null(summary_df)) {
        sd <- if (is.data.frame(nca)) nca else nca$subject_data
        req(sd)
        
        pk_cols <- setdiff(names(sd), c("Subject", "Treatment", "Period", "Sequence",
                                        "Time", "Concentration", "Group"))
        pk_cols <- pk_cols[sapply(pk_cols, function(col) is.numeric(sd[[col]]))]
        
        rows <- lapply(pk_cols, function(param) {
          test_vals <- sd[[param]][sd$Treatment %in% c("T", "Test")]
          ref_vals <- sd[[param]][sd$Treatment %in% c("R", "Reference")]
          test_vals <- test_vals[!is.na(test_vals)]
          ref_vals <- ref_vals[!is.na(ref_vals)]
          
          test_mean <- if (length(test_vals) > 0) mean(test_vals) else NA
          ref_mean <- if (length(ref_vals) > 0) mean(ref_vals) else NA
          test_sd <- if (length(test_vals) > 1) sd(test_vals) else NA
          ref_sd <- if (length(ref_vals) > 1) sd(ref_vals) else NA
          test_geo <- if (length(test_vals) > 0 && all(test_vals > 0)) exp(mean(log(test_vals))) else NA
          ref_geo <- if (length(ref_vals) > 0 && all(ref_vals > 0)) exp(mean(log(ref_vals))) else NA
          ratio <- if (!is.na(test_geo) && !is.na(ref_geo) && ref_geo > 0) test_geo / ref_geo * 100 else NA
          all_vals <- c(test_vals, ref_vals)
          cv_pct <- if (length(all_vals) > 1 && mean(all_vals) > 0) sd(all_vals) / mean(all_vals) * 100 else NA
          
          data.frame(
            Parameter = param,
            N_Test = length(test_vals),
            N_Reference = length(ref_vals),
            Test_Mean = round(test_mean, 6),
            Test_SD = round(test_sd, 6),
            Test_GeoMean = round(test_geo, 6),
            Reference_Mean = round(ref_mean, 6),
            Reference_SD = round(ref_sd, 6),
            Reference_GeoMean = round(ref_geo, 6),
            Ratio_Percent = round(ratio, 4),
            CV_Percent = round(cv_pct, 2),
            stringsAsFactors = FALSE
          )
        })
        summary_df <- do.call(rbind, rows)
      }
      
      meta <- build_metadata("NCA Summary Statistics")
      write_export_csv(summary_df, file, meta)
      showNotification("NCA summary statistics exported.", type = "message")
    }
  )
  
  # ── 3. ANOVA Results (SAS/Phoenix-style stacked tables) ──
  output$download_anova_results <- downloadHandler(
    filename = function() paste0("anova_results_", Sys.Date(), ".csv"),
    content = function(file) {
      req(values$be_results)
      be_res <- values$be_results
      
      all_rows <- list()
      
      # ── Case A: Parallel design (no ANOVA, t-test results) ──
      if (identical(be_res$design, "parallel") || !is.null(be_res$statistical_results)) {
        for (param in names(be_res$statistical_results)) {
          st <- be_res$statistical_results[[param]]
          ci <- be_res$confidence_intervals[[param]]
          all_rows[[length(all_rows) + 1]] <- data.frame(
            Parameter = param,
            Table_Type = "Parallel_T_Test",
            Source = "Treatment",
            DF = st$degrees_freedom %||% ci$df %||% NA,
            Sum_Sq = NA_real_,
            Mean_Sq = NA_real_,
            F_Value = NA_real_,
            t_Value = ci$t_statistic %||% NA,
            Pr = ci$p_value %||% st$p_value %||% NA,
            Method = st$method %||% "t-test",
            N_Test = st$n_test %||% NA,
            N_Reference = st$n_ref %||% NA,
            Residual_MSE = NA_real_,
            Residual_DF = NA_real_,
            Treatment_Coef = ci$log_difference %||% NA,
            Treatment_SE = ci$standard_error %||% NA,
            Treatment_Pval = ci$p_value %||% st$p_value %||% NA,
            CV_Percent = NA_real_,
            R_Squared = NA_real_,
            stringsAsFactors = FALSE
          )
        }
      }
      
      # ── Case B: Has ANOVA results (crossover, RSABE, ABEL) ──
      if (!is.null(be_res$anova_results) && !is.null(be_res$anova_results$anova_results)) {
        anova_data <- be_res$anova_results$anova_results
        
        for (param in names(anova_data)) {
          pr <- anova_data[[param]]
          if ("error" %in% names(pr)) next
          
          # ── ABEL (replicateBE) ──
          if (!is.null(pr$replicatebe_output)) {
            rbe <- pr$replicatebe_output
            all_rows[[length(all_rows) + 1]] <- data.frame(
              Parameter = param,
              Table_Type = "ABEL_Summary",
              Source = "replicateBE",
              DF = rbe$DF,
              Sum_Sq = NA_real_,
              Mean_Sq = NA_real_,
              F_Value = NA_real_,
              t_Value = NA_real_,
              Pr = NA_real_,
              Method = paste0("Method ", rbe$Method),
              N_Test = rbe$nTT,
              N_Reference = rbe$nRR,
              Residual_MSE = NA_real_,
              Residual_DF = rbe$DF,
              Treatment_Coef = NA_real_,
              Treatment_SE = NA_real_,
              Treatment_Pval = NA_real_,
              CV_Percent = NA_real_,
              R_Squared = NA_real_,
              stringsAsFactors = FALSE
            )
            # Add variability rows
            all_rows[[length(all_rows) + 1]] <- data.frame(
              Parameter = param, Table_Type = "ABEL_Variability",
              Source = "CVwR", DF = NA, Sum_Sq = NA, Mean_Sq = NA,
              F_Value = NA, t_Value = NA, Pr = rbe$`CVwR(%)`,
              Method = NA, N_Test = NA, N_Reference = NA,
              Residual_MSE = NA, Residual_DF = NA,
              Treatment_Coef = NA, Treatment_SE = NA, Treatment_Pval = NA,
              CV_Percent = rbe$`CVwR(%)`, R_Squared = NA,
              stringsAsFactors = FALSE
            )
            all_rows[[length(all_rows) + 1]] <- data.frame(
              Parameter = param, Table_Type = "ABEL_Variability",
              Source = "CVwT", DF = NA, Sum_Sq = NA, Mean_Sq = NA,
              F_Value = NA, t_Value = NA, Pr = rbe$`CVwT(%)`,
              Method = NA, N_Test = NA, N_Reference = NA,
              Residual_MSE = NA, Residual_DF = NA,
              Treatment_Coef = NA, Treatment_SE = NA, Treatment_Pval = NA,
              CV_Percent = rbe$`CVwT(%)`, R_Squared = NA,
              stringsAsFactors = FALSE
            )
            all_rows[[length(all_rows) + 1]] <- data.frame(
              Parameter = param, Table_Type = "ABEL_Variability",
              Source = "swR", DF = NA, Sum_Sq = rbe$swR, Mean_Sq = NA,
              F_Value = NA, t_Value = NA, Pr = NA,
              Method = NA, N_Test = NA, N_Reference = NA,
              Residual_MSE = NA, Residual_DF = NA,
              Treatment_Coef = NA, Treatment_SE = NA, Treatment_Pval = NA,
              CV_Percent = NA, R_Squared = NA,
              stringsAsFactors = FALSE
            )
            all_rows[[length(all_rows) + 1]] <- data.frame(
              Parameter = param, Table_Type = "ABEL_Variability",
              Source = "swT", DF = NA, Sum_Sq = rbe$swT, Mean_Sq = NA,
              F_Value = NA, t_Value = NA, Pr = NA,
              Method = NA, N_Test = NA, N_Reference = NA,
              Residual_MSE = NA, Residual_DF = NA,
              Treatment_Coef = NA, Treatment_SE = NA, Treatment_Pval = NA,
              CV_Percent = NA, R_Squared = NA,
              stringsAsFactors = FALSE
            )
            next
          }
          
          # ── RSABE ──
          if (!is.null(pr$s2_wR)) {
            # Model summary row
            all_rows[[length(all_rows) + 1]] <- data.frame(
              Parameter = param,
              Table_Type = "RSABE_Model_Summary",
              Source = "Model",
              DF = pr$residual_df,
              Sum_Sq = NA_real_,
              Mean_Sq = pr$residual_mse,
              F_Value = NA_real_,
              t_Value = NA_real_,
              Pr = NA_real_,
              Method = if (pr$anova_method == "fixed") "Fixed Effects" else "Mixed Effects (nlme)",
              N_Test = NA_real_,
              N_Reference = NA_real_,
              Residual_MSE = pr$residual_mse,
              Residual_DF = pr$residual_df,
              Treatment_Coef = pr$treatment_coef,
              Treatment_SE = pr$treatment_se,
              Treatment_Pval = NA_real_,
              CV_Percent = pr$cv_wr_percent,
              R_Squared = NA_real_,
              stringsAsFactors = FALSE
            )
            
            # RSABE ANOVA table rows (from anova(model))
            if (!is.null(pr$anova)) {
              anova_df <- tryCatch(as.data.frame(pr$anova), error = function(e) NULL)
              if (!is.null(anova_df) && nrow(anova_df) > 0) {
                for (i in 1:nrow(anova_df)) {
                  row_source <- rownames(anova_df)[i]
                  all_rows[[length(all_rows) + 1]] <- data.frame(
                    Parameter = param,
                    Table_Type = "RSABE_ANOVA",
                    Source = row_source,
                    DF = if ("numDF" %in% names(anova_df)) anova_df[i, "numDF"] else if ("Df" %in% names(anova_df)) anova_df[i, "Df"] else NA,
                    Sum_Sq = if ("Sum Sq" %in% names(anova_df)) anova_df[i, "Sum Sq"] else NA,
                    Mean_Sq = if ("Mean Sq" %in% names(anova_df)) anova_df[i, "Mean Sq"] else NA,
                    F_Value = if ("F-value" %in% names(anova_df)) anova_df[i, "F-value"] else if ("F value" %in% names(anova_df)) anova_df[i, "F value"] else NA,
                    t_Value = NA_real_,
                    Pr = if ("p-value" %in% names(anova_df)) anova_df[i, "p-value"] else if ("Pr(>F)" %in% names(anova_df)) anova_df[i, "Pr(>F)"] else NA,
                    Method = NA_character_,
                    N_Test = NA_real_, N_Reference = NA_real_,
                    Residual_MSE = NA_real_, Residual_DF = if ("denDF" %in% names(anova_df)) anova_df[i, "denDF"] else if ("DenDF" %in% names(anova_df)) anova_df[i, "DenDF"] else NA,
                    Treatment_Coef = NA_real_, Treatment_SE = NA_real_, Treatment_Pval = NA_real_,
                    CV_Percent = NA_real_, R_Squared = NA_real_,
                    stringsAsFactors = FALSE
                  )
                }
              }
            }
            
            # ISC variance rows
            all_rows[[length(all_rows) + 1]] <- data.frame(
              Parameter = param, Table_Type = "RSABE_Variance",
              Source = "s2_wR", DF = pr$df_wR, Sum_Sq = pr$s2_wR, Mean_Sq = NA,
              F_Value = NA, t_Value = NA, Pr = NA, Method = NA,
              N_Test = NA, N_Reference = NA, Residual_MSE = NA, Residual_DF = NA,
              Treatment_Coef = NA, Treatment_SE = NA, Treatment_Pval = NA,
              CV_Percent = pr$cv_wr_percent, R_Squared = NA,
              stringsAsFactors = FALSE
            )
            if (!is.na(pr$s2_wT %||% NA)) {
              all_rows[[length(all_rows) + 1]] <- data.frame(
                Parameter = param, Table_Type = "RSABE_Variance",
                Source = "s2_wT", DF = pr$df_wT, Sum_Sq = pr$s2_wT, Mean_Sq = NA,
                F_Value = NA, t_Value = NA, Pr = NA, Method = NA,
                N_Test = NA, N_Reference = NA, Residual_MSE = NA, Residual_DF = NA,
                Treatment_Coef = NA, Treatment_SE = NA, Treatment_Pval = NA,
                CV_Percent = pr$cv_wt_percent %||% NA, R_Squared = NA,
                stringsAsFactors = FALSE
              )
            }
            next
          }
          
          # ── ABE Crossover (standard ANOVA) ──
          anova_method_label <- if ((pr$anova_method %||% "fixed") == "fixed") "Fixed Effects" else "Mixed Effects (nlme)"
          
          # Model summary row
          all_rows[[length(all_rows) + 1]] <- data.frame(
            Parameter = param,
            Table_Type = "Model_Summary",
            Source = "Model",
            DF = pr$residual_df,
            Sum_Sq = NA_real_,
            Mean_Sq = pr$residual_mse,
            F_Value = NA_real_,
            t_Value = NA_real_,
            Pr = NA_real_,
            Method = anova_method_label,
            N_Test = NA_real_,
            N_Reference = NA_real_,
            Residual_MSE = pr$residual_mse,
            Residual_DF = pr$residual_df,
            Treatment_Coef = pr$treatment_coef,
            Treatment_SE = pr$treatment_se,
            Treatment_Pval = pr$treatment_pval %||% NA,
            CV_Percent = pr$cv_percent %||% NA,
            R_Squared = pr$r_squared %||% NA,
            stringsAsFactors = FALSE
          )
          
          # Type I SS rows
          if (!is.null(pr$anova)) {
            type1 <- tryCatch(as.data.frame(pr$anova), error = function(e) NULL)
            if (!is.null(type1) && nrow(type1) > 0) {
              for (i in 1:nrow(type1)) {
                all_rows[[length(all_rows) + 1]] <- data.frame(
                  Parameter = param,
                  Table_Type = "Type_I_SS",
                  Source = rownames(type1)[i],
                  DF = if ("Df" %in% names(type1)) type1[i, "Df"] else NA,
                  Sum_Sq = if ("Sum Sq" %in% names(type1)) type1[i, "Sum Sq"] else NA,
                  Mean_Sq = if ("Mean Sq" %in% names(type1)) type1[i, "Mean Sq"] else NA,
                  F_Value = if ("F value" %in% names(type1)) type1[i, "F value"] else NA,
                  t_Value = NA_real_,
                  Pr = if ("Pr(>F)" %in% names(type1)) type1[i, "Pr(>F)"] else NA,
                  Method = NA_character_,
                  N_Test = NA_real_, N_Reference = NA_real_,
                  Residual_MSE = NA_real_, Residual_DF = NA_real_,
                  Treatment_Coef = NA_real_, Treatment_SE = NA_real_, Treatment_Pval = NA_real_,
                  CV_Percent = NA_real_, R_Squared = NA_real_,
                  stringsAsFactors = FALSE
                )
              }
            }
          }
          
          # Type III SS rows
          if (!is.null(pr$type3_ss)) {
            type3 <- tryCatch(as.data.frame(pr$type3_ss), error = function(e) NULL)
            if (!is.null(type3) && nrow(type3) > 0) {
              for (i in 1:nrow(type3)) {
                all_rows[[length(all_rows) + 1]] <- data.frame(
                  Parameter = param,
                  Table_Type = "Type_III_SS",
                  Source = rownames(type3)[i],
                  DF = if ("Df" %in% names(type3)) type3[i, "Df"] else NA,
                  Sum_Sq = if ("Sum Sq" %in% names(type3)) type3[i, "Sum Sq"] else NA,
                  Mean_Sq = if ("Mean Sq" %in% names(type3)) type3[i, "Mean Sq"] else NA,
                  F_Value = if ("F value" %in% names(type3)) type3[i, "F value"] else NA,
                  t_Value = NA_real_,
                  Pr = if ("Pr(>F)" %in% names(type3)) type3[i, "Pr(>F)"] else NA,
                  Method = NA_character_,
                  N_Test = NA_real_, N_Reference = NA_real_,
                  Residual_MSE = NA_real_, Residual_DF = NA_real_,
                  Treatment_Coef = NA_real_, Treatment_SE = NA_real_, Treatment_Pval = NA_real_,
                  CV_Percent = NA_real_, R_Squared = NA_real_,
                  stringsAsFactors = FALSE
                )
              }
            }
          }
          
          # Comprehensive ANOVA (Model/Error/Corrected Total)
          if (!is.null(pr$anova_comprehensive)) {
            comp <- tryCatch(as.data.frame(pr$anova_comprehensive), error = function(e) NULL)
            if (!is.null(comp) && nrow(comp) > 0) {
              for (i in 1:nrow(comp)) {
                src <- if ("Source" %in% names(comp)) comp$Source[i] else rownames(comp)[i]
                all_rows[[length(all_rows) + 1]] <- data.frame(
                  Parameter = param,
                  Table_Type = "Comprehensive",
                  Source = src,
                  DF = if ("Df" %in% names(comp)) comp[i, "Df"] else NA,
                  Sum_Sq = if ("Sum Sq" %in% names(comp)) comp[i, "Sum Sq"] else NA,
                  Mean_Sq = if ("Mean Sq" %in% names(comp)) comp[i, "Mean Sq"] else NA,
                  F_Value = if ("F value" %in% names(comp)) comp[i, "F value"] else NA,
                  t_Value = NA_real_,
                  Pr = if ("Pr(>F)" %in% names(comp)) comp[i, "Pr(>F)"] else NA,
                  Method = NA_character_,
                  N_Test = NA_real_, N_Reference = NA_real_,
                  Residual_MSE = NA_real_, Residual_DF = NA_real_,
                  Treatment_Coef = NA_real_, Treatment_SE = NA_real_, Treatment_Pval = NA_real_,
                  CV_Percent = NA_real_, R_Squared = NA_real_,
                  stringsAsFactors = FALSE
                )
              }
            }
          }
        }
      }
      
      if (length(all_rows) == 0) {
        # Fallback: no ANOVA data available
        all_rows[[1]] <- data.frame(
          Parameter = "No ANOVA results", Table_Type = NA, Source = NA,
          DF = NA, Sum_Sq = NA, Mean_Sq = NA, F_Value = NA, t_Value = NA, Pr = NA,
          Method = NA, N_Test = NA, N_Reference = NA,
          Residual_MSE = NA, Residual_DF = NA,
          Treatment_Coef = NA, Treatment_SE = NA, Treatment_Pval = NA,
          CV_Percent = NA, R_Squared = NA,
          stringsAsFactors = FALSE
        )
      }
      
      result_df <- do.call(rbind, all_rows)
      meta <- build_metadata("ANOVA Results (SAS-Style)")
      be_type <- be_res$analysis_type %||% "ABE"
      meta <- c(meta, paste0("Analysis Type: ", be_type))
      write_export_csv(result_df, file, meta)
      showNotification("ANOVA results exported.", type = "message")
    }
  )
  
  # ── 4. BE Assessment Results ──
  output$download_be_results <- downloadHandler(
    filename = function() paste0("be_results_", Sys.Date(), ".csv"),
    content = function(file) {
      req(values$be_results)
      be_res <- values$be_results
      req(be_res$confidence_intervals)
      
      ci_results <- be_res$confidence_intervals
      be_conclusions <- be_res$be_conclusions %||% list()
      analysis_type <- be_res$analysis_type %||% "ABE"
      
      rows <- lapply(names(ci_results), function(param) {
        ci <- ci_results[[param]]
        if (is.null(ci) || is.na(ci$point_estimate %||% NA)) return(NULL)
        
        is_be <- be_conclusions[[param]]
        
        # Limits
        lower_limit <- 80
        upper_limit <- 125
        limit_type <- "fixed"
        if (!is.null(ci$limits_used)) {
          lower_limit <- ci$limits_used$lower %||% 80
          upper_limit <- ci$limits_used$upper %||% 125
          limit_type <- ci$limits_used$type %||% "fixed"
        }
        
        base_row <- data.frame(
          Parameter = param,
          Analysis_Type = analysis_type,
          Point_Estimate_Pct = round(ci$point_estimate, 4),
          CI_Lower_Pct = round(ci$ci_lower, 4),
          CI_Upper_Pct = round(ci$ci_upper, 4),
          Confidence_Level = ci$confidence_level %||% (100 * (1 - 2 * (values$analysis_config$alpha_level %||% 0.05))),
          Geometric_Mean_Ratio = round(ci$geometric_mean_ratio %||% (ci$point_estimate / 100), 6),
          BE_Lower_Limit = lower_limit,
          BE_Upper_Limit = upper_limit,
          Limit_Type = limit_type,
          Degrees_Freedom = ci$degrees_freedom %||% NA,
          N_Subjects = ci$n_subjects %||% be_res$n_subjects %||% NA,
          Within_Limits = ci$within_limits %||% NA,
          BE_Conclusion = if (is.na(is_be %||% NA)) "Unknown" else if (is_be) "Bioequivalent" else "Not Bioequivalent",
          Log_Difference = ci$log_difference %||% NA,
          Log_CI_Lower = ci$log_ci_lower %||% NA,
          Log_CI_Upper = ci$log_ci_upper %||% NA,
          Standard_Error = ci$standard_error %||% NA,
          MSE = ci$mse %||% NA,
          t_Critical = ci$t_critical %||% NA,
          stringsAsFactors = FALSE
        )
        
        # RSABE-specific columns
        if (analysis_type == "RSABE") {
          rsabe_det <- be_res$rsabe_details[[param]]
          rsabe_test <- if (!is.null(rsabe_det)) rsabe_det$rsabe_test else NULL
          base_row$CV_wR_Pct <- ci$cv_wr %||% NA
          base_row$s2_wR <- ci$s2_wR %||% NA
          base_row$Is_HV <- if (!is.null(rsabe_det)) rsabe_det$is_hv else NA
          base_row$RSABE_Method <- be_res$rsabe_method %||% NA
          base_row$Scaling_Pass <- if (!is.null(rsabe_test)) rsabe_test$rsabe_pass else NA
          base_row$PE_Constraint_Pass <- if (!is.null(rsabe_det)) rsabe_det$pe_constraint_pass else NA
          if (!is.null(rsabe_test)) {
            base_row$UCB <- rsabe_test$ucb %||% NA
            base_row$Scaled_Lower <- rsabe_test$scaled_lower %||% rsabe_test$scaled_lower_pct %||% NA
            base_row$Scaled_Upper <- rsabe_test$scaled_upper %||% rsabe_test$scaled_upper_pct %||% NA
          }
        }
        
        # ABEL-specific columns
        if (analysis_type == "ABEL") {
          base_row$CV_wR_Pct <- ci$cv_wr %||% NA
          base_row$CV_wT_Pct <- ci$cv_wt %||% NA
          base_row$Scaled_Lower <- ci$scaled_lower_limit %||% NA
          base_row$Scaled_Upper <- ci$scaled_upper_limit %||% NA
          base_row$Regulator <- ci$regulator %||% be_res$regulator %||% NA
          base_row$sw_Reference <- ci$sw_reference %||% NA
          base_row$sw_Test <- ci$sw_test %||% NA
          base_row$sw_Ratio <- ci$sw_ratio %||% NA
        }
        
        base_row
      })
      
      rows <- rows[!sapply(rows, is.null)]
      
      if (length(rows) == 0) {
        result_df <- data.frame(Note = "No BE results available", stringsAsFactors = FALSE)
      } else {
        # rbind with fill for differing columns across params
        all_cols <- unique(unlist(lapply(rows, names)))
        rows_filled <- lapply(rows, function(r) {
          missing_cols <- setdiff(all_cols, names(r))
          for (mc in missing_cols) r[[mc]] <- NA
          r[all_cols]
        })
        result_df <- do.call(rbind, rows_filled)
      }
      
      meta <- build_metadata("BE Assessment Results")
      meta <- c(meta, paste0("Analysis Type: ", analysis_type),
                paste0("BE Method: ", be_res$be_method %||% be_res$analysis_method %||% analysis_type))
      write_export_csv(result_df, file, meta)
      showNotification("BE assessment results exported.", type = "message")
    }
  )
  
  # ── Outlier Results: the two outlier tables of the BE Evaluation tab ──
  output$download_outlier_results <- downloadHandler(
    filename = function() paste0("outlier_results_", Sys.Date(), ".csv"),
    content = function(file) {
      oa <- values$be_results$outlier_analysis
      meta <- build_metadata("Outlier Results")
      if (is.null(oa)) {
        write_export_csv(data.frame(Note = "Outlier detection was not run for this analysis."),
                         file, meta)
        return()
      }
      meta <- c(meta, paste0("Outlier Fence (x IQR): ", oa$fence))
      plain <- function(df) {
        df[] <- lapply(df, function(x) gsub("\u2014|\u2013", "-", x))
        df
      }
      write_export_csv(plain(outlier_summary_table(oa)), file, meta)
      cat("\nResults without Outlying Subjects\n", file = file, append = TRUE)
      suppressWarnings(write.table(plain(outlier_excluded_table(oa)), file, sep = ",",
                                   row.names = FALSE, append = TRUE, quote = TRUE))
      showNotification("Outlier results exported.", type = "message")
    }
  )

  # ── 5. Raw Uploaded Data ──
  output$download_raw_data <- downloadHandler(
    filename = function() paste0("raw_uploaded_data_", Sys.Date(), ".csv"),
    content = function(file) {
      req(values$uploaded_data)
      meta <- c(
        "BioEQ Export: Raw Uploaded Data",
        paste0("Generated: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
        paste0("Rows: ", nrow(values$uploaded_data)),
        paste0("Columns: ", paste(names(values$uploaded_data), collapse = ", "))
      )
      write_export_csv(values$uploaded_data, file, meta)
      showNotification("Raw data exported.", type = "message")
    }
  )

  # ── 6. Missing Data Handling Log ──
  output$download_missing_data_log <- downloadHandler(
    filename = function() paste0("missing_data_log_", Sys.Date(), ".csv"),
    content = function(file) {
      log_df <- values$missing_data_log
      if (is.null(log_df) || nrow(log_df) == 0) {
        log_df <- data.frame(Note = "No missing/BLQ data points were imputed or removed in this analysis.",
                             stringsAsFactors = FALSE)
      }
      meta <- build_metadata("Missing Data Handling Log")
      meta <- c(meta,
                paste0("Middle-Point Method: ", values$analysis_config$missing_data_middle %||% "Unknown"),
                paste0("Terminal-Point Method: ", values$analysis_config$missing_data_terminal %||% "Unknown"))
      write_export_csv(log_df, file, meta)
      showNotification("Missing data log exported.", type = "message")
    }
  )

  # ── 7. Carryover Detection Summary ──
  output$download_carryover_summary <- downloadHandler(
    filename = function() paste0("carryover_summary_", Sys.Date(), ".csv"),
    content = function(file) {
      co <- values$carryover_results
      details_df <- co$carryover_details %||% co$carryover_data
      if (is.null(details_df) || nrow(details_df) == 0) {
        details_df <- data.frame(Note = "Carryover detection was not performed, or no periods were eligible for assessment (e.g. parallel design / no Period > 1 data).",
                                 stringsAsFactors = FALSE)
      }
      meta <- build_metadata("Carryover Detection Summary")
      meta <- c(meta,
                paste0("Threshold (% of Cmax): ", values$analysis_config$carryover_threshold %||% "Unknown"),
                paste0("Subjects Excluded: ", co$n_excluded_subjects %||% 0))
      write_export_csv(details_df, file, meta)
      showNotification("Carryover summary exported.", type = "message")
    }
  )

  # ── 9. Concentration-Time Profile Plots (PDF) ──
  # Mean profile page(s) (pooled T/R, plus T1/T2/R1/R2 for replicate designs),
  # followed by one full page per individual subject - each plot gets its own
  # page, nothing is combined onto a shared grid. Linear scale first, then the
  # same set again on a natural log scale.
  output$download_concentration_profiles_pdf <- downloadHandler(
    filename = function() paste0("concentration_time_profiles_", Sys.Date(), ".pdf"),
    content = function(file) {
      req(values$uploaded_data)
      raw <- values$uploaded_data
      has_conc_time <- any(c("time", "Time", "TIME") %in% names(raw)) &&
        any(c("concentration", "Concentration", "CONCENTRATION", "conc", "Conc") %in% names(raw))

      grDevices::pdf(file, width = 11, height = 8.5)
      on.exit(grDevices::dev.off(), add = TRUE)

      if (!has_conc_time) {
        plot.new()
        text(0.5, 0.5, paste(
          "Concentration-time profile plots are not available:",
          "this analysis was run from pre-calculated PK parameters",
          "(no raw concentration-time data to plot).", sep = "\n"))
      } else {
        plot_data <- .prepare_plot_data_for_export(raw)
        for (log_scale in c(FALSE, TRUE)) {
          for (p in plot_mean_profiles_export(plot_data, log_scale = log_scale)) print(p)
          for (p in plot_individual_profiles_paginated(plot_data, log_scale = log_scale)) print(p)
        }
      }
      showNotification("Concentration-time profile plots exported.", type = "message")
    }
  )

  # ── 10. Lambda Z Regression Plots (PDF) ──
  # Reuses create_lambda_z_regression_plots() verbatim - the exact function
  # and data sources (raw uploaded_data + nca_results$subject_data) already
  # driving the live "Lambda Z Regression" tab - paginated the same way.
  output$download_lambda_z_plots_pdf <- downloadHandler(
    filename = function() paste0("lambda_z_regression_plots_", Sys.Date(), ".pdf"),
    content = function(file) {
      req(values$nca_results, values$uploaded_data)
      nca_res <- values$nca_results
      subject_data <- if (is.data.frame(nca_res)) nca_res else nca_res$subject_data
      req(subject_data)

      grDevices::pdf(file, width = 11, height = 8.5)
      on.exit(grDevices::dev.off(), add = TRUE)

      if (is.null(subject_data) || !("lambda_z_terminal_times" %in% names(subject_data))) {
        plot.new()
        text(0.5, 0.5, "No lambda_z terminal-phase data available for this analysis.")
      } else {
        subject_data <- subject_data[order(suppressWarnings(as.numeric(as.character(subject_data$Subject)))), ]
        subjects <- unique(as.character(subject_data$Subject))
        per_page <- 8
        n_pages <- max(1, ceiling(length(subjects) / per_page))
        for (page in seq_len(n_pages)) {
          start <- (page - 1) * per_page + 1
          end <- min(page * per_page, length(subjects))
          page_subjects <- subjects[start:end]
          page_subject_data <- subject_data[subject_data$Subject %in% page_subjects, ]
          p <- create_lambda_z_regression_plots(
            conc_data = values$uploaded_data,
            nca_subject_data = page_subject_data,
            subjects = page_subjects,
            ncol = 4
          )
          print(p)
        }
      }
      showNotification("Lambda Z regression plots exported.", type = "message")
    }
  )

  # ── 8. SAS-style Bioequivalence Analysis Report (HTML) ──
  output$download_sas_style_report <- downloadHandler(
    filename = function() paste0("BioEQ_BE_Report_", Sys.Date(), ".html"),
    content = function(file) {
      req(values$be_results)
      tryCatch({
        generate_sas_style_html_report(
          be_results      = values$be_results,
          nca_results     = values$nca_results,
          analysis_config = values$analysis_config,
          output_file     = file,
          data_type       = values$data_type
        )
        showNotification("BE analysis report generated.", type = "message")
      }, error = function(e) {
        showNotification(paste("Report generation failed:", e$message),
                         type = "error", duration = 8)
        # Still write a minimal file so the download doesn't hang.
        writeLines(paste0(
          "<!DOCTYPE html><html><body><h2>Report generation failed</h2><pre>",
          gsub("<", "&lt;", e$message, fixed = TRUE), "</pre></body></html>"),
          file)
      })
    }
  )

  # Validation module server (black-box validation: always computes fresh)
  validation_server(input, output, session)
}

# Run the application
shinyApp(ui = ui, server = server)
