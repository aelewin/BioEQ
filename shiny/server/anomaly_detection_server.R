# Anomaly Detection Server Module
# Backs the anomaly_detection_ui module. Available once the BE analysis has
# been run: pairwise screens use the uploaded (mapped) concentration-time data;
# trend and subgroup BE use the PK data and settings of that BE run.

anomaly_detection_server <- function(id, uploaded_data, be_inputs) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # =========================================================================
    # Gate: module opens only after a BE analysis has been run
    # =========================================================================

    output$ad_ready <- reactive(!is.null(be_inputs()))
    outputOptions(output, "ad_ready", suspendWhenHidden = FALSE)

    # =========================================================================
    # Reactive data plumbing
    # =========================================================================

    # Concentration-time data as uploaded and mapped (T/R coded)
    source_data <- reactive({
      req(be_inputs())
      d <- uploaded_data()
      validate(need(!is.null(d) && nrow(d) > 0, "No dataset available."))
      validate(need(all(c("Subject", "Time", "Concentration") %in% names(d)),
                    "Pairwise comparison requires concentration-time data."))
      as.data.frame(d)
    })

    # Filtered data: optionally drop zero/negative concentration points
    filtered_data <- reactive({
      d <- source_data()
      if (isTRUE(input$exclude_blq)) {
        d$Concentration[d$Concentration <= 0] <- NA_real_
      }
      d
    })

    # Profile matrix object (cached)
    profile_obj <- reactive({
      d <- filtered_data()
      validate(need(nrow(d) > 0, "No data after filtering."))
      prepare_profile_matrix(d)
    })

    # =========================================================================
    # Tab 1: Data Selection -- status panels
    # =========================================================================

    output$data_status <- renderUI({
      d <- tryCatch(source_data(), error = function(e) conditionMessage(e))
      if (is.character(d)) {
        return(div(class = "alert alert-warning",
                   icon("circle-exclamation"), " ", d))
      }
      div(class = "alert alert-success",
          icon("circle-check"), strong(" Dataset ready."),
          br(), sprintf("Rows: %d  |  Subjects: %d  |  Columns: %s",
                        nrow(d),
                        length(unique(d$Subject)),
                        paste(names(d), collapse = ", ")))
    })

    output$profile_summary <- renderUI({
      obj <- tryCatch(profile_obj(), error = function(e) NULL)
      if (is.null(obj)) return(NULL)
      div(class = "alert alert-info",
          icon("chart-line"),
          sprintf(" %d profile(s) across %d timepoint(s).",
                  nrow(obj$matrix), length(obj$times)))
    })

    output$profile_preview <- DT::renderDataTable({
      obj <- profile_obj()
      df <- as.data.frame(obj$matrix)
      df <- cbind(ID = rownames(df), df)
      # Render values exactly as stored in the uploaded data — do not pad decimals.
      DT::datatable(df, options = list(pageLength = 10, scrollX = TRUE),
                    rownames = FALSE)
    })

    # =========================================================================
    # Tab 2: Pairwise Comparison (one comparison type at a time)
    # =========================================================================

    pair_screen <- reactiveVal(NULL)

    observeEvent(input$pair_help, {
      showModal(modalDialog(
        title = "Comparison types",
        p("Every profile is compared with every other profile, sample by sample at the same nominal times, ",
          "using the concentrations as reported."),
        tags$ul(
          tags$li(strong("Duplicate: "), "profiles with nearly the same concentrations at every time. ",
                  "Each matched sample pair gives a % difference; these are combined into a profile duplicate CV, ",
                  "and Similarity = 1 \u2212 CV (1 = identical). Ranked highest first."),
          tags$li(strong("Dilution: "), "Profile 2 is Profile 1 with every concentration lowered by the same ",
                  "proportion. Ranked by Ratio Variation (how consistent the P2 / P1 ratio is across samples), lowest first."),
          tags$li(strong("Over-spike: "), "Profile 2 is Profile 1 with every concentration raised by the same ",
                  "proportion. Ranked by Ratio Variation, lowest first."),
          tags$li(strong("Reordered samples: "), "the two profiles contain the same results assigned to different ",
                  "times. Results are matched lowest to lowest regardless of time; ranked by Matched Mean % Difference, lowest first.")
        ),
        easyClose = TRUE, size = "m", footer = modalButton("Close")
      ))
    })

    observeEvent(profile_obj(), {
      obj <- profile_obj()
      if (nrow(obj$matrix) < 2) { pair_screen(NULL); return() }
      subjects <- if ("Subject" %in% names(obj$meta)) obj$meta$Subject else obj$ids
      withProgress(message = "Scoring profile pairs...", value = 0.3, {
        pair_screen(tryCatch(run_pair_screen(obj$matrix, subjects),
                             error = function(e) {
                               showNotification(paste("Comparison failed:", e$message), type = "error")
                               NULL
                             }))
      })
    })

    # Dilution / over-spike factor limits are user settings (default 0.90 / 1.10);
    # a reordering moves at least 2 samples.
    pair_opts <- reactive({
      num_or <- function(x, d) if (is.null(x) || is.na(x)) d else x
      list(max_factor = num_or(input$max_factor, 0.90),
           min_factor = num_or(input$min_factor, 1.10),
           min_moved = 2, max_move = NA)
    })

    is_duplicate <- reactive(identical(input$pair_analysis %||% "duplicate", "duplicate"))

    # Ranked pairs for the selected comparison (all pair types)
    pair_ranked <- reactive({
      P <- pair_screen()
      req(P)
      rank_pair_comparison(P, input$pair_analysis %||% "duplicate", pair_opts())
    })

    # Displayed rows: pair type (Duplicate only; others between subjects), top N
    pair_view <- reactive({
      R <- pair_ranked()
      types <- switch(if (is_duplicate()) input$pair_type %||% "between" else "between",
                      between = "Between subjects", same = "Same subject",
                      both = c("Between subjects", "Same subject"))
      R <- R[R$pair_type %in% types, , drop = FALSE]
      head(R, input$top_n_pairs %||% 10)
    })

    output$pair_table <- DT::renderDataTable({
      validate(need(!is.null(pair_screen()), "Load a dataset with at least 2 profiles."))
      P <- pair_view()
      type <- input$pair_analysis %||% "duplicate"
      df <- data.frame(Rank = P$Rank, `Profile 1` = P$id1, `Profile 2` = P$id2,
                       check.names = FALSE, stringsAsFactors = FALSE)
      if (type == "duplicate") {
        df$Similarity               <- round(P$similarity, 3)
        df$`Mean % Difference`      <- round(P$pdiff_mean, 1)
        df$`Max % Difference`       <- round(P$pdiff_max, 1)
      } else if (type %in% c("dilution", "overspike")) {
        # Per-sample % change of Profile 2 vs Profile 1: 100 x (P2_t / P1_t - 1)
        df$`Factor (P2 / P1)`          <- round(P$factor, 3)
        df$`Change (%)`                <- round(100 * (P$factor - 1), 1)
        df$`Ratio Variation (%)`       <- round(P$ratio_cv, 1)
        df$`Minimum Percent Change`    <- round(100 * (P$ratio_min - 1), 1)
        df$`Maximum Percent Change`    <- round(100 * (P$ratio_max - 1), 1)
      } else if (type == "reordered") {
        df$`Matched Mean % Difference`  <- round(P$reorder_pdiff, 1)
        df$`In-order Mean % Difference` <- round(P$pdiff_mean, 1)
        df$`Samples Moved`           <- P$n_moved
        df$`Max Positions Moved`     <- P$max_move
        df$`Sample # Moves (P1→P2)` <- P$reorder_map
      }
      DT::datatable(df, selection = "single", rownames = FALSE,
                          class = "compact stripe hover",
                          options = list(paging = FALSE, scrollX = TRUE,
                                         scrollY = "260px", scrollCollapse = TRUE,
                                         dom = "rt", ordering = FALSE,
                                         language = list(zeroRecords = "No pairs to show")))
    })

    output$pair_overlay <- plotly::renderPlotly({
      validate(need(!is.null(pair_screen()), "Load a dataset with at least 2 profiles."))
      P <- pair_view()
      sel <- input$pair_table_rows_selected
      validate(need(length(sel) == 1 && sel <= nrow(P), "Select a row in the table to overlay."))
      pair <- P[sel, ]
      type <- input$pair_analysis %||% "duplicate"
      obj  <- profile_obj()
      a <- obj$matrix[pair$id1, ]
      b <- obj$matrix[pair$id2, ]
      by_sample <- identical(input$overlay_axis, "sample")
      x <- if (by_sample) seq_along(obj$times) else obj$times
      hover <- sprintf("Sample %d<br>Time %s", seq_along(obj$times), format(obj$times))

      p <- plotly::plot_ly() |>
        plotly::add_trace(x = x, y = a, name = pair$id1, text = hover,
                          hovertemplate = "%{text}<br>Conc %{y}",
                          type = "scatter", mode = "lines+markers") |>
        plotly::add_trace(x = x, y = b, name = pair$id2, text = hover,
                          hovertemplate = "%{text}<br>Conc %{y}",
                          type = "scatter", mode = "lines+markers")

      dash <- list(dash = "dash", color = "grey")
      if (type %in% c("dilution", "overspike")) {
        p <- plotly::add_trace(p, x = x, y = pair$factor * a, type = "scatter", mode = "lines",
                               name = sprintf("%.3f × %s", pair$factor, pair$id1), line = dash)
        sub <- sprintf("Factor %.3f (%+.1f%%); per-sample change %+.1f%% to %+.1f%%",
                       pair$factor, 100 * (pair$factor - 1),
                       100 * (pair$ratio_min - 1), 100 * (pair$ratio_max - 1))
      } else if (type == "reordered") {
        ok <- which(!is.na(a) & !is.na(b) & a > 0 & b > 0)
        oa <- ok[order(a[ok])]; ob <- ok[order(b[ok])]
        fit <- rep(NA_real_, length(a)); fit[ob] <- a[oa]
        src <- rep(NA_integer_, length(a)); src[ob] <- oa
        p <- plotly::add_trace(p, x = x, y = fit, name = sprintf("%s samples, matched order", pair$id1),
                               text = sprintf("%s sample %d", pair$id1, src),
                               hovertemplate = "%{text}<br>Conc %{y}",
                               type = "scatter", mode = "lines+markers", line = dash,
                               marker = list(symbol = "circle-open", color = "grey"))
        sub <- sprintf("Matched mean %% difference %.1f; in order %.1f; %d samples moved",
                       pair$reorder_pdiff, pair$pdiff_mean, pair$n_moved)
      } else {
        sub <- sprintf("Similarity %.3f; mean %% difference %.1f; max %% difference %.1f", pair$similarity, pair$pdiff_mean, pair$pdiff_max)
      }
      ttl <- sprintf("%s: %s vs %s<br><sup>%s</sup>", PAIR_COMPARISONS[[type]], pair$id1, pair$id2, sub)
      p <- plotly::config(p, displaylogo = FALSE,
                          modeBarButtonsToRemove = c("lasso2d", "select2d", "autoScale2d",
                                                     "hoverClosestCartesian", "hoverCompareCartesian",
                                                     "toggleSpikelines"))
      plotly::layout(p, title = list(text = ttl, font = list(size = 13), x = 0, xanchor = "left"),
                     margin = list(t = 48, b = 40, l = 55, r = 10),
                     legend = list(orientation = "h", x = 0, y = -0.18, font = list(size = 11)),
                     xaxis = if (by_sample) list(title = "Sample #", dtick = 1) else list(title = "Time"),
                     yaxis = list(title = "Concentration"))
    })

    # =========================================================================
    # Tab: Trend Analysis (cumulative BE evolution)
    # =========================================================================

    # PK table of the BE run (after the run's exclusions / missing-data
    # handling), columns lower-cased for the cumulative BE functions.
    be_pk <- reactive({
      bi <- be_inputs()
      req(bi)
      validate(need(!identical(bi$design, "parallel"),
                    "Cumulative/subgroup BE is not available for parallel designs."))
      pk <- prepare_cumulative_data(as.data.frame(bi$data))
      validate(need(!is.null(pk) && nrow(pk) > 0, "No PK data from the BE analysis."))
      pk
    })

    # PK parameters analysed in the BE run (log-ratio parameters only)
    be_param_choices <- reactive({
      bi <- be_inputs()
      req(bi)
      sel <- bi$config$selected_pk_params %||% c("Cmax", "AUC0t", "AUC0inf")
      ch <- setdiff(intersect(sel, names(bi$data)), "Tmax")
      if (length(ch) == 0) ch <- intersect(c("Cmax", "AUC0t", "AUC0inf"), names(bi$data))
      ch
    })

    output$trend_param_ui <- renderUI({
      ch <- be_param_choices()
      selectInput(ns("trend_parameter"), "PK parameter", choices = ch, selected = ch[1])
    })
    output$sg_param_ui <- renderUI({
      ch <- be_param_choices()
      selectInput(ns("sg_parameter"), "PK parameter", choices = ch, selected = ch[1])
    })

    # Read-only summary of the Analysis Setup settings used
    setup_summary_ui <- function(param) {
      bi <- be_inputs()
      req(bi)
      cfg <- bi$config
      d <- setup_be_defaults(cfg, param)
      model_lbl <- switch(d$anova_method,
                          fixed = "Fixed effects", nlme = "Mixed (nlme)",
                          satterthwaite = "Mixed (Satterthwaite)", d$anova_method)
      grp <- if (isTRUE(cfg$include_group)) {
        if (isTRUE(cfg$include_group_treatment_in_model)) "Group + Group\u00d7Treatment" else "Group"
      } else "None"
      tags$div(style = "font-size: 12px; color: #4a5568; margin-bottom: 8px;",
               strong("Analysis Setup: "),
               sprintf("ABE \u00b7 %s \u00b7 Group term: %s \u00b7 %s%% CI",
                       model_lbl, grp, format(round(d$ci_level, 2))))
    }
    output$trend_setup_ui <- renderUI(setup_summary_ui(input$trend_parameter %||% "Cmax"))
    output$sg_setup_ui    <- renderUI(setup_summary_ui(input$sg_parameter %||% "Cmax"))

    # Limits default to the Setup values for the selected parameter (editable)
    observeEvent(list(be_inputs(), input$trend_parameter), {
      req(be_inputs())
      d <- setup_be_defaults(be_inputs()$config, input$trend_parameter %||% "Cmax")
      updateNumericInput(session, "trend_be_lower", value = d$lower)
      updateNumericInput(session, "trend_be_upper", value = d$upper)
    })
    observeEvent(list(be_inputs(), input$sg_parameter), {
      req(be_inputs())
      d <- setup_be_defaults(be_inputs()$config, input$sg_parameter %||% "Cmax")
      updateNumericInput(session, "sg_be_lower", value = d$lower)
      updateNumericInput(session, "sg_be_upper", value = d$upper)
    })

    # Computed automatically whenever the data or settings change
    trend_results <- reactive({
      pk <- be_pk()
      req(input$trend_parameter)
      param <- input$trend_parameter
      validate(need(param %in% names(pk) || paste0("ln", param) %in% names(pk),
                    sprintf("Parameter %s is not in the BE data.", param)))
      d <- setup_be_defaults(be_inputs()$config, param)
      be_lo <- input$trend_be_lower
      be_hi <- input$trend_be_upper
      validate(need(is.numeric(be_lo) && is.numeric(be_hi) && !is.na(be_lo) && !is.na(be_hi) &&
                      be_lo > 0 && be_hi > be_lo, "Enter valid BE limits."))

      subjects <- sort(unique(pk$subject))
      order_mode <- input$trend_order_mode %||% "id"
      ordered <- switch(order_mode,
        "id"     = subjects,
        "custom" = {
          raw <- strsplit(input$trend_custom_order %||% "", "[,\\s]+")[[1]]
          raw <- trimws(raw); raw <- raw[nzchar(raw)]
          if (is.numeric(subjects)) raw <- suppressWarnings(as.numeric(raw))
          keep <- raw[raw %in% subjects]
          if (length(keep) < 2) subjects else keep
        },
        subjects
      )

      withProgress(message = "Running cumulative BE analysis...", value = 0.1, {
        prog <- tryCatch(
          perform_progressive_be_analysis(
            data = pk,
            parameter = param,
            subject_order = ordered,
            anova_method = d$anova_method,
            be_limits = c(be_lo, be_hi) / 100,
            anova_args = d$anova_args
          ),
          error = function(e) {
            showNotification(paste("Cumulative analysis failed:", e$message),
                             type = "error")
            NULL
          }
        )
        list(progress = prog, parameter = param,
             be_limits = c(be_lo, be_hi), ci_level = d$ci_level,
             order = ordered)
      })
    })

    trend_results_d <- debounce(trend_results, 600)

    output$trend_caption <- renderUI({
      req(be_inputs())
      ci <- setup_be_defaults(be_inputs()$config, input$trend_parameter %||% "Cmax")$ci_level
      helpText(sprintf("Blue line: cumulative point estimate. Black lines: %s%% CI. Red dashed: BE limits.",
                       format(round(ci, 2))))
    })

    output$trend_plot <- plotly::renderPlotly({
      tr <- trend_results_d()
      validate(need(!is.null(tr$progress) && nrow(tr$progress) > 0 &&
                      any(tr$progress$analysis_successful),
                    "Cumulative analysis could not be computed for this dataset."))
      p <- create_cumulative_plot(
        cumulative_data = tr$progress,
        parameter = tr$parameter,
        be_limits = tr$be_limits / 100,
        interactive = TRUE,
        ci_level = tr$ci_level
      )
      plotly::ggplotly(p)
    })

    # =========================================================================
    # Subgroup / Exclusion ABE
    # =========================================================================

    # Dynamic UI: subject multi-select for exclusion mode
    output$sg_exclude_ui <- renderUI({
      pk <- tryCatch(be_pk(), error = function(e) conditionMessage(e))
      if (is.character(pk)) return(helpText(pk))
      subjects <- sort(unique(pk$subject))
      selectizeInput(ns("sg_exclude_subjects"),
                     "Subjects to exclude",
                     choices  = subjects,
                     selected = NULL,
                     multiple = TRUE,
                     options  = list(placeholder = "Select subjects to exclude..."))
    })

    # Dynamic UI: one text input per subgroup
    output$sg_groups_ui <- renderUI({
      n   <- max(1L, min(6L, as.integer(input$sg_n_groups %||% 2L)))
      pk  <- tryCatch(be_pk(), error = function(e) NULL)
      hint <- if (!is.null(pk)) paste(sort(unique(pk$subject)), collapse = ", ") else ""
      lapply(seq_len(n), function(i) {
        textInput(ns(paste0("sg_subjects_", i)),
                  label       = paste0("Subgroup ", i, " subjects"),
                  placeholder = paste0("e.g. 1-7, 10, 12  \u2014 available: ", hint))
      })
    })

    sg_results <- reactiveVal(NULL)

    # Parse a free-text subject list supporting ranges (e.g. "1-7, 10, 12-14")
    parse_subject_tokens <- function(text, all_subj) {
      tokens <- trimws(strsplit(text, "[,\\s]+")[[1]])
      tokens <- tokens[nzchar(tokens)]
      is_numeric_subj <- all(grepl("^-?[0-9]+$", as.character(all_subj)))
      expanded <- unlist(lapply(tokens, function(tok) {
        if (grepl("^([0-9]+)-([0-9]+)$", tok)) {
          parts <- as.integer(regmatches(tok, regexec("^([0-9]+)-([0-9]+)$", tok))[[1]][2:3])
          as.character(parts[1]:parts[2])
        } else {
          tok
        }
      }))
      if (is_numeric_subj) {
        expanded <- suppressWarnings(as.numeric(expanded))
      }
      intersect(expanded, all_subj)
    }

    observeEvent(input$run_subgroup_abe, {
      pk <- tryCatch(be_pk(), error = function(e) {
        showNotification(paste("Data error:", e$message), type = "error")
        NULL
      })
      req(pk)

      param    <- input$sg_parameter %||% "Cmax"
      sg_def   <- setup_be_defaults(be_inputs()$config, param)
      sg_lo    <- (input$sg_be_lower %||% sg_def$lower) / 100
      sg_hi    <- (input$sg_be_upper %||% sg_def$upper) / 100
      log_param <- paste0("ln", param)

      if (!log_param %in% names(pk)) {
        validate(need(param %in% names(pk),
                      sprintf("Parameter %s could not be found in data.", param)))
        pk[[log_param]] <- log(pk[[param]])
      }

      all_subj <- sort(unique(pk$subject))
      mode     <- input$subgroup_mode %||% "exclude"

      specs <- if (mode == "exclude") {
        excluded <- input$sg_exclude_subjects %||% character(0)
        kept     <- setdiff(all_subj, excluded)
        label    <- if (length(excluded) == 0) "All subjects"
                    else paste0("Excl. [", paste(excluded, collapse = ", "), "]")
        list(list(label = label, subjects = kept))
      } else {
        n <- max(1L, min(6L, as.integer(input$sg_n_groups %||% 2L)))
        lapply(seq_len(n), function(i) {
          subj <- parse_subject_tokens(
            input[[paste0("sg_subjects_", i)]] %||% "", all_subj)
          list(label = paste0("Subgroup ", i), subjects = subj)
        })
      }

      withProgress(message = "Running subgroup ABE...", value = 0.1, {
        rows <- lapply(specs, function(spec) {
          base_row <- data.frame(
            Subgroup   = spec$label,
            N          = length(spec$subjects),
            Parameter  = param,
            PE_pct     = NA_real_,
            CI_lower   = NA_real_,
            CI_upper   = NA_real_,
            BE_limits  = sprintf("[%.2f%%, %.2f%%]", sg_lo * 100, sg_hi * 100),
            Pass       = NA_character_,
            stringsAsFactors = FALSE
          )

          if (length(spec$subjects) < 4) {
            base_row$Pass <- "Need \u22654 subj."
            return(base_row)
          }

          subset_pk <- pk[pk$subject %in% spec$subjects, , drop = FALSE]
          res <- tryCatch(
            perform_subset_be_analysis(subset_pk, log_param,
                                       anova_method = sg_def$anova_method,
                                       anova_args = sg_def$anova_args),
            error = function(e) NULL
          )

          if (is.null(res)) {
            base_row$Pass <- "Failed"
            return(base_row)
          }

          pass <- isTRUE(!is.na(res$ci_lower) && !is.na(res$ci_upper) &&
                         res$ci_lower >= sg_lo * 100 &&
                         res$ci_upper <= sg_hi * 100)

          base_row$PE_pct   <- res$point_estimate
          base_row$CI_lower <- res$ci_lower
          base_row$CI_upper <- res$ci_upper
          base_row$Pass     <- if (pass) "Yes" else "No"
          base_row
        })

        sg_results(do.call(rbind, rows))
      })
    })

    output$sg_results_table <- DT::renderDataTable({
      df <- sg_results()
      validate(need(!is.null(df), "Configure subgroups and click Run ABE."))
      num_cols <- which(sapply(df, is.numeric))

      dt <- DT::datatable(df,
                          options = list(pageLength = 10, scrollX = TRUE, dom = "t"),
                          rownames = FALSE) |>
        DT::formatRound(columns = num_cols, digits = 2)

      # Colour Pass column
      if ("Pass" %in% names(df)) {
        dt <- dt |>
          DT::formatStyle("Pass",
            backgroundColor = DT::styleEqual(c("Yes", "No"), c("#c6efce", "#ffc7ce")))
      }
      dt
    })

    # =========================================================================
    # Export
    # =========================================================================

    output$download_results <- downloadHandler(
      filename = function() {
        sprintf("anomaly_detection_pairwise_%s.csv", format(Sys.Date(), "%Y%m%d"))
      },
      content = function(file) {
        P <- pair_screen()
        if (is.null(P)) {
          write.csv(data.frame(Note = "No results yet"), file, row.names = FALSE)
        } else {
          write.csv(P, file, row.names = FALSE)
        }
      }
    )

    # Local null-coalescing operator (in case not in scope)
    `%||%` <- function(a, b) if (is.null(a)) b else a
  })
}
