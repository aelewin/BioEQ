# Validation Module Server
#
# Wires the Validation UI to the R/validation_runner.R engine. Holds NO cache
# of BioEQ-computed results - every "Run" click invokes the runner fresh.

# Helper: format a numeric-or-string value for display (shared by all
# validation table renderers below).
.validation_fmt <- function(x) {
  if (is.null(x) || length(x) == 0) return("-")
  n <- suppressWarnings(as.numeric(x))
  if (is.na(n)) return(as.character(x))
  formatC(n, format = "f", digits = 2)
}

# Helper: build the Parameter | Expected | BioEQ | Delta | Result table,
# optionally with a leading identifier column (e.g. "Subject" or
# "Checkpoint") whose values are supplied in `id_values` (same row order as
# `cmp`, and already grouped so identical values run consecutively). Runs of
# identical id_values are merged into a single rowspan-ed cell rather than
# repeating the label on every row.
.validation_build_comparison_table <- function(cmp, id_label = NULL, id_values = NULL) {
  fmt <- .validation_fmt
  n <- nrow(cmp)

  is_start <- rep(TRUE, n)
  span_at  <- rep(1L, n)
  if (!is.null(id_values) && n > 0) {
    rl <- rle(id_values)
    starts <- cumsum(c(1L, utils::head(rl$lengths, -1)))
    is_start <- rep(FALSE, n)
    is_start[starts] <- TRUE
    span_at[starts] <- rl$lengths
  }

  rows <- lapply(seq_len(n), function(i) {
    p   <- cmp$pass[i]
    lbl <- if (is.na(p)) "NO REF" else if (isTRUE(p)) "PASS" else "FAIL"
    colr <- if (is.na(p)) "#7f8c8d" else if (isTRUE(p)) "#27ae60" else "#c0392b"
    cells <- list()
    if (!is.null(id_values) && is_start[i]) {
      cells <- list(tags$td(rowspan = span_at[i],
                            style = "font-weight:600; vertical-align: middle;",
                            id_values[i]))
    }
    cells <- c(cells, list(
      tags$td(cmp$parameter[i]),
      tags$td(fmt(cmp$expected_value[i])),
      tags$td(fmt(cmp$computed_value[i])),
      tags$td(fmt(cmp$deviation[i])),
      tags$td(style = sprintf("color:%s; font-weight:700;", colr), lbl)
    ))
    do.call(tags$tr, cells)
  })
  header_cells <- if (!is.null(id_label)) list(tags$th(id_label)) else list()
  header_cells <- c(header_cells, list(
    tags$th("Parameter"), tags$th("Expected"),
    tags$th("BioEQ"), tags$th(HTML("&Delta;")), tags$th("Result")
  ))
  tags$table(class = "table table-sm table-striped",
    style = "margin: 0; font-size: 13px;",
    tags$thead(do.call(tags$tr, header_cells)),
    tags$tbody(rows)
  )
}

# Helper: for a check that runs MULTIPLE subjects/profiles through ONE
# dataset (e.g. TTT's 3 synthetic profiles, carryover's 3 synthetic
# subjects), compute "n subjects checked / n subjects total" per parameter.
.validation_param_coverage_by_subject <- function(cmp) {
  if (is.null(cmp) || nrow(cmp) == 0 || !("subject" %in% names(cmp))) return(NULL)
  n <- length(unique(cmp$subject))
  params <- unique(cmp$parameter)
  setNames(vapply(params, function(p) {
    sprintf("%d/%d", length(unique(cmp$subject[cmp$parameter == p])), n)
  }, character(1)), params)
}

# Helper: for a check that runs ONE profile through MULTIPLE separate
# validation datasets (e.g. missing data's 3 scenarios: exclude/interpolate/
# LOCF), compute "n data sets containing this parameter / n data sets total".
.validation_param_coverage_by_dataset <- function(results_list) {
  n <- length(results_list)
  if (n == 0) return(NULL)
  params <- unique(unlist(lapply(results_list, function(r) {
    if (is.null(r$comparison) || nrow(r$comparison) == 0) return(character(0))
    unique(r$comparison$parameter)
  })))
  if (length(params) == 0) return(NULL)
  setNames(vapply(params, function(p) {
    cnt <- sum(vapply(results_list, function(r) {
      !is.null(r$comparison) && nrow(r$comparison) > 0 && p %in% r$comparison$parameter
    }, logical(1)))
    sprintf("%d/%d", cnt, n)
  }, character(1)), params)
}

# Helper: render the "<noun> analyzed per parameter" summary line. `noun` is
# "subjects" for per-subject checks (TTT, carryover) or "data sets" for
# per-scenario checks (missing data's exclude/interpolate/LOCF).
.validation_coverage_line <- function(coverage_named_vec, noun = "subjects") {
  if (is.null(coverage_named_vec) || length(coverage_named_vec) == 0) return(NULL)
  div(style = "font-size: 12px; color: #4a5568; margin: 0 0 6px 0;",
    strong(sprintf("%s analyzed per parameter: ", tools::toTitleCase(noun))),
    paste(sprintf("%s (%s)", names(coverage_named_vec), coverage_named_vec), collapse = " · ")
  )
}

# Helper: render a per-dataset comparison panel (compact). Used for NCA
# datasets and any standalone result that isn't bundled into a BE group.
.validation_render_dataset_panel <- function(result) {
  status <- result$overall %||% "NOT_RUN"
  status_text <- switch(status,
    "PASS" = "PASS", "FAIL" = "FAIL",
    "NO_REFERENCE" = "NO REF", "DATA_MISSING" = "NO DATA",
    "ERROR" = "ERROR", "NOT_RUN" = "NOT RUN", status
  )
  layer <- toupper(result$layer %||% "")

  fmt <- function(x) {
    if (is.null(x) || length(x) == 0) return("-")
    n <- suppressWarnings(as.numeric(x))
    if (is.na(n)) return(as.character(x))
    formatC(n, format = "f", digits = 2)
  }

  # Header "#/#" = number of TESTS. For a single-profile check (e.g. NCA,
  # one profile vs. WinNonlin) a "test" is one parameter comparison, so this
  # defaults to the parameter-row pass/total from result$summary (e.g.
  # 13/13). For a per-subject check (TTT, carryover - multiple synthetic
  # profiles in one data set) a "test" is one subject fully screened, so
  # this gets overridden below to subject-level pass/total (e.g. 3/3),
  # where a subject only counts as passing if every one of its rows passed.
  s <- result$summary %||% c(total = 0, pass = 0)
  header_total_n <- s[["total"]] %||% 0
  header_pass_n  <- s[["pass"]] %||% 0

  # ---- Body content -----------------------------------------------------
  body_content <- if (!is.null(result$error) && status %in% c("ERROR", "DATA_MISSING")) {
    div(class = "alert alert-warning", style = "margin: 0;", result$error)

  } else if (status == "NO_REFERENCE") {
    # No expected values yet. For NCA: show download button. For BE: show computed.
    computed_summary <- NULL
    if (!is.null(result$computed$study) && length(result$computed$study) > 0) {
      cs <- result$computed$study
      df <- data.frame(
        Parameter = names(cs),
        Computed  = vapply(cs, function(x) fmt(x[1]), character(1)),
        stringsAsFactors = FALSE
      )
      computed_summary <- tags$table(class = "table table-sm table-striped",
        style = "margin: 8px 0; font-size: 13px;",
        tags$thead(tags$tr(tags$th("Parameter"), tags$th("BioEQ"))),
        tags$tbody(lapply(seq_len(nrow(df)), function(i)
          tags$tr(tags$td(df$Parameter[i]), tags$td(df$Computed[i]))))
      )
    }
    tagList(
      div(class = "alert alert-info", style = "margin: 0 0 8px 0; font-size: 13px;",
          "No reference values populated. BioEQ ran successfully."),
      if (layer == "NCA") downloadButton(
        paste0("dl_nca_", result$dataset_id),
        "Download full NCA results (CSV)",
        class = "btn-sm"
      ),
      computed_summary
    )

  } else if (!is.null(result$comparison)) {
    cmp <- result$comparison
    # When this one dataset carries results for MULTIPLE subjects/profiles
    # (e.g. TTT's 3 synthetic profiles, carryover's 3 synthetic subjects),
    # group all of each subject's rows together and label them "Subject N"
    # (in order of first appearance) so a reader can see, at a glance, which
    # profile each row belongs to. Rows sharing a Subject are then merged
    # into one rowspan-ed cell by .validation_build_comparison_table().
    id_label <- NULL
    id_values <- NULL
    coverage_line <- NULL
    if ("subject" %in% names(cmp) && length(unique(cmp$subject)) > 1) {
      uniq_subs <- unique(cmp$subject)
      ds_map <- setNames(paste("Subject", seq_along(uniq_subs)), as.character(uniq_subs))
      cmp <- cmp[order(match(cmp$subject, uniq_subs)), , drop = FALSE]
      id_label <- "Subject"
      id_values <- unname(ds_map[as.character(cmp$subject)])
      coverage_line <- .validation_coverage_line(.validation_param_coverage_by_subject(cmp), noun = "subjects")
      subj_all_pass <- vapply(split(cmp$pass, cmp$subject), function(p) all(isTRUE_vec(p)), logical(1))
      header_total_n <- length(subj_all_pass)
      header_pass_n  <- sum(subj_all_pass)
    }
    tbl <- .validation_build_comparison_table(cmp, id_label, id_values)
    extra <- NULL
    if (layer == "NCA") {
      extra <- div(style = "margin-top: 8px;",
        downloadButton(
          paste0("dl_nca_", result$dataset_id),
          "Download full NCA results (CSV)",
          class = "btn-sm"
        )
      )
    }
    tagList(coverage_line, tbl, extra)

  } else {
    div(class = "text-muted", em("No data."))
  }

  # ---- Header ----------------------------------------------------------
  # Header format: "Title n/N" (N tests - see header_total_n/header_pass_n
  # above) followed by the colored PASS/FAIL bubble. No separate
  # parenthetical status word - one #/# per panel, one status bubble.
  status_color <- switch(status,
    "PASS" = "#27ae60", "FAIL" = "#c0392b",
    "ERROR" = "#c0392b", "DATA_MISSING" = "#7f8c8d",
    "NO_REFERENCE" = "#7f8c8d", "#7f8c8d"
  )

  box(
    width = 12, collapsible = TRUE, collapsed = (status == "PASS"),
    title = tagList(
      span(style = "font-weight: 600;",
           sprintf("%s %d/%d", result$name %||% result$dataset_id, header_pass_n, header_total_n)),
      span(style = sprintf("float: right; background: %s; color: white; padding: 2px 10px; border-radius: 10px; font-weight: 700; font-size: 11px;", status_color),
           status_text)
    ),
    body_content
  )
}

# Helper: render a SINGLE collapsible panel that aggregates every dataset in
# one BE validation group (parallel / 2x2 / replicate) into one wide table
# matching the requested layout:
#
#   | <dataset> | Expected | <param1> | <param2> | ... | PASS/FAIL |
#   |           | BioEQ    | <param1> | <param2> | ... |           |
#
# Title is "<Group name> (PASS) k/n" or "(FAIL) k/n".
.validation_render_group_panel <- function(results, group_name) {
  if (length(results) == 0) return(NULL)

  fmt <- function(x) {
    if (is.null(x) || length(x) == 0) return("-")
    n <- suppressWarnings(as.numeric(x))
    if (is.na(n)) return(as.character(x))
    formatC(n, format = "f", digits = 2)
  }

  # Strip common dataset_id prefixes for compact row labels (P01, A, rds01, ...)
  short_name <- function(id) {
    s <- sub("^fuglsang_parallel_", "", id)
    s <- sub("^schutz_2x2_", "", s)
    s <- sub("^replicateBE_", "", s)
    s
  }

  # Collect all parameter names across all results, preserving first-seen order
  param_order <- character()
  for (r in results) {
    cmp <- r$comparison
    if (is.null(cmp) || nrow(cmp) == 0) next
    for (p in cmp$parameter) if (!(p %in% param_order)) param_order <- c(param_order, p)
  }

  # Header row
  header <- tags$thead(tags$tr(
    tags$th(group_name),
    tags$th(""),                        # Expected/BioEQ label column
    lapply(param_order, function(p) tags$th(p)),
    tags$th("PASS/FAIL")
  ))

  body_rows <- list()
  n_pass <- 0
  n_total <- 0
  for (r in results) {
    n_total <- n_total + 1
    overall <- r$overall %||% "NOT_RUN"
    if (overall == "PASS") n_pass <- n_pass + 1
    pf_color <- switch(overall,
      "PASS" = "#27ae60", "FAIL" = "#c0392b",
      "NO_REFERENCE" = "#d35400", "#7f8c8d"
    )
    pf_text <- switch(overall,
      "PASS" = "PASS", "FAIL" = "FAIL",
      "NO_REFERENCE" = "NO REF", "DATA_MISSING" = "NO DATA",
      "ERROR" = "ERROR", overall
    )

    cmp <- r$comparison
    # Build per-parameter expected and computed values as named lookups
    exp_lookup <- setNames(rep(NA_character_, length(param_order)), param_order)
    obs_lookup <- setNames(rep(NA_character_, length(param_order)), param_order)
    if (!is.null(cmp) && nrow(cmp) > 0) {
      for (i in seq_len(nrow(cmp))) {
        pn <- cmp$parameter[i]
        exp_lookup[pn] <- fmt(cmp$expected_value[i])
        obs_lookup[pn] <- fmt(cmp$computed_value[i])
      }
    }

    label <- short_name(r$dataset_id)

    exp_row_style <- "background-color:#e8f8f0;"
    obs_row_style <- "background-color:#eef4fb;"
    exp_lbl_style <- "font-weight:700; color:#1a7a46; background-color:#e8f8f0;"
    obs_lbl_style <- "font-weight:700; color:#1a5fa8; background-color:#eef4fb;"

    body_rows[[length(body_rows) + 1]] <- tags$tr(
      style = exp_row_style,
      tags$td(rowspan = 2, style = "vertical-align: middle; font-weight: 600; background-color:#fff;", label),
      tags$td(style = exp_lbl_style, "Expected"),
      lapply(param_order, function(p) tags$td(style = exp_row_style, if (is.na(exp_lookup[p])) "-" else exp_lookup[p])),
      tags$td(rowspan = 2,
              style = sprintf("vertical-align: middle; color:%s; font-weight:700; background-color:#fff;", pf_color),
              pf_text)
    )
    body_rows[[length(body_rows) + 1]] <- tags$tr(
      style = obs_row_style,
      tags$td(style = obs_lbl_style, "BioEQ"),
      lapply(param_order, function(p) tags$td(style = obs_row_style, if (is.na(obs_lookup[p])) "-" else obs_lookup[p]))
    )
  }

  n_fail <- sum(vapply(results, function(r) identical(r$overall %||% "", "FAIL"), logical(1)))
  status_overall <- if (n_fail > 0) "FAIL" else if (n_pass == n_total && n_total > 0) "PASS" else "PARTIAL"
  status_color <- switch(status_overall,
    "PASS" = "#27ae60", "FAIL" = "#c0392b", "#d35400"
  )

  tbl <- div(
    style = "overflow-x: auto; width: 100%;",
    tags$table(
      class = "table table-sm table-bordered",
      style = "margin: 0; font-size: 13px; white-space: nowrap;",
      header,
      tags$tbody(body_rows)
    )
  )

  box(
    width = 12, collapsible = TRUE, collapsed = (status_overall == "PASS"),
    title = tagList(
      span(style = "font-weight: 600;",
           sprintf("%s %d/%d", group_name, n_pass, n_total)),
      span(style = sprintf("float: right; background: %s; color: white; padding: 2px 10px; border-radius: 10px; font-weight: 700; font-size: 11px;", status_color),
           status_overall)
    ),
    tbl
  )
}

# Helper: render the Missing Data Handling group (3 datasets - exclude /
# interpolate / LOCF - all run against the same synthetic profile through
# the exact same handle_missing_data() call the app uses) as ONE panel
# containing all 3 scenario tables at once, each titled with the specific
# setting it tests. The header/coverage line summarize across all 3.
.validation_render_missing_data_shell <- function(results_by_id, ordered_ids, manifest) {
  results_list <- lapply(ordered_ids, function(id) results_by_id[[id]])
  names(results_list) <- ordered_ids

  # "Missing Data Handling - Exclude (complete)" -> "Exclude (complete)" -
  # the "Missing Data Handling" part is already the panel's own title.
  scenario_name <- function(id) {
    name <- id
    if (!is.null(manifest)) {
      row <- manifest[manifest$dataset_id == id, , drop = FALSE]
      if (nrow(row) > 0) name <- row$name[1]
    }
    sub("^Missing Data Handling - ", "", name)
  }

  # Header count is data-set-level (how many of the 3 scenario files fully
  # passed), matching the group panels - not the parameter-level count.
  overalls <- vapply(results_list, function(r) r$overall %||% "NOT_RUN", character(1))
  n_total <- length(results_list)
  n_pass  <- sum(overalls == "PASS")
  n_fail  <- sum(overalls == "FAIL")
  status_overall <- if (n_fail > 0) "FAIL" else if (n_total > 0 && n_pass == n_total) "PASS" else "NO_REFERENCE"
  status_color <- switch(status_overall, "PASS" = "#27ae60", "FAIL" = "#c0392b", "#7f8c8d")

  coverage_line <- .validation_coverage_line(.validation_param_coverage_by_dataset(results_list), noun = "data sets")

  # Composite subject key ("1_t0.5") -> human-readable checkpoint description
  # - this profile has exactly 3: a BLQ point, a middle gap, a terminal gap
  # (see validation/datasets/missing_data_synthetic.csv).
  checkpoint_label <- function(subj) {
    tm <- sub("^.*_t", "", as.character(subj))
    desc <- switch(tm, "0.5" = "BLQ", "4" = "Missing (middle)", "24" = "Missing (terminal)", "Checkpoint")
    sprintf("T%s = %s", tm, desc)
  }

  scenario_tables <- lapply(ordered_ids, function(id) {
    r <- results_list[[id]]
    heading <- h5(style = "margin: 16px 0 4px; font-weight: 700;", scenario_name(id))
    if (is.null(r) || is.null(r$comparison) || nrow(r$comparison) == 0) {
      return(tagList(heading, div(class = "text-muted", em("No data."))))
    }
    cmp <- r$comparison
    id_values <- vapply(cmp$subject, checkpoint_label, character(1))
    tagList(heading, .validation_build_comparison_table(cmp, "Checkpoint", id_values))
  })

  box(
    width = 12, collapsible = TRUE, collapsed = (status_overall == "PASS"),
    title = tagList(
      span(style = "font-weight: 600;", sprintf("Missing Data Handling %d/%d", n_pass, n_total)),
      span(style = sprintf("float: right; background: %s; color: white; padding: 2px 10px; border-radius: 10px; font-weight: 700; font-size: 11px;", status_color),
           status_overall)
    ),
    div(coverage_line, do.call(tagList, scenario_tables))
  )
}

validation_server <- function(input, output, session) {

  # ---------------------------------------------------------------------
  # Load manifest + groups from the embedded store on session start
  # ---------------------------------------------------------------------
  manifest_rv <- reactiveVal(NULL)
  groups_rv   <- reactiveVal(NULL)
  observe({
    m <- tryCatch(load_validation_manifest(), error = function(e) {
      showNotification(paste("Failed to load validation manifest:", conditionMessage(e)),
                       type = "error", duration = 8)
      NULL
    })
    g <- tryCatch(load_validation_groups(), error = function(e) {
      showNotification(paste("Failed to load validation groups:", conditionMessage(e)),
                       type = "error", duration = 8)
      NULL
    })
    manifest_rv(m)
    groups_rv(g)
  })

  # Compute per-group summary stats from the manifest (ground truth: actual
  # number of datasets attached to each group_id and how many have data files).
  groups_with_stats <- reactive({
    g <- groups_rv()
    m <- manifest_rv()
    if (is.null(g) || is.null(m)) return(NULL)
    g$n_datasets_actual    <- vapply(g$group_id, function(gid) sum(m$group_id == gid, na.rm = TRUE), integer(1))
    g$n_datasets_runnable  <- vapply(g$group_id, function(gid) {
      ids <- m$dataset_id[!is.na(m$group_id) & m$group_id == gid]
      sum(vapply(ids, validation_dataset_available, logical(1)))
    }, integer(1))
    g$status <- ifelse(g$n_datasets_runnable == 0, "placeholder",
                ifelse(g$n_datasets_runnable < g$n_datasets_actual, "partial", "available"))
    g
  })

  # ---------------------------------------------------------------------
  # Groups table
  # ---------------------------------------------------------------------
  output$validation_groups_table <- DT::renderDT({
    g <- groups_with_stats()
    if (is.null(g) || nrow(g) == 0) {
      return(DT::datatable(data.frame(Message = "Validation groups not loaded.")))
    }
    # Build a "Source" cell that combines a tag + clickable link to the citation/URL
    src_cell <- vapply(seq_len(nrow(g)), function(i) {
      bioeq <- isTRUE(g$is_bioeq_generated[i])
      tag <- if (bioeq) {
        "<span class='validation-source-bioeq'>BioEQ</span>"
      } else {
        "<span class='validation-source-public'>PUBLIC</span>"
      }
      cite <- htmltools::htmlEscape(g$citation[i])
      url  <- g$reference_url[i]
      pmid <- if (!is.na(g$pmid[i]) && nzchar(g$pmid[i])) {
        sprintf("<br><span style='font-size:11px;color:#4a5568;'>PMID: <a href='https://pubmed.ncbi.nlm.nih.gov/%s/' target='_blank'>%s</a></span>",
                htmltools::htmlEscape(g$pmid[i]), htmltools::htmlEscape(g$pmid[i]))
      } else ""
      doi <- if (!is.na(g$doi[i]) && nzchar(g$doi[i])) {
        sprintf("<br><span style='font-size:11px;color:#4a5568;'>DOI: <a href='https://doi.org/%s' target='_blank'>%s</a></span>",
                htmltools::htmlEscape(g$doi[i]), htmltools::htmlEscape(g$doi[i]))
      } else ""
      cite_html <- if (!is.na(url) && nzchar(url)) {
        sprintf("<a href='%s' target='_blank'>%s</a>",
                htmltools::htmlEscape(url), cite)
      } else cite
      paste0(tag, "<br>", cite_html, pmid, doi)
    }, character(1))

    display <- data.frame(
      `Reference Data Set` = g$name,
      Source     = src_cell,
      Description = g$description,
      Status     = g$status,
      stringsAsFactors = FALSE,
      check.names = FALSE
    )
    DT::datatable(
      display,
      rownames = FALSE,
      escape = FALSE,                                       # allow HTML in Source
      selection = list(mode = "multiple", target = "row"),
      options = list(
        pageLength = 10, scrollX = TRUE, dom = 'tip',
        columnDefs = list(
          list(targets = 0, width = "220px"),
          list(targets = 1, width = "260px"),
          list(targets = 2, width = "460px")
        )
      )
    ) |>
      DT::formatStyle("Status",
        target = "cell",
        backgroundColor = DT::styleEqual(
          c("available", "partial", "placeholder"),
          c("#d4edda",  "#fff3cd", "#f8d7da")
        )
      )
  })

  # ---------------------------------------------------------------------
  # Selected group detail panel
  # ---------------------------------------------------------------------
  output$validation_group_detail <- renderUI({
    g <- groups_with_stats()
    m <- manifest_rv()
    if (is.null(g) || is.null(m)) return(NULL)
    sel <- input$validation_groups_table_rows_selected
    if (length(sel) == 0) return(NULL)
    panels <- lapply(sel, function(i) {
      gid <- g$group_id[i]
      ds  <- m[!is.na(m$group_id) & m$group_id == gid, , drop = FALSE]
      bioeq <- isTRUE(g$is_bioeq_generated[i])
      links <- tagList(
        if (!is.na(g$reference_url[i]) && nzchar(g$reference_url[i]))
          tags$p(icon("external-link-alt"), " ",
                 tags$a(href = g$reference_url[i], target = "_blank",
                        "Open reference / source")),
        if (!is.na(g$pmid[i]) && nzchar(g$pmid[i]))
          tags$p(strong("PMID: "),
                 tags$a(href = paste0("https://pubmed.ncbi.nlm.nih.gov/", g$pmid[i], "/"),
                        target = "_blank", g$pmid[i])),
        if (!is.na(g$doi[i]) && nzchar(g$doi[i]))
          tags$p(strong("DOI: "),
                 tags$a(href = paste0("https://doi.org/", g$doi[i]),
                        target = "_blank", g$doi[i]))
      )
      download_ctrl <- if (bioeq) {
        tagList(
          tags$p(strong("BioEQ-generated reference set:"),
                 " click below to download the bundled input data and ",
                 "expected reference values as a ZIP archive."),
          downloadButton(paste0("validation_download_group_", gid),
                         label = paste0("Download '", g$name[i], "' (.zip)"),
                         class = "btn-primary")
        )
      } else {
        tags$p(em("This is a publicly available reference set. Use the link ",
                  "above to access the original published data."))
      }
      ds_table <- if (nrow(ds) > 0) {
        DT::datatable(
          data.frame(
            ID = ds$dataset_id, Name = ds$name, Design = ds$design,
            N = ds$n_subjects, Status = ds$status,
            stringsAsFactors = FALSE
          ),
          rownames = FALSE,
          options = list(pageLength = 5, scrollX = TRUE, dom = 'tip', searching = FALSE)
        )
      } else NULL
      div(class = "validation-group-detail",
        h4(g$name[i],
           tags$small(style = "margin-left: 10px; color: #4a5568;",
                      sprintf("(%d datasets, %d runnable)",
                              g$n_datasets_actual[i], g$n_datasets_runnable[i]))),
        tags$p(g$description[i]),
        links,
        download_ctrl,
        h5("Datasets in this group"),
        ds_table
      )
    })
    do.call(tagList, panels)
  })

  # Per-group BioEQ download handlers are not needed for the embedded store
  # (data is not user-accessible). This block is intentionally empty.

  # ---------------------------------------------------------------------
  # Run actions - ALWAYS computes fresh
  # ---------------------------------------------------------------------
  results_rv <- reactiveVal(NULL)

  do_run <- function(ids) {
    if (length(ids) == 0) {
      showNotification("No datasets selected.", type = "warning")
      return()
    }
    withProgress(message = "Running validation...", value = 0, {
      n <- length(ids)
      progress_fn <- function(i, total, id) {
        incProgress(1 / total, detail = paste0("[", i, "/", total, "] ", id))
      }
      # CRITICAL: this call performs analysis from raw data each time. No caching.
      results <- run_validation_suite(ids,
                                      progress_fn = progress_fn)
      results_rv(results)
    })
    showNotification(sprintf("Validation complete: %d dataset(s) processed.", length(ids)),
                     type = "message", duration = 4)
  }

  observeEvent(input$validation_run_all, {
    m <- manifest_rv()
    if (is.null(m)) return()
    # Only run datasets where the data file actually exists
    runnable <- m$dataset_id[vapply(m$dataset_id, validation_dataset_available, logical(1))]
    if (length(runnable) == 0) {
      showNotification("No validation datasets found in the embedded store.",
                       type = "warning", duration = 8)
      return()
    }
    do_run(runnable)
  })

  observeEvent(input$validation_run_selected, {
    g <- groups_with_stats()
    m <- manifest_rv()
    if (is.null(g) || is.null(m)) return()
    sel <- input$validation_groups_table_rows_selected
    if (length(sel) == 0) {
      showNotification("Select at least one group from the table.",
                       type = "warning")
      return()
    }
    selected_gids <- g$group_id[sel]
    ids <- m$dataset_id[!is.na(m$group_id) & m$group_id %in% selected_gids]
    # Filter to runnable
    ids <- ids[vapply(ids, validation_dataset_available, logical(1))]
    if (length(ids) == 0) {
      showNotification(
        paste0("No runnable datasets in the selected group(s). ",
               "Reference data files have not been populated yet - ",
               "see validation/datasets/PLACEHOLDERS.md."),
        type = "warning", duration = 8)
      return()
    }
    do_run(ids)
  })

  # ---------------------------------------------------------------------
  # Results rendering
  # ---------------------------------------------------------------------
  output$validation_run_summary <- renderUI({
    res <- results_rv()
    if (is.null(res)) {
      return(div(class = "validation-summary-box",
                 em("No validation runs yet. Click ",
                    strong("Run Validation Data Sets"), ".")))
    }
    overall <- vapply(res, function(r) r$overall %||% "NOT_RUN", character(1))
    n_pass  <- sum(overall == "PASS")
    n_fail  <- sum(overall == "FAIL")
    n_noref <- sum(overall == "NO_REFERENCE")
    n_miss  <- sum(overall == "DATA_MISSING")
    n_err   <- sum(overall == "ERROR")
    started <- attr(res, "started_at")
    finished <- attr(res, "finished_at")
    div(class = "validation-summary-box",
      h4(sprintf("Validation run: %d dataset(s)", length(res))),
      p(
        span(class = "validation-status-PASS",         sprintf("%d PASS",  n_pass)), " | ",
        span(class = "validation-status-FAIL",         sprintf("%d FAIL",  n_fail)), " | ",
        span(class = "validation-status-NO_REFERENCE", sprintf("%d NO-REF", n_noref)), " | ",
        span(class = "validation-status-DATA_MISSING", sprintf("%d DATA-MISSING", n_miss)), " | ",
        span(class = "validation-status-ERROR",        sprintf("%d ERROR", n_err))
      ),
      p(em(sprintf("Started: %s | Finished: %s | Duration: %.2fs",
                   format(started, "%Y-%m-%d %H:%M:%S"),
                   format(finished, "%Y-%m-%d %H:%M:%S"),
                   as.numeric(difftime(finished, started, units = "secs")))))
    )
  })

  output$validation_results_panels <- renderUI({
    res <- results_rv()
    if (is.null(res) || length(res) == 0) return(NULL)
    m <- manifest_rv()
    g <- groups_rv()

    # Map dataset_id -> group_id
    if (is.null(m)) {
      gid_of <- function(id) NA_character_
    } else {
      gid_of <- function(id) {
        row <- m[m$dataset_id == id, , drop = FALSE]
        if (nrow(row) == 0) NA_character_ else row$group_id[1]
      }
    }
    gname_of <- function(gid) {
      if (is.null(g) || is.na(gid)) return(gid)
      row <- g[g$group_id == gid, , drop = FALSE]
      if (nrow(row) == 0) gid else row$name[1]
    }

    # Group ids that should render as a single combined table.
    combine_gids <- c("be_parallel", "be_2x2_crossover", "be_replicate_abel")
    # The missing-data and carryover groups render separately (missing data
    # as one panel with a scenario dropdown; carryover as an ordinary
    # dataset panel) but both need to be pulled OUT of standalone here so
    # they can be placed at the end, after the ANOVA groups - matching the
    # Coverage Map's table order (Table 1 NCA, Table 2/3 ANOVA, Table 5
    # Data Handling: missing data then carryover).
    missing_data_gid <- "missing_data_handling"
    carryover_gid <- "carryover_detection"
    missing_data_ids <- if (!is.null(m)) {
      m$dataset_id[!is.na(m$group_id) & m$group_id == missing_data_gid]
    } else character(0)
    carryover_ids <- if (!is.null(m)) {
      m$dataset_id[!is.na(m$group_id) & m$group_id == carryover_gid]
    } else character(0)

    # Bin results
    by_gid <- list()
    standalone <- list()
    missing_data_results <- list()
    carryover_results <- list()
    for (r in res) {
      if (r$dataset_id %in% missing_data_ids) {
        missing_data_results[[r$dataset_id]] <- r
        next
      }
      if (r$dataset_id %in% carryover_ids) {
        carryover_results[[length(carryover_results) + 1]] <- r
        next
      }
      gid <- gid_of(r$dataset_id)
      if (!is.na(gid) && gid %in% combine_gids) {
        by_gid[[gid]] <- c(by_gid[[gid]], list(r))
      } else {
        standalone[[length(standalone) + 1]] <- r
      }
    }

    # Order standalone (Table 1 - NCA) results to match the Coverage Map's
    # own row order - AUC methods first (Linear, Linear-up/Log-down, Edge
    # Cases), then lambda_z methods (TTT, ARS, ARS Tie-Break, Manual). Several
    # datasets validate more than one Table 1 row at once (e.g. nca_pending
    # covers both the Linear-trapezoidal AUC row and the Manual lambda_z
    # row) - each dataset is placed at its first-appearing row.
    nca_table1_order <- c("nca_pending", "nca_theoph_linlog", "nca_auc_edge_cases",
                           "ttt_point_selection", "nca_theoph_linear", "nca_pending_ars")
    if (length(standalone) > 0) {
      standalone_ids <- vapply(standalone, function(r) r$dataset_id %||% "", character(1))
      rank <- match(standalone_ids, nca_table1_order)
      rank[is.na(rank)] <- length(nca_table1_order) + seq_len(sum(is.na(rank)))
      standalone <- standalone[order(rank)]
    }

    panels <- list()
    # 1. Standalone Table 1 (NCA) content - NCA, TTT.
    for (r in standalone) {
      panels[[length(panels) + 1]] <- .validation_render_dataset_panel(r)
    }
    # 2. Table 2/3 ANOVA groups (Parallel, 2x2 Crossover, Replicate).
    for (gid in combine_gids) {
      if (is.null(by_gid[[gid]])) next
      panels[[length(panels) + 1]] <- .validation_render_group_panel(
        by_gid[[gid]], gname_of(gid)
      )
    }
    # 3. Table 5 Data Handling - missing data (pre-NCA), then carryover (post-NCA).
    if (length(missing_data_results) > 0) {
      panels[[length(panels) + 1]] <- .validation_render_missing_data_shell(
        missing_data_results, missing_data_ids, m
      )
    }
    for (r in carryover_results) {
      panels[[length(panels) + 1]] <- .validation_render_dataset_panel(r)
    }
    do.call(tagList, panels)
  })

  # Register per-NCA-dataset full-results download handlers as results land.
  observe({
    res <- results_rv()
    if (is.null(res)) return()
    for (r in res) {
      if (!identical(toupper(r$layer %||% ""), "NCA")) next
      local({
        rr <- r
        out_id <- paste0("dl_nca_", rr$dataset_id)
        output[[out_id]] <- downloadHandler(
          filename = function() {
            sprintf("BioEQ_NCA_%s_%s.csv", rr$dataset_id,
                    format(Sys.time(), "%Y%m%d_%H%M%S"))
          },
          content = function(file) {
            df <- rr$computed$subject_df
            if (is.null(df) || nrow(df) == 0) {
              df <- data.frame(message = "No NCA results computed.")
            }
            utils::write.csv(df, file, row.names = FALSE)
          }
        )
      })
    }
  })

  output$validation_has_results <- reactive({ !is.null(results_rv()) })
  outputOptions(output, "validation_has_results", suspendWhenHidden = FALSE)

  # ---------------------------------------------------------------------
  # Download the raw validation data sets (all of them) as a ZIP, so a user
  # can reproduce the checks manually outside the app. Rebuilt fresh from
  # the embedded store every time - never requires the loose CSVs under
  # validation/ to be present on disk (they may not be; see
  # R/validation_runner.R's embedded-store design).
  # ---------------------------------------------------------------------
  output$validation_download_all_csv <- downloadHandler(
    filename = function() paste0("BioEQ_validation_datasets_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".zip"),
    content = function(file) {
      m <- manifest_rv() %||% load_validation_manifest()
      g <- groups_rv()   %||% load_validation_groups()

      tmp_dir <- tempfile("bioeq_validation_")
      dir.create(file.path(tmp_dir, "datasets"), recursive = TRUE)
      dir.create(file.path(tmp_dir, "expected_results"), recursive = TRUE)

      utils::write.csv(m, file.path(tmp_dir, "manifest.csv"), row.names = FALSE, na = "")
      if (!is.null(g)) utils::write.csv(g, file.path(tmp_dir, "groups.csv"), row.names = FALSE, na = "")

      readme_src <- file.path("validation", "README.md")
      if (file.exists(readme_src)) file.copy(readme_src, file.path(tmp_dir, "README.md"))

      for (id in m$dataset_id) {
        if (!validation_dataset_available(id)) next
        ds <- tryCatch(load_validation_dataset(id), error = function(e) NULL)
        if (!is.null(ds)) {
          utils::write.csv(ds, file.path(tmp_dir, "datasets", paste0(id, ".csv")), row.names = FALSE)
        }
        exp <- tryCatch(load_expected_results(id), error = function(e) NULL)
        if (!is.null(exp) && nrow(exp) > 0) {
          utils::write.csv(exp, file.path(tmp_dir, "expected_results", paste0(id, ".csv")), row.names = FALSE, na = "")
        }
      }

      zip::zip(zipfile = file, files = list.files(tmp_dir, recursive = TRUE), root = tmp_dir)
      unlink(tmp_dir, recursive = TRUE)
    }
  )

  # ---------------------------------------------------------------------
  # Downloads
  # ---------------------------------------------------------------------
  output$validation_download_csv <- downloadHandler(
    filename = function() paste0("BioEQ_validation_report_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".csv"),
    content = function(file) {
      res <- results_rv()
      df <- if (!is.null(res)) validation_suite_to_dataframe(res) else data.frame()
      utils::write.csv(df, file, row.names = FALSE)
    }
  )

  output$validation_download_html <- downloadHandler(
    filename = function() paste0("BioEQ_validation_report_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".html"),
    content = function(file) {
      res <- results_rv()
      df <- if (!is.null(res)) validation_suite_to_dataframe(res) else data.frame()
      html <- .validation_build_html_report(res, df)
      writeLines(html, file)
    }
  )

  output$validation_download_pdf <- downloadHandler(
    filename = function() paste0("BioEQ_validation_report_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".pdf"),
    content = function(file) {
      res <- results_rv()
      df <- if (!is.null(res)) validation_suite_to_dataframe(res) else data.frame()
      ok <- tryCatch({
        if (!requireNamespace("rmarkdown", quietly = TRUE)) stop("rmarkdown not installed")
        td <- tempfile(fileext = ".Rmd")
        writeLines(.validation_build_rmd(res, df), td)
        rmarkdown::render(td, output_format = "pdf_document",
                          output_file = file, quiet = TRUE)
        TRUE
      }, error = function(e) {
        # Fallback: write HTML with .pdf extension warning
        showNotification(paste("PDF rendering failed (", conditionMessage(e),
                               "). Use HTML export instead."),
                         type = "warning", duration = 8)
        writeLines(.validation_build_html_report(res, df), file)
        FALSE
      })
    }
  )

  # ---------------------------------------------------------------------
  # (No per-dataset query-param download handler in the groups-based UI;
  # downloads are surfaced per-group via the BioEQ ZIP download buttons.)
  # ---------------------------------------------------------------------
}

# ---------------------------------------------------------------------------
# HTML / Rmd report builders
# ---------------------------------------------------------------------------

.validation_build_html_report <- function(suite, df) {
  if (is.null(suite) || length(suite) == 0) {
    return("<html><body><h1>BioEQ Validation Report</h1><p>No results.</p></body></html>")
  }
  started  <- attr(suite, "started_at")
  finished <- attr(suite, "finished_at")

  esc <- function(x) {
    if (is.null(x) || length(x) == 0) return("")
    x <- as.character(x)
    x <- gsub("&", "&amp;", x, fixed = TRUE)
    x <- gsub("<", "&lt;", x, fixed = TRUE)
    x <- gsub(">", "&gt;", x, fixed = TRUE)
    x
  }
  fmt2 <- function(x) {
    if (is.null(x) || length(x) == 0) return("-")
    n <- suppressWarnings(as.numeric(x))
    if (is.na(n)) return(as.character(x))
    formatC(n, format = "f", digits = 2)
  }

  # ── Overall summary (prominent, at the top) ───────────────────────────────
  statuses <- vapply(suite, function(r) r$overall %||% "NOT_RUN", character(1))
  n_total <- length(suite)
  n_pass  <- sum(statuses == "PASS")
  n_fail  <- sum(statuses == "FAIL")
  n_noref <- sum(statuses == "NO_REFERENCE")
  n_miss  <- sum(statuses == "DATA_MISSING")
  n_err   <- sum(statuses == "ERROR")
  pass_rate <- if (n_total > 0) sprintf("%.0f%%", 100 * n_pass / n_total) else "-"
  failing_ids <- statuses %in% c("FAIL", "ERROR")
  failing_names <- if (any(failing_ids)) vapply(suite[failing_ids],
    function(r) paste0(r$name %||% r$dataset_id, " (", r$overall, ")"), character(1)) else character(0)

  overall_html <- paste0(
    "<div class='overall-summary'>",
    "<h2 style='margin-top:0;'>Overall Summary</h2>",
    "<table class='meta-tbl'>",
    "<tr><th>Datasets Run</th><td>", n_total, "</td></tr>",
    "<tr><th>Pass Rate</th><td>", pass_rate, " (", n_pass, "/", n_total, ")</td></tr>",
    "<tr><th>Started</th><td>", esc(format(started, "%Y-%m-%d %H:%M:%S")), "</td></tr>",
    "<tr><th>Finished</th><td>", esc(format(finished, "%Y-%m-%d %H:%M:%S")), "</td></tr>",
    "<tr><th>Duration</th><td>", sprintf("%.2fs", as.numeric(difftime(finished, started, units = "secs"))), "</td></tr>",
    "</table>",
    "<p class='counts'>",
    "<span class='status status-PASS'>", n_pass, " PASS</span> ",
    "<span class='status status-FAIL'>", n_fail, " FAIL</span> ",
    "<span class='status status-NO_REFERENCE'>", n_noref, " NO-REF</span> ",
    "<span class='status status-DATA_MISSING'>", n_miss, " DATA-MISSING</span> ",
    "<span class='status status-ERROR'>", n_err, " ERROR</span>",
    "</p>",
    if (length(failing_names) > 0) paste0(
      "<p class='failing-list'><strong>Datasets requiring attention:</strong> ",
      paste(esc(failing_names), collapse = "; "), "</p>"
    ) else "<p class='failing-list' style='color:#27ae60;'><strong>All datasets passed.</strong></p>",
    "<p><em>This report was generated by running each BioEQ analysis from raw input data; ",
    "no cached or pre-computed BioEQ values were used.</em></p>",
    "</div>"
  )

  # ── Group each dataset by its validation group (mirrors the interactive
  #    Validation tab: Parallel BE / 2x2 Crossover BE / Replicate ABEL are
  #    shown under their own headers; anything else — e.g. NCA — is
  #    appended afterward as standalone.) ────────────────────────────────
  manifest <- tryCatch(load_validation_manifest(), error = function(e) NULL)
  groups   <- tryCatch(load_validation_groups(), error = function(e) NULL)
  combine_gids <- c("be_parallel", "be_2x2_crossover", "be_replicate_abel")
  gid_of <- function(id) {
    if (is.null(manifest) || is.null(id)) return(NA_character_)
    row <- manifest[manifest$dataset_id == id, , drop = FALSE]
    if (nrow(row) == 0) NA_character_ else row$group_id[1]
  }
  gname_of <- function(gid) {
    if (is.null(groups) || is.na(gid)) return(gid)
    row <- groups[groups$group_id == gid, , drop = FALSE]
    if (nrow(row) == 0) gid else row$name[1]
  }

  render_one <- function(r) {
    status <- r$overall %||% "NOT_RUN"
    sum_str <- if (!is.null(r$summary)) {
      sprintf("%d total | %d pass | %d fail | %d no-ref",
              r$summary[["total"]] %||% 0, r$summary[["pass"]] %||% 0,
              r$summary[["fail"]] %||% 0, r$summary[["no_ref"]] %||% 0)
    } else ""
    cmp_html <- if (!is.null(r$comparison) && nrow(r$comparison) > 0) {
      cmp <- r$comparison
      rows <- vapply(seq_len(nrow(cmp)), function(i) {
        pass <- cmp$pass[i]
        cls <- if (is.na(pass)) "noref" else if (isTRUE(pass)) "pass" else "fail"
        txt <- if (is.na(pass)) "NO REF" else if (isTRUE(pass)) "PASS" else "FAIL"
        sprintf(paste0(
          "<tr class='%s'>",
          "<td>%s</td><td>%s</td><td>%s</td><td>%s</td>",
          "<td>%s</td><td>%s</td><td>%s</td><td>%s</td>",
          "<td>%s</td><td><strong>%s</strong></td>",
          "</tr>"),
          cls,
          esc(cmp$parameter[i]), esc(cmp$scope[i]), esc(cmp$subject[i]), esc(cmp$treatment[i]),
          esc(fmt2(cmp$expected_value[i])), esc(fmt2(cmp$computed_value[i])),
          esc(cmp$tolerance_type[i]), esc(cmp$tolerance_value[i]),
          esc(if (is.na(cmp$deviation[i])) "-" else formatC(cmp$deviation[i], format = "f", digits = 2)),
          txt
        )
      }, character(1))
      paste0(
        "<table class='cmp'><thead><tr>",
        "<th>Parameter</th><th>Scope</th><th>Subject</th><th>Treatment</th>",
        "<th>Expected</th><th>Computed</th><th>Tol type</th><th>Tol value</th>",
        "<th>Deviation</th><th>Result</th>",
        "</tr></thead><tbody>",
        paste(rows, collapse = ""),
        "</tbody></table>"
      )
    } else if (!is.null(r$error)) {
      sprintf("<p class='error'>%s</p>", esc(r$error))
    } else {
      "<p><em>No comparison data.</em></p>"
    }
    sprintf(paste0(
      "<section class='ds %s'>",
      "<h3>%s <span class='status status-%s'>%s</span></h3>",
      "<p class='meta'>ID: <code>%s</code> | Layer: %s | Design: %s | %s</p>",
      "%s",
      "</section>"),
      status, esc(r$name %||% r$dataset_id), status, esc(status),
      esc(r$dataset_id), esc(r$layer), esc(r$design), esc(sum_str),
      cmp_html)
  }

  by_gid <- list()
  standalone <- list()
  for (r in suite) {
    gid <- gid_of(r$dataset_id %||% "")
    if (!is.na(gid) && gid %in% combine_gids) {
      by_gid[[gid]] <- c(by_gid[[gid]], list(r))
    } else {
      standalone[[length(standalone) + 1]] <- r
    }
  }

  group_html <- character(0)
  for (gid in combine_gids) {
    if (is.null(by_gid[[gid]])) next
    grp <- by_gid[[gid]]
    grp_statuses <- vapply(grp, function(r) r$overall %||% "NOT_RUN", character(1))
    group_html <- c(group_html, paste0(
      "<h2 class='group-head'>", esc(gname_of(gid)),
      " <span class='group-count'>(", sum(grp_statuses == "PASS"), "/", length(grp), " PASS)</span></h2>",
      paste(vapply(grp, render_one, character(1)), collapse = "")
    ))
  }
  if (length(standalone) > 0) {
    standalone_statuses <- vapply(standalone, function(r) r$overall %||% "NOT_RUN", character(1))
    group_html <- c(group_html, paste0(
      "<h2 class='group-head'>Other / NCA",
      " <span class='group-count'>(", sum(standalone_statuses == "PASS"), "/", length(standalone), " PASS)</span></h2>",
      paste(vapply(standalone, render_one, character(1)), collapse = "")
    ))
  }

  paste0(
    "<!DOCTYPE html><html><head><meta charset='utf-8'>",
    "<title>BioEQ Validation Report</title>",
    "<style>",
    "body{font-family:-apple-system,Segoe UI,Roboto,Helvetica,Arial,sans-serif;",
    "max-width:1200px;margin:24px auto;padding:0 16px;color:#1a202c;}",
    "h1{border-bottom:3px solid #2563eb;padding-bottom:6px;}",
    "h2.group-head{border-bottom:2px solid #cbd5e0;margin-top:36px;padding-bottom:6px;",
    "color:#1e3a5f;}",
    ".group-count{font-weight:400;font-size:14px;color:#4a5568;}",
    ".overall-summary{background:#f7fafc;border:1px solid #cbd5e0;border-radius:8px;",
    "padding:16px 20px;margin-bottom:24px;}",
    "table.meta-tbl{border-collapse:collapse;font-size:13px;margin-bottom:10px;}",
    "table.meta-tbl th{text-align:left;padding:2px 14px 2px 0;color:#4a5568;font-weight:600;}",
    "table.meta-tbl td{padding:2px 0;}",
    "p.counts{margin:10px 0;}",
    "p.failing-list{color:#c0392b;}",
    "table.cmp{border-collapse:collapse;width:100%;margin:12px 0;font-size:13px;}",
    "table.cmp th,table.cmp td{border:1px solid #cbd5e0;padding:6px 8px;text-align:left;}",
    "table.cmp th{background:#edf2f7;}",
    "tr.pass{background:#f0fdf4;} tr.fail{background:#fef2f2;} tr.noref{background:#fff7ed;}",
    "section.ds{margin:18px 0;padding:14px;border:1px solid #e2e8f0;border-radius:6px;",
    "border-left:5px solid #cbd5e0;}",
    "section.ds.PASS{border-left-color:#27ae60;}",
    "section.ds.FAIL{border-left-color:#c0392b;}",
    "section.ds.NO_REFERENCE{border-left-color:#d35400;}",
    "section.ds.DATA_MISSING{border-left-color:#95a5a6;}",
    "section.ds.ERROR{border-left-color:#c0392b;}",
    ".status{padding:2px 8px;border-radius:4px;font-size:13px;margin-left:8px;}",
    ".status-PASS{background:#27ae60;color:white;}",
    ".status-FAIL{background:#c0392b;color:white;}",
    ".status-NO_REFERENCE{background:#d35400;color:white;}",
    ".status-DATA_MISSING{background:#95a5a6;color:white;}",
    ".status-ERROR{background:#c0392b;color:white;}",
    ".meta{color:#4a5568;font-size:12px;margin:4px 0 12px;}",
    ".error{color:#c0392b;font-style:italic;}",
    "</style></head><body>",
    "<h1>BioEQ Black-Box Validation Report</h1>",
    overall_html,
    paste(group_html, collapse = ""),
    "</body></html>"
  )
}

.validation_build_rmd <- function(suite, df) {
  statuses <- vapply(suite, function(r) r$overall %||% "NOT_RUN", character(1))
  n_total <- length(suite)
  n_pass  <- sum(statuses == "PASS")
  n_fail  <- sum(statuses == "FAIL")
  n_noref <- sum(statuses == "NO_REFERENCE")
  n_miss  <- sum(statuses == "DATA_MISSING")
  n_err   <- sum(statuses == "ERROR")
  pass_rate <- if (n_total > 0) sprintf("%.0f%%", 100 * n_pass / n_total) else "-"

  # Sort so failing/error datasets surface first (most important to review).
  if ("dataset_overall" %in% names(df)) {
    ord <- order(!(df$dataset_overall %in% c("FAIL", "ERROR")))
    df <- df[ord, , drop = FALSE]
  }

  paste0(
    "---\n",
    "title: 'BioEQ Black-Box Validation Report'\n",
    "date: '", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "'\n",
    "output: pdf_document\n",
    "---\n\n",
    "```{r setup, include=FALSE}\nknitr::opts_chunk$set(echo = FALSE, message = FALSE, warning = FALSE)\n```\n\n",
    "## Overall Summary\n\n",
    "- **Datasets evaluated:** ", n_total, "\n",
    "- **Pass rate:** ", pass_rate, " (", n_pass, "/", n_total, ")\n",
    "- **PASS:** ", n_pass, " | **FAIL:** ", n_fail,
    " | **NO-REF:** ", n_noref, " | **DATA-MISSING:** ", n_miss,
    " | **ERROR:** ", n_err, "\n\n",
    "This report was generated by running each BioEQ analysis from raw input data; ",
    "no cached or pre-computed BioEQ values were used.\n\n",
    "## Detailed Results\n\n",
    "```{r}\n",
    "df <- structure(", paste(deparse(df), collapse = ""), ", class='data.frame')\n",
    "knitr::kable(df[, intersect(c('dataset_id','parameter','expected_value','computed_value','deviation','pass','dataset_overall'), names(df))])\n",
    "```\n"
  )
}
