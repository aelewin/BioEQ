# BioEQ - Bioequivalence Analysis Functions
# Reorganized and improved version with better structure

# =============================================================================
# SECTION 1: MAIN ANALYSIS FUNCTIONS (High-level interfaces)
# =============================================================================

#' Main Bioequivalence Analysis Function
#'
#' @param data Validated BE study data
#' @param design Study design ("2x2x2", "parallel", "replicate", "auto")
#' @param alpha Significance level (default 0.05)
#' @param be_limits Bioequivalence limits (default c(0.8, 1.25))
#' @param parameters PK parameters to analyze
#' @param regulatory_standard Regulatory standard ("FDA", "EMA", "ICH")
#' @param custom_config Custom configuration overrides
#' @return BE analysis results
#' @export
perform_be_analysis <- function(data, 
                               design = "auto",
                               alpha = 0.05,
                               be_limits = c(0.8, 1.25),
                               parameters = c("lnAUC0t", "lnAUC0inf", "lnCmax"),
                               regulatory_standard = "FDA",
                               custom_config = NULL,
                               welch_correction = TRUE) {
  
  cat("🔬 Starting bioequivalence analysis...\n")
  
  # Create analysis configuration
  config <- create_analysis_config(regulatory_standard, custom_config)
  config$alpha <- alpha
  config$be_limits <- be_limits
  
  # Validate and prepare data
  validated_data <- validate_be_data(data, design)
  
  # Auto-detect design if needed
  if (design == "auto") {
    design <- detect_study_design(validated_data)
    cat("📊 Auto-detected study design:", design, "\n")
  }
  
  # Perform analysis by design
  results <- switch(design,
    "2x2x2" = be_crossover_2x2x2(validated_data, alpha, be_limits, parameters, "fixed"),
    "parallel" = be_parallel(validated_data, alpha, be_limits, parameters, welch_correction),
    "replicate" = be_replicate(validated_data, alpha, be_limits, parameters),
    stop("Unsupported study design: ", design)
  )
  
  # Apply regulatory evaluation
  results <- apply_ich_m13a_evaluation(results, config)
  
  cat("✅ Bioequivalence analysis completed!\n")
  return(results)
}

#' Perform bioequivalence analysis based on selected analysis type
#' 
#' Routes analysis to appropriate BE method (ABE, RSABE, or ABEL)
#' 
#' @param data Data frame with PK parameters
#' @param analysis_type Type of BE analysis: "ABE", "RSABE", or "ABEL"
#' @param design Study design ("2x2x2", "parallel", "replicate", etc.)
#' @param params Analysis parameters including limits and confidence level
#' @return BE analysis results with analysis type metadata
#' @export
perform_be_analysis_by_type <- function(data, analysis_type = "ABE", design = "auto", params = list()) {

  bioeq_log(sprintf(
    "[BE-ROUTER] %s analysis (design=%s), %d rows, pk_parameters: %s",
    analysis_type, design, nrow(data), paste(params$pk_parameters %||% "(none)", collapse = ", ")
  ), "DEBUG")

  # Route to appropriate analysis function
  results <- switch(analysis_type,
    "ABE" = perform_average_be(data, design, params),
    "RSABE" = perform_rsabe_placeholder(data, design, params),
    "ABEL" = perform_abel(data, design, params),
    # Default to ABE if unknown type
    perform_average_be(data, design, params)
  )
  
  # Add analysis type metadata to results
  results$analysis_type <- analysis_type
  results$analysis_method <- switch(analysis_type,
    "ABE" = "Average Bioequivalence",
    "RSABE" = "Reference-Scaled Average Bioequivalence", 
    "ABEL" = "Average Bioequivalence with Expanding Limits"
  )
  
  return(results)
}

#' Perform standard Average Bioequivalence (ABE) analysis
#' 
#' Standard BE analysis with fixed limits (typically 80-125%)
#' 
#' @param data Data frame with PK parameters
#' @param design Study design
#' @param params Analysis parameters
#' @return ABE analysis results
#' @export
perform_average_be <- function(data, design = "auto", params = list()) {
  
  bioeq_log("Performing Average Bioequivalence (ABE) analysis", "DEBUG")
  
  # Extract parameters with defaults
  alpha <- params$alpha_level %||% 0.05
  be_limits <- c(
    (params$be_limits$lower %||% 80) / 100,
    (params$be_limits$upper %||% 125) / 100
  )
  parameters <- params$pk_parameters %||% c("lnAUC0t", "lnAUC0inf", "lnCmax")
  anova_model <- params$anova_model %||% "fixed"
  anova_results <- params$anova_results %||% NULL
  welch_correction <- params$welch_correction %||% TRUE
  
  # Extract per-parameter BE limits (from ABE Advanced Options)
  be_limits_per_param <- params$be_limits_per_param %||% NULL
  
  # Use existing BE analysis functions
  results <- switch(design,
    "2x2x2" = be_crossover_2x2x2(data, alpha, be_limits, parameters, anova_model, anova_results, be_limits_per_param),
    "parallel" = be_parallel(data, alpha, be_limits, parameters, welch_correction, be_limits_per_param,
                             group_options = params$group_options),
    "replicate" = be_replicate(data, alpha, be_limits, parameters, anova_results = anova_results, be_limits_per_param = be_limits_per_param),
    "2x2x3" = be_replicate(data, alpha, be_limits, parameters, anova_results = anova_results, be_limits_per_param = be_limits_per_param),
    "2x2x4" = be_replicate(data, alpha, be_limits, parameters, anova_results = anova_results, be_limits_per_param = be_limits_per_param),
    stop("Unsupported study design for ABE: ", design)
  )
  
  # Add ABE-specific metadata
  results$be_method <- "ABE"
  results$limits_type <- "fixed"
  results$limits_justification <- "Standard regulatory limits (80.00% - 125.00%)"
  
  return(results)
}

#' Perform RSABE analysis
#' 
#' FDA Reference Scaled Average Bioequivalence
#' Supports two methods:
#'   - FDA Linearized Scaled Criterion (Howe UCB) — default
#'   - Non-Central TOST (ncTOST) — exact method
#' 
#' @param data Data frame with PK parameters
#' @param design Study design
#' @param params Analysis parameters (includes rsabe_method: "fda_linearized" or "nctost")
#' @return RSABE analysis results
#' @export
perform_rsabe_placeholder <- function(data, design = "auto", params = list()) {
  
  # Source the RSABE analysis module if perform_rsabe is not yet available
  if (!exists("perform_rsabe", mode = "function")) {
    # Try multiple paths (from different working directories)
    possible_paths <- c(
      "R/rsabe_analysis.R",
      "../R/rsabe_analysis.R",
      file.path(getwd(), "R", "rsabe_analysis.R")
    )

    sourced <- FALSE
    for (path in possible_paths) {
      if (file.exists(path)) {
        source(path)
        sourced <- TRUE
        break
      }
    }

    if (!sourced) {
      stop("RSABE analysis module not found. Expected at: R/rsabe_analysis.R")
    }
  }
  
  # Delegate to the RSABE engine
  perform_rsabe(data, design, params)
}

#' Perform ABEL analysis
#' 
#' EMA Average Bioequivalence with Expanding Limits using replicateBE package
#' Supports both Method A (ANOVA) and Method B (mixed model)
#' 
#' @param data Data frame with PK parameters (expects capitalized columns: Subject, Treatment, Period, Sequence)
#' @param design Study design  
#' @param params Analysis parameters (including abel_method: "A" or "B")
#' @return ABEL analysis results
#' @export
# Prepare data for replicateBE (expects lowercase: subject, period, sequence, treatment, PK)
# IMPORTANT: replicateBE requires the sequence string to use the SAME letters as the
# treatment column (e.g. treatment in {T,R} ⇒ sequence like "TRTR"/"RTRT").
# If the upstream Sequence column uses different codes (e.g. "ABAB"/"BABA"), info.design()
# cannot map sequence positions to treatments and method.A/B fails with
# "missing value where TRUE/FALSE needed".
#
# Strategy (handles partial-data subjects without dropping them):
#   1. For each unique value in the original Sequence column, look at any
#      subject in that group with a COMPLETE period set; reconstruct the
#      T/R-letter sequence from their ordered (Period, Treatment) pairs.
#   2. Map every subject (including those missing periods) to the canonical
#      sequence string of their group. This way a subject with only periods
#      1–2 in group "ABAB" still gets sequence="TRTR", which is what
#      replicateBE::info.design() needs.
rbe_replicate_data <- function(data, param_to_use) {
  .trt_chars <- as.character(data$Treatment)
  .subj_chr  <- as.character(data$Subject)
  .seq_orig  <- as.character(data$Sequence)
  .per_num   <- suppressWarnings(as.numeric(as.character(data$Period)))

  # periods-per-subject and full count
  .periods_per_subject <- tapply(.per_num, .subj_chr, function(p) length(unique(p)))
  .full_n_periods <- max(.periods_per_subject, na.rm = TRUE)

  # Build canonical mapping: orig-sequence-code -> "TRTR"-style string.
  # If the upstream Sequence column already uses Treatment-letter codes AND
  # has the correct length, USE IT AS-IS. Reconstructing from a single
  # subject's observed (period,treatment) pairs is unsafe when no subject
  # in the group has a complete period set (would yield truncated codes
  # like "RR" from incomplete RRT subjects → replicateBE then fails with
  # "the condition has length > 1").
  .trt_letters <- unique(.trt_chars)
  .canonical_map <- list()
  for (g in unique(.seq_orig)) {
    g_chars <- strsplit(as.character(g), "")[[1]]
    if (length(g_chars) == .full_n_periods &&
        all(g_chars %in% .trt_letters)) {
      .canonical_map[[g]] <- as.character(g)
      next
    }
    idx_g <- which(.seq_orig == g)
    subjs_g <- unique(.subj_chr[idx_g])
    # prefer a subject with all periods present
    chosen_subj <- NULL
    for (s in subjs_g) {
      if (isTRUE(.periods_per_subject[[s]] == .full_n_periods)) {
        chosen_subj <- s; break
      }
    }
    if (is.null(chosen_subj)) chosen_subj <- subjs_g[1]
    idx_s <- which(.subj_chr == chosen_subj)
    ord <- order(.per_num[idx_s])
    .canonical_map[[g]] <- paste(.trt_chars[idx_s][ord], collapse = "")
  }

  .new_sequence <- vapply(.seq_orig, function(g) .canonical_map[[g]], character(1))

  bioeq_log(sprintf("Sequence map (orig -> reconstructed T/R): %s",
                     paste0(names(.canonical_map), "->", unlist(.canonical_map), collapse = ", ")), "DEBUG")

  replicate_data <- data.frame(
    subject = as.factor(data$Subject),
    period = as.factor(data$Period),
    sequence = as.factor(.new_sequence),
    treatment = as.factor(data$Treatment),
    PK = as.numeric(data[[param_to_use]]),
    stringsAsFactors = FALSE
  )

  replicate_data
}

# Outlier detection for replicate designs, by replicateBE (ola = TRUE): studentized
# residuals of the Reference-only model, boxplot fence x IQR. Informational only:
# the BE analysis keeps all data. CVwR is replicateBE's recalculated value without
# the outlying subjects. The box plot is the PNG written by replicateBE, which it
# only draws when an outlier is found.
detect_replicate_outliers <- function(data, param_cols, fence = 2) {
  out_dir <- tempfile("outlier_")
  dir.create(out_dir)
  on.exit(unlink(out_dir, recursive = TRUE), add = TRUE)
  results <- list()
  for (p in param_cols) {
    base <- sub("^(ln|log)", "", p)
    col <- if (base %in% names(data)) base else p
    res <- tryCatch({
      rd <- rbe_replicate_data(data, col)
      # ln-only input: back-transform, replicateBE takes the raw scale
      if (col != base) rd$PK <- exp(rd$PK)
      rd <- rd[!is.na(rd$PK), ]
      # replicateBE takes residuals by row position: sort by subject and period
      rd <- rd[order(rd$subject, as.numeric(as.character(rd$period))), ]
      file <- paste0("ola_", base)
      utils::write.csv(rd, file.path(out_dir, paste0(file, ".csv")),
                       row.names = FALSE, quote = FALSE)
      # replicateBE closes its plot with dev.off(dev.list()["png"]), which fails
      # when another device is open and none is named "png" (the macOS default
      # is "quartz_off_screen"). The cairo type is named "png".
      open_devices <- grDevices::dev.list()
      bitmap_type <- if (capabilities("cairo")) options(bitmapType = "cairo")
      r <- tryCatch(
        replicateBE::method.A(
          path.in = paste0(out_dir, "/"), path.out = paste0(out_dir, "/"),
          file = file, ext = "csv", print = FALSE, details = TRUE,
          regulator = "EMA", ola = TRUE, fence = fence, plot.bxp = TRUE),
        finally = {
          for (d in setdiff(grDevices::dev.list(), open_devices)) grDevices::dev.off(d)
          if (!is.null(bitmap_type)) options(bitmap_type)
        })
      subj <- character(0)
      if ("outlier" %in% names(r) && !is.na(r[1, "outlier"])) {
        subj <- strsplit(as.character(r[1, "outlier"]), "|", fixed = TRUE)[[1]]
      }
      png_file <- file.path(out_dir, paste0(file, "_boxplot.png"))
      list(subjects = subj,
           sequences = as.character(rd$sequence[match(subj, as.character(rd$subject))]),
           cv_wr_without = if (length(subj)) r[1, "CVwR.rec(%)"],
           png = if (file.exists(png_file)) readBin(png_file, "raw", file.size(png_file)))
    }, error = function(e) {
      bioeq_log(sprintf("Outlier detection failed for %s: %s", base, e$message), "ERROR")
      list(error = e$message)
    })
    results[[base]] <- res
  }
  list(fence = fence, parameters = results)
}

# Subject-periods with no observed value (no rows, or every concentration / PK
# value blank), against all periods present in the dataset.
find_missing_periods <- function(data) {
  cols <- stats::setNames(names(data), tolower(names(data)))
  is_conc <- "concentration" %in% names(cols)
  if (!all(c("subject", "period") %in% names(cols))) {
    return(list(is_concentration = is_conc, applicable = FALSE, table = NULL))
  }
  subject <- as.character(data[[cols[["subject"]]]])
  period  <- as.character(data[[cols[["period"]]]])
  value_cols <- if (is_conc) cols[["concentration"]] else
    grep("^(ln|log)?(auc|cmax|tmax|pauc)", names(data), ignore.case = TRUE, value = TRUE)
  observed <- if (length(value_cols)) {
    Reduce(`|`, lapply(data[value_cols], function(v) !is.na(v) & as.character(v) != ""))
  } else rep(TRUE, nrow(data))

  natural <- function(x) x[order(suppressWarnings(as.numeric(x)), x)]
  periods <- natural(unique(period[!is.na(period)]))
  have <- unique(paste(subject, period, sep = "\r")[observed])
  seq_col <- if ("sequence" %in% names(cols)) as.character(data[[cols[["sequence"]]]])
  rows <- lapply(natural(unique(subject)), function(s) {
    miss <- periods[!paste(s, periods, sep = "\r") %in% have]
    if (!length(miss)) return(NULL)
    data.frame(Subject = s,
               Sequence = if (is.null(seq_col)) "\u2014" else seq_col[match(s, subject)],
               `Missing Period(s)` = paste(miss, collapse = ", "),
               check.names = FALSE, stringsAsFactors = FALSE)
  })
  list(is_concentration = is_conc, applicable = TRUE, table = do.call(rbind, rows))
}

# Second assessment with limits from CVwR without the outlying subjects
# (replicateBE L.rec/U.rec, CI.rec, GMR.rec, BE.rec). PE and CI are those of the
# main ABEL run (all data). The cap setting and the parameters selected for
# scaling match the main run; other parameters keep fixed limits and get none.
outlier_recalculated_assessment <- function(oa, ci_list, cap_input, eligible = "Cmax") {
  regulator <- abel_regulator(cap_input)$reg
  for (nm in names(oa$parameters)) {
    r <- oa$parameters[[nm]]
    ci <- ci_list[[nm]]
    if (is.null(r$cv_wr_without) || is.null(ci) || !toupper(nm) %in% toupper(eligible)) next
    lim <- as.numeric(PowerTOST::scABEL(CV = r$cv_wr_without / 100, regulator = regulator))
    dec <- abel_decision(ci$point_estimate, ci$ci_lower, ci$ci_upper, lim)
    oa$parameters[[nm]] <- c(r, list(limits_rec = 100 * lim), dec)
  }
  oa
}

# BE analysis refitted without each parameter's outlying subjects: same model
# and settings as the main run, so limits follow from the CVwR of the retained
# data. Parameters without outliers carry the main-run result.
outlier_excluded_analysis <- function(oa, data, design, params, main, anova_model,
                                      random_effects) {
  oa$ci_level <- 100 * (1 - 2 * params$alpha_level)
  for (nm in names(oa$parameters)) {
    removed <- oa$parameters[[nm]]$subjects
    res <- if (!length(removed)) main else tryCatch({
      keep <- data[!as.character(data$Subject) %in% removed, ]
      col <- params$pk_parameters[sub("^(ln|log)", "", params$pk_parameters) == nm][1]
      # Unscaled parameters are read from the log-scale model
      ln_col <- paste0("ln", nm)
      if (!ln_col %in% names(keep)) keep[[ln_col]] <- log(keep[[nm]])
      params$pk_parameters <- col
      params$anova_results <- perform_simple_anova(keep, ln_col, anova_model, random_effects,
                                                   alpha = 2 * params$alpha_level)
      perform_be_analysis_by_type(keep, "ABEL", design, params)
    }, error = function(e) {
      bioeq_log(sprintf("Analysis without outliers failed for %s: %s", nm, e$message), "ERROR")
      NULL
    })
    oa$parameters[[nm]]$excluded <- list(ci = res$confidence_intervals[[nm]],
                                         pass = res$be_conclusions[[nm]])
  }
  oa
}

# Results without the outlying subjects, one row per parameter
outlier_excluded_table <- function(oa) {
  rows <- lapply(names(oa$parameters), function(nm) {
    r <- oa$parameters[[nm]]
    ci <- r$excluded$ci
    na <- "\u2014"
    removed <- if (length(r$subjects)) paste(r$subjects, collapse = ", ") else "None"
    lim <- ci$limits_used
    data.frame(
      Parameter = nm, `Subjects Removed` = removed,
      N = if (is.null(ci$n_subjects)) na else as.character(ci$n_subjects),
      `Point Estimate` = if (is.null(ci)) na else sprintf("%.2f%%", ci$point_estimate),
      `CI Lower` = if (is.null(ci)) na else sprintf("%.2f%%", ci$ci_lower),
      `CI Upper` = if (is.null(ci)) na else sprintf("%.2f%%", ci$ci_upper),
      `BE Criteria` = if (is.null(lim)) na else sprintf("%.2f%% \u2013 %.2f%% (%s)", lim$lower, lim$upper,
        switch(lim$type, expanded = "expanded ABEL", nti = "NTI", "fixed")),
      `BE Status` = if (is.null(r$excluded$pass)) na else if (isTRUE(r$excluded$pass)) "PASS" else "FAIL",
      check.names = FALSE, stringsAsFactors = FALSE)
  })
  tab <- do.call(rbind, rows)
  names(tab) <- sub("^CI ", sprintf("%g%% CI ", oa$ci_level), names(tab))
  tab
}

# One row per parameter, shared by the results tab, report and export
outlier_summary_table <- function(oa) {
  rows <- lapply(names(oa$parameters), function(nm) {
    r <- oa$parameters[[nm]]
    found <- if (!is.null(r$error)) paste("Not available:", r$error)
             else if (length(r$subjects) == 0) "None"
             else paste(sprintf("%s (%s)", r$subjects, r$sequences), collapse = ", ")
    verdict <- function(x) if (is.null(x)) "\u2014" else if (x) "pass" else "fail"
    data.frame(`PK Parameter` = nm, `Outlying Subjects (Sequence)` = found,
               `CVwR without Outliers (%)` = if (is.null(r$cv_wr_without)) "\u2014"
                                             else sprintf("%.2f", r$cv_wr_without),
               `Recalculated Limits (%)` = if (is.null(r$limits_rec)) "\u2014"
                                           else sprintf("%.2f \u2013 %.2f", r$limits_rec[1], r$limits_rec[2]),
               CI = verdict(r$ci_pass), GMR = verdict(r$gmr_pass), BE = verdict(r$be_pass),
               check.names = FALSE, stringsAsFactors = FALSE)
  })
  do.call(rbind, rows)
}

# ---------------------------------------------------------------------------
# ABEL helpers shared by the replicateBE path and abel_bioeq_engine()
# ---------------------------------------------------------------------------

# Regulatory settings for the cap selector. "none" = EMA switching CV (30%)
# and regulatory constant (0.760) without the 50% cap on CVwR. replicateBE only
# knows EMA/HC/GCC, so for "none" it is run as EMA (the CI and CVwR do not
# depend on the regulator) and the limits/decision are recomputed here.
abel_regulator <- function(cap_input) {
  cap_input <- cap_input %||% "50"
  code <- switch(cap_input, "none" = "EMA", "50" = "EMA", "HC" = "HC", "fixed" = "GCC", "EMA")
  reg <- if (identical(cap_input, "none")) {
    PowerTOST::reg_const("USER", r_const = 0.760, CVswitch = 0.3, CVcap = Inf)
  } else code
  list(code = code, reg = reg, uncapped = identical(cap_input, "none"))
}

# ABEL decision as in replicateBE: CI limits and PE rounded to 2 decimals;
# CI within the (expanded) limits and PE within 80.00-125.00%.
abel_decision <- function(pe_pct, lo_pct, hi_pct, lim_ratio) {
  ci_pass <- round(lo_pct, 2) >= 100 * lim_ratio[1] && round(hi_pct, 2) <= 100 * lim_ratio[2]
  gmr_pass <- round(pe_pct, 2) >= 80 && round(pe_pct, 2) <= 125
  list(ci_pass = ci_pass, gmr_pass = gmr_pass, be_pass = ci_pass && gmr_pass)
}

# Replace the limit columns and CI/BE verdicts of a replicateBE result row.
.abel_set_limits <- function(row, lim) {
  row <- row[, setdiff(names(row), c("L(%)", "U(%)", "BE.lo(%)", "BE.hi(%)")), drop = FALSE]
  scaled <- !isTRUE(all.equal(lim, c(0.8, 1.25)))
  row[[if (scaled) "L(%)" else "BE.lo(%)"]] <- 100 * lim[1]
  row[[if (scaled) "U(%)" else "BE.hi(%)"]] <- 100 * lim[2]
  dec <- abel_decision(row[1, "PE(%)"], row[1, "CL.lo(%)"], row[1, "CL.hi(%)"], lim)
  row$CI <- if (dec$ci_pass) "pass" else "fail"
  row$GMR <- if (dec$gmr_pass) "pass" else "fail"
  row$BE <- if (dec$be_pass) "pass" else "fail"
  row
}

# ---------------------------------------------------------------------------
# ABEL computed by BioEQ (used when Group is in the model; replicateBE has no
# group term). Same steps as replicateBE::method.A()/method.B():
#   CI     : treatment contrast of the BE model from perform_simple_anova()
#            (fixed = Method A; nlme / Satterthwaite / Kenward-Roger = Method B)
#   CVwR   : Reference data only, Sequence + Subject(Sequence) + Period
#            (with Group: Period(Group)); CVwT likewise on Test data
#   Limits : PowerTOST::scABEL(CVwR, regulator)
#   BE     : CI (rounded to 2 decimals) within the limits and PE within
#            80.00-125.00%
#   Outliers (optional): boxplot of studentized residuals of the Reference
#            model, CVwR recalculated without those subjects (reported only,
#            as in the replicateBE path)
# Returns the replicateBE-style result row plus the pieces perform_abel() uses.
# ---------------------------------------------------------------------------
abel_bioeq_engine <- function(param_anova, alpha = 0.05, regulator = "EMA",
                              design_type = NA_character_) {
  if (is.null(param_anova) || !is.null(param_anova$error)) {
    stop("ANOVA results for this parameter are not available: ", param_anova$error %||% "")
  }
  b <- param_anova$treatment_coef; se <- param_anova$treatment_se
  df <- param_anova$residual_df
  if (any(is.na(c(b, se, df))) || df <= 0) stop("Treatment contrast could not be estimated.")
  q <- stats::qt(1 - alpha, df)
  pe <- exp(b); lo <- exp(b - q * se); hi <- exp(b + q * se)

  vd <- param_anova$variability_data
  yc <- param_anova$parameter
  rep_info <- compute_replicate_intra_subject_variability(
    param_anova$model, is_log_scale = TRUE, data = vd, y_col = yc)
  if (is.null(rep_info) || is.na(rep_info$s2_wR)) {
    stop("CVwR could not be estimated (no subject has two Reference administrations).")
  }
  cvwr <- rep_info$cv_wR / 100
  cvwt <- if (!is.na(rep_info$s2_wT)) rep_info$cv_wT / 100 else NA_real_
  lim <- as.numeric(PowerTOST::scABEL(CV = cvwr, regulator = regulator))

  r2 <- function(x) round(100 * x, 2)
  ci_pass  <- r2(lo) >= 100 * lim[1] && r2(hi) <= 100 * lim[2]
  gmr_pass <- r2(pe) >= 80 && r2(pe) <= 125
  be_pass  <- ci_pass && gmr_pass

  subj_rep <- function(lvl) {
    if (is.null(vd)) return(NA_integer_)
    t <- table(as.character(vd$subj[as.character(vd$drug) == lvl & is.finite(vd[[yc]])]))
    sum(t >= 2)
  }
  row <- data.frame(
    Design = design_type, Method = if (identical(param_anova$anova_method, "fixed")) "A" else "B",
    n = param_anova$n_subjects, nTT = subj_rep(rep_info$test_label), nRR = subj_rep(rep_info$ref_label),
    alpha = alpha, DF = df,
    `CVwT(%)` = 100 * cvwt, `CVwR(%)` = 100 * cvwr,
    swT = sqrt(rep_info$s2_wT), swR = sqrt(rep_info$s2_wR),
    sw.ratio = sqrt(rep_info$s2_wT) / sqrt(rep_info$s2_wR),
    `L(%)` = 100 * lim[1], `U(%)` = 100 * lim[2],
    `CL.lo(%)` = 100 * lo, `CL.hi(%)` = 100 * hi, `PE(%)` = 100 * pe,
    CI = if (ci_pass) "pass" else "fail", GMR = if (gmr_pass) "pass" else "fail",
    BE = if (be_pass) "pass" else "fail",
    check.names = FALSE, stringsAsFactors = FALSE)
  if (isTRUE(all.equal(lim, c(0.8, 1.25)))) {
    names(row)[names(row) == "L(%)"] <- "BE.lo(%)"; names(row)[names(row) == "U(%)"] <- "BE.hi(%)"
  }
  list(row = row, pe = 100 * pe, lo = 100 * lo, hi = 100 * hi, df = df,
       cv_wr = 100 * cvwr, cv_wt = 100 * cvwt, limits = 100 * lim,
       be_pass = be_pass, rep_info = rep_info)
}

perform_abel <- function(data, design = "auto", params = list()) {
  
  # Derive replicateBE method from ANOVA model selection
  # Fixed Effects → Method A (linear model)
  # Mixed Effects (nlme/Satterthwaite/Kenward-Roger) → Method B with appropriate DF
  anova_model <- params$anova_model %||% "fixed"
  
  # Determine method and DF approximation
  # replicateBE::method.B() option parameter:
  #   1 = lmerTest with Satterthwaite DF
  #   2 = nlme::lme (SAS DDFM=CONTAIN equivalent) — default
  #   3 = lmerTest with Kenward-Roger DF
  if (anova_model == "fixed") {
    use_method_a <- TRUE
    method_label <- "Method A (ANOVA/Linear Model)"
    df_method <- NULL  # Not used for Method A
  } else {
    use_method_a <- FALSE
    if (grepl("satterthwaite", anova_model, ignore.case = TRUE)) {
      df_method <- 1  # lmerTest Satterthwaite DF
      method_label <- "Method B (Satterthwaite DF, option=1)"
    } else if (grepl("kenward", anova_model, ignore.case = TRUE)) {
      df_method <- 3  # lmerTest Kenward-Roger DF
      method_label <- "Method B (Kenward-Roger DF, option=3)"
    } else {
      # Default for "nlme" or other mixed models
      df_method <- 2  # nlme::lme (SAS CONTAIN equivalent)
      method_label <- "Method B (nlme, SAS CONTAIN DF, option=2)"
    }
  }
  
  bioeq_log(sprintf("Performing ABEL analysis using replicateBE::%s (model=%s)", method_label, anova_model), "DEBUG")

  # Extract parameters
  alpha <- params$alpha_level %||% 0.05
  parameters <- params$pk_parameters %||% c("Cmax", "AUC0t", "AUC0inf")

  # User-selected eligibility: which base parameters are evaluated for expanded limits.
  # All other parameters use fixed 80–125% limits regardless of CVwR.
  # This is independent of the CVwR cap (set via abel_upper_cap) and the ANOVA model.
  abel_eligible_params <- params$abel_eligible_params %||% c("Cmax")
  abel_eligible_upper <- toupper(abel_eligible_params)
  bioeq_log(sprintf("ABEL-eligible parameters (user-selected): %s",
                     paste(abel_eligible_params, collapse = ", ")), "DEBUG")
  
  # Helper: determine if a parameter is in the user-selected ABEL-eligible list.
  is_abel_eligible <- function(param_name, eligible = abel_eligible_upper) {
    # Normalize: strip ln/log prefix to get base parameter
    base <- sub("^(ln|log)", "", param_name, ignore.case = TRUE)
    base_upper <- toupper(base)
    return(base_upper %in% eligible)
  }
  
  # Also used for unscaled parameters and the run summary
  abel_regulator_code <- abel_regulator(params$abel_upper_cap)$code

  # Detect replicate design
  design_info <- detect_replicate_design(data)
  
  if (!design_info$is_replicate) {
    stop("ABEL analysis requires a replicate design (2x2x3, 2x2x4, or Balaam 2x4x2). Detected: ", design_info$design_type)
  }
  
  # Verify required columns exist (capitalized)
  required_cols <- c("Subject", "Period", "Sequence", "Treatment")
  missing_cols <- setdiff(required_cols, names(data))
  if (length(missing_cols) > 0) {
    stop("Missing required columns: ", paste(missing_cols, collapse = ", "))
  }
  
  # Analyze each parameter
  all_results <- list()
  ci_list <- list()
  conclusion_list <- list()
  processed_params <- c()  # Track which base parameters we've already processed

  # Group in the model -> BioEQ computes ABEL itself (replicateBE has no group
  # term). params$abel_engine = "bioeq" forces it without Group (validation).
  group_col <- intersect(c("Group", "group"), names(data))[1]
  data_has_groups <- !is.na(group_col) &&
    length(unique(stats::na.omit(data[[group_col]]))) > 1
  use_group_model <- data_has_groups && isTRUE(params$group_options$include_group)
  use_bioeq_engine <- use_group_model || identical(params$abel_engine, "bioeq")
  if (use_bioeq_engine) {
    method_label <- paste0(
      if (use_method_a) "Method A (fixed effects)" else switch(as.character(df_method),
        "1" = "Method B (Satterthwaite DF)", "3" = "Method B (Kenward-Roger DF)",
        "Method B (nlme, SAS CONTAIN DF)"),
      if (use_group_model) ", Group in model" else "")
  }
  
  for (param in parameters) {
    
    # Determine whether to use non-log or log-transformed data
    # Priority: Non-log data > Log-transformed data
    # Detection: Check if parameter starts with "ln" or "log"
    
    is_log_param <- grepl("^(ln|log)", param, ignore.case = TRUE)
    
    # Extract base parameter name for tracking duplicates
    if (is_log_param) {
      base_param_name <- sub("^(ln|log)", "", param, ignore.case = TRUE)
    } else {
      base_param_name <- param
    }
    
    # Check if we've already processed this base parameter
    if (base_param_name %in% processed_params) {
      bioeq_log(sprintf("Skipping '%s' - already processed as '%s'", param, base_param_name), "DEBUG")
      next
    }

    # If this is a log parameter, check if non-log version exists
    if (is_log_param) {
      # Extract base parameter name (e.g., "Cmax" from "lnCmax")
      base_param <- sub("^(ln|log)", "", param, ignore.case = TRUE)

      if (base_param %in% names(data)) {
        # Non-log version exists - use that instead
        bioeq_log(sprintf("Found non-log version '%s' for '%s' - using non-log data (replicateBE will log-transform)",
                           base_param, param), "DEBUG")
        param_to_use <- base_param
        data_is_logged <- FALSE
      } else {
        # Only log version available - use it
        bioeq_log(sprintf("Only log-transformed '%s' available - using pre-logged data", param), "DEBUG")
        param_to_use <- param
        data_is_logged <- TRUE
      }
    } else {
      # This is a non-log parameter
      # Check if log version exists and warn if both present
      log_versions <- c(paste0("ln", param), paste0("log", param), paste0("Log", param))
      found_log <- log_versions[log_versions %in% names(data)]

      if (length(found_log) > 0 && param %in% names(data)) {
        # Both exist - prefer non-log
        bioeq_log(sprintf("Using non-log '%s' (ignoring log version: %s)",
                           param, paste(found_log, collapse = ", ")), "DEBUG")
        param_to_use <- param
        data_is_logged <- FALSE
      } else if (length(found_log) > 0) {
        # Only log version exists
        bioeq_log(sprintf("Non-log '%s' not found, using log-transformed version '%s'",
                           param, found_log[1]), "DEBUG")
        param_to_use <- found_log[1]
        data_is_logged <- TRUE
      } else if (param %in% names(data)) {
        # Only non-log exists
        param_to_use <- param
        data_is_logged <- FALSE
      } else {
        # Neither exists
        bioeq_log(sprintf("Parameter %s not found in data - skipping", param), "WARNING")
        next
      }
    }

    # Check if the parameter exists in data
    if (!param_to_use %in% names(data)) {
      bioeq_log(sprintf("Parameter %s not found in data - skipping", param_to_use), "WARNING")
      next
    }
    
    # Mark this base parameter as processed
    processed_params <- c(processed_params, base_param_name)
    
    # =====================================================================
    # Per-parameter routing: Determine if this param gets ABEL or fixed ABE
    # =====================================================================
    use_abel_for_param <- is_abel_eligible(base_param_name)
    
    if (!use_abel_for_param) {
      # ---------------------------------------------------------------
      # NON-ELIGIBLE: Use standard ABE with fixed 80-125% limits
      # (e.g., AUC parameters under EMA, AUC0inf under HC)
      # ---------------------------------------------------------------
      bioeq_log(sprintf("%s: not eligible for ABEL scaling under %s - using fixed ABE limits (80-125%%)",
                        base_param_name, paste(abel_eligible_params, collapse = "+")), "DEBUG")
      
      tryCatch({
        # Use the ANOVA results already computed for this parameter
        anova_res_for_param <- params$anova_results
        
        # Try to find results for this param (log-transformed)
        ln_param <- paste0("ln", base_param_name)
        param_anova <- NULL
        if (!is.null(anova_res_for_param)) {
          if (!is.null(anova_res_for_param[[ln_param]])) {
            param_anova <- anova_res_for_param[[ln_param]]
          } else if (!is.null(anova_res_for_param[[base_param_name]])) {
            param_anova <- anova_res_for_param[[base_param_name]]
          }
        }
        
        if (!is.null(param_anova) && !is.null(param_anova$treatment_coef) &&
            !is.na(param_anova$treatment_coef)) {
          # Recompute CIs from model coefficients using the same Wald approach as
          # extract_be_from_anova(), ensuring the BE decision is consistent regardless
          # of which ANOVA model was used (lm confint vs nlme profile likelihood)
          treatment_diff_abel <- param_anova$treatment_coef
          treatment_se_abel   <- param_anova$treatment_se
          df_val              <- param_anova$residual_df

          if (!is.null(treatment_se_abel) && !is.na(treatment_se_abel) &&
              !is.null(df_val) && !is.na(df_val) && df_val > 0) {
            t_crit    <- qt(1 - alpha, df_val)  # one-sided TOST alpha=0.05 -> qt(0.95,df) -> 90% CI
            pe        <- 100 * exp(treatment_diff_abel)
            ci_lo_val <- 100 * exp(treatment_diff_abel - t_crit * treatment_se_abel)
            ci_hi_val <- 100 * exp(treatment_diff_abel + t_crit * treatment_se_abel)
          } else {
            # Fallback to stored values if coefficient SE is unavailable
            pe        <- param_anova$pe_estimate
            ci_lo_val <- param_anova$ci_lower
            ci_hi_val <- param_anova$ci_upper
          }
          
          # Fixed limits for non-scaling parameters
          fixed_lower <- 80.0
          fixed_upper <- 125.0
          
          be_pass <- isTRUE(be_within_limits(ci_lo_val, ci_hi_val, fixed_lower, fixed_upper))
          
          ci_list[[base_param_name]] <- list(
            parameter = base_param_name,
            point_estimate = pe,
            ci_lower = ci_lo_val,
            ci_upper = ci_hi_val,
            confidence_level = (1 - 2 * alpha) * 100,
            geometric_mean_ratio = pe / 100,
            within_limits = be_pass,
            # Fixed limits - no scaling
            cv_wr = NA,
            scaled_lower_limit = fixed_lower,
            scaled_upper_limit = fixed_upper,
            limits_used = list(lower = fixed_lower, upper = fixed_upper, type = "fixed"),
            method = "ABE (fixed 80-125% limits — parameter not selected for ABEL scaling)",
            standard_error = treatment_se_abel,
            regulator = abel_regulator_code,
            degrees_freedom = df_val,
            cv_wt = NA,
            n_subjects = length(unique(data$Subject)),
            sw_test = NA,
            sw_reference = NA,
            sw_ratio = NA
          )
          
          all_results[[base_param_name]] <- list(
            model = NULL,
            anova = param_anova$anova,
            anova_comprehensive = param_anova$anova_comprehensive,  # For Type III SS display
            subj_seq_analysis = param_anova$subj_seq_analysis,       # For second ANOVA table
            type3_ss = param_anova$type3_ss,
            treatment_coef = param_anova$treatment_coef,
            treatment_se = param_anova$treatment_se,
            residual_mse = param_anova$residual_mse,
            residual_df = df_val,
            n_observations = param_anova$n_observations,
            anova_method = param_anova$anova_method %||% "fixed",
            pe_estimate = pe,
            ci_lower = ci_lo_val,
            ci_upper = ci_hi_val,
            cv_wr_percent = NA,
            cv_wt_percent = NA,
            data_was_logged = TRUE,
            abel_routing = "fixed_abe"
          )
          
          conclusion_list[[base_param_name]] <- be_pass

          bioeq_log(sprintf("%s (ABE): PE=%.2f%%, CI [%.2f%%, %.2f%%], Limits [%.1f%%, %.1f%%], BE=%s",
                             base_param_name, pe, ci_lo_val, ci_hi_val, fixed_lower, fixed_upper,
                             ifelse(be_pass, "Pass", "Fail")), "DEBUG")
        } else {
          bioeq_log(sprintf("%s: No ANOVA results available - skipping", base_param_name), "WARNING")
        }
      }, error = function(e) {
        bioeq_log(sprintf("Error processing %s (ABE fallback): %s", base_param_name, e$message), "ERROR")
      })
      
      next  # Skip to next parameter
    }
    
    # =====================================================================
    # ABEL-ELIGIBLE: Route through replicateBE for scaled limits
    # =====================================================================
    bioeq_log(sprintf("%s: eligible for ABEL scaling (user-selected)", base_param_name), "DEBUG")

    if (use_bioeq_engine) {
      tryCatch({
        reg <- abel_regulator(params$abel_upper_cap)
        abel_regulator_code <- reg$code
        ln_param <- paste0("ln", base_param_name)
        param_anova <- params$anova_results[[ln_param]] %||% params$anova_results[[base_param_name]]
        # HC requires Method B (as in the replicateBE path)
        anova_used <- if (use_method_a) "fixed" else switch(as.character(df_method),
          "1" = "satterthwaite", "3" = "kenward-roger", "nlme")
        if (abel_regulator_code == "HC" && anova_used == "fixed") {
          anova_used <- "nlme"
          method_label <- paste0("Method B (nlme, SAS CONTAIN DF; required for HC)",
                                 if (use_group_model) ", Group in model" else "")
        }
        if (is.null(param_anova) || !identical(param_anova$anova_method, anova_used)) {
          refit_data <- data
          if (!ln_param %in% names(refit_data)) {
            refit_data[[ln_param]] <- if (data_is_logged) as.numeric(refit_data[[param_to_use]])
                                      else log(as.numeric(refit_data[[param_to_use]]))
          }
          param_anova <- perform_simple_anova(
            refit_data, ln_param, anova_used, "(1|subject)",
            include_group = use_group_model,
            include_group_treatment_interaction = isTRUE(params$group_options$assess_interaction),
            alpha = 2 * alpha,
            include_group_treatment_in_model = isTRUE(params$group_options$interaction_in_model))[[ln_param]]
        }
        eng <- abel_bioeq_engine(param_anova, alpha = alpha, regulator = reg$reg,
                                 design_type = design_info$design_type)
        lim_lo <- eng$limits[1]; lim_hi <- eng$limits[2]
        ci_list[[base_param_name]] <- list(
          parameter = base_param_name,
          point_estimate = eng$pe, ci_lower = eng$lo, ci_upper = eng$hi,
          confidence_level = (1 - 2 * alpha) * 100,
          uncapped = reg$uncapped,
          geometric_mean_ratio = eng$pe / 100,
          within_limits = eng$be_pass,
          cv_wr = eng$cv_wr,
          scaled_lower_limit = lim_lo, scaled_upper_limit = lim_hi,
          limits_used = list(lower = lim_lo, upper = lim_hi,
                             type = if (lim_lo < 80 || lim_hi > 125) "expanded" else "fixed"),
          method = method_label, regulator = abel_regulator_code,
          degrees_freedom = eng$df, cv_wt = eng$cv_wt,
          n_subjects = param_anova$n_subjects,
          standard_error = param_anova$treatment_se,
          sw_test = eng$row$swT, sw_reference = eng$row$swR, sw_ratio = eng$row$sw.ratio
        )
        all_results[[base_param_name]] <- c(
          param_anova[setdiff(names(param_anova), c("pe_estimate", "ci_lower", "ci_upper", "anova_method"))],
          list(
            pe_estimate = eng$pe, ci_lower = eng$lo, ci_upper = eng$hi,
            cv_wr_percent = eng$cv_wr, cv_wt_percent = eng$cv_wt,
            replicatebe_output = eng$row,
            abel_engine = "BioEQ",
            # Same naming as the replicateBE path (display keys off these)
            anova_method = switch(anova_used, "fixed" = "lm", "nlme" = "nlme", "lmerTest"),
            df_method = switch(anova_used, "fixed" = NA, "nlme" = 2, "satterthwaite" = 1, "kenward-roger" = 3),
            df_method_label = switch(anova_used, "fixed" = NA, "nlme" = "nlme/SAS CONTAIN",
                                     "satterthwaite" = "Satterthwaite", "kenward-roger" = "Kenward-Roger"),
            data_was_logged = TRUE,
            n_wR = eng$row$nRR, n_wT = eng$row$nTT
          ))
        conclusion_list[[base_param_name]] <- eng$be_pass
      }, error = function(e) {
        bioeq_log(sprintf("Error analyzing %s (ABEL, BioEQ engine): %s", param, e$message), "ERROR")
      })
      next
    }
    
    tryCatch({
      replicate_data <- rbe_replicate_data(data, param_to_use)

      # Remove any rows with missing PK values
      replicate_data <- replicate_data[!is.na(replicate_data$PK), ]

      # Sanity: report any subjects with partial data — kept (replicateBE handles
      # unbalanced subject×period via its mixed/fixed-effects models).
      .periods_kept <- tapply(replicate_data$period, replicate_data$subject,
                              function(p) length(unique(p)))
      .partial_subj <- names(.periods_kept)[.periods_kept < max(.periods_kept)]
      if (length(.partial_subj) > 0) {
        bioeq_log(sprintf(
          "%d subject(s) with partial periods retained (replicateBE handles unbalanced data): %s",
          length(.partial_subj), paste(.partial_subj, collapse = ", ")), "DEBUG")
      }

      bioeq_log(sprintf("Reconstructed sequence levels: %s (n=%d rows, %d subjects)",
                         paste(levels(replicate_data$sequence), collapse = ", "),
                         nrow(replicate_data),
                         length(unique(as.character(replicate_data$subject)))), "DEBUG")

      if (nrow(replicate_data) == 0) {
        stop("No valid data for parameter ", param_to_use)
      }
      
      # Call replicateBE method (A or B) for ABEL (EMA method)
      # Method A: ANOVA-based approach (default)
      # Method B: Mixed model approach with subjects as random effect
      # NOTE: Write to temp CSV and read from file (required for file-based params)
      temp_dir <- tempdir()
      temp_file <- file.path(temp_dir, paste0("abel_temp_", param_to_use))
      write.csv(replicate_data, paste0(temp_file, ".csv"), row.names = FALSE, quote = FALSE)

      bioeq_log(sprintf(
        "Wrote %s.csv - %d rows, PK range [%.2f, %.2f], using %s data",
        temp_file, nrow(replicate_data),
        min(replicate_data$PK, na.rm = TRUE), max(replicate_data$PK, na.rm = TRUE),
        ifelse(data_is_logged, "pre-logged", "non-log")), "DEBUG")


      # Get ABEL-specific parameters from params (with defaults)
      # The cap selector directly chooses the replicateBE regulator code:
      #   "50"    -> EMA   (CVwR cap at 50% -> limits 69.84% – 143.19%)
      #   "none"  -> EMA   (no explicit cap; replicateBE applies EMA logic)
      #   "HC"    -> HC    (CVwR cap at 57.4% -> limits 66.67% – 150.0%)
      #   "fixed" -> GCC   (fixed widened limits 75.00% – 133.33%)
      abel_cap_input <- if (!is.null(params$abel_upper_cap)) params$abel_upper_cap else "50"
      reg <- abel_regulator(abel_cap_input)
      abel_regulator_code <- reg$code
      
      
      bioeq_log(sprintf("ABEL settings: Cap=%s -> replicateBE regulator=%s ",
                        abel_cap_input, abel_regulator_code), "DEBUG")

      # replicateBE::method.A() does NOT support regulator="HC" — only method.B() does.
      # If user selected HC + Fixed Effects, auto-fall back to method.B(option=2) (nlme/SAS CONTAIN),
      # which is the closest equivalent to a linear/ANOVA model for HC.
      if (use_method_a && abel_regulator_code == "HC") {
        bioeq_log("HC regulator requires replicateBE::method.B() - auto-switching to Method B (option=2, nlme/SAS CONTAIN DF)", "WARNING")
        use_method_a <- FALSE
        df_method <- 2
        method_label <- "Method B (HC-required, nlme/SAS CONTAIN DF, option=2)"
      }
      
      # Call appropriate replicateBE method based on ANOVA model selection
      if (use_method_a) {
        # Method A: Linear model (ANOVA-based)
        abel_result <- tryCatch({
          replicateBE::method.A(
            path.in = temp_dir,
            file = basename(temp_file),
            ext = "csv",
            print = FALSE,
            details = TRUE,
            alpha = alpha,
            regulator = abel_regulator_code,  # Regulator: EMA, HC, or GCC
            logtrans = !data_is_logged,  # Only log-transform if data is NOT already logged
          )
        }, error = function(e) {
          bioeq_log(sprintf("replicateBE::method.A() failed for %s: %s", param, e$message), "ERROR")
          stop(e)
        })
      } else {
        # Method B: Mixed effects model with specified DF approximation
        # The 'option' parameter must be numeric: 1=Satterthwaite, 2=nlme/SAS, 3=Kenward-Roger
        bioeq_log(sprintf("Method B option=%d (%s)", df_method,
                          switch(as.character(df_method), "1"="Satterthwaite", "2"="nlme/SAS CONTAIN", "3"="Kenward-Roger")), "DEBUG")
        abel_result <- tryCatch({
          replicateBE::method.B(
            path.in = temp_dir,
            file = basename(temp_file),
            ext = "csv",
            print = FALSE,
            details = TRUE,
            alpha = alpha,
            regulator = abel_regulator_code,  # Regulator: EMA, HC, or GCC
            logtrans = !data_is_logged,  # Only log-transform if data is NOT already logged
            option = df_method           # DF approximation: 1=Satterthwaite, 2=nlme, 3=KR
          )
        }, error = function(e) {
          bioeq_log(sprintf("replicateBE::method.B(option=%d) failed for %s: %s", df_method, param, e$message), "ERROR")
          stop(e)
        })
      }
      # EMA without cap: replicateBE ran as EMA; limits and decision from the
      # uncapped settings (same rounding rules as replicateBE).
      if (reg$uncapped) {
        abel_result <- .abel_set_limits(
          abel_result, as.numeric(PowerTOST::scABEL(CV = abel_result[1, "CVwR(%)"] / 100,
                                                    regulator = reg$reg)))
      }

      # Clean up temp file
      unlink(paste0(temp_file, ".csv"))
      
      # Extract key results from the data frame (single row)
      # Use row/column indexing: result[1, "column_name"]
      pe <- abel_result[1, "PE(%)"]  # Point estimate as percentage
      ci_lower <- abel_result[1, "CL.lo(%)"]  # Lower CI limit as percentage
      ci_upper <- abel_result[1, "CL.hi(%)"]  # Upper CI limit as percentage
      
      # ABEL-specific values
      cv_wr <- abel_result[1, "CVwR(%)"]  # CV% for reference (already in %)

      # Scaled limits — replicateBE returns these as L(%) / U(%) ONLY when ABEL
      # actually widened the limits (i.e. CVwR > 30%). When CVwR <= 30% no
      # scaling is applied and replicateBE instead reports the fixed limits in
      # BE.lo(%) / BE.hi(%). Handle BOTH layouts so the BE call doesn't blow
      # up with "missing value where TRUE/FALSE needed" downstream.
      .pick_col <- function(row, names_) {
        for (n in names_) if (n %in% names(row)) {
          v <- row[[n]]
          if (!is.null(v) && !all(is.na(v))) return(v)
        }
        NA_real_
      }
      scaled_lower <- .pick_col(abel_result[1, ], c("L(%)", "BE.lo(%)"))
      scaled_upper <- .pick_col(abel_result[1, ], c("U(%)", "BE.hi(%)"))
      # Fallback to standard fixed limits if neither set was populated.
      if (is.na(scaled_lower)) scaled_lower <- 80
      if (is.na(scaled_upper)) scaled_upper <- 125
      
      # BE conclusion
      be_pass <- abel_result[1, "BE"] == "pass"

      # ---------------------------------------------------------------
      # Independent ANOVA table for display (replicateBE itself does not
      # expose the SS decomposition). Reuse fit_rsabe_model() — verified
      # to reproduce replicateBE's own PE/CI exactly for both Method A
      # (fixed) and Method B (mixed) on real 4x4 replicate data — fitting
      # the same y ~ seq + subj:seq + prd + drug (fixed) or
      # y ~ seq + prd + drug, random=~1|subj (mixed) model on log-scale PK.
      # ---------------------------------------------------------------
      log_col <- ".log_pk_for_anova"
      anova_input <- data
      anova_input[[log_col]] <- if (data_is_logged) {
        as.numeric(data[[param_to_use]])
      } else {
        log(as.numeric(data[[param_to_use]]))
      }
      real_anova <- tryCatch({
        fit_rsabe_model(anova_input, log_col, anova_model = if (use_method_a) "fixed" else "nlme",
                        alpha = alpha)
      }, error = function(e) {
        bioeq_log(sprintf("Could not fit independent ANOVA model for %s: %s", base_param_name, e$message), "WARNING")
        NULL
      })

      # ---------------------------------------------------------------
      # Reference-only (and Test-only) ANOVA — the same intra-subject-variance
      # step RSABE uses (compute_reference_anova_variance(), Sequence +
      # Subject(Sequence) + Period fit only on subjects with >= 2 periods of
      # that treatment). replicateBE's own CVwR/CVwT above remain the
      # authoritative numbers (replicateBE is the validated, published EMA
      # Method A/B implementation) — this is purely a cross-check + the
      # actual ANOVA table for display, since replicateBE's method.A()/
      # method.B() don't expose their internal SS decomposition. If the two
      # disagree beyond rounding, that's flagged rather than silently
      # overriding replicateBE's number.
      refvar_result <- tryCatch({
        compute_reference_anova_variance(anova_input, log_col)
      }, error = function(e) {
        bioeq_log(sprintf("Could not fit reference-only ANOVA for %s: %s", base_param_name, e$message), "WARNING")
        NULL
      })
      if (!is.null(refvar_result) && !is.na(refvar_result$cv_wR)) {
        cv_wr_check <- abel_result[1, "CVwR(%)"]
        if (!is.na(cv_wr_check) && abs(refvar_result$cv_wR - cv_wr_check) > 0.05) {
          bioeq_log(sprintf(
            "Reference-only-ANOVA CVwR (%.4f%%) disagrees with replicateBE's CVwR (%.4f%%) for %s - using replicateBE's (authoritative)",
            refvar_result$cv_wR, cv_wr_check, base_param_name), "WARNING")
        }
      }

      # Extract ANOVA-related information from replicateBE output
      # These will be used to populate ANOVA results display
      anova_df <- abel_result[1, "DF"]  # Degrees of freedom
      cv_wt <- abel_result[1, "CVwT(%)"]  # CV% for test
      n_total <- abel_result[1, "n"]  # Total subjects
      n_tt <- abel_result[1, "nTT"]  # Subjects with both test treatments
      n_rr <- abel_result[1, "nRR"]  # Subjects with both reference treatments
      sw_t <- abel_result[1, "swT"]  # Within-subject SD for test
      sw_r <- abel_result[1, "swR"]  # Within-subject SD for reference
      sw_ratio <- abel_result[1, "sw.ratio"]  # Ratio of within-subject SDs
      
      # Convert percentages back to ratios for display consistency
      gmr <- pe / 100
      ci_lo <- ci_lower / 100
      ci_hi <- ci_upper / 100
      limit_lo <- scaled_lower / 100
      limit_hi <- scaled_upper / 100
      
      # Store confidence interval as LIST (matching ABE format)
      # Must match structure from extract_be_from_anova for compatibility with results display
      # Use method_label from ANOVA model determination above
      # Store under BASE parameter name to avoid duplicates (e.g., "Cmax" not "lnCmax")
      ci_list[[base_param_name]] <- list(
        parameter = base_param_name,  # Use base name for display
        point_estimate = pe,  # Already as percentage from replicateBE
        ci_lower = ci_lower,  # Already as percentage
        ci_upper = ci_upper,  # Already as percentage
        confidence_level = (1 - 2 * alpha) * 100,
        uncapped = reg$uncapped,
        geometric_mean_ratio = gmr,  # As ratio
        within_limits = be_pass,
        # ABEL-specific fields
        cv_wr = cv_wr,  # Within-subject CV for reference
        scaled_lower_limit = scaled_lower,  # Scaled lower limit (%)
        scaled_upper_limit = scaled_upper,  # Scaled upper limit (%)
        # Mark limits as "expanded" only when scaling actually widened them past 80-125%.
        # When CVwR <= 30%, ABEL leaves limits at the standard fixed range; reporting
        # "scaled" in that case is misleading since no expansion was applied.
        limits_used = list(
          lower = scaled_lower,
          upper = scaled_upper,
          type = if (scaled_lower < 80 || scaled_upper > 125) "expanded" else "fixed"
        ),
        method = method_label,
        regulator = abel_regulator_code,
        # ANOVA-related fields from replicateBE
        degrees_freedom = anova_df,
        standard_error = (log(ci_hi) - log(gmr)) / qt(1 - alpha, anova_df),
        cv_wt = cv_wt,  # CV for test
        n_subjects = n_total,
        sw_test = sw_t,
        sw_reference = sw_r,
        sw_ratio = sw_ratio
      )
      
      # Store ANOVA-like results for this parameter
      # Create structure similar to standard ANOVA output for results display
      # Store under BASE parameter name to avoid duplicates
      all_results[[base_param_name]] <- list(
        # Supportive Group x Treatment test from the ABE ANOVA (independent of ABEL)
        group_treatment_interaction =
          (params$anova_results[[paste0("ln", base_param_name)]] %||%
             params$anova_results[[base_param_name]])$group_treatment_interaction,
        model = if (!is.null(real_anova)) real_anova$model else NULL,
        anova = if (!is.null(real_anova)) real_anova$anova_table else NULL,
        # SAS-style comprehensive Type III SS table / Subject(Seq) error-term test /
        # LSMeans — computed by fit_rsabe_model() on this same treatment-effect
        # model (see build_crossover_anova_tables()/compute_lsmeans_ci() in
        # R/simple_anova.R), so the ANOVA Results tab can show the same SAS PROC
        # GLM-style output for ABEL that ABE and RSABE show.
        anova_comprehensive = if (!is.null(real_anova)) real_anova$anova_comprehensive else NULL,
        subj_seq_analysis   = if (!is.null(real_anova)) real_anova$subj_seq_analysis else NULL,
        type3_ss             = if (!is.null(real_anova)) real_anova$type3_ss else NULL,
        lsmeans_result       = if (!is.null(real_anova)) real_anova$lsmeans_result else NULL,
        treatment_coef = log(gmr),  # Log of GMR
        treatment_se = (log(ci_hi) - log(gmr)) / qt(1 - alpha, anova_df),  # Back-calculate SE; one-sided TOST alpha=0.05 -> qt(0.95,df) -> 90% CI
        residual_mse = sw_r^2,
        residual_df = anova_df,
        # Actual rows used by the fitted treatment-effect model (fit_rsabe_model()
        # already excludes NA-parameter rows before fitting), not the naive
        # n_subjects * n_periods product, which overcounts whenever any subject is
        # missing an observation for this parameter (e.g. a BLQ/unquantifiable
        # sample) — that product no longer matches the model's own Corrected
        # Total DF once that happens.
        n_observations = if (!is.null(real_anova)) real_anova$n_observations else n_total * design_info$n_periods,
        anova_method = if(use_method_a) "lm" else switch(as.character(df_method), "1"="lmerTest", "3"="lmerTest", "nlme"),
        df_method = if(use_method_a) NA else df_method,
        df_method_label = if(use_method_a) NA else switch(as.character(df_method), "1"="Satterthwaite", "2"="nlme/SAS CONTAIN", "3"="Kenward-Roger"),
        cv_wr_percent = cv_wr,
        cv_wt_percent = cv_wt,
        replicatebe_output = abel_result[1, ],  # Store full replicateBE output row
        data_was_logged = data_is_logged,  # Track whether we used pre-logged data
        # Reference-only / Test-only ANOVA (Sequence + Subject(Sequence) + Period,
        # subjects with >=2 periods of that treatment only) — the actual ANOVA
        # behind CVwR/CVwT above (replicateBE's own numbers remain authoritative;
        # see compute_reference_anova_variance() cross-check above).
        anova_wR = if (!is.null(refvar_result)) refvar_result$anova_wR else NULL,
        anova_wT = if (!is.null(refvar_result)) refvar_result$anova_wT else NULL,
        n_wR = if (!is.null(refvar_result)) refvar_result$n_R else NA,
        n_wT = if (!is.null(refvar_result)) refvar_result$n_T else NA
      )
      
      conclusion_list[[base_param_name]] <- be_pass

      bioeq_log(sprintf("%s: GMR=%.4f, %g%% CI [%.4f, %.4f], CV_WR=%.2f%%, BE=%s",
                        base_param_name, gmr, round((1 - 2 * alpha) * 100, 2), ci_lo, ci_hi, cv_wr, ifelse(be_pass, "Pass", "Fail")), "DEBUG")

    }, error = function(e) {
      bioeq_log(sprintf("Error analyzing %s: %s", param, e$message), "ERROR")
    })
  }

  if (length(ci_list) == 0) {
    bioeq_log(sprintf(
      "[ABEL-FATAL] ci_list empty after processing %d parameters (%s); processed_params: %s; anova_results keys: %s",
      length(parameters), paste(parameters, collapse = ", "), paste(processed_params, collapse = ", "),
      if (is.null(params$anova_results)) "(NULL params$anova_results)" else paste(names(params$anova_results), collapse = ", ")
    ), "DEBUG")
    stop("No parameters could be analyzed successfully")
  }
  
  # Convert conclusion_list to proper format (TRUE/FALSE values)
  be_conclusions_formatted <- list()
  for (param in names(conclusion_list)) {
    be_conclusions_formatted[[param]] <- conclusion_list[[param]]
  }
  
  # Combine into results structure matching BioEQ format
  # NOTE: Keep confidence_intervals as a LIST (not data frame) to match ABE/standard format
  # Each element should be: confidence_intervals[[param]] = list(parameter, point_estimate, ci_lower, ci_upper, ...)
  # IMPORTANT: Wrap ANOVA results in nested structure to match simple ANOVA format
  # Display expects: be_res$anova_results$anova_results[[param]]
  results <- list(
    confidence_intervals = ci_list,  # Keep as list, NOT data frame
    be_conclusions = be_conclusions_formatted,
    anova_results = list(
      anova_results = all_results,  # Nested structure for display compatibility
      design = design_info$design_type,
      parameters = names(all_results),
      note = if (use_bioeq_engine) sprintf("ABEL computed by BioEQ, %s", method_label)
           else sprintf("ANOVA performed by replicateBE %s", method_label)
    ),
    design_type = design_info$design_type,
    n_subjects = length(unique(data$Subject)),
    n_periods = design_info$n_periods,
    analysis_type = "ABEL",  # CRITICAL: Required for UI to recognize ABEL analysis
    analysis_method = sprintf("ABEL (%s)", method_label),
    be_method = sprintf("Average Bioequivalence with Expanding Limits (ABEL) — %s", method_label),
    anova_model = anova_model,
    replicatebe_method = if(use_method_a) "A" else "B",
    df_approximation = if(use_method_a) NA else df_method,
    alpha_level = alpha,
    regulator = abel_regulator_code,
    limits_justification = sprintf("ABEL with replicateBE regulator=%s, eligible parameters=%s, fixed 80-125%% for others", abel_regulator_code, paste(abel_eligible_params, collapse = "+"))
  )
  
  bioeq_log("ABEL analysis completed", "DEBUG")
  return(results)
}

#' Analyze 2x2x2 Crossover Bioequivalence Study
#'
#' @param data Validated BE study data
#' @param alpha Significance level (default 0.05)
#' @param be_limits Bioequivalence limits (default c(0.8, 1.25))
#' @param parameters PK parameters to analyze
#' @return BE analysis results
#' @export
be_crossover_2x2x2 <- function(data, alpha = 0.05, be_limits = c(0.8, 1.25), 
                               parameters = c("lnAUC0t", "lnAUC0inf", "lnCmax"),
                               anova_model = "fixed", anova_results = NULL,
                               be_limits_per_param = NULL) {
  
  # Check if ANOVA results are provided
  if (is.null(anova_results)) {
    stop("ANOVA results must be provided. Use the ANOVA module to generate results first.")
  }

  # Validate PK parameters against available ANOVA results
  available_params <- names(anova_results)
  pk_params <- parameters[parameters %in% available_params]

  if (length(pk_params) == 0) {
    stop("No valid parameters found in ANOVA results. Available: ", paste(available_params, collapse = ", "))
  }

  # Extract BE results from ANOVA
  be_results <- extract_be_from_anova(anova_results, alpha, be_limits, be_limits_per_param)

  # Instead of filtering based on input parameters, use all parameters that were successfully analyzed
  # This ensures that all user-selected parameters that had valid ANOVA results are included
  filtered_ci <- be_results$confidence_intervals
  filtered_anova <- be_results$anova_results

  # Remove any NULL or NA entries
  filtered_ci <- filtered_ci[!sapply(filtered_ci, is.null)]
  filtered_anova <- filtered_anova[!sapply(filtered_anova, is.null)]

  bioeq_log(sprintf("2x2x2 crossover: %d parameters, including CIs for: %s",
                     length(pk_params), paste(names(filtered_ci), collapse = ", ")), "DEBUG")

  if (length(filtered_ci) == 0) {
    stop("No valid confidence intervals available for the requested parameters")
  }
  
  # Generate bioequivalence conclusions (uses limits_used from each CI)
  be_conclusions <- evaluate_bioequivalence(filtered_ci, be_limits)
  
  # Compile results
  result <- create_be_results(
    design = "2x2x2",
    data = data,
    anova_results = filtered_anova,
    confidence_intervals = filtered_ci,
    be_conclusions = be_conclusions,
    parameters = pk_params,
    alpha = alpha,
    be_limits = be_limits
  )
  
  # Add ANOVA method information to the results for display
  # Get the method from the first available ANOVA result
  if (length(filtered_anova) > 0) {
    result$anova_method <- filtered_anova[[1]]$anova_method %||% anova_model
    result$anova_method_description <- if (result$anova_method == "mixed") "Mixed Effects Model (REML)" else "Fixed Effects Model"
  } else {
    result$anova_method <- anova_model
    result$anova_method_description <- if (anova_model == "mixed") "Mixed Effects Model (REML)" else "Fixed Effects Model"
  }
  
  bioeq_log("2x2x2 crossover analysis completed", "DEBUG")
  return(result)
}

#' Analyze Parallel Group Bioequivalence Study
#'
#' @param data Validated BE study data
#' @param alpha Significance level (default 0.05)
#' @param be_limits Bioequivalence limits (default c(0.8, 1.25))
#' @param parameters PK parameters to analyze
#' @return BE analysis results
#' @export
be_parallel <- function(data, alpha = 0.05, be_limits = c(0.8, 1.25), 
                       parameters = c("AUC0t", "AUC0inf", "Cmax"), 
                       welch_correction = TRUE,
                       be_limits_per_param = NULL,
                       group_options = NULL) {

  # group_options: list(include_group, interaction_in_model, assess_interaction).
  # Group is only used when the data contain a group column with 2+ levels.
  has_groups <- parallel_has_groups(data)
  use_group <- has_groups && isTRUE(group_options$include_group)
  interaction_in_model <- use_group && isTRUE(group_options$interaction_in_model)
  assess_interaction <- has_groups && isTRUE(group_options$assess_interaction)
  parameter_errors <- list()

  # For parallel BE analysis, we need raw parameters because log transformation
  # happens inside the analysis function (prepare_parameter_data)
  # Filter to only raw parameters (not log-transformed ones)
  available_params <- intersect(parameters, names(data))

  # Remove any log-transformed parameters to avoid double log transformation
  raw_params <- available_params[!startsWith(available_params, "ln")]

  # Remove Tmax as it requires non-parametric analysis, not confidence intervals
  # Tmax should be analyzed using median differences and Wilcoxon tests per regulatory guidance
  if ("Tmax" %in% raw_params) {
    bioeq_log("Tmax excluded from parametric BE analysis (requires non-parametric methods - median differences / Wilcoxon signed-rank per FDA/EMA guidance)", "DEBUG")
    raw_params <- raw_params[raw_params != "Tmax"]
  }

  if (length(raw_params) == 0) {
    bioeq_log(sprintf(
      "No suitable raw parameters found for parallel BE analysis - available: %s, requested: %s",
      paste(names(data), collapse = ", "), paste(parameters, collapse = ", ")), "WARNING")
    return(NULL)
  }

  bioeq_log(sprintf("Using raw parameters for parallel analysis: %s", paste(raw_params, collapse = ", ")), "DEBUG")
  
  # Validate PK parameters
  pk_params <- validate_pk_parameters(data, raw_params)
  
  # Perform analysis for each parameter
  confidence_intervals <- list()
  statistical_results <- list()
  
  for (param in pk_params) {
    bioeq_log(sprintf("Analyzing %s", param), "DEBUG")

    # Perform parallel group analysis
    tryCatch({
      param_results <- if (use_group) {
        analyze_parallel_group_parameter(data, param, alpha, welch_correction,
                                         interaction = interaction_in_model)
      } else {
        analyze_parallel_parameter(data, param, alpha, welch_correction)
      }
      if (!is.null(param_results) && has_groups) {
        param_results$stats$group_summary <- parallel_group_summary(data, param)
        if (assess_interaction) {
          param_results$stats$group_treatment_interaction <-
            parallel_group_interaction_test(data, param, welch_correction)
        }
      }

      if (!is.null(param_results)) {
        ci <- param_results$ci
        
        # Add per-parameter limits_used metadata
        if (!is.null(be_limits_per_param)) {
          param_upper_name <- toupper(param)
          if (grepl("CMAX", param_upper_name) && !is.null(be_limits_per_param$Cmax)) {
            ci$limits_used <- list(
              lower = be_limits_per_param$Cmax$lower %||% 80,
              upper = be_limits_per_param$Cmax$upper %||% 125,
              type = be_limit_type(be_limits_per_param$Cmax)
            )
          } else if (grepl("AUC|AUMC", param_upper_name) && !is.null(be_limits_per_param$AUC)) {
            ci$limits_used <- list(
              lower = be_limits_per_param$AUC$lower %||% 80,
              upper = be_limits_per_param$AUC$upper %||% 125,
              type = be_limit_type(be_limits_per_param$AUC)
            )
          }
        }
        
        confidence_intervals[[param]] <- ci
        statistical_results[[param]] <- param_results$stats
        
        bioeq_log(sprintf("%s: %.2f%% (%.2f%% - %.2f%%)",
                          param, param_results$ci$point_estimate,
                          param_results$ci$ci_lower, param_results$ci$ci_upper), "DEBUG")
      } else {
        bioeq_log(sprintf("%s: analysis returned NULL", param), "WARNING")
      }
    }, error = function(e) {
      bioeq_log(sprintf("%s: Error - %s", param, e$message), "ERROR")
      parameter_errors[[param]] <<- e$message
      # Continue with other parameters
    })
  }
  
  # Generate bioequivalence conclusions
  be_conclusions <- evaluate_bioequivalence(confidence_intervals, be_limits)
  
  # Compile results
  result <- create_be_results(
    design = "parallel",
    data = data,
    statistical_results = statistical_results,
    confidence_intervals = confidence_intervals,
    be_conclusions = be_conclusions,
    parameters = pk_params,
    alpha = alpha,
    be_limits = be_limits
  )
  
  result$parallel_model <- list(
    include_group        = use_group,
    interaction_in_model = interaction_in_model,
    assess_interaction   = assess_interaction,
    welch                = isTRUE(welch_correction),
    label                = parallel_model_label(use_group, interaction_in_model, isTRUE(welch_correction))
  )
  result$parameter_errors <- parameter_errors

  bioeq_log("Parallel group analysis completed", "DEBUG")
  return(result)
}

#' Analyze Replicate Crossover Bioequivalence Study
#'
#' @param data Validated BE study data
#' @param alpha Significance level (default 0.05)
#' @param be_limits Bioequivalence limits (default c(0.8, 1.25))
#' @param parameters PK parameters to analyze
#' @param scaling Whether to use scaled average bioequivalence
#' @return BE analysis results
#' @export
be_replicate <- function(data, alpha = 0.05, be_limits = c(0.8, 1.25),
                        parameters = c("lnAUC0t", "lnAUC0inf", "lnCmax"),
                        scaling = TRUE,
                        anova_results = NULL,
                        be_limits_per_param = NULL) {

  # ── PRIMARY PATH: use pre-computed ANOVA results (same approach as 2x2x2) ──
  # This is the preferred path when ANOVA has already been run by the Shiny app.
  if (!is.null(anova_results) && length(anova_results) > 0) {
    bioeq_log("Using pre-computed ANOVA results for replicate BE analysis", "DEBUG")

    be_from_anova <- extract_be_from_anova(anova_results, alpha, be_limits, be_limits_per_param)
    filtered_ci <- be_from_anova$confidence_intervals
    filtered_ci <- filtered_ci[!sapply(filtered_ci, is.null)]

    if (length(filtered_ci) > 0) {
      be_conclusions <- evaluate_bioequivalence(filtered_ci, be_limits)

      result <- create_be_results(
        design = "replicate",
        data = data,
        anova_results = be_from_anova$anova_results,
        confidence_intervals = filtered_ci,
        be_conclusions = be_conclusions,
        parameters = names(filtered_ci),
        alpha = alpha,
        be_limits = be_limits
      )

      bioeq_log("Replicate ABE analysis from ANOVA completed", "DEBUG")
      return(result)
    }
    bioeq_log("ANOVA path produced no CIs - falling back to mixed model", "WARNING")
  }

  # ── FALLBACK PATH: standalone mixed-effects model ──
  # Used when anova_results are not available (standalone calls).
  pk_params <- validate_pk_parameters(data, parameters)

  data_with_seq <- add_sequence_info_replicate(data)

  design_info <- tryCatch(detect_replicate_design(data_with_seq), error = function(e) list(
    design_name = "Replicate", sequences = character(0), n_periods = NA,
    is_replicate = TRUE, is_partial_replicate = FALSE
  ))
  bioeq_log(sprintf("Detected design: %s, %s periods", design_info$design_name, design_info$n_periods), "DEBUG")

  confidence_intervals <- list()
  variability_results  <- list()
  scaling_decisions    <- list()

  for (param in pk_params) {
    tryCatch({
      param_results <- analyze_replicate_parameter(data_with_seq, param, alpha, scaling)
      if (!is.null(param_results)) {
        confidence_intervals[[param]] <- param_results$ci
        variability_results[[param]]  <- param_results$variability
        scaling_decisions[[param]] <- list(
          use_scaling = param_results$scaling_applied,
          cv_wr = param_results$variability$cv_wr,
          threshold = 30
        )
        bioeq_log(sprintf("[%s] CV_wR: %.1f%%  CI: %.1f%% [%.1f%%, %.1f%%]",
                          param, param_results$variability$cv_wr,
                          param_results$ci$point_estimate,
                          param_results$ci$ci_lower,
                          param_results$ci$ci_upper), "DEBUG")
      }
    }, error = function(e) {
      bioeq_log(sprintf("Mixed model failed for %s: %s", param, e$message), "WARNING")
    })
  }

  be_conclusions <- evaluate_bioequivalence(confidence_intervals, be_limits)

  result <- create_be_results(
    design = "replicate",
    data = data_with_seq,
    variability_results = variability_results,
    confidence_intervals = confidence_intervals,
    be_conclusions = be_conclusions,
    parameters = pk_params,
    alpha = alpha,
    be_limits = be_limits,
    scaling_decisions = scaling_decisions,
    design_info = design_info
  )

  bioeq_log("Replicate crossover analysis completed", "DEBUG")
  return(result)
}

# =============================================================================
# SECTION 2: PARAMETER-SPECIFIC ANALYSIS FUNCTIONS
# =============================================================================

#' Analyze Single Parameter for Crossover Design
#'
#' @param data Study data
#' @param parameter Parameter name
#' @param alpha Significance level
#' @param be_limits Bioequivalence limits
#' @return Parameter analysis results
#' Extract BE confidence intervals from ANOVA results
#'
#' @param anova_results ANOVA results from perform_simple_anova
#' @param alpha Significance level (default 0.05) 
#' @param be_limits Bioequivalence limits (default c(0.8, 1.25))
#' @return BE analysis results extracted from ANOVA
#' CI containment for fixed BE limits
#'
#' CI bounds are rounded to two decimals before comparison with the limits
#' (lower >= limit, upper <= limit when rounded; EMA CPMP/EWP/QWP/1401/98
#' Rev. 1 section 4.1.8). All values in percent.
#' @return TRUE / FALSE, NA if any input is missing
be_within_limits <- function(ci_lower, ci_upper, lower, upper) {
  if (any(is.na(c(ci_lower, ci_upper, lower, upper)))) return(NA)
  round(ci_lower, 2) >= lower && round(ci_upper, 2) <= upper
}

#' Limit type of a per-parameter limit entry ("fixed" when not given)
be_limit_type <- function(cat_limits) {
  if (is.null(cat_limits) || is.null(cat_limits$type)) "fixed" else cat_limits$type
}

extract_be_from_anova <- function(anova_results, alpha = 0.05, be_limits = c(0.8, 1.25), be_limits_per_param = NULL) {
  
  # Helper: resolve BE limits for a specific parameter
  # Maps parameter names like lnCmax -> Cmax category, lnAUC0t -> AUC category
  resolve_param_limits <- function(param_name, global_limits, per_param) {
    if (is.null(per_param)) return(global_limits)
    
    # Determine category: Cmax or AUC
    param_upper <- toupper(param_name)
    if (grepl("CMAX", param_upper)) {
      cat_limits <- per_param$Cmax
    } else if (grepl("AUC|AUMC", param_upper)) {
      cat_limits <- per_param$AUC
    } else {
      # Unknown parameter category — use global limits
      return(global_limits)
    }
    
    if (is.null(cat_limits)) return(global_limits)
    
    lower <- (cat_limits$lower %||% 80) / 100
    upper <- (cat_limits$upper %||% 125) / 100
    
    # Only use per-param limits if they differ from default 80/125
    # (i.e. user actually changed them in Advanced Options)
    return(c(lower, upper))
  }
  
  # Limit type ("fixed" / "nti") of the per-parameter entry used
  param_limit_type <- function(param_name, per_param) {
    if (is.null(per_param)) return("fixed")
    param_upper <- toupper(param_name)
    if (grepl("CMAX", param_upper)) be_limit_type(per_param$Cmax)
    else if (grepl("AUC|AUMC", param_upper)) be_limit_type(per_param$AUC)
    else "fixed"
  }

  # Filter to only log-transformed parameters for BE analysis
  log_params <- names(anova_results)[grepl("^ln", names(anova_results))]
  
  if (length(log_params) == 0) {
    stop("No log-transformed parameters found in ANOVA results. BE analysis requires log-transformed data.")
  }
  
  bioeq_log(sprintf("Extracting BE results from ANOVA for %d log-transformed parameters: %s",
                     length(log_params), paste(log_params, collapse = ", ")), "DEBUG")

  confidence_intervals <- list()
  anova_be_results <- list()

  for (param in log_params) {

    # Wrap each parameter processing in error handling
    tryCatch({
      anova_result <- anova_results[[param]]
    
    # Extract key ANOVA outputs for BE calculation
    model <- anova_result$model
    anova_table <- anova_result$anova
    mse <- anova_result$residual_mse
    df <- anova_result$residual_df
    n_observations <- anova_result$n_observations
    
    # Validate extracted values
    if (is.na(mse) || is.null(mse) || mse <= 0) {
      bioeq_log(sprintf("Invalid MSE (%s) for %s - skipping", mse, param), "ERROR")
      next
    }

    if (is.na(df) || is.null(df) || df <= 0) {
      bioeq_log(sprintf("Invalid degrees of freedom (%s) for %s - skipping", df, param), "ERROR")
      next
    }

    # Extract pre-calculated treatment difference from ANOVA results
    # This ensures consistent T/R ratio calculation
    treatment_diff <- anova_result$treatment_coef

    # Check if treatment_diff is valid
    if (is.na(treatment_diff) || is.null(treatment_diff)) {
      bioeq_log(sprintf("Invalid treatment effect for %s - skipping", param), "WARNING")
      next
    }

    # Use the pre-calculated standard error from ANOVA for imbalanced designs
    # This is more accurate than the simplified formula SE = sqrt(2 * MSE / n_subjects)
    treatment_se <- anova_result$treatment_se

    if (is.na(treatment_se) || is.null(treatment_se)) {
      bioeq_log(sprintf("Invalid treatment SE for %s - using fallback calculation", param), "WARNING")

      # Fallback: Calculate standard error for balanced design
      # Extract number of subjects from the data structure
      tryCatch({
        if (anova_result$anova_method == "nlme") {
          # For nlme models, extract subjects from the grouping structure
          groups_info <- model$groups
          if (!is.null(groups_info) && "subject" %in% names(groups_info)) {
            n_subjects <- length(unique(groups_info$subject))
          } else {
            # Fallback: get from model frame
            model_frame <- model.frame(model)
            if ("subject" %in% names(model_frame)) {
              n_subjects <- length(unique(model_frame$subject))
            } else {
              # Last fallback: estimate from total observations
              n_subjects <- n_observations / 2
            }
          }
        } else {
          # For other model types, use model.frame approach
          model_frame <- model.frame(model)
          subject_var <- NULL
          
          # Look for subject variable in model frame
          if ("subject" %in% names(model_frame)) {
            subject_var <- "subject"
          } else if ("subj" %in% names(model_frame)) {
            subject_var <- "subj"
          } else {
            # Look for variables that might be subject IDs
            for (var_name in names(model_frame)) {
              if (grepl("subj", var_name, ignore.case = TRUE)) {
                subject_var <- var_name
                break
              }
            }
          }
          
          if (!is.null(subject_var)) {
            n_subjects <- length(unique(model_frame[[subject_var]]))
          } else {
            # Fallback: estimate from total observations
            n_subjects <- n_observations / 2
          }
        }
        
        # Validate n_subjects
        if (is.null(n_subjects) || is.na(n_subjects) || n_subjects <= 0) {
          n_subjects <- n_observations / 2
          bioeq_log(sprintf("Using fallback subject count for %s: %d", param, n_subjects), "WARNING")
        }

      }, error = function(e) {
        n_subjects <- n_observations / 2
        bioeq_log(sprintf("Error extracting subject count for %s (%s) - using fallback: %d",
                          param, e$message, n_subjects), "WARNING")
      })

      # Fallback SE calculation (only accurate for balanced designs)
      treatment_se <- sqrt(2 * mse / n_subjects)
      bioeq_log(sprintf("Using fallback SE calculation for %s: %f", param, treatment_se), "WARNING")
    } else {
      bioeq_log(sprintf("Using pre-calculated treatment SE from ANOVA for %s: %f", param, treatment_se), "DEBUG")
    }
    
    # Extract subject count for results reporting. perform_simple_anova()
    # stores the count for every model type; model.frame() fails for nlme
    # fits, which used to fall back to n_observations / 2.
    model <- anova_result$model
    n_subjects <- anova_result$n_subjects %||% NA
    if (is.na(n_subjects)) tryCatch({
      model_frame <- model.frame(model)
      subject_var <- NULL
      
      # Look for subject variable in model frame
      if ("subject" %in% names(model_frame)) {
        subject_var <- "subject"
      } else if ("subj" %in% names(model_frame)) {
        subject_var <- "subj"
      } else {
        # Look for variables that might be subject IDs
        for (var_name in names(model_frame)) {
          if (grepl("subj", var_name, ignore.case = TRUE)) {
            subject_var <- var_name
            break
          }
        }
      }
      
      if (!is.null(subject_var)) {
        n_subjects <- length(unique(model_frame[[subject_var]]))
      } else {
        # Fallback: estimate from total observations
        n_subjects <- n_observations / 2
      }
    }, error = function(e) {
      n_subjects <- n_observations / 2
    })
    
    # Calculate 90% confidence interval for the difference in log means
    # CI = (Ln(Mean_T) - Ln(Mean_R)) ± t * (standard error of the difference)
    confidence_level <- 1 - 2 * alpha
    
    # Validate degrees of freedom
    if (is.na(df) || is.null(df) || df <= 0) {
      bioeq_log(sprintf("Invalid degrees of freedom (%s) for %s - skipping", df, param), "ERROR")
      next
    }
    
    t_critical <- qt(1 - alpha, df)  # one-sided TOST alpha=0.05 -> qt(0.95,df) -> 90% CI
    ci_lower_log <- treatment_diff - t_critical * treatment_se
    ci_upper_log <- treatment_diff + t_critical * treatment_se
    
    # Convert to geometric scale (ratio scale) and express as percentages
    # Point estimate = exp(treatment_diff) = Geometric Mean Ratio
    point_estimate <- exp(treatment_diff) * 100
    ci_lower <- exp(ci_lower_log) * 100
    ci_upper <- exp(ci_upper_log) * 100
    
    # Resolve per-parameter limits (falls back to global be_limits)
    param_be_limits <- resolve_param_limits(param, be_limits, be_limits_per_param)
    
    # Pre-compute limits for storage regardless of CI validity
    if (is.null(param_be_limits) || length(param_be_limits) < 2 || 
        is.na(param_be_limits[1]) || is.na(param_be_limits[2])) {
      lower_limit <- 80.0
      upper_limit <- 125.0
    } else {
      # Convert decimal limits to percentage if needed
      if (max(param_be_limits, na.rm = TRUE) <= 10) {
        lower_limit <- param_be_limits[1] * 100
        upper_limit <- param_be_limits[2] * 100
      } else {
        lower_limit <- param_be_limits[1]
        upper_limit <- param_be_limits[2]
      }
    }
    
    bioeq_log(sprintf("%s limits: %.2f%% - %.2f%%", param, lower_limit, upper_limit), "DEBUG")

    if (is.na(ci_lower) || is.na(ci_upper) || is.infinite(ci_lower) || is.infinite(ci_upper)) {
      bioeq_log(sprintf("Invalid confidence interval values for %s - skipping BE evaluation", param), "WARNING")
      within_limits <- FALSE
    } else {
      # Evaluate bioequivalence with robust error handling
      tryCatch({
        within_limits <- be_within_limits(ci_lower, ci_upper, lower_limit, upper_limit)

        if (is.na(within_limits)) {
          bioeq_log(sprintf("NA conditions in BE evaluation for %s", param), "WARNING")
          within_limits <- FALSE
        }
      }, error = function(e) {
        bioeq_log(sprintf("Error in BE evaluation for %s: %s", param, e$message), "ERROR")
        within_limits <- FALSE
      })
    }
    
    # Store confidence interval with correct BE calculations
    confidence_intervals[[param]] <- list(
      parameter = param,
      point_estimate = point_estimate,
      ci_lower = ci_lower,
      ci_upper = ci_upper,
      confidence_level = confidence_level * 100,
      log_difference = treatment_diff,        # Corrected: Ln(Mean_T) - Ln(Mean_R)
      log_ci_lower = ci_lower_log,
      log_ci_upper = ci_upper_log,
      standard_error = treatment_se,            # Corrected: SE from ANOVA model
      degrees_freedom = df,
      within_limits = within_limits,
      # Per-parameter limits used for this evaluation
      limits_used = list(lower = lower_limit, upper = upper_limit,
                         type = param_limit_type(param, be_limits_per_param)),
      # Additional BE-specific information
      geometric_mean_ratio = exp(treatment_diff),  # Raw GMR (not as percentage)
      mse = mse,                            # MSE from ANOVA
      n_subjects = n_subjects,              # Number of subjects
      t_critical = t_critical,              # t-value used
      anova_method = anova_result$anova_method %||% "fixed"
    )
    
    # Store ANOVA-based results (point to original ANOVA results)
    anova_be_results[[param]] <- anova_result
    
    bioeq_log(sprintf("%s: %.1f%% (%.1f%% - %.1f%%) [%s]",
                       param, point_estimate, ci_lower, ci_upper,
                       if (within_limits) "BE" else "Not BE"), "DEBUG")

    }, error = function(e) {
      bioeq_log(sprintf("Error in BE Analysis for %s: %s", param, e$message), "ERROR")
      # Store error result
      confidence_intervals[[param]] <<- list(
        parameter = param,
        error = e$message,
        point_estimate = NA,
        ci_lower = NA,
        ci_upper = NA,
        within_limits = FALSE
      )
    })
  }
  
  # Generate bioequivalence conclusions
  be_conclusions <- evaluate_bioequivalence(confidence_intervals, be_limits)
  
  return(list(
    confidence_intervals = confidence_intervals,
    anova_results = anova_be_results,
    be_conclusions = be_conclusions,
    method = "ANOVA-based analysis",
    design = "2x2x2 crossover",
    limits = be_limits,
    alpha = alpha
  ))
}

# =============================================================================
# SECTION 3: ANALYSIS FUNCTIONS FOR SPECIFIC DESIGNS
# =============================================================================

#' Analyze Single Parameter for Parallel Design (Geometric Mean Ratio Method)
#'
#' @param data Study data
#' @param parameter Parameter name
#' @param alpha Significance level
#' @return Parameter analysis results
analyze_parallel_parameter <- function(data, parameter, alpha, welch_correction = TRUE) {
  
  # Prepare parameter data
  param_data <- prepare_parameter_data(data, parameter)
  
  if (nrow(param_data) < 4) {
    warning("Insufficient data for parameter: ", parameter)
    return(NULL)
  }
  
  # Separate test and reference data - handle all possible column names and values
  treatment_col <- NULL
  
  # Check all possible treatment column names in order of preference
  possible_cols <- c("Treatment", "Treatment", "treatment", "Treat")
  for (col in possible_cols) {
    if (col %in% names(param_data)) {
      treatment_col <- col
      break
    }
  }
  
  if (is.null(treatment_col)) {
    stop("Cannot find treatment column in data. Available columns: ", paste(names(param_data), collapse = ", "))
  }
  
  # Get unique treatment values
  unique_treatments <- unique(param_data[[treatment_col]])
  
  # Handle all possible test/reference value mappings
  test_data <- subset(param_data, param_data[[treatment_col]] %in% c("Test", "T", "test"))
  ref_data <- subset(param_data, param_data[[treatment_col]] %in% c("Reference", "R", "ref", "reference"))
  
  if (nrow(test_data) == 0 || nrow(ref_data) == 0) {
    warning("Missing test or reference data for parameter: ", parameter)
    return(NULL)
  }
  
  # BE requires the 90% CI = two one-sided tests at `alpha` (per-side).
  # `alpha` here is the per-side alpha (0.05), consistent with the crossover
  # path which uses qt(1-alpha). A two-sided t.test at conf.level = 1 - 2*alpha
  # therefore yields the correct 90% BE interval.
  test_result <- t.test(
    test_data$log_param,
    ref_data$log_param,
    conf.level = 1 - 2 * alpha,  # 90% CI for BE (per-side alpha)
    var.equal = !welch_correction    # Use welch_correction parameter
  )
  
  
  # EXACTLY like reference code: calculate results
  logPE <- as.numeric(test_result$estimate[1] - test_result$estimate[2])
  point_estimate <- 100 * exp(logPE)
  ci_lower <- 100 * exp(test_result$conf.int[1])
  ci_upper <- 100 * exp(test_result$conf.int[2])
  
  # Return simple results structure
  ci_result <- list(
    point_estimate = point_estimate,
    ci_lower = ci_lower,
    ci_upper = ci_upper,
    confidence_level = (1 - 2 * alpha) * 100,  # 90% CI for BE (1 - 2*alpha)
    t_statistic = test_result$statistic,
    df = test_result$parameter,
    p_value = test_result$p.value,
    standard_error = unname(test_result$stderr),
    lsmean_test_log = unname(test_result$estimate[1]),
    lsmean_ref_log  = unname(test_result$estimate[2]),
    # Pooled within-treatment variance of ln(PK) (total variability)
    mse_total = ((nrow(test_data) - 1) * stats::var(test_data$log_param) +
           (nrow(ref_data) - 1) * stats::var(ref_data$log_param)) /
          (nrow(test_data) + nrow(ref_data) - 2)
  )
  
  stats_result <- list(
    method = test_result$method,
    degrees_freedom = test_result$parameter,
    p_value = test_result$p.value,
    n_test = nrow(test_data),
    n_ref = nrow(ref_data)
  )
  
  return(list(
    ci = ci_result,
    stats = stats_result
  ))
}

# =============================================================================
# Parallel design with a Group factor
# =============================================================================
# Model: ln(PK) = Group + Treatment [+ Group x Treatment] + error.
#   welch = FALSE: ordinary least squares (lm), common residual variance.
#   welch = TRUE : generalized least squares (nlme::gls) with a separate
#                  residual variance for T and R (varIdent), REML, Satterthwaite
#                  df. With no Group term this reduces to Welch's t-test.
# The T-R difference is the least-squares-means contrast (emmeans), i.e. the
# treatment effect averaged with equal weight over groups. Without the
# interaction term this equals the Treatment coefficient.

# TRUE when `data` has a usable group column (2+ levels).
parallel_has_groups <- function(data) {
  "group" %in% names(data) &&
    length(unique(stats::na.omit(as.character(data$group)))) > 1
}

# Analysis frame for one parameter: y = ln(PK), trt (R/T), grp.
.parallel_group_frame <- function(data, parameter) {
  param_data <- prepare_parameter_data(data, parameter)
  trt <- as.character(param_data$Treatment)
  trt[trt %in% c("Test", "T", "test")] <- "T"
  trt[trt %in% c("Reference", "R", "ref", "reference")] <- "R"
  d <- data.frame(
    y   = param_data$log_param,
    trt = factor(trt, levels = c("R", "T")),
    grp = as.character(param_data$group),
    stringsAsFactors = FALSE
  )
  d <- d[!is.na(d$trt) & !is.na(d$grp) & is.finite(d$y), , drop = FALSE]
  d$grp <- factor(d$grp, levels = sort(unique(d$grp)))
  d
}

# Fit the parallel group model (lm or gls) on frame `d`.
.fit_parallel_group_model <- function(d, interaction, welch) {
  rhs <- if (interaction) "grp + trt + grp:trt" else "grp + trt"
  f <- stats::as.formula(paste("y ~", rhs))
  if (welch) {
    # bquote() puts the literal formula into the call so emmeans can refit it
    # when computing Satterthwaite df.
    eval(bquote(nlme::gls(.(f), data = d, weights = nlme::varIdent(form = ~ 1 | trt),
                          method = "REML")))
  } else {
    stats::lm(f, data = d)
  }
}

# Type III tests for every term of a fitted parallel group model.
.parallel_type3_table <- function(fit, d, welch) {
  jt <- if (welch) {
    suppressMessages(emmeans::joint_tests(fit, data = d, mode = "satterthwaite"))
  } else {
    suppressMessages(emmeans::joint_tests(fit, data = d))
  }
  jt <- as.data.frame(jt)
  label <- c(grp = "Group", trt = "Treatment", "grp:trt" = "Group × Treatment")
  out <- data.frame(
    Source = unname(label[jt$`model term`]),
    term   = jt$`model term`,
    DF     = jt$df1,
    DenDF  = jt$df2,
    F      = jt$F.ratio,
    p      = jt$p.value,
    stringsAsFactors = FALSE
  )
  if (!welch) {
    mse <- summary(fit)$sigma^2
    out$SS <- out$F * out$DF * mse
    out$MS <- out$SS / out$DF
  }
  out[match(intersect(c("grp", "trt", "grp:trt"), out$term), out$term), , drop = FALSE]
}

#' Per-group descriptive summary for a parallel study (ln scale)
#'
#' @return data.frame: Group, n_T, n_R, gm_T, gm_R (geometric means, original
#'   scale) and ratio_pct (100 * gm_T / gm_R; NA when a treatment is missing)
parallel_group_summary <- function(data, parameter) {
  d <- .parallel_group_frame(data, parameter)
  do.call(rbind, lapply(levels(d$grp), function(g) {
    yt <- d$y[d$grp == g & d$trt == "T"]
    yr <- d$y[d$grp == g & d$trt == "R"]
    data.frame(
      Group = g, n_T = length(yt), n_R = length(yr),
      gm_T = if (length(yt)) exp(mean(yt)) else NA_real_,
      gm_R = if (length(yr)) exp(mean(yr)) else NA_real_,
      ratio_pct = if (length(yt) && length(yr)) 100 * exp(mean(yt) - mean(yr)) else NA_real_,
      stringsAsFactors = FALSE
    )
  }))
}

#' Group x Treatment interaction test for a parallel study (supportive)
#'
#' Fits ln(PK) = Group + Treatment + Group x Treatment with the same variance
#' assumption as the BE analysis, using only groups that contain both
#' treatments, and returns the Type III F-test for Group x Treatment. Does not
#' affect the BE result.
#'
#' @return list(df1, df2, f, p, ss, ms, error_term, groups_used,
#'   groups_excluded) or NULL if fewer than 2 groups contain both treatments
parallel_group_interaction_test <- function(data, parameter, welch_correction = TRUE) {
  d <- .parallel_group_frame(data, parameter)
  both <- levels(d$grp)[vapply(levels(d$grp), function(g)
    all(c("R", "T") %in% d$trt[d$grp == g]), logical(1))]
  excluded <- setdiff(levels(d$grp), both)
  if (length(both) < 2) return(NULL)
  d <- d[d$grp %in% both, , drop = FALSE]
  d$grp <- droplevels(d$grp)
  tryCatch({
    fit <- .fit_parallel_group_model(d, interaction = TRUE, welch = welch_correction)
    tab <- .parallel_type3_table(fit, d, welch_correction)
    row <- tab[tab$term == "grp:trt", , drop = FALSE]
    if (nrow(row) != 1) return(NULL)
    list(
      df1 = row$DF, df2 = row$DenDF, f = row$F, p = row$p,
      ss = if (welch_correction) NA_real_ else row$SS,
      ms = if (welch_correction) NA_real_ else row$MS,
      error_term = if (welch_correction) "Residual (separate T and R variances, Satterthwaite df)" else "Residual",
      groups_used = both, groups_excluded = excluded
    )
  }, error = function(e) {
    bioeq_log(sprintf("Group x Treatment test failed for %s: %s", parameter, e$message), "WARNING")
    NULL
  })
}

#' Analyze one parameter of a parallel study with a Group term in the model
#'
#' @param interaction Include Group x Treatment in the BE model
#' @return list(ci, stats) in the same shape as analyze_parallel_parameter(),
#'   with stats$group_model holding the Type III table, LS means and notes
analyze_parallel_group_parameter <- function(data, parameter, alpha,
                                             welch_correction = TRUE,
                                             interaction = FALSE) {
  d <- .parallel_group_frame(data, parameter)
  if (nrow(d) < 4) stop("Insufficient data for parameter: ", parameter)

  has_t <- vapply(levels(d$grp), function(g) any(d$trt[d$grp == g] == "T"), logical(1))
  has_r <- vapply(levels(d$grp), function(g) any(d$trt[d$grp == g] == "R"), logical(1))
  single <- levels(d$grp)[!(has_t & has_r)]
  if (!any(has_t & has_r)) {
    stop("No group contains both Test and Reference subjects; the treatment effect cannot be estimated with Group in the model.")
  }
  if (interaction && length(single) > 0) {
    stop(sprintf("Group × Treatment in the BE model requires both treatments in every group; group(s) %s contain only one treatment.",
                 paste(single, collapse = ", ")))
  }
  notes <- character(0)
  if (length(single) > 0) {
    notes <- c(notes, sprintf(
      "Group(s) %s contain only one treatment and do not contribute to the Test vs Reference comparison.",
      paste(single, collapse = ", ")))
  }

  fit <- .fit_parallel_group_model(d, interaction = interaction, welch = welch_correction)
  level <- 1 - 2 * alpha
  emm <- suppressMessages(if (welch_correction) {
    emmeans::emmeans(fit, ~ trt, data = d, mode = "satterthwaite")
  } else {
    emmeans::emmeans(fit, ~ trt, data = d)
  })
  diff <- as.data.frame(summary(
    emmeans::contrast(emm, list("T - R" = c(-1, 1))),
    infer = c(TRUE, TRUE), level = level))
  lsm <- as.data.frame(summary(emm, level = level))

  type3 <- .parallel_type3_table(fit, d, welch_correction)
  residual <- if (welch_correction) {
    ratio <- stats::coef(fit$modelStruct$varStruct, unconstrained = FALSE, allCoef = TRUE)
    var_by_trt <- (fit$sigma * ratio)^2
    list(variance_R = unname(var_by_trt["R"]), variance_T = unname(var_by_trt["T"]))
  } else {
    s <- summary(fit)
    list(df = fit$df.residual, ss = sum(stats::residuals(fit)^2), ms = s$sigma^2)
  }

  ci_result <- list(
    point_estimate   = 100 * exp(diff$estimate),
    ci_lower         = 100 * exp(diff$lower.CL),
    ci_upper         = 100 * exp(diff$upper.CL),
    confidence_level = level * 100,
    t_statistic      = diff$t.ratio,
    df               = diff$df,
    p_value          = diff$p.value,
    standard_error   = diff$SE,
    lsmean_test_log  = lsm$emmean[as.character(lsm$trt) == "T"],
    lsmean_ref_log   = lsm$emmean[as.character(lsm$trt) == "R"],
    # Residual variance of the equal-variance Group model (total variability)
    mse_total        = if (welch_correction) {
      summary(.fit_parallel_group_model(d, interaction = interaction, welch = FALSE))$sigma^2
    } else residual$ms
  )

  stats_result <- list(
    method          = parallel_model_label(TRUE, interaction, welch_correction),
    degrees_freedom = diff$df,
    p_value         = diff$p.value,
    n_test          = sum(d$trt == "T"),
    n_ref           = sum(d$trt == "R"),
    group_model = list(
      welch       = welch_correction,
      interaction = interaction,
      n_groups    = nlevels(d$grp),
      type3       = type3,
      residual    = residual,
      lsmeans     = data.frame(Treatment = as.character(lsm$trt), lsmean = lsm$emmean,
                               se = lsm$SE, df = lsm$df, lower = lsm$lower.CL,
                               upper = lsm$upper.CL, stringsAsFactors = FALSE),
      difference  = list(estimate = diff$estimate, se = diff$SE, df = diff$df,
                         t = diff$t.ratio, p = diff$p.value,
                         lower = diff$lower.CL, upper = diff$upper.CL, level = level),
      notes       = notes
    )
  )

  list(ci = ci_result, stats = stats_result)
}

#' Display label for the parallel-design model actually used
parallel_model_label <- function(include_group, interaction, welch) {
  if (!include_group) {
    return(if (welch) "Welch's Two-Sample t-test" else "Student's Two-Sample t-test")
  }
  terms <- if (interaction) "Group + Treatment + Group × Treatment" else "Group + Treatment"
  if (welch) {
    sprintf("Linear model: %s (separate T and R variances, Satterthwaite df)", terms)
  } else {
    sprintf("ANOVA: %s (equal variances)", terms)
  }
}

#' Analyze Single Parameter for Replicate Design
#'
#' @param data Study data with sequence information
#' @param parameter Parameter name
#' @param alpha Significance level
#' @param scaling Whether to use scaled bioequivalence
#' @return Parameter analysis results
analyze_replicate_parameter <- function(data, parameter, alpha, scaling) {
  
  # Prepare parameter data
  param_data <- prepare_parameter_data(data, parameter)
  
  if (nrow(param_data) < 8) {
    warning("Insufficient data for replicate analysis: ", parameter)
    return(NULL)
  }
  
  # Detect replicate design structure
  design_info <- detect_replicate_design(param_data)
  
  # Perform mixed-effects analysis
  mixed_result <- perform_replicate_mixed_effects(param_data, parameter)
  
  # Calculate within-subject variability with design-specific handling
  variability <- calculate_within_subject_variability(mixed_result, design_info)
  
  # Determine if scaling should be applied
  use_scaling <- scaling && (variability$cv_wr > 30)
  
  # Calculate confidence interval (scaled or unscaled)
  ci_result <- if (use_scaling) {
    calculate_scaled_ci(mixed_result, variability, alpha)
  } else {
    calculate_unscaled_ci(mixed_result, alpha)
  }
  
  return(list(
    ci = ci_result,
    variability = variability,
    mixed_effects = mixed_result,
    scaling_applied = use_scaling,
    design_info = design_info
  ))
}

# =============================================================================
# SECTION 3: STATISTICAL COMPUTATION FUNCTIONS
# =============================================================================

#' Perform Mixed-Effects Analysis for Replicate Design
#'
#' @param param_data Parameter data
#' @param parameter Parameter name
#' @return Mixed-effects model results
perform_replicate_mixed_effects <- function(param_data, parameter) {
  
  # Require nlme for mixed-effects modeling
  if (!requireNamespace("nlme", quietly = TRUE)) {
    stop("Package 'nlme' is required for replicate design analysis")
  }
  
  # Ensure proper factor levels
  param_data$Subject <- as.factor(param_data$Subject)
  param_data$Period <- as.factor(param_data$Period)
  param_data$Treatment <- as.factor(param_data$Treatment)
  
  # Add sequence information if not present
  if (!"Sequence" %in% names(param_data)) {
    param_data <- add_sequence_info_replicate(param_data)
  }
  param_data$Sequence <- as.factor(param_data$Sequence)
  
  # Fit mixed-effects model
  model <- nlme::lme(
    log_param ~ Treatment + Period + Sequence,
    random = ~ 1 | Subject,
    data = param_data,
    method = "REML"
  )
  
  return(list(
    model = model,
    fixed_effects = nlme::fixed.effects(model),
    random_effects = nlme::random.effects(model),
    variance_components = nlme::VarCorr(model)
  ))
}

#' Add Sequence Information for Replicate Design
#'
#' Adds a Sequence column to replicate data if not already present,
#' by concatenating Treatment values ordered by Period for each Subject.
#'
#' @param data Data frame with Subject, Treatment, Period columns
#' @return Data frame with Sequence column added
add_sequence_info_replicate <- function(data) {
  if ("Sequence" %in% names(data)) {
    return(data)
  }

  subjects <- unique(data$Subject)
  seq_map <- vapply(subjects, function(s) {
    subj_data <- data[data$Subject == s, ]
    subj_data <- subj_data[order(as.numeric(as.character(subj_data$Period))), ]
    paste(as.character(subj_data$Treatment), collapse = "")
  }, character(1))

  seq_df <- data.frame(Subject = subjects, Sequence = seq_map, stringsAsFactors = FALSE)
  data <- merge(data, seq_df, by = "Subject", all.x = TRUE)
  return(data)
}

#' Calculate Within-Subject Variability from Mixed-Effects Model
#'
#' Extracts within-subject (residual) variance and computes CV_wR from the
#' nlme mixed-effects model fitted for a replicate design.
#'
#' @param mixed_result Output from perform_replicate_mixed_effects
#' @param design_info Output from detect_replicate_design
#' @return List with cv_wr (%), sigma_wr (SD), sigma2_wr (variance)
calculate_within_subject_variability <- function(mixed_result, design_info) {

  vc <- mixed_result$variance_components

  # nlme::VarCorr returns a character matrix; "Variance" column contains the values.
  # The Residual row is identified by rowname "Residual".
  sigma2_res <- tryCatch({
    # VarCorr is a character matrix with "Variance" and "StdDev" columns
    variance_col <- vc[, "Variance"]
    # Find Residual row
    res_idx <- which(rownames(vc) == "Residual")
    if (length(res_idx) == 0) res_idx <- nrow(vc)
    as.numeric(variance_col[res_idx])
  }, error = function(e) NA_real_)

  # Fallback to model sigma if VarCorr parsing failed
  if (is.null(sigma2_res) || is.na(sigma2_res) || sigma2_res <= 0) {
    sigma2_res <- as.numeric(mixed_result$model$sigma)^2
  }

  sigma_wr <- sqrt(sigma2_res)
  cv_wr <- sqrt(exp(sigma2_res) - 1) * 100  # exact CV from log-scale variance

  bioeq_log(sprintf("Within-subject variance (sigma2_wR)=%.6f, SD=%.6f, CV_wR=%.2f%%",
                     sigma2_res, sigma_wr, cv_wr), "DEBUG")

  return(list(
    sigma2_wr = sigma2_res,
    sigma_wr  = sigma_wr,
    cv_wr     = cv_wr
  ))
}

#' Calculate Unscaled Confidence Interval from Mixed-Effects Model
#'
#' Extracts the treatment effect and its SE from the nlme model and
#' computes the standard 90% CI on the ratio scale.
#'
#' @param mixed_result Output from perform_replicate_mixed_effects
#' @param alpha Significance level (one-sided, default 0.05 for 90% CI)
#' @return List with point_estimate, ci_lower, ci_upper, confidence_level,
#'         treatment_diff (log scale), degrees_freedom
calculate_unscaled_ci <- function(mixed_result, alpha) {

  model <- mixed_result$model
  model_summary <- summary(model)

  # Extract treatment coefficient and SE from fixed-effects table
  tTable <- model_summary$tTable
  trt_rows <- grepl("^Treatment", rownames(tTable), ignore.case = TRUE)

  if (!any(trt_rows)) {
    stop("No Treatment fixed effect found in mixed model t-table. Rows: ",
         paste(rownames(tTable), collapse = ", "))
  }

  # Take first Treatment row (Treatment T vs R as reference)
  trt_row <- tTable[trt_rows, , drop = FALSE][1, ]
  treatment_diff <- trt_row["Value"]
  treatment_se   <- trt_row["Std.Error"]
  df_val         <- trt_row["DF"]

  # t-value for one-sided alpha (two one-sided tests = 90% CI when alpha = 0.05)
  t_val <- qt(1 - alpha, df_val)

  ci_lower_log <- treatment_diff - t_val * treatment_se
  ci_upper_log <- treatment_diff + t_val * treatment_se

  point_estimate <- exp(treatment_diff) * 100
  ci_lower       <- exp(ci_lower_log) * 100
  ci_upper       <- exp(ci_upper_log) * 100

  bioeq_log(sprintf("Treatment diff (log)=%.6f SE=%.6f DF=%.1f -> %g%% CI [%.4f%%, %.4f%%]",
                     treatment_diff, treatment_se, df_val, round((1 - 2 * alpha) * 100, 2), ci_lower, ci_upper), "DEBUG")

  return(list(
    point_estimate   = point_estimate,
    ci_lower         = ci_lower,
    ci_upper         = ci_upper,
    confidence_level = (1 - alpha * 2) * 100,
    treatment_diff   = treatment_diff,
    treatment_se     = treatment_se,
    degrees_freedom  = df_val,
    ci_lower_log     = ci_lower_log,
    ci_upper_log     = ci_upper_log
  ))
}

#' Calculate Scaled (Reference-Scaled ABE) CI from Mixed-Effects Model
#'
#' Uses within-subject reference variance to compute scaled limits and
#' applies the standard linearized criterion (Howe UCB) for scaled ABE.
#' This is the ABE-with-scaling fallback when CV_wR > 30% but full RSABE
#' is not selected. For full replicate studies with ABE type, falls back
#' to unscaled CI to avoid over-widening limits without regulatory basis.
#'
#' @param mixed_result Output from perform_replicate_mixed_effects
#' @param variability Output from calculate_within_subject_variability
#' @param alpha Significance level (default 0.05)
#' @return CI list (same structure as calculate_unscaled_ci)
calculate_scaled_ci <- function(mixed_result, variability, alpha) {
  # For ABE analysis type, always use unscaled limits regardless of CV
  # (scaling is only appropriate in RSABE/ABEL workflows)
  bioeq_log("Scaling requested but ABE uses fixed limits - reverting to unscaled CI", "DEBUG")
  calculate_unscaled_ci(mixed_result, alpha)
}

# =============================================================================
# SECTION 4: DATA VALIDATION AND PREPARATION FUNCTIONS
# =============================================================================

#' Validate BE Study Data
#'
#' @param data Raw study data
#' @param design Expected study design
#' @return Validated and standardized data
validate_be_data <- function(data, design) {
  
  # Check basic data structure
  if (!is.data.frame(data) || nrow(data) == 0) {
    stop("Data must be a non-empty data frame")
  }
  
  # Data should already have standardized column names from Shiny upload process
  # No need to call standardize_column_names() - removed to avoid redundancy
  
  # Check required columns
  required_cols <- get_required_columns(design)
  missing_cols <- setdiff(required_cols, names(data))
  
  if (length(missing_cols) > 0) {
    stop("Missing required columns for ", design, " design: ", 
         paste(missing_cols, collapse = ", "),
         "\nAvailable columns: ", paste(names(data), collapse = ", "))
  }
  
  # Validate data quality
  data <- validate_data_quality(data, design)
  
  return(data)
}

#' Validate Data Quality - Simplified
#'
#' @param data Study data
#' @param design Study design
#' @param missing_data_method Method for handling missing data (simplified to complete cases only)
#' @return Quality-validated data
validate_data_quality <- function(data, design, missing_data_method = "complete") {
  
  # Use complete cases approach - remove rows with missing critical data
  critical_cols <- get_required_columns(design)
  data <- data[complete.cases(data[critical_cols]), ]
  
  if (missing_data_method != "complete") {
    bioeq_log("Missing data method simplified to complete cases approach", "DEBUG")
  }
  
  # Validate subject consistency
  data <- validate_subject_consistency(data, design)
  
  # Validate formulation coding
  data <- validate_formulation_coding(data)
  
  # Validate numeric parameters
  data <- validate_numeric_parameters(data)
  
  return(data)
}

#' Validate PK Parameters
#'
#' @param data Study data
#' @param parameters Requested parameters
#' @return Available validated parameters
validate_pk_parameters <- function(data, parameters) {
  
  pk_params <- intersect(parameters, names(data))
  
  if (length(pk_params) == 0) {
    stop("No PK parameters found in data. Available columns: ", 
         paste(names(data), collapse = ", "))
  }
  
  bioeq_log(sprintf("Found PK parameters: %s", paste(pk_params, collapse = ", ")), "DEBUG")
  return(pk_params)
}

#' Prepare Parameter Data for Analysis
#'
#' @param data Study data
#' @param parameter Parameter name
#' @return Prepared parameter data
prepare_parameter_data <- function(data, parameter) {
  
  # Ensure parameter exists
  if (!parameter %in% names(data)) {
    stop("Parameter '", parameter, "' not found in data")
  }
  
  # Convert parameter to numeric if needed
  param_values <- data[[parameter]]
  if (!is.numeric(param_values)) {
    bioeq_log(sprintf("Converting %s to numeric", parameter), "DEBUG")
    param_values <- as.numeric(as.character(param_values))
    data[[parameter]] <- param_values
  }
  
  # Filter data for the parameter (remove NA and non-positive values)
  param_data <- data[!is.na(param_values) & param_values > 0, ]
  
  if (nrow(param_data) == 0) {
    stop("No valid data for parameter '", parameter, "' (all values are NA or <= 0)")
  }
  
  # Add log-transformed parameter (now safe since we validated numeric > 0)
  param_data$log_param <- log(param_data[[parameter]])
  
  # Ensure proper factor levels
  param_data$Subject <- as.factor(param_data$Subject)
  param_data$Treatment <- as.factor(param_data$Treatment)
  
  if ("Period" %in% names(param_data)) {
    param_data$Period <- as.factor(param_data$Period)
  }
  
  bioeq_log(sprintf("Prepared %d observations for %s", nrow(param_data), parameter), "DEBUG")
  return(param_data)
}

# =============================================================================
# SECTION 5: UTILITY AND HELPER FUNCTIONS
# =============================================================================

#' Detect Study Design from Data
#'
#' @param data Study data
#' @return Detected design
detect_study_design <- function(data) {
  
  # Count observations per subject
  obs_per_subject <- table(data$Subject)
  unique_obs_counts <- unique(obs_per_subject)
  
  # Check for period column existence
  has_period <- "Period" %in% names(data)
  
  if (has_period) {
    max_periods <- max(as.numeric(as.character(data$Period)), na.rm = TRUE)
    
    if (max_periods == 2 && all(obs_per_subject == 2)) {
      return("2x2x2")
    } else if (max_periods > 2) {
      return("replicate")
    }
  }
  
  # If no period or single observation per subject
  if (all(obs_per_subject == 1)) {
    return("parallel")
  }
  
  # Default fallback
  warning("Could not auto-detect design, defaulting to parallel")
  return("parallel")
}

#' Create Analysis Configuration
#'
#' @param regulatory_standard Regulatory standard
#' @param custom_config Custom configuration
#' @return Analysis configuration
create_analysis_config <- function(regulatory_standard, custom_config) {
  
  base_configs <- list(
    FDA = list(
      alpha = 0.05,
      be_limits = c(0.8, 1.25),
      confidence_level = 90,
      primary_params = c("AUC0t", "AUC0inf", "Cmax"),
      scaling_threshold = 30,
      scaling_cap = c(0.8, 1.25),
      tmax_required = FALSE
    ),
    EMA = list(
      alpha = 0.05,
      be_limits = c(0.8, 1.25),
      confidence_level = 90,
      primary_params = c("AUC0t", "AUC0inf", "Cmax"),
      scaling_threshold = 30,
      scaling_cap = c(0.69, 1.43),
      tmax_required = FALSE
    ),
    ICH = list(
      alpha = 0.05,
      be_limits = c(0.8, 1.25),
      confidence_level = 90,
      primary_params = c("AUC0t", "AUC0inf", "Cmax"),
      scaling_threshold = 30,
      scaling_cap = c(0.8, 1.25),
      tmax_required = FALSE
    )
  )
  
  config <- base_configs[[regulatory_standard]]
  
  # Override with custom settings
  if (!is.null(custom_config)) {
    config <- modifyList(config, custom_config)
  }
  
  config$regulatory_standard <- regulatory_standard
  return(config)
}

#' Evaluate Bioequivalence
#'
#' @param confidence_intervals CI results for all parameters
#' @param be_limits Bioequivalence limits
#' @return Bioequivalence conclusions
evaluate_bioequivalence <- function(confidence_intervals, be_limits) {
  
  # Filter out invalid parameter names (NA, NULL, empty)
  valid_params <- names(confidence_intervals)
  valid_params <- valid_params[!is.na(valid_params) & !is.null(valid_params) & valid_params != ""]
  confidence_intervals <- confidence_intervals[valid_params]
  
  # NOTE: every message in this function is DEBUG-level, not just the noisy
  # ones - this function is called up to twice per BE run for the same
  # parameters (see be_crossover_2x2x2()/be_replicate(), which both call it
  # once directly AND once already inside extract_be_from_anova()), so at
  # any visible log level its progress lines would print twice. The
  # analysis's actual bioequivalence conclusion is reported once by
  # print_be_analysis_summary() (R/analysis_summary.R), not here.
  bioeq_log(sprintf("Evaluating bioequivalence for %d parameters", length(confidence_intervals)), "DEBUG")

  be_conclusions <- list()

  # Handle BE limits - check if they're already in percentage or decimal format
  # Default to standard ABE limits if be_limits is null or invalid
  if (is.null(be_limits) || all(is.na(be_limits)) || length(be_limits) == 0) {
    bioeq_log("BE limits not provided or invalid - using default ABE limits: 80.00% - 125.00%", "DEBUG")
    lower_limit <- 80.0
    upper_limit <- 125.0
  } else if (is.list(be_limits) && "lower" %in% names(be_limits)) {
    # Already in percentage format from the analysis setup
    lower_limit <- be_limits$lower
    upper_limit <- be_limits$upper
  } else if (is.numeric(be_limits) && max(be_limits, na.rm = TRUE) > 10) {
    # Already in percentage format
    lower_limit <- ifelse(length(be_limits) >= 1, be_limits[1], 80.0)
    upper_limit <- ifelse(length(be_limits) >= 2, be_limits[2], 125.0)
  } else if (is.numeric(be_limits) && length(be_limits) >= 2) {
    # Decimal format - convert to percentage
    lower_limit <- be_limits[1] * 100
    upper_limit <- be_limits[2] * 100
  } else {
    # Fallback to default limits
    bioeq_log("Invalid BE limits format - using default ABE limits: 80.00% - 125.00%", "DEBUG")
    lower_limit <- 80.0
    upper_limit <- 125.0
  }

  bioeq_log(sprintf("BE limits: %.1f%% - %.1f%%", lower_limit, upper_limit), "DEBUG")
  
  for (param in names(confidence_intervals)) {
    ci <- confidence_intervals[[param]]
    
    # Use per-parameter limits_used if already set on the CI result (from extract_be_from_anova)
    if (!is.null(ci$limits_used)) {
      param_lower <- ci$limits_used$lower %||% lower_limit
      param_upper <- ci$limits_used$upper %||% upper_limit
    } else {
      param_lower <- lower_limit
      param_upper <- upper_limit
    }
    
    # Handle different CI structure possibilities
    ci_lower <- NULL
    ci_upper <- NULL
    point_est <- NULL
    
    # Try to extract confidence interval bounds
    if ("ci_lower" %in% names(ci) && !is.na(ci$ci_lower)) {
      ci_lower <- ci$ci_lower
      ci_upper <- ci$ci_upper
      point_est <- ci$point_estimate
    } else if ("log_ci_lower" %in% names(ci) && !is.na(ci$log_ci_lower)) {
      # Use log-scale CIs if regular CIs are NA (for log-transformed parameters)
      ci_lower <- exp(ci$log_ci_lower) * 100  # Convert from log scale to percentage
      ci_upper <- exp(ci$log_ci_upper) * 100
      point_est <- exp(ci$log_point_estimate) * 100
      bioeq_log(sprintf("Using log-scale CI values converted to %%: lower=%.2f, upper=%.2f",
                        ci_lower, ci_upper), "DEBUG")
    } else if (length(ci) >= 2 && is.numeric(ci)) {
      # Handle vector format
      ci_lower <- ci[1]
      ci_upper <- ci[2]
      point_est <- mean(c(ci_lower, ci_upper))
    } else {
      bioeq_log(sprintf("Unknown CI structure for %s - available fields: %s",
                        param, paste(names(ci), collapse = ", ")), "DEBUG")
      be_conclusions[[param]] <- NA
      next
    }

    # Validate CI values before BE evaluation
    if (is.null(ci_lower) || is.null(ci_upper) || is.na(ci_lower) || is.na(ci_upper)) {
      bioeq_log(sprintf("Invalid CI values for %s: lower=%s, upper=%s",
                        param, ci_lower, ci_upper), "DEBUG")
      be_conclusions[[param]] <- NA
      next
    }

    # Evaluate bioequivalence with robust error handling
    # Validate all values before logical operations
    if (is.null(param_lower) || is.null(param_upper) || is.na(param_lower) || is.na(param_upper)) {
      bioeq_log(sprintf("Invalid BE limits for %s: lower=%s, upper=%s",
                        param, param_lower, param_upper), "DEBUG")
      be_conclusions[[param]] <- NA
      next
    }

    tryCatch({
      # CI bounds are rounded to two decimals for every limit type
      condition1 <- round(ci_lower, 2) >= param_lower
      condition2 <- round(ci_upper, 2) <= param_upper

      if (is.na(condition1) || is.na(condition2)) {
        bioeq_log(sprintf("NA conditions in BE evaluation for %s", param), "DEBUG")
        is_be <- FALSE
      } else {
        is_be <- condition1 && condition2
      }

      bioeq_log(sprintf("%s: CI [%.1f%%, %.1f%%] vs Limits [%.1f%%, %.1f%%] -> %s",
                        param, ci_lower, ci_upper, param_lower, param_upper,
                        ifelse(is_be, "Bioequivalent", "Not Bioequivalent")), "DEBUG")

    }, error = function(e) {
      bioeq_log(sprintf("Error in BE evaluation for %s: %s", param, e$message), "DEBUG")
      is_be <- FALSE
    })

    be_conclusions[[param]] <- is_be

    status <- ifelse(is_be, "BIOEQUIVALENT", "NOT BIOEQUIVALENT")
    bioeq_log(sprintf("%s: %.1f%% (%.1f%% - %.1f%%) %s",
                      param, point_est, ci_lower, ci_upper, status), "DEBUG")
  }

  # Summary
  valid_conclusions <- be_conclusions[!is.na(be_conclusions)]
  if (length(valid_conclusions) > 0) {
    be_count <- sum(unlist(valid_conclusions), na.rm = TRUE)
    total_count <- length(valid_conclusions)
    bioeq_log(sprintf("Summary: %d of %d parameters are bioequivalent", be_count, total_count), "DEBUG")
  }

  return(be_conclusions)
}

#' Create BE Results Object
#'
#' @param design Study design
#' @param data Study data
#' @param ... Additional result components
#' @return Standardized BE results object
create_be_results <- function(design, data, ...) {
  
  result <- list(
    design = design,
    data = data,
    n_subjects = length(unique(data$Subject)),
    ...
  )
  
  class(result) <- c("bioeq", "list")
  return(result)
}

# =============================================================================
# SECTION 7: HELPER FUNCTIONS FOR STATISTICAL COMPUTATIONS
# =============================================================================

#' Validate Subject Consistency
#'
#' @param data Study data
#' @param design Study design
#' @return Validated data
validate_subject_consistency <- function(data, design) {
  # Check for proper subject-period combinations
  if (design == "2x2x2") {
    # Each subject should have exactly 2 observations
    obs_per_subject <- table(data$Subject)
    invalid_subjects <- names(obs_per_subject)[obs_per_subject != 2]
    
    if (length(invalid_subjects) > 0) {
      warning("Removing subjects with != 2 observations: ", paste(invalid_subjects, collapse = ", "))
      data <- data[!data$Subject %in% invalid_subjects, ]
    }
  } else if (design == "replicate") {
    # Check for replicate design requirements
    design_info <- detect_replicate_design(data)
    
    if (design_info$is_partial_replicate) {
      # For partial replicate, check reference formulation replication
      formulations <- unique(data$Treatment)
      ref_formulation <- if ("Reference" %in% formulations) {
        "Reference"
      } else if ("R" %in% formulations) {
        "R"
      } else {
        formulations[1]
      }
      
      # Count reference observations per subject without dplyr
      ref_data <- data[data$Treatment == ref_formulation, ]
      ref_counts <- tapply(rep(1, nrow(ref_data)), ref_data$Subject, sum)
      
      subjects_with_ref_replicates <- sum(ref_counts >= 2, na.rm = TRUE)
      
      if (subjects_with_ref_replicates == 0) {
        warning("Partial replicate design requires subjects with multiple reference observations")
      }
    }
  }
  
  return(data)
}

#' Get Required Columns by Design
get_required_columns <- function(design) {
  switch(design,
    "2x2x2" = c("Subject", "Period", "Treatment"),
    "parallel" = c("Subject", "Treatment"),
    "replicate" = c("Subject", "Period", "Treatment"),
    "auto" = c("Subject", "Treatment")  # Minimum for auto-detection
  )
}

#' Validate Numeric Parameters
#'
#' @param data Study data
#' @return Data with validated numeric parameters
validate_numeric_parameters <- function(data) {
  # Identify potential PK parameters (numeric columns excluding ID variables)
  id_cols <- c("Subject", "Period", "Treatment", "Sequence")
  numeric_cols <- names(data)[sapply(data, is.numeric)]
  pk_cols <- setdiff(numeric_cols, id_cols)
  
  # Check for negative or zero values in PK parameters
  for (col in pk_cols) {
    if (any(data[[col]] <= 0, na.rm = TRUE)) {
      warning("Found non-positive values in ", col, " - these will be excluded from analysis")
    }
  }
  
  return(data)
}

#' Validate Treatment Coding
#'
#' @param data Study data
#' @return Data with validated formulation coding
validate_formulation_coding <- function(data) {
  # Standardize formulation levels
  if ("Treatment" %in% names(data)) {
    # Map common formulation codes
    data$Treatment <- as.character(data$Treatment)
    data$Treatment[data$Treatment %in% c("T", "Test", "1")] <- "Test"
    data$Treatment[data$Treatment %in% c("R", "Reference", "2")] <- "Reference"
    data$Treatment <- as.factor(data$Treatment)
    
    # Check that we have both levels
    levels_present <- levels(data$Treatment)
    if (!"Test" %in% levels_present || !"Reference" %in% levels_present) {
      warning("Missing Test or Reference formulation in data")
    }
  }
  
  return(data)
}

# =============================================================================
# SECTION 8: ADVANCED REPLICATE DESIGN FUNCTIONS
# =============================================================================

#' Detect Replicate Design Type and Structure
#'
#' @param data Study data with Subject, Period, Treatment columns
#' @return List with design information
detect_replicate_design <- function(data) {
  
  # Data should already have standardized capitalized column names from Shiny upload
  # PREFER Sequence column if available (most accurate), otherwise infer from Period/Treatment
  
  # Check minimum required columns
  if (!"Subject" %in% colnames(data)) {
    stop("Data must contain Subject column. Found: ", paste(colnames(data), collapse = ", "))
  }
  
  # PREFERRED METHOD: Use Sequence column if available
  if ("Sequence" %in% colnames(data)) {
    bioeq_log("Using Sequence column for design detection (most accurate)", "DEBUG")
    
    # Extract unique sequences
    sequences <- unique(data$Sequence)
    sequences <- sequences[!is.na(sequences)]
    
    if (length(sequences) == 0) {
      stop("Sequence column exists but contains no valid data")
    }
    
    # Determine periods from sequence length
    n_periods <- nchar(as.character(sequences[1]))
    
    # Count subjects per sequence
    sequence_dist <- table(sapply(unique(data$Subject), function(s) {
      as.character(data$Sequence[data$Subject == s][1])
    }))
    
    # Build design info
    design_info <- list()
    design_info$sequences <- as.character(sequences)
    design_info$n_periods <- n_periods
    design_info$sequence_distribution <- sequence_dist
    design_info$n_subjects_total <- length(unique(data$Subject))
    design_info$n_subjects_complete <- length(unique(data$Subject))
    design_info$subjects_with_missing_periods <- character(0)
    design_info$n_subjects_incomplete <- 0
    
    # Helper: classify a sequence pattern by its structure (treatment-letter agnostic).
    # Returns one of: "full_rep_4", "partial_rep_3", "full_rep_3", "simple_2", "other"
    # The actual treatment letters (T/R, A/B, etc.) don't matter — only the pattern of
    # each subject receiving Test and Reference, with at least one being replicated.
    classify_seq_pattern <- function(seqs) {
      seqs <- as.character(seqs)
      # All sequences must have the same length
      if (length(unique(nchar(seqs))) != 1) return("other")
      np <- nchar(seqs[1])
      # Get the set of distinct letters used across all sequences
      all_letters <- unique(unlist(strsplit(seqs, "")))
      # Replicate designs use exactly 2 treatments
      if (length(all_letters) != 2) return("other")
      # For each sequence, check letter counts
      counts_list <- lapply(strsplit(seqs, ""), function(chars) sort(as.integer(table(chars))))
      if (np == 4) {
        # Full replicate 2x2x4: each subject gets 2 of each treatment (e.g. TRTR, RTRT, ABAB, BABA)
        ok <- all(sapply(counts_list, function(cnt) length(cnt) == 2 && all(cnt == c(2, 2))))
        if (ok && length(seqs) >= 2) return("full_rep_4")
        return("other")
      } else if (np == 3) {
        # Partial replicate (TRR/RTR/RRT or TRT/RTT etc.): one treatment appears 2x, the other 1x
        cnts <- sapply(counts_list, function(cnt) paste(cnt, collapse = ","))
        # Each sequence has counts (1,2) — one treatment replicated, the other given once
        if (all(cnts == "1,2")) {
          # Distinguish full 3-period replicate (each subject gets BOTH replicated across cohort
          # via two sequences like TRT and RTR) from partial replicate (TRR/RTR/RRT)
          # Simple heuristic: if exactly 2 sequences and they are "mirror" patterns
          # (e.g. TRT/RTR = positions swap), it's full 3-period replicate; otherwise partial.
          if (length(seqs) == 2) {
            s1 <- strsplit(seqs[1], "")[[1]]
            s2 <- strsplit(seqs[2], "")[[1]]
            if (all(s1 != s2)) return("full_rep_3")  # each position differs
          }
          return("partial_rep_3")
        }
        return("other")
      } else if (np == 2) {
        return("simple_2")
      }
      return("other")
    }

    seq_class <- classify_seq_pattern(sequences)

    # Detect design type from sequences (treatment-letter agnostic)
    if (n_periods == 4) {
      if (seq_class == "full_rep_4") {
        design_info$design_name <- "2x2x4 (Full Replicate)"
        design_info$design_type <- "2x2x4 Full Replicate"
        design_info$is_replicate <- TRUE
        design_info$is_partial_replicate <- FALSE
      } else {
        design_info$design_name <- "4-Period Crossover"
        design_info$design_type <- "4-Period Crossover"
        design_info$is_replicate <- FALSE
        design_info$is_partial_replicate <- FALSE
      }
    } else if (n_periods == 3) {
      if (seq_class == "partial_rep_3") {
        design_info$design_name <- "2x2x3 (Partial Replicate)"
        design_info$design_type <- "2x2x3 Partial Replicate"
        design_info$is_replicate <- TRUE
        design_info$is_partial_replicate <- TRUE
      } else if (seq_class == "full_rep_3") {
        # 2 treatments, 2 sequences, 3 periods (TRT/RTR): both T and R are
        # replicated across the two sequences, so both s_wT and s_wR are
        # estimable — a 3-period full replicate. (Notation: 2×2×3, matching the
        # partial-replicate label above; the previous "2x3x3" wrongly implied 3
        # sequences.)
        design_info$design_name <- "2x2x3 Full Replicate (TRT/RTR)"
        design_info$design_type <- "2x2x3 Full Replicate"
        design_info$is_replicate <- TRUE
        design_info$is_partial_replicate <- FALSE
      } else {
        design_info$design_name <- "3-Period Crossover"
        design_info$design_type <- "3-Period Crossover"
        design_info$is_replicate <- FALSE
        design_info$is_partial_replicate <- FALSE
      }
    } else if (n_periods == 2) {
      # Balaam's design (2-period, 4-sequence: TR/RT/TT/RR) is a replicate
      # design that replicateBE handles. Each subject gets two periods, but
      # the TT and RR sequences allow within-subject variability estimation.
      # Detect by: 2 periods + at least 3 distinct sequences containing at
      # least one homo-treatment sequence (TT or RR).
      seq_chars_list <- strsplit(as.character(sequences), "")
      has_homo <- any(sapply(seq_chars_list, function(ch) length(unique(ch)) == 1))
      if (length(sequences) >= 3 && has_homo) {
        design_info$design_name <- "Balaam (2x4x2 Replicate)"
        design_info$design_type <- "2x4x2 Balaam"
        design_info$is_replicate <- TRUE
        design_info$is_partial_replicate <- FALSE
      } else {
        design_info$design_name <- "2x2x2 Crossover"
        design_info$design_type <- "2x2x2 Crossover"
        design_info$is_replicate <- FALSE
        design_info$is_partial_replicate <- FALSE
      }
    } else {
      design_info$design_name <- paste0(n_periods, "-Period Crossover")
      design_info$design_type <- paste0(n_periods, "-Period Crossover")
      design_info$is_replicate <- FALSE
      design_info$is_partial_replicate <- FALSE
    }
    
    return(design_info)
  }
  
  # FALLBACK METHOD: Infer from Period and Treatment columns
  bioeq_log("Sequence column not found - inferring design from Period and Treatment", "DEBUG")
  
  required_cols <- c("Period", "Treatment")
  if (!all(required_cols %in% colnames(data))) {
    stop("Data must contain Period and Treatment columns (or Sequence column). Found: ", 
         paste(colnames(data), collapse = ", "))
  }
  
  # Prefer Sequence column if available, otherwise use Treatment
  use_sequence <- "Sequence" %in% colnames(data)
  
  if (use_sequence) {
    bioeq_log("Using Sequence column for design detection", "DEBUG")
    # Extract pattern from Sequence column directly
    subjects <- unique(data$Subject)
    subject_patterns <- data.frame(
      Subject = character(),
      pattern = character(),
      n_periods = numeric(),
      has_missing_periods = logical(),
      stringsAsFactors = FALSE
    )
    
    for (subj in subjects) {
      subj_data <- data[data$Subject == subj, ]
      
      # Get sequence from first row (should be same for all rows of same subject)
      pattern <- as.character(subj_data$Sequence[1])
      n_periods <- nchar(pattern)  # RTRT = 4, TRR = 3, etc.
      
      # Check for missing periods
      expected_periods <- 1:n_periods
      actual_periods <- unique(subj_data$Period)
      has_missing <- !all(expected_periods %in% actual_periods)
      
      subject_patterns <- rbind(subject_patterns, data.frame(
        Subject = subj,
        pattern = pattern,
        n_periods = n_periods,
        has_missing_periods = has_missing,
        stringsAsFactors = FALSE
      ))
    }
    
  } else {
    # Fallback: use Treatment column to build pattern
    if (!"Treatment" %in% colnames(data)) {
      stop("Data must contain either Sequence or Treatment column for design detection")
    }
    
    bioeq_log("Using Treatment column to infer design (Sequence column preferred)", "DEBUG")
    
    subjects <- unique(data$Subject)
    subject_patterns <- data.frame(
      Subject = character(),
      pattern = character(),
      n_periods = numeric(),
      has_missing_periods = logical(),
      stringsAsFactors = FALSE
    )
    
    for (subj in subjects) {
      subj_data <- data[data$Subject == subj, ]
      subj_data <- subj_data[order(subj_data$Period), ]
      
      # Check for missing periods
      expected_periods <- 1:max(subj_data$Period)
      actual_periods <- subj_data$Period
      has_missing <- !all(expected_periods %in% actual_periods)
      
      pattern <- paste(subj_data$Treatment, collapse = "")
      n_periods <- nrow(subj_data)
      
      subject_patterns <- rbind(subject_patterns, data.frame(
        Subject = subj,
        pattern = pattern,
        n_periods = n_periods,
        has_missing_periods = has_missing,
        stringsAsFactors = FALSE
      ))
    }
  }
  
  # Identify subjects with missing periods
  subjects_with_missing <- subject_patterns$Subject[subject_patterns$has_missing_periods]
  
  # Filter to complete subjects only for design detection
  complete_patterns <- subject_patterns[!subject_patterns$has_missing_periods, ]
  
  # Get unique patterns from complete subjects
  unique_patterns <- unique(complete_patterns$pattern)
  n_periods <- max(complete_patterns$n_periods)
  
  # Determine design type based on complete subjects only
  design_info <- list()
  
  if (n_periods == 3) {
    # Check for 2x2x3 designs (TRR, RTT, etc.)
    if (any(grepl("TRR|RTT", unique_patterns))) {
      design_info$design_name <- "2x2x3 (Partial Replicate)"
      design_info$design_type <- "2x2x3 Partial Replicate"
      design_info$is_replicate <- TRUE
      design_info$is_partial_replicate <- TRUE
      design_info$sequences <- unique_patterns
    } else if (any(grepl("TRT|RTR", unique_patterns))) {
      design_info$design_name <- "2x3x3 (Full Replicate)"
      design_info$design_type <- "2x3x3 Full Replicate"
      design_info$is_replicate <- TRUE
      design_info$is_partial_replicate <- FALSE
      design_info$sequences <- unique_patterns
    } else {
      design_info$design_name <- "3-Period Crossover"
      design_info$design_type <- "3-Period Crossover"
      design_info$is_replicate <- FALSE
      design_info$is_partial_replicate <- FALSE
      design_info$sequences <- unique_patterns
    }
  } else if (n_periods == 4) {
    # Check for 2x2x4 designs
    if (any(grepl("TRTR|RTRT", unique_patterns))) {
      design_info$design_name <- "2x2x4 (Full Replicate)"
      design_info$design_type <- "2x2x4 Full Replicate"
      design_info$is_replicate <- TRUE
      design_info$is_partial_replicate <- FALSE
      design_info$sequences <- unique_patterns
    } else {
      design_info$design_name <- "4-Period Crossover"
      design_info$design_type <- "4-Period Crossover"
      design_info$is_replicate <- FALSE
      design_info$is_partial_replicate <- FALSE
      design_info$sequences <- unique_patterns
    }
  } else if (n_periods == 2) {
    # Standard 2x2x2 crossover
    design_info$design_name <- "2x2x2 Crossover"
    design_info$design_type <- "2x2x2 Crossover"
    design_info$is_replicate <- FALSE
    design_info$is_partial_replicate <- FALSE
    design_info$sequences <- unique_patterns
  } else {
    design_info$design_name <- paste0(n_periods, "-Period Crossover")
    design_info$design_type <- paste0(n_periods, "-Period Crossover")
    design_info$is_replicate <- FALSE
    design_info$is_partial_replicate <- FALSE
    design_info$sequences <- unique_patterns
  }
  
  design_info$n_periods <- n_periods
  design_info$n_subjects_complete <- nrow(complete_patterns)
  design_info$n_subjects_total <- nrow(subject_patterns)
  design_info$sequence_distribution <- table(complete_patterns$pattern)
  design_info$subjects_with_missing_periods <- subjects_with_missing
  design_info$n_subjects_incomplete <- length(subjects_with_missing)
  
  # Add warnings if there are subjects with missing data
  if (length(subjects_with_missing) > 0) {
    design_info$warnings <- paste0(
      "WARNING: ", length(subjects_with_missing), 
      " subject(s) have missing periods and were excluded from design detection: ",
      paste(head(subjects_with_missing, 10), collapse = ", "),
      if (length(subjects_with_missing) > 10) " ..." else ""
    )
  }
  
  return(design_info)
}