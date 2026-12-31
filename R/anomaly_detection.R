# BioEQ - Anomaly / Fraud Detection Analysis Functions
#
# Pure-R analysis functions for the Anomaly Detection Shiny module.
# Detection methods are organised by category and operate on concentration-
# time profile matrices (rows = subject-period, cols = nominal time).
#
# References:
#   - Fuglsang A. Detection of data manipulation in bioequivalence trials.
#     Eur J Pharm Sci (2021), PMID 33053409 (pairwise profile similarity ranking)
#   - Schuetz H. Data Manipulation in Bioequivalence. BE Working Group,
#     Brussels, 29 Nov 2023 (most/least similar profiles, dilution slopes)

# =============================================================================
# Profile preparation
# =============================================================================

#' Build a (subject-period) x time concentration matrix
#'
#' @param data Long-format data frame with Subject, Time, Concentration, and
#'   optionally Treatment / Period columns.
#' @param treatment Optional treatment filter (e.g. "T" or "R"). NULL keeps all.
#' @return list(matrix = numeric matrix, ids = character, treatments = character,
#'   periods = character or NULL, times = numeric)
prepare_profile_matrix <- function(data,
                                    treatment = NULL,
                                    subject_col = "Subject",
                                    time_col = "Time",
                                    conc_col = "Concentration",
                                    treatment_col = "Treatment",
                                    period_col = "Period") {
  if (!subject_col %in% names(data) || !time_col %in% names(data) ||
      !conc_col %in% names(data)) {
    stop("Data must contain Subject, Time, and Concentration columns")
  }

  d <- data
  d[[subject_col]] <- as.character(d[[subject_col]])

  if (!is.null(treatment) && treatment_col %in% names(d)) {
    d <- d[d[[treatment_col]] %in% treatment, , drop = FALSE]
  }

  has_period <- period_col %in% names(d)
  has_trt    <- treatment_col %in% names(d)

  d$.id <- if (has_period && has_trt) {
    paste(d[[subject_col]], d[[period_col]], d[[treatment_col]], sep = "_")
  } else if (has_trt) {
    paste(d[[subject_col]], d[[treatment_col]], sep = "_")
  } else {
    d[[subject_col]]
  }

  times <- sort(unique(as.numeric(d[[time_col]])))
  ids   <- unique(d$.id)

  M <- matrix(NA_real_, nrow = length(ids), ncol = length(times),
              dimnames = list(ids, as.character(times)))

  for (i in seq_along(ids)) {
    sub <- d[d$.id == ids[i], , drop = FALSE]
    idx <- match(as.numeric(sub[[time_col]]), times)
    M[i, idx] <- as.numeric(sub[[conc_col]])
  }

  # Carry metadata for display
  meta <- unique(d[, c(".id", subject_col,
                       intersect(c(treatment_col, period_col), names(d))),
                  drop = FALSE])
  meta <- meta[match(ids, meta$.id), , drop = FALSE]

  list(matrix = M, ids = ids, times = times, meta = meta)
}

# =============================================================================
# Internal helpers
# =============================================================================

`%||%` <- function(a, b) if (is.null(a)) b else a

# Iterate every unordered pair (i < j); returns indices as two integer vectors
.pair_indices <- function(n) {
  if (n < 2) return(list(i = integer(0), j = integer(0)))
  ij <- which(upper.tri(matrix(0, n, n)), arr.ind = TRUE)
  list(i = ij[, 1], j = ij[, 2])
}

# =============================================================================
# Pair comparisons: duplicate, dilution, over-spike, reordered samples
# =============================================================================
#
# Every pair of profiles is compared sample by sample at corresponding nominal
# sampling times, using points where both concentrations are > 0. All measures
# use the concentrations as measured (no transformation). Each comparison type
# is ranked on its own. Profile 1 (A) is the profile evaluated; Profile 2 (B)
# the candidate created from it.
#
#   Duplicate          Profile similarity = 1 - duplicate CV, where each
#                      matched sample pair gives a relative difference
#                      d_t = (B_t - A_t) / ((A_t + B_t) / 2) and the profile's
#                      duplicate CV = sqrt(sum(d_t^2) / (2n)) (precision estimated
#                      from duplicate pairs). 1 = identical; every sample weighted
#                      equally; floored at 0. Ranked high to low.
#                      Per-sample % difference = 100 x |d_t|; mean and maximum
#                      reported.
#   Dilution           B = f x A with f < 1 (same factor for every sample)
#   Over-spike         B = f x A with f > 1
#                      r_t = B_t / A_t; f = mean(r_t);
#                      score = CV of r_t (%) (0 = constant ratio); low to high.
#                      Each pair is oriented by its median ratio (< 1 dilution,
#                      > 1 over-spike).
#   Reordered samples  each sample of A is matched to one sample of B regardless
#                      of order (smallest with smallest, ...); score = mean
#                      per-sample % difference of the matched samples; low to high.

PAIR_COMPARISONS <- c(duplicate = "Duplicate", dilution = "Dilution",
                      overspike = "Over-spike", reordered = "Reordered samples")

PAIR_SCORE_COL <- c(duplicate = "similarity", dilution = "ratio_cv",
                    overspike = "ratio_cv", reordered = "reorder_pdiff")

# TRUE = higher score is the closer match (ranked high to low)
PAIR_SCORE_DESC <- c(duplicate = TRUE, dilution = FALSE, overspike = FALSE, reordered = FALSE)

#' Score every pair of profiles for all comparison types
#'
#' @param M profile matrix (rows = subject-period profiles, cols = nominal times)
#' @param subjects subject ID for each row of M
#' @param min_points minimum number of common positive samples to score a pair
run_pair_screen <- function(M, subjects, min_points = 5) {
  ids <- rownames(M)
  pi  <- .pair_indices(nrow(M))
  n_pairs <- length(pi$i)
  out <- data.frame(id1 = ids[pi$i], id2 = ids[pi$j],
                    subject1 = as.character(subjects[pi$i]),
                    subject2 = as.character(subjects[pi$j]),
                    stringsAsFactors = FALSE)
  out$pair_type <- ifelse(out$subject1 == out$subject2, "Same subject", "Between subjects")
  num <- function() rep(NA_real_, n_pairs)
  n_common <- integer(n_pairs)
  similarity <- dup_cv <- pdiff_mean <- pdiff_max <- med_ratio <- reorder_pdiff <- num()
  # ratio statistics in both directions: _ab = B / A, _ba = A / B
  f_ab <- cv_ab <- min_ab <- max_ab <- f_ba <- cv_ba <- min_ba <- max_ba <- num()
  n_moved <- max_move <- rep(NA_integer_, n_pairs)
  reorder_map <- rep(NA_character_, n_pairs)
  ratio_stats <- function(r) c(mean(r), 100 * stats::sd(r) / mean(r), min(r), max(r))
  for (k in seq_len(n_pairs)) {
    a <- M[pi$i[k], ]; b <- M[pi$j[k], ]
    ok <- !is.na(a) & !is.na(b) & a > 0 & b > 0
    n <- sum(ok); n_common[k] <- n
    if (n < min_points) next
    pos <- which(ok)
    a <- a[ok]; b <- b[ok]
    # Duplicate
    rd <- (b - a) / ((a + b) / 2)          # per-sample relative difference
    dup_cv[k] <- sqrt(sum(rd^2) / (2 * n))  # duplicate CV of the profile
    similarity[k] <- max(0, 1 - dup_cv[k])
    pdiff_mean[k] <- 100 * mean(abs(rd))
    pdiff_max[k]  <- 100 * max(abs(rd))
    # Dilution / over-spike: per-sample ratios
    r <- b / a
    med_ratio[k] <- stats::median(r)
    x <- ratio_stats(r);     f_ab[k] <- x[1]; cv_ab[k] <- x[2]; min_ab[k] <- x[3]; max_ab[k] <- x[4]
    x <- ratio_stats(1 / r); f_ba[k] <- x[1]; cv_ba[k] <- x[2]; min_ba[k] <- x[3]; max_ba[k] <- x[4]
    # Reordered samples
    oa <- order(a); ob <- order(b)
    moved <- oa != ob
    n_moved[k] <- sum(moved)
    reorder_pdiff[k] <- mean(100 * abs(b[ob] - a[oa]) / ((a[oa] + b[ob]) / 2))
    max_move[k] <- max(abs(oa - ob))
    if (any(moved)) {
      mv <- which(moved)
      reorder_map[k] <- paste(sprintf("%d\u2192%d", pos[oa[mv]], pos[ob[mv]]), collapse = ", ")
    }
  }
  out$n_common <- n_common
  out$similarity <- similarity; out$dup_cv <- dup_cv; out$pdiff_mean <- pdiff_mean; out$pdiff_max <- pdiff_max
  out$med_ratio <- med_ratio
  out$f_ab <- f_ab; out$cv_ab <- cv_ab; out$min_ab <- min_ab; out$max_ab <- max_ab
  out$f_ba <- f_ba; out$cv_ba <- cv_ba; out$min_ba <- min_ba; out$max_ba <- max_ba
  out$reorder_pdiff <- reorder_pdiff; out$n_moved <- n_moved; out$max_move <- max_move
  out$reorder_map <- reorder_map
  out
}

#' Rank pairs for one comparison type
#'
#' @param P output of run_pair_screen()
#' @param type one of names(PAIR_COMPARISONS)
#' @param opts comparison-specific settings:
#'   dilution:  max_factor (keep f <= this, e.g. 0.90)
#'   overspike: min_factor (keep f >= this, e.g. 1.10)
#'   reordered: min_moved      (minimum samples that change position)
#'              max_move       (maximum positions any sample moves; NA = any)
#' @return P with eligible rows only, Rank within pair type, sorted by Rank
rank_pair_comparison <- function(P, type, opts = list()) {
  type <- match.arg(type, names(PAIR_COMPARISONS))
  if (type %in% c("dilution", "overspike")) {
    # Orient each pair so Profile 2 = f x Profile 1 in the direction tested:
    # median ratio B/A < 1 is a dilution of A, > 1 an over-spike of A.
    flip <- !is.na(P$med_ratio) & (if (type == "dilution") P$med_ratio >= 1 else P$med_ratio <= 1)
    P[flip, c("id1", "id2", "subject1", "subject2")] <- P[flip, c("id2", "id1", "subject2", "subject1")]
    pick <- function(ab, ba) ifelse(flip, P[[ba]], P[[ab]])
    P$factor        <- pick("f_ab", "f_ba")
    P$ratio_cv      <- pick("cv_ab", "cv_ba")
    P$ratio_min     <- pick("min_ab", "min_ba")
    P$ratio_max     <- pick("max_ab", "max_ba")
    P$reorder_map[flip] <- NA_character_
  }
  score <- P[[PAIR_SCORE_COL[[type]]]]
  keep <- !is.na(score)
  if (type == "dilution") {
    keep <- keep & P$factor <= (opts$max_factor %||% 1)
  } else if (type == "overspike") {
    keep <- keep & P$factor >= (opts$min_factor %||% 1)
  } else if (type == "reordered") {
    keep <- keep & P$n_moved >= (opts$min_moved %||% 2)
    mm <- opts$max_move
    if (!is.null(mm) && !is.na(mm)) keep <- keep & P$max_move <= mm
  }
  keep[is.na(keep)] <- FALSE
  P <- P[keep, , drop = FALSE]
  P$score <- P[[PAIR_SCORE_COL[[type]]]]
  desc <- PAIR_SCORE_DESC[[type]]
  key <- if (desc) -P$score else P$score
  P$Rank <- NA_real_
  for (ty in unique(P$pair_type)) {
    idx <- which(P$pair_type == ty)
    P$Rank[idx] <- rank(key[idx], ties.method = "min")
  }
  P[order(P$Rank, P$pair_type), , drop = FALSE]
}
