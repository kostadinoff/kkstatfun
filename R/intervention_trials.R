#' Cluster-Randomized Trial Analysis
#'
#' Estimates treatment effects for cluster-randomized trials on individual-level
#' data, adjusting standard errors for clustering via cluster-robust sandwich
#' estimators (`sandwich::vcovCL`) and reporting the within-arm intracluster
#' correlation coefficient (ICC), planning design effect (DEFF), and effective
#' sample size.
#'
#' @param data A data frame or tibble containing patient-level data.
#' @param outcome Column name (bare name or string) for the outcome variable
#'   (continuous numeric, or binary 0/1, logical, or two-level factor/character).
#' @param treatment Column name (bare name or string) for the two-arm treatment
#'   indicator. Supports `0/1` (or two-value) numeric (smaller value = reference,
#'   larger = treated), logical (`FALSE` = reference, `TRUE` = treated),
#'   two-level factors (first level = reference, second = treated), and
#'   two-level character vectors (sorted alphabetically, first = reference).
#'   Override the reference arm explicitly via `reference`.
#' @param cluster Column name (bare name or string) identifying the cluster unit
#'   (e.g., hospital, clinic, general practice, or village).
#' @param alpha Significance level for confidence intervals (default `0.05`).
#' @param reference Optional value naming the reference (control) arm explicitly
#'   (matched against the observed values of `treatment`). Default `NULL` uses
#'   the type-based convention described under `treatment`.
#'
#' @return A one-row tidy tibble (of class `kk_cluster_trial` for ungrouped
#'   data; grouped `dplyr::group_by()` input returns a stacked per-group
#'   tibble) containing:
#'   \describe{
#'     \item{n_clusters}{Total number of clusters.}
#'     \item{n_patients}{Total number of complete-case participants.}
#'     \item{estimate}{Cluster-adjusted treatment effect (mean difference for
#'       continuous outcomes; log-odds ratio for binary outcomes).}
#'     \item{se_unadjusted}{Naive individual-level standard error ignoring clustering.}
#'     \item{se_cluster}{Cluster-robust sandwich standard error (`sandwich::vcovCL`).}
#'     \item{conf.low}{Lower confidence limit based on `se_cluster`.}
#'     \item{conf.high}{Upper confidence limit based on `se_cluster`.}
#'     \item{p.value}{Two-sided p-value based on `se_cluster`.}
#'     \item{icc}{Within-arm intracluster correlation coefficient (ICC),
#'       estimated after removing the treatment-arm mean effect.}
#'     \item{deff}{Planning design effect accounting for cluster size and
#'       cluster-size variation.}
#'     \item{effective_n}{Planning-equivalent effective sample size
#'       (`round(n_patients / deff)`).}
#'     \item{method}{Regression and variance-estimation method used.}
#'     \item{interpretation}{Human-readable summary of the trial results.}
#'     \item{contrast}{Explicit arm comparison string (`"<treated> vs <reference>"`).}
#'   }
#'
#' @details
#' **Within-arm ICC.** The intracluster correlation coefficient is estimated
#' from an arm-adjusted ANOVA (`y ~ factor(arm) + factor(cluster)`), so
#' between-cluster variance is computed *within* arms after removing the
#' treatment-arm mean:
#' \deqn{\widehat{\mathrm{ICC}} = \max\!\left(0,\; \frac{MS_B - MS_W}{MS_B + (m_0 - 1)\,MS_W}\right),}
#' where \eqn{MS_B} is the arm-adjusted between-cluster mean square, \eqn{MS_W}
#' is the within-cluster residual mean square, and \eqn{m_0} is the exact
#' ANOVA variance-component coefficient
#' \eqn{m_0 = \mathrm{tr}\{(P_{\mathrm{arm+cluster}} - P_{\mathrm{arm}}) Z Z^\top\} / df_B},
#' where \eqn{Z} is the cluster indicator matrix. For standard cluster-randomized
#' designs (clusters nested within arms), \eqn{m_0} equals the pooled within-arm
#' effective cluster size and reduces to the common cluster size \eqn{m} when all
#' clusters are equal. For continuous outcomes, \eqn{\widehat{\mathrm{ICC}}} is
#' strictly invariant to any additive treatment shift. For binary 0/1 outcomes,
#' the ANOVA ICC is an observed-scale moment estimator whose value can vary with
#' arm prevalences because binary variance depends on the mean. When outcomes
#' are constant or residual degrees of freedom are zero (e.g., all clusters of
#' size 1), ICC, DEFF, and effective sample size are returned as `NA`.
#'
#' **Planning design effect (DEFF) and effective sample size.** When all
#' clusters have equal size \eqn{m}, \eqn{\mathrm{DEFF} = 1 + (m - 1)\,\mathrm{ICC}}.
#' For unequal cluster sizes \eqn{m_j}, \code{kk_cluster_trial()} reports the
#' planning design effect of Eldridge, Ashby & Kerry (2006):
#' \deqn{\mathrm{DEFF} = 1 + \left\{(1 + CV_m^2)\,\bar{m} - 1\right\}\mathrm{ICC} = 1 + \left(\frac{\sum_j m_j^2}{N} - 1\right)\mathrm{ICC},}
#' where \eqn{CV_m = \sqrt{\frac{1}{K}\sum_j (m_j - \bar{m})^2} / \bar{m}} uses
#' the population standard deviation of cluster sizes (reducing identically to
#' \eqn{1 + (m - 1)\,\mathrm{ICC}} when \eqn{CV_m = 0}). Both `deff` and
#' `effective_n` are planning summaries; under strongly asymmetric cluster sizes
#' between arms, the exact variance inflation of the fitted contrast can differ.
#'
#' **Cluster-robust inference.** Treatment effects are estimated with linear
#' regression (continuous outcomes) or logistic regression (binary outcomes) and
#' cluster-robust sandwich standard errors (`sandwich::vcovCL`). Nested cluster
#' trials require at least 2 clusters per arm (and at least 4 clusters total).
#' With a small number of clusters (e.g., fewer than 20--30), asymptotic
#' sandwich SEs and normal-reference p-values can be anti-conservative; consider
#' cluster-level t-tests or mixed-effects models with small-sample degrees of
#' freedom in that setting (Bland & Kerry, 1997; Kerry & Bland, 1998).
#'
#' @references
#' Bland JM, Kerry SM (1997). Statistics notes: Trials randomised in clusters.
#' \emph{BMJ}, 315:600. \doi{10.1136/bmj.315.7108.600}
#'
#' Kerry SM, Bland JM (1998). Statistics notes: Sample size in cluster
#' randomisation. \emph{BMJ}, 316:549. \doi{10.1136/bmj.316.7130.549}
#'
#' Kerry SM, Bland JM (1998). Statistics notes: The intracluster correlation
#' coefficient in cluster randomisation. \emph{BMJ}, 316:1455.
#' \doi{10.1136/bmj.316.7142.1455}
#'
#' Eldridge SM, Ashby D, Kerry S (2006). Sample size for cluster randomized
#' trials: effect of coefficient of variation of cluster size and analysis
#' method. \emph{Int J Epidemiol}, 35(5):1292-1300.
#' \doi{10.1093/ije/dyl129}
#'
#' Woodward M (2014). \emph{Epidemiology: Study Design and Data Analysis},
#' 3rd Edition, Chapter 7.4.2. Chapman & Hall/CRC.
#'
#' @seealso [kk_crossover_trial()], [kk_sample_size_epi()], [kk_icc()]
#'
#' @export
#' @examples
#' library(dplyr)
#' set.seed(42)
#' cluster_df <- tibble(
#'   cluster_id = rep(1:20, each = 15),
#'   treatment = factor(
#'     rep(rep(c("Control", "Intervention"), each = 10), each = 15),
#'     levels = c("Control", "Intervention")
#'   ),
#'   outcome = rnorm(
#'     300,
#'     mean = 50 + ifelse(rep(rep(c(0, 1), each = 10), each = 15) == 1, 5, 0) +
#'       rep(rnorm(20, 0, 2), each = 15),
#'     sd = 4
#'   )
#' )
#' kk_cluster_trial(cluster_df, outcome, treatment, cluster_id)
kk_cluster_trial <- function(data, outcome, treatment, cluster,
                             alpha = 0.05, reference = NULL) {
  if (dplyr::is_grouped_df(data)) {
    return(.kk_by_group(data, match.call(), parent.frame()))
  }

  validate_data_frame(data)
  if (!is.numeric(alpha) || length(alpha) != 1L || !is.finite(alpha) ||
      alpha <= 0 || alpha >= 1) {
    stop("`alpha` must be a single finite number strictly between 0 and 1.")
  }

  out_col <- .kk_colname(rlang::enquo(outcome))
  trt_col <- .kk_colname(rlang::enquo(treatment))
  cls_col <- .kk_colname(rlang::enquo(cluster))

  missing_cols <- setdiff(c(out_col, trt_col, cls_col), names(data))
  if (length(missing_cols) > 0L) {
    stop("Column(s) not found in data: ", paste(missing_cols, collapse = ", "))
  }

  df <- data %>%
    dplyr::select(dplyr::all_of(c(out_col, trt_col, cls_col))) %>%
    stats::na.omit()

  if (nrow(df) == 0L) {
    stop("No complete cases remaining after removing missing values.")
  }

  # Parse and validate two-arm treatment indicator
  trt_raw <- df[[trt_col]]
  if (is.factor(trt_raw)) {
    trt_f <- droplevels(trt_raw)
    lvls <- levels(trt_f)
    if (length(lvls) != 2L) {
      stop("`treatment` must have exactly 2 distinct arms; found ", length(lvls), ".")
    }
    trt_chr <- as.character(trt_f)
    default_ref <- lvls[1]
    default_trt <- lvls[2]
  } else if (is.logical(trt_raw)) {
    u_trt <- unique(trt_raw)
    if (length(u_trt) != 2L) {
      stop("`treatment` must have exactly 2 distinct arms; found ", length(u_trt), ".")
    }
    trt_chr <- as.character(trt_raw)
    default_ref <- "FALSE"
    default_trt <- "TRUE"
  } else if (is.numeric(trt_raw)) {
    u_trt <- sort(unique(trt_raw))
    if (length(u_trt) != 2L) {
      stop("`treatment` must have exactly 2 distinct arms; found ", length(u_trt), ".")
    }
    trt_chr <- as.character(trt_raw)
    default_ref <- as.character(u_trt[1])
    default_trt <- as.character(u_trt[2])
  } else {
    trt_f <- factor(as.character(trt_raw))
    lvls <- levels(trt_f)
    if (length(lvls) != 2L) {
      stop("`treatment` must have exactly 2 distinct arms; found ", length(lvls), ".")
    }
    trt_chr <- as.character(trt_f)
    default_ref <- lvls[1]
    default_trt <- lvls[2]
  }

  if (!is.null(reference)) {
    ref_chr <- as.character(reference)[1]
    arm_set <- c(default_ref, default_trt)
    if (!ref_chr %in% arm_set) {
      stop("`reference` ('", ref_chr, "') not found among treatment arms: ",
           paste(arm_set, collapse = ", "), ".")
    }
    ref_label <- ref_chr
    trt_label <- setdiff(arm_set, ref_chr)[1]
  } else {
    ref_label <- default_ref
    trt_label <- default_trt
  }
  trt_num <- as.integer(trt_chr == trt_label)
  contrast_label <- paste0(trt_label, " vs ", ref_label)

  # Parse outcome (continuous numeric or binary 0/1, logical, or 2-level factor/character)
  y_raw <- df[[out_col]]
  if (is.logical(y_raw)) {
    y_vec <- as.integer(y_raw)
    is_binary <- TRUE
  } else if (is.factor(y_raw)) {
    lvls_y <- levels(y_raw)
    if (length(lvls_y) == 2L) {
      y_vec <- as.integer(y_raw == lvls_y[2])
      is_binary <- TRUE
    } else {
      y_f <- droplevels(y_raw)
      if (nlevels(y_f) != 2L) {
        stop("Non-numeric `outcome` must have 2 levels; found ", nlevels(y_f), ".")
      }
      y_vec <- as.integer(y_f) - 1L
      is_binary <- TRUE
    }
  } else if (is.character(y_raw)) {
    y_f <- factor(y_raw)
    if (nlevels(y_f) != 2L) {
      stop("Non-numeric `outcome` must have exactly 2 levels; found ", nlevels(y_f), ".")
    }
    y_vec <- as.integer(y_f) - 1L
    is_binary <- TRUE
  } else if (is.numeric(y_raw)) {
    y_vec <- as.numeric(y_raw)
    is_binary <- all(y_vec %in% c(0, 1))
  } else {
    stop("`outcome` must be numeric (continuous or 0/1), logical, or a two-level factor/character.")
  }

  cls_fac <- droplevels(factor(df[[cls_col]]))
  n_clusters <- nlevels(cls_fac)
  n_patients <- nrow(df)

  if (n_clusters < 4L) {
    stop("Cluster RCT analysis requires at least 4 clusters.")
  }

  work_df <- data.frame(y = y_vec, trt = trt_num, cls = cls_fac)

  # Check whether clusters are nested within arms (standard CRT)
  arms_per_cls <- tapply(work_df$trt, work_df$cls, function(z) length(unique(z)))
  is_nested <- all(arms_per_cls == 1L)
  if (is_nested) {
    n_cls_0 <- length(unique(work_df$cls[work_df$trt == 0L]))
    n_cls_1 <- length(unique(work_df$cls[work_df$trt == 1L]))
    if (n_cls_0 < 2L || n_cls_1 < 2L) {
      stop(
        "Cluster RCT inference requires at least 2 clusters per arm; found ",
        n_cls_0, " in reference arm ('", ref_label, "') and ",
        n_cls_1, " in treated arm ('", trt_label, "')."
      )
    }
  }

  y_is_constant <- (length(unique(y_vec)) < 2L)
  if (y_is_constant) {
    warning("Outcome has zero variance across all observations; inference and ICC are undefined.",
            call. = FALSE)
  }

  if (is_binary) {
    fit <- suppressWarnings(stats::glm(y ~ trt, data = work_df, family = stats::binomial()))
    arm_p <- c(mean(work_df$y[work_df$trt == 0L]), mean(work_df$y[work_df$trt == 1L]))
    has_sep <- any(arm_p == 0 | arm_p == 1) || !isTRUE(fit$converged)
    if (has_sep && !y_is_constant) {
      warning(
        "Binary outcome exhibits arm-level separation or non-convergence in logistic regression; ",
        "Wald confidence intervals and p-values may be unreliable.",
        call. = FALSE
      )
    }
  } else {
    fit <- stats::lm(y ~ trt, data = work_df)
  }

  # Unadjusted SE and cluster-robust SE
  sum_fit <- summary(fit)
  est <- unname(stats::coef(fit)[["trt"]])
  se_unadj <- unname(sum_fit$coefficients["trt", 2])

  vcov_cl <- sandwich::vcovCL(fit, cluster = work_df$cls)
  se_clust <- unname(sqrt(max(0, vcov_cl["trt", "trt"])))

  z <- stats::qnorm(1 - alpha / 2)
  if (y_is_constant || !is.finite(se_clust) || se_clust <= 0) {
    ci_low <- NA_real_
    ci_high <- NA_real_
    p_val <- NA_real_
  } else {
    ci_low <- est - z * se_clust
    ci_high <- est + z * se_clust
    p_val <- 2 * stats::pnorm(-abs(est / se_clust))
  }

  # Within-arm ICC via arm-adjusted ANOVA (exact rank-aware projection m0 for
  # both nested unequal-size and crossed cluster/arm designs)
  anova_fit <- stats::lm(y ~ factor(trt) + cls, data = work_df)
  anova_tbl <- stats::anova(anova_fit)

  ms_b <- anova_tbl["cls", "Mean Sq"]
  df_b <- anova_tbl["cls", "Df"]
  ms_w <- anova_tbl["Residuals", "Mean Sq"]
  df_w <- anova_tbl["Residuals", "Df"]

  cluster_sizes <- as.numeric(table(work_df$cls))
  m0 <- NA_real_
  if (!is.na(df_b) && df_b > 0) {
    X1 <- stats::model.matrix(~ factor(trt), data = work_df)
    X12 <- stats::model.matrix(~ factor(trt) + cls, data = work_df)
    Z <- stats::model.matrix(~ 0 + cls, data = work_df)
    qr1 <- qr(X1)
    qr12 <- qr(X12)
    Q1 <- qr.Q(qr1)[, seq_len(qr1$rank), drop = FALSE]
    Q12 <- qr.Q(qr12)[, seq_len(qr12$rank), drop = FALSE]
    rank_diff <- qr12$rank - qr1$rank
    if (rank_diff > 0L) {
      m0 <- (sum((crossprod(Q12, Z))^2) - sum((crossprod(Q1, Z))^2)) / rank_diff
    }
  }

  if (y_is_constant || is.na(df_b) || df_b <= 0 || is.na(df_w) || df_w <= 0 ||
      !is.finite(ms_b) || !is.finite(ms_w) || !is.finite(m0) || m0 <= 1) {
    icc_val <- NA_real_
    deff_val <- NA_real_
    eff_n <- NA_real_
  } else {
    denom <- ms_b + (m0 - 1) * ms_w
    icc_val <- if (denom > 0) max(0, (ms_b - ms_w) / denom) else NA_real_
    # Planning DEFF accounting for unequal cluster sizes (Eldridge et al. 2006):
    # DEFF = 1 + ((1 + CV_m^2) * m_bar - 1) * ICC = 1 + (sum(m_j^2) / N - 1) * ICC
    m_deff <- sum(cluster_sizes^2) / n_patients
    deff_val <- if (is.na(icc_val)) NA_real_ else 1 + (m_deff - 1) * icc_val
    eff_n <- if (is.na(deff_val)) NA_real_ else round(n_patients / deff_val)
  }

  ci_pct <- round(100 * (1 - alpha))
  effect_unit <- if (is_binary) "log-OR" else "mean difference"
  interp <- paste0(
    "Cluster RCT Analysis (", n_clusters, " clusters, N = ", n_patients, " patients; ",
    contrast_label, "):\n",
    "Treatment effect (", effect_unit, ") = ", sprintf("%.2f", est),
    " (Cluster-robust ", ci_pct, "% CI: ",
    if (is.na(ci_low)) "NA" else sprintf("%.2f", ci_low), " to ",
    if (is.na(ci_high)) "NA" else sprintf("%.2f", ci_high),
    ", p = ", if (is.na(p_val)) "NA" else format.pval(p_val, digits = 3), "). ",
    "Within-arm ICC = ", if (is.na(icc_val)) "NA" else sprintf("%.3f", icc_val),
    ", Planning DEFF = ", if (is.na(deff_val)) "NA" else sprintf("%.2f", deff_val),
    " (Effective N = ", if (is.na(eff_n)) "NA" else eff_n, ")."
  )

  # Append `contrast` after all legacy columns so positional consumers are unaffected
  res <- tibble::tibble(
    n_clusters = n_clusters,
    n_patients = n_patients,
    estimate = est,
    se_unadjusted = se_unadj,
    se_cluster = se_clust,
    conf.low = ci_low,
    conf.high = ci_high,
    p.value = p_val,
    icc = icc_val,
    deff = deff_val,
    effective_n = eff_n,
    method = paste0(
      "Cluster-Adjusted ",
      if (is_binary) "Logistic" else "Linear",
      " Regression (Sandwich vcovCL)"
    ),
    interpretation = interp,
    contrast = contrast_label
  )

  class(res) <- c("kk_cluster_trial", class(res))
  return(res)
}


#' 2x2 Crossover Trial Analysis (Grizzle Model)
#'
#' Performs Grizzle's two-stage statistical analysis for 2x2 crossover trials on patient-level data,
#' testing for sequence/carryover effects, period effects, and direct treatment effects.
#'
#' @param data A data frame or tibble containing patient-level trial data.
#' @param id Column name (quoted or unquoted) for patient identifier.
#' @param sequence Column name (quoted or unquoted) for treatment sequence (e.g. `"AB"` vs `"BA"`).
#' @param period1 Column name (quoted or unquoted) for outcome measurement in Period 1.
#' @param period2 Column name (quoted or unquoted) for outcome measurement in Period 2.
#' @param alpha Significance level for confidence intervals (default `0.05`).
#'
#' @return A tidy tibble of class `kk_crossover_trial` containing carryover test, period test, and treatment effect estimates.
#'
#' @details
#' Implements Grizzle's 2-stage crossover trial model as outlined in Woodward (2014), Chapter 7.5.
#' Stage 1 checks for carryover (sequence) effect using patient sum scores ($Y_1 + Y_2$).
#' Stage 2 evaluates period differences ($Y_1 - Y_2$) and derives the direct treatment effect.
#'
#' @export
#' @examples
#' library(dplyr)
#' set.seed(123)
#' crossover_df <- tibble(
#'   patient_id = 1:30,
#'   sequence = rep(c("AB", "BA"), each = 15),
#'   period1 = rnorm(30, mean = 100, sd = 10),
#'   period2 = rnorm(30, mean = ifelse(sequence == "AB", 90, 105), sd = 10)
#' )
#' kk_crossover_trial(crossover_df, patient_id, sequence, period1, period2)
kk_crossover_trial <- function(data, id, sequence, period1, period2, alpha = 0.05) {
  if (dplyr::is_grouped_df(data)) {
    return(.kk_by_group(data, match.call(), parent.frame()))
  }

  id_col <- rlang::as_name(rlang::enquo(id))
  seq_col <- rlang::as_name(rlang::enquo(sequence))
  p1_col <- rlang::as_name(rlang::enquo(period1))
  p2_col <- rlang::as_name(rlang::enquo(period2))

  df <- data %>%
    dplyr::select(dplyr::all_of(c(id_col, seq_col, p1_col, p2_col))) %>%
    stats::na.omit()

  seq_vals <- unique(df[[seq_col]])
  if (length(seq_vals) != 2) {
    stop("Crossover trial requires exactly 2 sequences (e.g. 'AB' and 'BA').")
  }

  seq1 <- seq_vals[1]
  seq2 <- seq_vals[2]

  df$patient_sum <- df[[p1_col]] + df[[p2_col]]
  df$patient_diff <- (df[[p1_col]] - df[[p2_col]]) / 2

  # Stage 1: Carryover / Sequence effect test on patient sums
  t_carryover <- stats::t.test(patient_sum ~ get(seq_col), data = df)
  p_carryover <- t_carryover$p.value

  # Stage 2: Period effect test on patient diffs
  t_period <- stats::t.test(patient_diff ~ get(seq_col), data = df)
  p_period <- t_period$p.value

  # Direct Treatment effect estimate
  # Difference in diffs between sequences
  grp1 <- df %>% dplyr::filter(.data[[seq_col]] == seq1)
  grp2 <- df %>% dplyr::filter(.data[[seq_col]] == seq2)

  mean_diff1 <- mean(grp1$patient_diff)
  mean_diff2 <- mean(grp2$patient_diff)

  trt_est <- mean_diff1 - mean_diff2

  n1 <- nrow(grp1)
  n2 <- nrow(grp2)
  var1 <- stats::var(grp1$patient_diff)
  var2 <- stats::var(grp2$patient_diff)

  sp2 <- ((n1 - 1) * var1 + (n2 - 1) * var2) / (n1 + n2 - 2)
  se_trt <- sqrt(sp2 * (1 / n1 + 1 / n2))

  df_trt <- n1 + n2 - 2
  t_crit <- stats::qt(1 - alpha / 2, df = df_trt)

  ci_low <- trt_est - t_crit * se_trt
  ci_high <- trt_est + t_crit * se_trt
  p_trt <- 2 * (1 - stats::pt(abs(trt_est / se_trt), df = df_trt))

  interp <- paste0(
    "2x2 Crossover Trial Analysis (N = ", n1 + n2, " patients):\n",
    "Carryover/Sequence effect test p = ", format.pval(p_carryover, digits = 3),
    if (p_carryover < 0.10) " (WARNING: Significant carryover effect detected; treatment effect may be confounded)." else " (No significant carryover effect).", "\n",
    "Treatment effect = ", sprintf("%.2f", trt_est),
    " (95% CI: ", sprintf("%.2f", ci_low), " to ", sprintf("%.2f", ci_high),
    ", p = ", format.pval(p_trt, digits = 3), ")."
  )

  res <- tibble::tibble(
    n_patients = n1 + n2,
    seq1_label = as.character(seq1),
    seq2_label = as.character(seq2),
    carryover_p = p_carryover,
    period_p = p_period,
    treatment_effect = trt_est,
    std.error = se_trt,
    conf.low = ci_low,
    conf.high = ci_high,
    p.value = p_trt,
    method = "Grizzle 2-Stage 2x2 Crossover Analysis",
    interpretation = interp
  )

  class(res) <- c("kk_crossover_trial", class(res))
  return(res)
}
