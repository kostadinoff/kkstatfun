# ============================================================
# MODEL VALIDATION & CAUSAL WEIGHTING
# ============================================================

#' Calibration Table of a Risk Model (KK)
#'
#' @description Assesses how well predicted probabilities from a binary risk
#'   model agree with observed event rates. Returns the grouped calibration
#'   table (mean predicted vs. observed risk within equal-count risk groups)
#'   suitable for plotting a calibration curve, carrying the Brier score and the
#'   Hosmer-Lemeshow goodness-of-fit test as attributes. This complements
#'   discrimination measures such as [kk_roc()].
#'
#'   For a one-row summary of calibration statistics (Hosmer-Lemeshow, O/E
#'   ratio, calibration slope and intercept) rather than the per-group table,
#'   use [kk_calibration()].
#'
#' @param data Data frame.
#' @param truth Binary outcome column (bare name or string); coerced to 0/1.
#' @param predicted Predicted-probability column (bare name or string), on the
#'   0-1 scale.
#' @param groups Number of risk groups for the calibration table and
#'   Hosmer-Lemeshow test (default 10).
#'
#' @return Tibble (the per-group calibration table) with attributes `brier` and
#'   `hosmer_lemeshow` (a one-row tibble with the chi-square statistic, degrees
#'   of freedom, and p-value).
#'
#' @seealso [kk_calibration()] for the one-row summary form.
#'
#' @examples
#' set.seed(42)
#' df <- data.frame(y = rbinom(500, 1, 0.3))
#' df$p <- plogis(qlogis(0.3) + 0.5 * scale(df$y) + rnorm(500))
#' cal <- kk_calibration_table(df, y, p)
#' cal
#' attr(cal, "brier")
#' attr(cal, "hosmer_lemeshow")
#'
#' @export
kk_calibration_table <- function(data, truth, predicted, groups = 10) {
              validate_data_frame(data)

              truth_name <- .kk_colname(rlang::enquo(truth))
              pred_name <- .kk_colname(rlang::enquo(predicted))
              missing_cols <- setdiff(c(truth_name, pred_name), names(data))
              if (length(missing_cols) > 0) {
                            stop("Column(s) not found in data: ", paste(missing_cols, collapse = ", "))
              }

              y_raw <- data[[truth_name]]
              y <- if (is.factor(y_raw)) as.integer(y_raw) - 1L else as.numeric(y_raw)
              p <- data[[pred_name]]
              ok <- stats::complete.cases(y, p)
              y <- y[ok]; p <- p[ok]
              if (!all(y %in% c(0, 1))) stop("`truth` must be binary (0/1).")
              if (any(p < 0 | p > 1)) stop("`predicted` must be probabilities in [0, 1].")

              # Brier score
              brier <- mean((p - y)^2)

              # Risk groups by quantiles of predicted probability
              qs <- stats::quantile(p, probs = seq(0, 1, length.out = groups + 1),
                                    na.rm = TRUE, type = 7)
              qs[1] <- -Inf; qs[length(qs)] <- Inf
              grp <- cut(p, breaks = unique(qs), include.lowest = TRUE, labels = FALSE)

              cal <- tibble::tibble(grp = grp, y = y, p = p) %>%
                            dplyr::group_by(.data$grp) %>%
                            dplyr::summarise(
                                          n = dplyr::n(),
                                          observed_events = sum(.data$y),
                                          observed_rate = mean(.data$y),
                                          predicted_rate = mean(.data$p),
                                          .groups = "drop"
                            )

              # Hosmer-Lemeshow statistic
              o1 <- cal$observed_events
              e1 <- cal$predicted_rate * cal$n
              o0 <- cal$n - o1
              e0 <- (1 - cal$predicted_rate) * cal$n
              hl_stat <- sum((o1 - e1)^2 / e1 + (o0 - e0)^2 / e0, na.rm = TRUE)
              hl_df <- nrow(cal) - 2
              hl_p <- stats::pchisq(hl_stat, df = hl_df, lower.tail = FALSE)

              attr(cal, "brier") <- brier
              attr(cal, "hosmer_lemeshow") <- tibble::tibble(
                            statistic = hl_stat, df = hl_df, p.value = hl_p
              )
              cal
}

#' Inverse-Probability-of-Treatment Weighting (KK)
#'
#' @description Estimates a propensity score from the supplied covariates,
#'   constructs inverse-probability-of-treatment weights (ATE or ATT, optionally
#'   stabilized), and estimates the weighted marginal treatment effect for
#'   either a **binary** outcome (risk difference and risk ratio) or a
#'   **continuous** outcome (mean difference). Use [kk_smd()] to assess
#'   pre-weighting balance and compute weighted standardized mean differences
#'   with `attr(res, "weights")` (aligned via `attr(res, "row_index")`) to verify
#'   post-weighting balance.
#'
#' @param data Data frame.
#' @param treatment Binary treatment column (bare name or string); accepts 0/1
#'   numeric, logical, or two-level factor/character (first level = control,
#'   second level = treated).
#' @param outcome Outcome column (bare name or string). Binary outcomes (0/1
#'   numeric, logical, or two-level factor/character) yield weighted risk
#'   difference and risk ratio; continuous numeric outcomes yield the weighted
#'   mean difference.
#' @param covariates Character vector of covariate names for the propensity
#'   score logistic model. Must not include `treatment` or `outcome`.
#' @param estimand Target causal estimand: `"ATE"` (average treatment effect in
#'   the whole population, default) or `"ATT"` (average treatment effect among
#'   the treated).
#' @param stabilize Use stabilized weights for ATE (default `TRUE`). Ignored for
#'   ATT, where treated units receive weight 1 and control units receive
#'   \eqn{\hat{e}(X) / \{1 - \hat{e}(X)\}}.
#' @param conf.level Confidence level (default `0.95`).
#' @param se_method Variance estimation method: `"robust"` (default, HC2
#'   sandwich standard errors treating weights as fixed, falling back to HC0
#'   with an explicit `"robust (HC0)"` label when any observation leverage
#'   reaches 1) or `"bootstrap"` (non-parametric percentile bootstrap that
#'   refits both the propensity-score model and the weighted outcome model in
#'   every replicate to propagate propensity-score estimation uncertainty).
#' @param n_boot Number of bootstrap resamples when `se_method = "bootstrap"`
#'   (default `200`, minimum `20`, must be a finite whole number). Ignored when
#'   `se_method = "robust"`.
#' @param outcome_type Outcome scale: `"auto"` (default: detects 0/1 numeric,
#'   logical, and two-level factor/character as `"binary"`, other numeric as
#'   `"continuous"`), or explicitly `"binary"` / `"continuous"` to disambiguate
#'   edge cases such as an all-zero numeric outcome.
#'
#' @return A tibble with columns `estimand`, `metric`, `estimate`, `std.error`
#'   (on the analysis scale: difference scale for Risk/Mean difference, log
#'   scale for Risk ratio), `conf.low`, `conf.high`, `p.value`, `conf.level`,
#'   and `se_method`. On ungrouped calls (grouped `dplyr::group_by()` input
#'   returns the stacked per-group tibble without pooled attributes), the
#'   returned tibble carries the following attributes:
#'   \describe{
#'     \item{weights}{Numeric vector of IPTW weights for the complete-case rows.}
#'     \item{propensity}{Named numeric vector of estimated propensity scores.}
#'     \item{row_index}{Integer vector of row positions in `data` retained after
#'       complete-case filtering, aligning `weights` and `propensity` back to
#'       `data`.}
#'     \item{diagnostics}{A three-row tibble (`Overall`, `Treated`, `Control`)
#'       summarizing `n`, `min_weight`, `mean_weight`, `max_weight`,
#'       `p99_weight`, Kish effective sample size (`ess` and `ess_pct`),
#'       `ps_min`, `ps_max`, `n_extreme_ps` (propensity scores below 0.01 or
#'       above 0.99), and `positivity_ok`.}
#'     \item{boot_valid}{(Only when `se_method = "bootstrap"`) Named integer
#'       vector recording the number of finite bootstrap replicates retained
#'       per metric.}
#'   }
#'
#' @details
#' **Estimands and weights.** Let \eqn{\hat{e}_i = \hat{P}(A = 1 \mid L_i)} be
#' the estimated propensity score from a logistic model on `covariates`.
#' \itemize{
#'   \item **ATE (stabilized, default):**
#'     \eqn{w_i = \hat{p}_A / \hat{e}_i} if \eqn{A_i = 1}, and
#'     \eqn{(1 - \hat{p}_A) / (1 - \hat{e}_i)} if \eqn{A_i = 0}, where
#'     \eqn{\hat{p}_A = \bar{A}}. For this saturated binary-treatment Hajek
#'     contrast (`y ~ a`), multiplying weights by a constant within each arm
#'     leaves the point estimate and its sampling variance unchanged while
#'     centering the ATE weights near 1 for diagnostics and downstream models
#'     (Mansournia & Altman, 2016).
#'   \item **ATT:** \eqn{w_i = 1} for treated units (\eqn{A_i = 1}) and
#'     \eqn{\hat{e}_i / (1 - \hat{e}_i)} for control units (\eqn{A_i = 0}).
#' }
#'
#' **Boundary binary outcomes.** Weighted arm risks \eqn{\hat{p}_1} and
#' \eqn{\hat{p}_0} are computed directly from the weighted arm means. The risk
#' difference \eqn{\hat{p}_1 - \hat{p}_0} remains well-defined even when one
#' arm has zero events (and every such bootstrap replicate is retained for RD).
#' When either arm has zero weighted risk, the log risk ratio is unidentified;
#' `kk_iptw()` reports the boundary ratio (`0`, `Inf`, or `NA`) and withholds
#' log-RR standard error, interval, and p-value (`NA`) with a warning.
#'
#' **Variance estimation.** Fixed-weight sandwich standard errors
#' (`se_method = "robust"`, using leverage-adjusted HC2 from `sandwich::vcovHC`
#' and falling back to HC0 if any leverage reaches 1) ignore uncertainty from
#' estimating the propensity score. For ATE with a correctly specified
#' propensity model, fixed-weight sandwich SEs are typically mildly
#' conservative; for ATT they can be either conservative or anti-conservative
#' (Reifeis & Hudgens, 2022). Set `se_method = "bootstrap"` to refit both the
#' propensity-score model and the weighted outcome model in every resample and
#' obtain percentile confidence intervals. Bootstrap p-values are two-sided
#' normal-reference Wald p-values computed from the bootstrap SD
#' (`2 * pnorm(-abs(est / boot_se))`), so near the null they can occasionally
#' differ slightly from percentile CI inclusion.
#'
#' **Diagnostics and positivity.** Inspect `attr(res, "diagnostics")` before
#' interpreting the effect estimate: stabilized ATE weights should have a mean
#' near 1, no extreme tail, and high effective sample size (ESS). Propensity
#' scores outside `[0.01, 0.99]` trigger a practical positivity warning; model
#' non-convergence or numerical separation triggers a separate fitting warning.
#' Causal interpretation requires exchangeability (no unmeasured confounding),
#' positivity, consistency, and a correctly specified propensity model.
#'
#' @references
#' Mansournia MA, Altman DG (2016). Inverse probability weighting.
#' \emph{BMJ}, 352:i189. \doi{10.1136/bmj.i189}
#'
#' Reifeis SA, Hudgens MG (2022). On variance of the treatment effect in the
#' treated when estimated by inverse probability weighting.
#' \emph{Am J Epidemiol}, 191(6):1092-1097. \doi{10.1093/aje/kwac014}
#'
#' @seealso [kk_smd()], [kk_tmle()], [kk_paf()]
#'
#' @examples
#' set.seed(65)
#' df <- data.frame(
#'   age = rnorm(400, 50, 10),
#'   sex = rbinom(400, 1, 0.5)
#' )
#' df$trt <- rbinom(400, 1, plogis(-0.5 + 0.04 * (df$age - 50) + 0.5 * df$sex))
#' df$out_bin <- rbinom(400, 1, plogis(-1 + 0.5 * df$trt + 0.03 * (df$age - 50)))
#' df$out_cont <- 120 - 5 * df$trt + 0.4 * df$age + rnorm(400, 0, 8)
#'
#' # Binary outcome (risk difference and risk ratio) + weight diagnostics
#' res_bin <- kk_iptw(df, trt, out_bin, covariates = c("age", "sex"))
#' res_bin
#' attr(res_bin, "diagnostics")
#'
#' # Continuous outcome (weighted mean difference)
#' kk_iptw(df, trt, out_cont, covariates = c("age", "sex"))
#'
#' # Two-stage bootstrap refitting both propensity and outcome models
#' kk_iptw(df, trt, out_cont, covariates = c("age", "sex"),
#'         se_method = "bootstrap", n_boot = 50)
#'
#' @export
kk_iptw <- function(data, treatment, outcome, covariates,
                    estimand = c("ATE", "ATT"), stabilize = TRUE,
                    conf.level = 0.95,
                    se_method = c("robust", "bootstrap"),
                    n_boot = 200,
                    outcome_type = c("auto", "binary", "continuous")) {
  if (dplyr::is_grouped_df(data)) {
    return(.kk_by_group(data, match.call(), parent.frame()))
  }

  validate_data_frame(data)
  estimand <- match.arg(estimand)
  se_method <- match.arg(se_method)
  outcome_type_arg <- match.arg(outcome_type)

  if (!requireNamespace("sandwich", quietly = TRUE)) {
    stop("Package 'sandwich' is required for kk_iptw().")
  }
  if (!is.character(covariates) || length(covariates) < 1L || anyNA(covariates)) {
    stop("`covariates` must be a non-empty character vector without NA.")
  }
  covariates <- unique(covariates)
  if (!is.numeric(conf.level) || length(conf.level) != 1L ||
      !is.finite(conf.level) || conf.level <= 0 || conf.level >= 1) {
    stop("`conf.level` must be a single finite number strictly between 0 and 1.")
  }
  if (se_method == "bootstrap") {
    if (!is.numeric(n_boot) || length(n_boot) != 1L || !is.finite(n_boot) ||
        n_boot < 20 || n_boot != floor(n_boot) || n_boot > .Machine$integer.max) {
      stop("`n_boot` must be a finite whole number >= 20 when `se_method = \"bootstrap\"`.")
    }
    n_boot <- as.integer(n_boot)
  }

  treat_name <- .kk_colname(rlang::enquo(treatment))
  out_name <- .kk_colname(rlang::enquo(outcome))
  if (treat_name %in% covariates || out_name %in% covariates) {
    stop("`covariates` must not contain `treatment` ('", treat_name,
         "') or `outcome` ('", out_name, "').")
  }
  missing_cols <- setdiff(c(treat_name, out_name, covariates), names(data))
  if (length(missing_cols) > 0L) {
    stop("Column(s) not found in data: ", paste(missing_cols, collapse = ", "))
  }

  # Complete-case data with preserved original row indices and row names
  keep_cols <- unique(c(treat_name, out_name, covariates))
  df_sub <- as.data.frame(data[, keep_cols, drop = FALSE])
  cc_mask <- stats::complete.cases(df_sub)
  row_index <- which(cc_mask)
  df_cc <- df_sub[cc_mask, , drop = FALSE]
  if (nrow(df_cc) < 4L) {
    stop("Insufficient complete cases for kk_iptw().")
  }

  # Parse binary treatment indicator
  a_raw <- df_cc[[treat_name]]
  if (is.factor(a_raw)) {
    a_f <- droplevels(a_raw)
    if (nlevels(a_f) != 2L) {
      stop("`treatment` must be binary (2 observed levels); found ", nlevels(a_f), ".")
    }
    a <- as.integer(a_f) - 1L
  } else if (is.logical(a_raw)) {
    if (length(unique(a_raw)) != 2L) {
      stop("`treatment` must have both treated and control observations.")
    }
    a <- as.integer(a_raw)
  } else if (is.character(a_raw)) {
    a_f <- factor(a_raw)
    if (nlevels(a_f) != 2L) {
      stop("`treatment` must be binary (2 distinct values); found ", nlevels(a_f), ".")
    }
    a <- as.integer(a_f) - 1L
  } else if (is.numeric(a_raw)) {
    u_a <- sort(unique(a_raw))
    if (!all(u_a %in% c(0, 1)) || length(u_a) != 2L) {
      stop("`treatment` must be binary (0/1, logical, or two-level factor/character).")
    }
    a <- as.numeric(a_raw)
  } else {
    stop("`treatment` must be binary (0/1, logical, or two-level factor/character).")
  }

  # Detect or enforce binary vs continuous outcome (preserving binary type for
  # declared 2-level factors, logicals, and 0/1 numeric even if constant)
  y_raw_full <- data[[out_name]]
  y_raw <- df_cc[[out_name]]
  if (is.factor(y_raw)) {
    lvls_y <- levels(y_raw_full)
    if (length(lvls_y) == 2L) {
      y <- as.integer(y_raw == lvls_y[2])
      detected_type <- "binary"
    } else {
      y_f <- droplevels(y_raw)
      if (nlevels(y_f) != 2L) {
        stop("Non-numeric `outcome` must be binary (2 levels); found ", nlevels(y_f), ".")
      }
      y <- as.integer(y_f) - 1L
      detected_type <- "binary"
    }
  } else if (is.character(y_raw)) {
    y_f <- factor(y_raw)
    if (nlevels(y_f) != 2L) {
      stop("Non-numeric `outcome` must be binary (2 distinct values); found ", nlevels(y_f), ".")
    }
    y <- as.integer(y_f) - 1L
    detected_type <- "binary"
  } else if (is.logical(y_raw)) {
    y <- as.integer(y_raw)
    detected_type <- "binary"
  } else if (is.numeric(y_raw)) {
    y <- as.numeric(y_raw)
    detected_type <- if (all(y %in% c(0, 1))) "binary" else "continuous"
  } else {
    stop("`outcome` must be numeric (continuous or 0/1), logical, or a two-level factor/character.")
  }

  if (outcome_type_arg == "auto") {
    outcome_type <- detected_type
  } else if (outcome_type_arg == "binary") {
    if (!all(y %in% c(0, 1))) {
      stop("`outcome_type = \"binary\"` requires a binary (0/1, logical, or 2-level factor/character) outcome.")
    }
    outcome_type <- "binary"
  } else {
    if (!is.numeric(y_raw)) {
      stop("`outcome_type = \"continuous\"` requires a numeric outcome.")
    }
    outcome_type <- "continuous"
  }

  df_cc[[treat_name]] <- a
  ps_rhs <- paste(sprintf("`%s`", covariates), collapse = " + ")
  ps_fml <- stats::as.formula(paste(sprintf("`%s`", treat_name), "~", ps_rhs))

  # Compute HC2 SE, explicitly detecting leverage >= 1 or HC2 failure before falling back to HC0
  safe_hc_se <- function(mod, coef_name = "a") {
    hv <- tryCatch(stats::hatvalues(mod), error = function(e) NA_real_)
    high_lev <- any(!is.finite(hv)) || any(hv >= 1 - 1e-10)
    if (!high_lev) {
      v2 <- tryCatch(sandwich::vcovHC(mod, type = "HC2")[coef_name, coef_name],
                     error = function(e) NA_real_)
      if (is.finite(v2) && v2 >= 0) {
        return(list(se = unname(sqrt(v2)), type = "HC2"))
      }
    }
    v0 <- tryCatch(sandwich::vcovHC(mod, type = "HC0")[coef_name, coef_name],
                   error = function(e) NA_real_)
    se0 <- if (is.finite(v0) && v0 >= 0) unname(sqrt(v0)) else NA_real_
    list(se = se0, type = "HC0")
  }

  has_single_level_factor <- function(dat, cols) {
    any(vapply(cols, function(col) {
      v <- dat[[col]]
      (is.factor(v) || is.character(v)) && length(unique(stats::na.omit(v))) < 2L
    }, logical(1)))
  }

  fit_iptw_once <- function(dat_b, y_b, a_b, compute_se = TRUE) {
    ps_mod <- suppressWarnings(stats::glm(ps_fml, data = dat_b, family = stats::binomial()))
    ps_b <- stats::fitted(ps_mod) # preserves row names of dat_b
    ps_converged <- isTRUE(ps_mod$converged)
    ps_aliased <- any(is.na(stats::coef(ps_mod)))
    ps_boundary <- any(ps_b <= 1e-12 | ps_b >= 1 - 1e-12)
    ps_safe <- pmin(pmax(as.numeric(ps_b), 1e-12), 1 - 1e-12)

    if (estimand == "ATE") {
      w_b <- ifelse(a_b == 1, 1 / ps_safe, 1 / (1 - ps_safe))
      if (isTRUE(stabilize)) {
        pa_b <- mean(a_b)
        w_b <- ifelse(a_b == 1, pa_b / ps_safe, (1 - pa_b) / (1 - ps_safe))
      }
    } else { # ATT
      w_b <- ifelse(a_b == 1, 1, ps_safe / (1 - ps_safe))
    }

    df_w <- data.frame(y = y_b, a = a_b, w = w_b)

    if (outcome_type == "continuous") {
      fit_md <- stats::lm(y ~ a, data = df_w, weights = w)
      md <- unname(stats::coef(fit_md)[["a"]])
      hc_md <- if (compute_se) safe_hc_se(fit_md, "a") else list(se = NA_real_, type = NA_character_)
      return(list(
        est = c(md = md),
        se = c(md = hc_md$se),
        hc_type = c(md = hc_md$type),
        ps = ps_b, w = w_b,
        ps_converged = ps_converged, ps_aliased = ps_aliased, ps_boundary = ps_boundary
      ))
    }

    # Binary outcome: direct weighted arm risks so RD is always valid and RR
    # boundaries (p0 == 0 or p1 == 0) are handled explicitly without artifacts.
    p1 <- sum(w_b[a_b == 1] * y_b[a_b == 1]) / sum(w_b[a_b == 1])
    p0 <- sum(w_b[a_b == 0] * y_b[a_b == 0]) / sum(w_b[a_b == 0])
    rd <- p1 - p0

    hc_rd <- if (compute_se) {
      fit_rd <- stats::glm(y ~ a, data = df_w, weights = w, family = stats::gaussian())
      safe_hc_se(fit_rd, "a")
    } else {
      list(se = NA_real_, type = NA_character_)
    }

    rr_identified <- is.finite(p1) && is.finite(p0) && p1 > 0 && p0 > 0
    if (rr_identified) {
      rr <- p1 / p0
      lrr <- log(rr)
      hc_rr <- if (compute_se) {
        fit_rr <- suppressWarnings(
          stats::glm(y ~ a, data = df_w, weights = w, family = stats::poisson(link = "log"))
        )
        safe_hc_se(fit_rr, "a")
      } else {
        list(se = NA_real_, type = NA_character_)
      }
    } else {
      rr <- if (!is.finite(p1) || !is.finite(p0) || (p1 == 0 && p0 == 0)) {
        NA_real_
      } else if (p0 == 0) {
        Inf
      } else {
        0
      }
      lrr <- NA_real_
      hc_rr <- list(se = NA_real_, type = NA_character_)
    }

    list(
      est = c(rd = rd, rr = rr, lrr = lrr),
      se = c(rd = hc_rd$se, lrr = hc_rr$se),
      hc_type = c(rd = hc_rd$type, lrr = hc_rr$type),
      rr_identified = rr_identified,
      ps = ps_b, w = w_b,
      ps_converged = ps_converged, ps_aliased = ps_aliased, ps_boundary = ps_boundary
    )
  }

  # Main fit
  main_fit <- fit_iptw_once(df_cc, y, a, compute_se = (se_method == "robust"))
  ps <- main_fit$ps
  w <- main_fit$w
  ps_num <- as.numeric(ps)

  # Separate fitting/separation warnings from practical positivity warnings
  if (!isTRUE(main_fit$ps_converged) || isTRUE(main_fit$ps_aliased) || isTRUE(main_fit$ps_boundary)) {
    issues <- c(
      if (!isTRUE(main_fit$ps_converged)) "did not converge",
      if (isTRUE(main_fit$ps_aliased)) "has aliased/rank-deficient covariates",
      if (isTRUE(main_fit$ps_boundary)) "produced fitted probabilities at the 0/1 numerical boundary"
    )
    warning(
      "Propensity-score model fitting issue (", paste(issues, collapse = "; "),
      "); IPTW estimates and weights may be unstable.",
      call. = FALSE
    )
  }

  # Positivity & weight diagnostics
  summarize_weights <- function(lbl, w_sub, ps_sub) {
    ess <- (sum(w_sub)^2) / sum(w_sub^2)
    n_ext <- sum(ps_sub < 0.01 | ps_sub > 0.99)
    tibble::tibble(
      group = lbl,
      n = length(w_sub),
      min_weight = min(w_sub),
      mean_weight = mean(w_sub),
      max_weight = max(w_sub),
      p99_weight = unname(stats::quantile(w_sub, probs = 0.99, names = FALSE)),
      ess = ess,
      ess_pct = 100 * ess / length(w_sub),
      ps_min = min(ps_sub),
      ps_max = max(ps_sub),
      n_extreme_ps = n_ext,
      positivity_ok = (n_ext == 0L)
    )
  }

  diag_tbl <- dplyr::bind_rows(
    summarize_weights("Overall", w, ps_num),
    summarize_weights("Treated", w[a == 1], ps_num[a == 1]),
    summarize_weights("Control", w[a == 0], ps_num[a == 0])
  )

  if (any(ps_num < 0.01 | ps_num > 0.99)) {
    warning(
      sprintf(
        "Practical positivity concern: %d observation(s) have propensity scores outside [0.01, 0.99] (range %.4f to %.4f). Inspect attr(res, \"diagnostics\").",
        sum(ps_num < 0.01 | ps_num > 0.99), min(ps_num), max(ps_num)
      ),
      call. = FALSE
    )
  }

  if (outcome_type == "binary" && !isTRUE(main_fit$rr_identified)) {
    warning(
      "Zero weighted event rate in at least one treatment arm; log-RR inference is unidentified and withheld (NA).",
      call. = FALSE
    )
  }

  wald_p <- function(est_val, se_val) {
    if (!is.finite(est_val) || !is.finite(se_val) || se_val <= 0) {
      return(NA_real_)
    }
    2 * stats::pnorm(-abs(est_val / se_val))
  }

  z <- stats::qnorm(1 - (1 - conf.level) / 2)
  alpha <- 1 - conf.level
  boot_valid_attr <- NULL

  if (se_method == "robust") {
    if (outcome_type == "continuous") {
      md <- main_fit$est[["md"]]
      md_se <- main_fit$se[["md"]]
      md_type <- main_fit$hc_type[["md"]]
      res <- tibble::tibble(
        estimand = estimand,
        metric = "Mean difference",
        estimate = md,
        std.error = md_se,
        conf.low = if (is.finite(md_se)) md - z * md_se else NA_real_,
        conf.high = if (is.finite(md_se)) md + z * md_se else NA_real_,
        p.value = wald_p(md, md_se),
        conf.level = conf.level,
        se_method = sprintf("robust (%s)", md_type)
      )
    } else {
      rd <- main_fit$est[["rd"]]
      rd_se <- main_fit$se[["rd"]]
      rd_type <- main_fit$hc_type[["rd"]]
      rr <- main_fit$est[["rr"]]
      lrr <- main_fit$est[["lrr"]]
      lrr_se <- main_fit$se[["lrr"]]
      lrr_type <- main_fit$hc_type[["lrr"]]

      rr_lo <- if (is.finite(lrr) && is.finite(lrr_se)) exp(lrr - z * lrr_se) else NA_real_
      rr_hi <- if (is.finite(lrr) && is.finite(lrr_se)) exp(lrr + z * lrr_se) else NA_real_
      rr_lbl <- if (!is.na(lrr_type)) sprintf("robust (%s)", lrr_type) else NA_character_

      res <- tibble::tibble(
        estimand = estimand,
        metric = c("Risk difference", "Risk ratio"),
        estimate = c(rd, rr),
        std.error = c(rd_se, lrr_se),
        conf.low = c(if (is.finite(rd_se)) rd - z * rd_se else NA_real_, rr_lo),
        conf.high = c(if (is.finite(rd_se)) rd + z * rd_se else NA_real_, rr_hi),
        p.value = c(wald_p(rd, rd_se), wald_p(lrr, lrr_se)),
        conf.level = conf.level,
        se_method = c(sprintf("robust (%s)", rd_type), rr_lbl)
      )
    }
  } else {
    # Two-stage non-parametric bootstrap (refits PS model and weighted outcome model)
    n_obs <- nrow(df_cc)
    min_valid_req <- min(n_boot, 20L)

    if (outcome_type == "continuous") {
      boot_md <- rep(NA_real_, n_boot)
      for (b_i in seq_len(n_boot)) {
        idx <- sample.int(n_obs, replace = TRUE)
        a_b <- a[idx]
        dat_b <- df_cc[idx, , drop = FALSE]
        if (length(unique(a_b)) < 2L || has_single_level_factor(dat_b, covariates)) next
        b_res <- tryCatch(
          fit_iptw_once(dat_b, y[idx], a_b, compute_se = FALSE),
          error = function(e) NULL
        )
        if (!is.null(b_res) && is.finite(b_res$est[["md"]])) {
          boot_md[b_i] <- b_res$est[["md"]]
        }
      }
      md <- main_fit$est[["md"]]
      md_fin <- boot_md[is.finite(boot_md)]
      n_md <- length(md_fin)
      boot_valid_attr <- c(mean_difference = n_md)

      if (n_md < min_valid_req) {
        warning(sprintf("Only %d/%d bootstrap replicates produced finite Mean difference estimates; CI withheld.",
                        n_md, n_boot), call. = FALSE)
        md_se <- NA_real_
        ci_md <- c(NA_real_, NA_real_)
      } else {
        md_se <- stats::sd(md_fin)
        ci_md <- unname(stats::quantile(md_fin, probs = c(alpha / 2, 1 - alpha / 2)))
      }
      lbl_md <- if (n_md == n_boot) sprintf("bootstrap (B=%d)", n_boot) else sprintf("bootstrap (B=%d/%d)", n_md, n_boot)

      res <- tibble::tibble(
        estimand = estimand,
        metric = "Mean difference",
        estimate = md,
        std.error = md_se,
        conf.low = ci_md[1],
        conf.high = ci_md[2],
        p.value = wald_p(md, md_se),
        conf.level = conf.level,
        se_method = lbl_md
      )
    } else {
      boot_rd <- rep(NA_real_, n_boot)
      boot_lrr <- rep(NA_real_, n_boot)
      for (b_i in seq_len(n_boot)) {
        idx <- sample.int(n_obs, replace = TRUE)
        a_b <- a[idx]
        y_b <- y[idx]
        dat_b <- df_cc[idx, , drop = FALSE]
        # Retain every draw with both arms for RD; never discard zero-event RD draws!
        if (length(unique(a_b)) < 2L || has_single_level_factor(dat_b, covariates)) next
        b_res <- tryCatch(
          fit_iptw_once(dat_b, y_b, a_b, compute_se = FALSE),
          error = function(e) NULL
        )
        if (!is.null(b_res)) {
          if (is.finite(b_res$est[["rd"]])) boot_rd[b_i] <- b_res$est[["rd"]]
          if (isTRUE(b_res$rr_identified) && is.finite(b_res$est[["lrr"]])) {
            boot_lrr[b_i] <- b_res$est[["lrr"]]
          }
        }
      }
      rd <- main_fit$est[["rd"]]
      rr <- main_fit$est[["rr"]]
      lrr <- main_fit$est[["lrr"]]

      rd_fin <- boot_rd[is.finite(boot_rd)]
      lrr_fin <- boot_lrr[is.finite(boot_lrr)]
      n_rd <- length(rd_fin)
      n_lrr <- length(lrr_fin)
      boot_valid_attr <- c(risk_difference = n_rd, risk_ratio = n_lrr)

      if (n_rd < min_valid_req) {
        warning(sprintf("Only %d/%d bootstrap replicates produced finite Risk difference estimates; CI withheld.",
                        n_rd, n_boot), call. = FALSE)
        rd_se <- NA_real_
        ci_rd <- c(NA_real_, NA_real_)
      } else {
        rd_se <- stats::sd(rd_fin)
        ci_rd <- unname(stats::quantile(rd_fin, probs = c(alpha / 2, 1 - alpha / 2)))
      }

      if (!isTRUE(main_fit$rr_identified) || n_lrr < min_valid_req) {
        if (isTRUE(main_fit$rr_identified) && n_lrr < min_valid_req) {
          warning(sprintf("Only %d/%d bootstrap replicates produced finite log-RR estimates; RR CI withheld.",
                          n_lrr, n_boot), call. = FALSE)
        }
        lrr_se <- NA_real_
        ci_rr <- c(NA_real_, NA_real_)
      } else {
        lrr_se <- stats::sd(lrr_fin)
        ci_lrr <- unname(stats::quantile(lrr_fin, probs = c(alpha / 2, 1 - alpha / 2)))
        ci_rr <- exp(ci_lrr)
      }

      lbl_rd <- if (n_rd == n_boot) sprintf("bootstrap (B=%d)", n_boot) else sprintf("bootstrap (B=%d/%d)", n_rd, n_boot)
      lbl_rr <- if (n_lrr == n_boot) sprintf("bootstrap (B=%d)", n_boot) else sprintf("bootstrap (B=%d/%d)", n_lrr, n_boot)

      res <- tibble::tibble(
        estimand = estimand,
        metric = c("Risk difference", "Risk ratio"),
        estimate = c(rd, rr),
        std.error = c(rd_se, lrr_se),
        conf.low = c(ci_rd[1], ci_rr[1]),
        conf.high = c(ci_rd[2], ci_rr[2]),
        p.value = c(wald_p(rd, rd_se), if (isTRUE(main_fit$rr_identified)) wald_p(lrr, lrr_se) else NA_real_),
        conf.level = conf.level,
        se_method = c(lbl_rd, lbl_rr)
      )
    }
  }

  attr(res, "weights") <- w
  attr(res, "propensity") <- ps
  attr(res, "row_index") <- row_index
  attr(res, "diagnostics") <- diag_tbl
  if (!is.null(boot_valid_attr)) {
    attr(res, "boot_valid") <- boot_valid_attr
  }
  res
}
