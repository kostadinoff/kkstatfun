#' Population Attributable Fraction (PAF) and Attributable Risk
#'
#' Calculates crude and model-adjusted Population Attributable Fraction (PAF),
#' Attributable Fraction in the Exposed (\eqn{\mathrm{AF}_{\mathrm{exp}}}), and
#' Population Attributable Risk (PAR). Accepts either individual-level data
#' (unadjusted and covariate-adjusted) or a fitted binomial \code{glm} object.
#'
#' @param data A data frame containing the variables, or a fitted \code{glm}
#'   object (binomial or quasibinomial family, without non-unit prior weights or
#'   offsets).
#' @param outcome Name of the binary outcome variable (bare name or string;
#'   0/1, logical, or two-level factor/character). Omit if \code{data} is a
#'   \code{glm} object.
#' @param exposure Name of the binary exposure variable (bare name or string;
#'   0/1, logical, or two-level factor/character). Omit if \code{data} is a
#'   \code{glm} object (defaults to the first predictor in the model).
#' @param covariates Optional character vector of covariate names for adjusted
#'   PAF estimation. Ignored when \code{data} is a fitted \code{glm} object (all
#'   non-exposure predictors in the model are treated as covariates).
#' @param conf_level Confidence level for confidence intervals (default 0.95).
#' @param n_boot Number of non-parametric bootstrap resamples for adjusted PAF
#'   confidence intervals (default 200; set to 0 to skip bootstrapping). Must be
#'   a finite non-negative integer.
#'
#' @return A tidy \code{tibble} with columns:
#'   \describe{
#'     \item{metric}{Name of the metric (\code{"PAF (Crude)"}, \code{"AF (Exposed)"},
#'       \code{"PAR (Population Attributable Risk)"}, and when covariates are
#'       present, \code{"PAF (Adjusted - Bruzzi)"} and
#'       \code{"PAF (Adjusted - Miettinen)"}).}
#'     \item{estimate}{Point estimate (proportion for PAF and AF; absolute risk
#'       difference for PAR).}
#'     \item{conf_low}{Lower confidence limit.}
#'     \item{conf_high}{Upper confidence limit.}
#'     \item{method}{Calculation method used.}
#'   }
#'   When adjusted estimates are bootstrapped (\code{n_boot > 0}) on ungrouped
#'   data, \code{attr(res, "boot_valid")} records the number of finite
#'   bootstrap draws retained for \code{bruzzi} and \code{miettinen}.
#'
#' @details
#' **Crude (unadjusted) PAF and Levin's formula.** Without confounding,
#' \deqn{\mathrm{PAF}_{\mathrm{crude}} = \frac{R_{\mathrm{pop}} - R_0}{R_{\mathrm{pop}}} = \frac{P(E)(RR - 1)}{1 + P(E)(RR - 1)},}
#' which is Levin's formula. Under confounding, plugging an adjusted risk ratio
#' into Levin's formula is biased because it combines a conditional risk ratio
#' with the marginal exposure prevalence (Mansournia & Altman, 2018). Confidence
#' intervals for crude PAF use the log-scale delta-method variance of
#' \eqn{\ln(1 - \mathrm{PAF})} (Walter, 1975; Greenland, 1987); confidence
#' intervals for PAR use a first-order multinomial delta-method variance. At
#' boundary tables, \code{a = 0} with \eqn{R_0 > 0} leaves
#' \eqn{\mathrm{AF}_{\mathrm{exp}}} undefined, \code{c = 0} with observed cases
#' yields crude PAF and \eqn{\mathrm{AF}_{\mathrm{exp}}} equal to 1 with
#' unavailable log-scale intervals, and the PAR delta interval can degenerate.
#'
#' **Miettinen's adjusted PAF.** When a common adjusted risk ratio
#' \eqn{RR_{\mathrm{adj}}} holds across confounder strata, Miettinen (1974)
#' showed that
#' \deqn{\mathrm{PAF}_{\mathrm{Miettinen}} = P(E = 1 \mid D = 1)\,\frac{RR_{\mathrm{adj}} - 1}{RR_{\mathrm{adj}}}.}
#' Crucially, this identity requires an adjusted **risk ratio**, not an adjusted
#' odds ratio: substituting a logistic-regression odds ratio exaggerates
#' departure from the null whenever the outcome is not rare (inflating PAF for
#' harmful exposures and making PAF overly negative for protective exposures).
#' For main-effects models, \code{kk_paf()} estimates \eqn{RR_{\mathrm{adj}}}
#' via modified Poisson regression (log-link Poisson GLM; Zou, 2004). When the
#' supplied \code{glm} includes exposure-by-covariate interactions (effect
#' modification) or when the log-link Poisson model fails, \code{kk_paf()}
#' computes the **exposed-standardized risk ratio** (standardized to the
#' covariate distribution among the exposed, \eqn{E = 1}) from the binomial
#' model, which preserves Miettinen's exact identity under effect modification
#' (Miettinen, 1974), and emits a warning stating the reason.
#'
#' **Bruzzi's model-standardized adjusted PAF.** Averaging the
#' counterfactual-to-observed predicted risk ratio across observed cases gives
#' \deqn{\mathrm{PAF}_{\mathrm{Bruzzi}} = 1 - \frac{1}{N_{\mathrm{cases}}} \sum_{i:\, D_i = 1} \frac{\hat{P}(D = 1 \mid E = 0, C_i)}{\hat{P}(D = 1 \mid E = E_i, C_i)}.}
#' When \code{data} is a fitted binomial \code{glm}, \code{kk_paf()} preserves
#' the supplied model, link function, and formula directly for point
#' predictions and bootstrap refits. Because predictions are probabilities from
#' the fitted risk model rather than odds, this estimator handles both rare and
#' common outcomes as well as effect modification in cohort or cross-sectional
#' samples with calibrated population risk predictions. Note that Bruzzi et al.
#' (1985) originally formulated the case-control version using rare-disease odds
#' ratio approximations; in case-control samples, uncalibrated logistic
#' probabilities do not directly estimate population risks without sampling
#' weights. A causal removal interpretation of any PAF further requires
#' exchangeability (no unmeasured confounding), positivity, and consistency.
#'
#' Confidence intervals for both adjusted PAF estimators are computed by
#' non-parametric percentile bootstrap resampling of the analysis rows, refitting
#' the underlying model(s) in every replicate.
#'
#' @references
#' Mansournia MA, Altman DG (2018). Population attributable fraction.
#' \emph{BMJ}, 360:k757. \doi{10.1136/bmj.k757}
#'
#' Bruzzi P, Green SB, Byar DP, Brinton LA, Schairer C (1985). Estimating the
#' population attributable risk for multiple risk factors using case-control
#' data. \emph{Am J Epidemiol}, 122(5):904-914.
#' \doi{10.1093/oxfordjournals.aje.a114174}
#'
#' Miettinen OS (1974). Proportion of disease caused or prevented by a given
#' exposure, trait or intervention. \emph{Am J Epidemiol}, 99(5):325-332.
#' \doi{10.1093/oxfordjournals.aje.a121617}
#'
#' Zou G (2004). A modified Poisson regression approach to prospective studies
#' with binary data. \emph{Am J Epidemiol}, 159(7):702-706.
#' \doi{10.1093/aje/kwh090}
#'
#' Walter SD (1975). The distribution of Levin's measure of attributable risk.
#' \emph{Biometrika}, 62(2):371-374. \doi{10.1093/biomet/62.2.371}
#'
#' Greenland S (1987). Variance estimators for attributable fraction estimates
#' consistent in both large strata and sparse data. \emph{Stat Med},
#' 6(6):701-708. \doi{10.1002/sim.4780060607}
#'
#' @seealso [kk_twobytwo()], [kk_rr_reg()], [kk_iptw()]
#'
#' @export
#'
#' @examples
#' set.seed(123)
#' n <- 400
#' conf <- rbinom(n, 1, 0.4)
#' smoking <- rbinom(n, 1, ifelse(conf == 1, 0.65, 0.25))
#' risk <- pmin(0.95, 0.10 * (2 ^ smoking) * (1.8 ^ conf))
#' dat <- data.frame(
#'   disease = rbinom(n, 1, risk),
#'   smoking = smoking,
#'   age_high = conf
#' )
#'
#' # Crude and confounder-adjusted PAF (Bruzzi and Miettinen with adjusted RR)
#' kk_paf(dat, outcome = disease, exposure = smoking, covariates = "age_high", n_boot = 50)
#'
#' # From a fitted binomial glm directly
#' fit <- glm(disease ~ smoking + age_high, data = dat, family = binomial)
#' kk_paf(fit, exposure = "smoking", n_boot = 50)
kk_paf <- function(data, outcome = NULL, exposure = NULL, covariates = NULL,
                   conf_level = 0.95, n_boot = 200) {
  if (dplyr::is_grouped_df(data)) {
    return(.kk_by_group(data, match.call(), parent.frame()))
  }

  if (!is.numeric(conf_level) || length(conf_level) != 1L ||
      !is.finite(conf_level) || conf_level <= 0 || conf_level >= 1) {
    stop("`conf_level` must be a single finite number strictly between 0 and 1.")
  }
  if (!is.numeric(n_boot) || length(n_boot) != 1L || !is.finite(n_boot) ||
      n_boot < 0 || n_boot != floor(n_boot) || n_boot > .Machine$integer.max) {
    stop("`n_boot` must be a single finite non-negative whole number.")
  }
  n_boot <- as.integer(n_boot)

  # Parse a binary column into 0/1 numeric plus canonical unexposed/exposed values
  # matching the column's original class/levels so counterfactual predictions
  # work on unmodified fitted glm objects.
  parse_binary <- function(v, label) {
    if (is.factor(v)) {
      lvls_all <- levels(v)
      v_obs <- droplevels(v[!is.na(v)])
      lvls_obs <- levels(v_obs)
      if (length(lvls_all) == 2L) {
        ref_val <- factor(lvls_all[1], levels = lvls_all)
        exp_val <- factor(lvls_all[2], levels = lvls_all)
        num <- as.integer(v == lvls_all[2])
        return(list(num = num, unexp = ref_val, exp = exp_val, n_obs_levels = length(lvls_obs)))
      }
      if (length(lvls_obs) != 2L) {
        stop("`", label, "` must be binary (2 levels); found ", length(lvls_obs), ".")
      }
      ref_val <- factor(lvls_obs[1], levels = lvls_all)
      exp_val <- factor(lvls_obs[2], levels = lvls_all)
      num <- as.integer(v == lvls_obs[2])
      return(list(num = num, unexp = ref_val, exp = exp_val, n_obs_levels = 2L))
    }
    if (is.logical(v)) {
      u <- unique(stats::na.omit(v))
      return(list(num = as.integer(v), unexp = FALSE, exp = TRUE, n_obs_levels = length(u)))
    }
    if (is.character(v)) {
      u <- sort(unique(stats::na.omit(v)))
      if (length(u) != 2L) {
        stop("`", label, "` must be binary (2 distinct values); found ", length(u), ".")
      }
      return(list(num = as.integer(v == u[2]), unexp = u[1], exp = u[2], n_obs_levels = 2L))
    }
    if (!is.numeric(v)) {
      stop("`", label, "` must be binary (0/1, logical, or 2-level factor/character).")
    }
    vn <- as.numeric(v)
    u <- sort(unique(stats::na.omit(vn)))
    if (length(u) == 2L && all(u == c(1, 2))) {
      return(list(num = vn - 1, unexp = 1, exp = 2, n_obs_levels = 2L))
    }
    if (!all(u %in% c(0, 1))) {
      stop("`", label, "` must be binary (0/1, logical, or 2-level factor/character).")
    }
    list(num = vn, unexp = 0, exp = 1, n_obs_levels = length(u))
  }

  exp_quo <- rlang::enquo(exposure)
  out_quo <- rlang::enquo(outcome)
  supplied_glm <- inherits(data, "glm")

  if (supplied_glm) {
    model <- data
    fam <- stats::family(model)
    if (!fam$family %in% c("binomial", "quasibinomial")) {
      stop("kk_paf requires a binomial family glm model.")
    }
    model_data <- stats::model.frame(model)
    mw <- stats::model.weights(model_data)
    if (!is.null(mw) && any(mw != 1)) {
      stop("kk_paf() does not support fitted glm objects with non-unit prior weights.")
    }
    mo <- stats::model.offset(model_data)
    if (!is.null(mo) && any(mo != 0)) {
      stop("kk_paf() does not support fitted glm objects with offsets.")
    }

    orig_fml <- stats::formula(model)
    lhs_expr <- orig_fml[[2]]
    if (!is.symbol(lhs_expr)) {
      stop("kk_paf() requires a simple binary response variable in the fitted glm formula.")
    }
    outcome_name <- as.character(lhs_expr)
    fml_vars <- all.vars(orig_fml)
    pred_vars <- setdiff(fml_vars, outcome_name)

    if (rlang::quo_is_null(exp_quo)) {
      if (length(pred_vars) < 1L) {
        stop("Fitted glm has no predictors to use as `exposure`.")
      }
      exposure_name <- pred_vars[1]
    } else {
      exposure_name <- .kk_colname(exp_quo)
    }
    if (!exposure_name %in% pred_vars) {
      stop("Exposure '", exposure_name, "' not found among predictors of the fitted model.")
    }
    covariates <- setdiff(pred_vars, exposure_name)

    # Recover exact analysis rows with raw variable names so transformed
    # covariates (e.g. log(age)) and interactions are preserved verbatim.
    if (all(fml_vars %in% names(model_data))) {
      df <- as.data.frame(model_data[, fml_vars, drop = FALSE])
    } else if (is.data.frame(model$data) && all(fml_vars %in% names(model$data))) {
      raw_df <- as.data.frame(model$data)
      mf_rn <- rownames(model_data)
      if (!is.null(mf_rn) && all(mf_rn %in% rownames(raw_df))) {
        df <- raw_df[mf_rn, fml_vars, drop = FALSE]
      } else if (nrow(raw_df) == nrow(model_data)) {
        df <- raw_df[, fml_vars, drop = FALSE]
      } else {
        stop(
          "Could not align transformed model predictors back to `model$data`. ",
          "Refit the glm on a data frame with preserved row names or pass raw data."
        )
      }
    } else {
      stop(
        "Fitted glm contains transformed predictors not present as raw columns in ",
        "`model$data`; refit with `data = ...` or pass the data frame directly."
      )
    }
    model_formula <- orig_fml
    binom_family <- fam
  } else {
    validate_data_frame(data)
    if (rlang::quo_is_null(out_quo) || rlang::quo_is_null(exp_quo)) {
      stop("`outcome` and `exposure` must be specified when `data` is a data frame.")
    }
    outcome_name <- .kk_colname(out_quo)
    exposure_name <- .kk_colname(exp_quo)
    if (!is.null(covariates)) {
      covariates <- as.character(covariates)
      covariates <- setdiff(covariates, c(outcome_name, exposure_name))
    }
    needed <- c(outcome_name, exposure_name, covariates)
    missing_cols <- setdiff(needed, names(data))
    if (length(missing_cols) > 0L) {
      stop("Column(s) not found in data: ", paste(missing_cols, collapse = ", "))
    }
    df <- as.data.frame(data[, needed, drop = FALSE])
    df <- stats::na.omit(df)
    if (nrow(df) == 0L) {
      stop("No complete cases remaining after removing missing values.")
    }
    rhs_terms <- sprintf("`%s`", c(exposure_name, covariates))
    model_formula <- stats::as.formula(
      paste(sprintf("`%s`", outcome_name), "~", paste(rhs_terms, collapse = " + "))
    )
    binom_family <- stats::binomial()
  }

  # Parse binary outcome & exposure while preserving original df columns for glm prediction
  y_info <- parse_binary(df[[outcome_name]], "outcome")
  x_info <- parse_binary(df[[exposure_name]], "exposure")
  y <- y_info$num
  x <- x_info$num

  # Crude 2x2 counts stored as doubles to prevent 32-bit integer overflow
  a <- as.numeric(sum(x == 1 & y == 1))
  b <- as.numeric(sum(x == 1 & y == 0))
  c <- as.numeric(sum(x == 0 & y == 1))
  d <- as.numeric(sum(x == 0 & y == 0))
  n_total <- a + b + c + d

  p_exp_cases <- if ((a + c) > 0) a / (a + c) else NA_real_
  r1 <- if ((a + b) > 0) a / (a + b) else NA_real_
  r0 <- if ((c + d) > 0) c / (c + d) else NA_real_
  r_pop <- if (n_total > 0) (a + c) / n_total else NA_real_

  # Crude PAF, AF_exp, and PAR
  paf_crude <- if (!is.na(r_pop) && r_pop > 0 && !is.na(r0)) (r_pop - r0) / r_pop else NA_real_
  af_exp_crude <- if (!is.na(r1) && r1 > 0 && !is.na(r0)) (r1 - r0) / r1 else NA_real_
  par_crude <- if (!is.na(r_pop) && !is.na(r0)) r_pop - r0 else NA_real_

  z_crit <- stats::qnorm((1 + conf_level) / 2)

  # Log-scale delta-method CI for crude PAF (Walter 1975; Greenland 1987)
  if (!is.na(paf_crude) && c > 0 && (a + c) > 0 && (c + d) > 0 && n_total > 0) {
    var_ln_1mpaf <- 1 / c - 1 / (c + d) - 1 / (a + c) +
      2 * (c / (c + d)) / (a + c) - 1 / n_total
    se_ln_1mpaf <- sqrt(max(0, var_ln_1mpaf))
    paf_crude_low <- 1 - (1 - paf_crude) * exp(z_crit * se_ln_1mpaf)
    paf_crude_high <- 1 - (1 - paf_crude) * exp(-z_crit * se_ln_1mpaf)
  } else {
    paf_crude_low <- NA_real_
    paf_crude_high <- NA_real_
  }

  # Log-scale CI for AF in exposed: 1 - AF_exp = r0 / r1 = 1 / RR_crude
  if (!is.na(af_exp_crude) && a > 0 && c > 0 && (a + b) > 0 && (c + d) > 0) {
    se_ln_rr <- sqrt(max(0, 1 / a - 1 / (a + b) + 1 / c - 1 / (c + d)))
    af_low <- 1 - (1 - af_exp_crude) * exp(z_crit * se_ln_rr)
    af_high <- 1 - (1 - af_exp_crude) * exp(-z_crit * se_ln_rr)
  } else {
    af_low <- NA_real_
    af_high <- NA_real_
  }

  # First-order multinomial delta-method CI for PAR = (a + c) / N - c / (c + d)
  if (!is.na(par_crude) && (c + d) > 0 && n_total > 0) {
    ga <- 1 / n_total
    gc <- 1 / n_total - d / (c + d)^2
    gd <- c / (c + d)^2
    s1 <- a * ga + c * gc + d * gd
    s2 <- a * ga^2 + c * gc^2 + d * gd^2
    se_par <- sqrt(max(0, s2 - s1^2 / n_total))
    par_low <- par_crude - z_crit * se_par
    par_high <- par_crude + z_crit * se_par
  } else {
    par_low <- NA_real_
    par_high <- NA_real_
  }

  results_list <- list(
    tibble::tibble(
      metric = "PAF (Crude)",
      estimate = paf_crude,
      conf_low = if (is.na(paf_crude_low) || is.na(paf_crude_high)) NA_real_ else min(paf_crude_low, paf_crude_high),
      conf_high = if (is.na(paf_crude_low) || is.na(paf_crude_high)) NA_real_ else max(paf_crude_low, paf_crude_high),
      method = "Crude Risk Difference / Population Risk (Levin-equivalent)"
    ),
    tibble::tibble(
      metric = "AF (Exposed)",
      estimate = af_exp_crude,
      conf_low = if (is.na(af_low) || is.na(af_high)) NA_real_ else min(af_low, af_high),
      conf_high = if (is.na(af_low) || is.na(af_high)) NA_real_ else max(af_low, af_high),
      method = "Attributable Fraction in Exposed (Etiologic Fraction)"
    ),
    tibble::tibble(
      metric = "PAR (Population Attributable Risk)",
      estimate = par_crude,
      conf_low = par_low,
      conf_high = par_high,
      method = "Absolute Risk Difference (Risk_pop - Risk_unexposed)"
    )
  )

  # Helper: detect whether exposure interacts with any covariate in the model formula
  has_exposure_interaction <- function(fml, dat, exp_col) {
    trms <- attr(stats::terms(fml, data = dat), "factors")
    if (is.null(trms) || !exp_col %in% rownames(trms)) {
      return(FALSE)
    }
    cols_with_exp <- which(trms[exp_col, ] > 0)
    any(colSums(trms[, cols_with_exp, drop = FALSE] > 0) > 1L)
  }

  # Helper: check whether all factor covariates have >= 2 observed levels
  has_single_level_factor <- function(dat, cols) {
    any(vapply(cols, function(col) {
      v <- dat[[col]]
      (is.factor(v) || is.character(v)) && length(unique(stats::na.omit(v))) < 2L
    }, logical(1)))
  }

  # Helper: estimate adjusted RR for Miettinen's formula.
  # Main-effects models use modified Poisson (Zou 2004). Under interactions or
  # Poisson failure, falls back to the exposed-standardized RR (standardizing
  # both counterfactual risks over the covariate distribution among the exposed),
  # which preserves Miettinen's exact identity under effect modification.
  fit_miettinen_rr <- function(dat, y01, x01, fml, exp_col, out_col,
                               unexp_val, exp_val, fit_binom, warn = FALSE) {
    has_inter <- has_exposure_interaction(fml, dat, exp_col)
    reason <- NULL

    if (has_inter) {
      reason <- "interaction"
    } else {
      dat_pois <- dat
      dat_pois[[out_col]] <- y01
      dat_pois[[exp_col]] <- x01
      rr_fit <- tryCatch(
        suppressWarnings(stats::glm(fml, data = dat_pois, family = stats::poisson(link = "log"))),
        error = function(e) NULL
      )
      if (is.null(rr_fit)) {
        reason <- "error"
      } else if (!isTRUE(rr_fit$converged)) {
        reason <- "non_convergence"
      } else {
        cf <- stats::coef(rr_fit)
        beta <- if (exp_col %in% names(cf)) {
          cf[[exp_col]]
        } else if (paste0("`", exp_col, "`") %in% names(cf)) {
          cf[[paste0("`", exp_col, "`")]]
        } else {
          NA_real_
        }
        rr_val <- if (length(beta) == 1L && is.finite(beta)) unname(exp(beta)) else NA_real_
        if (is.finite(rr_val) && rr_val > 0) {
          return(list(rr = rr_val, source = "modified_poisson", reason = NULL))
        }
        reason <- "aliased_or_nonfinite"
      }
    }

    # Exact exposed-standardized RR fallback (Miettinen 1974)
    dat_exp <- dat[x01 == 1, , drop = FALSE]
    if (nrow(dat_exp) == 0L) {
      rr_exp <- NA_real_
    } else {
      d1 <- dat_exp
      d1[[exp_col]] <- rep(exp_val, nrow(d1))
      d0 <- dat_exp
      d0[[exp_col]] <- rep(unexp_val, nrow(d0))
      r1_exp <- mean(stats::predict(fit_binom, newdata = d1, type = "response"), na.rm = TRUE)
      r0_exp <- mean(stats::predict(fit_binom, newdata = d0, type = "response"), na.rm = TRUE)
      rr_exp <- if (is.finite(r0_exp) && r0_exp > 0 && is.finite(r1_exp) && r1_exp > 0) {
        r1_exp / r0_exp
      } else {
        NA_real_
      }
    }

    if (warn) {
      msg <- switch(
        reason,
        interaction = paste0(
          "Exposure interacts with covariate(s) in the model; no single common RR_adj ",
          "holds across strata. Computing Miettinen PAF with the exposed-standardized ",
          "risk ratio (standardized to the covariate distribution among the exposed)."
        ),
        error = paste0(
          "Modified Poisson log-link model errored while estimating Miettinen adjusted RR; ",
          "falling back to the exposed-standardized risk ratio from the binomial model."
        ),
        non_convergence = paste0(
          "Modified Poisson log-link model did not converge while estimating Miettinen ",
          "adjusted RR; falling back to the exposed-standardized risk ratio from the binomial model."
        ),
        paste0(
          "Modified Poisson log-link model produced an aliased or non-finite exposure RR; ",
          "falling back to the exposed-standardized risk ratio from the binomial model."
        )
      )
      warning(msg, call. = FALSE)
    }

    list(rr = rr_exp, source = "exposed_standardized", reason = reason)
  }

  boot_valid_attr <- NULL

  # Adjusted PAF calculation (if covariates present)
  if (!is.null(covariates) && length(covariates) > 0L) {
    if (x_info$n_obs_levels < 2L || y_info$n_obs_levels < 2L) {
      stop("Adjusted PAF requires both outcome and exposure to have 2 observed levels.")
    }
    if (!supplied_glm && has_single_level_factor(df, covariates)) {
      stop("Adjusted PAF covariates must each have at least 2 observed levels.")
    }

    if (supplied_glm) {
      fit_adj <- model
    } else {
      df_fit <- df
      df_fit[[outcome_name]] <- y
      df_fit[[exposure_name]] <- x
      fit_adj <- stats::glm(model_formula, data = df_fit, family = binom_family)
      # Update df and counterfactual values to match the numeric 0/1 fit_adj
      df <- df_fit
      x_info$unexp <- 0
      x_info$exp <- 1
    }

    if (!isTRUE(fit_adj$converged)) {
      warning("Binomial risk model did not converge; adjusted PAF estimates may be unreliable.",
              call. = FALSE)
    }

    # Miettinen's Adjusted PAF using adjusted RR (not OR)
    rr_res <- fit_miettinen_rr(
      dat = df, y01 = y, x01 = x, fml = model_formula,
      exp_col = exposure_name, out_col = outcome_name,
      unexp_val = x_info$unexp, exp_val = x_info$exp,
      fit_binom = fit_adj, warn = TRUE
    )
    rr_adj <- rr_res$rr
    paf_miettinen <- if (!is.na(p_exp_cases) && is.finite(rr_adj) && rr_adj > 0) {
      (p_exp_cases * (rr_adj - 1)) / rr_adj
    } else {
      NA_real_
    }

    # Bruzzi's Model-based PAF: 1 - mean(p_unexp / p_orig) over cases
    cases_idx <- which(y == 1)
    if (length(cases_idx) > 0L) {
      cases_df <- df[cases_idx, , drop = FALSE]
      cases_unexp <- cases_df
      cases_unexp[[exposure_name]] <- rep(x_info$unexp, nrow(cases_unexp))
      p_orig <- stats::predict(fit_adj, newdata = cases_df, type = "response")
      p_unexp <- stats::predict(fit_adj, newdata = cases_unexp, type = "response")
      ratio_cases <- ifelse(is.finite(p_orig) & p_orig > 0 & is.finite(p_unexp),
                            p_unexp / p_orig, NA_real_)
      paf_bruzzi <- if (any(is.finite(ratio_cases))) 1 - mean(ratio_cases, na.rm = TRUE) else NA_real_
    } else {
      paf_bruzzi <- NA_real_
    }

    # Non-parametric percentile bootstrap CIs for adjusted estimates
    if (n_boot > 0L) {
      boot_bruzzi <- rep(NA_real_, n_boot)
      boot_miettinen <- rep(NA_real_, n_boot)
      n_rows <- nrow(df)

      for (b_i in seq_len(n_boot)) {
        idx <- sample.int(n_rows, replace = TRUE)
        b_df <- df[idx, , drop = FALSE]
        b_y <- y[idx]
        b_x <- x[idx]
        b_cases_idx <- which(b_y == 1)
        if (length(b_cases_idx) == 0L ||
            length(unique(b_x)) < 2L ||
            length(unique(b_y)) < 2L ||
            has_single_level_factor(b_df, covariates)) {
          next
        }
        tryCatch({
          b_fit <- suppressWarnings(
            stats::glm(model_formula, data = b_df, family = binom_family)
          )
          if (!isTRUE(b_fit$converged)) {
            next
          }
          b_cases <- b_df[b_cases_idx, , drop = FALSE]
          b_cases_unexp <- b_cases
          b_cases_unexp[[exposure_name]] <- rep(x_info$unexp, nrow(b_cases_unexp))
          b_po <- stats::predict(b_fit, newdata = b_cases, type = "response")
          b_pu <- stats::predict(b_fit, newdata = b_cases_unexp, type = "response")
          b_ratio <- ifelse(is.finite(b_po) & b_po > 0 & is.finite(b_pu),
                            b_pu / b_po, NA_real_)
          if (any(is.finite(b_ratio))) {
            boot_bruzzi[b_i] <- 1 - mean(b_ratio, na.rm = TRUE)
          }

          b_rr_res <- fit_miettinen_rr(
            dat = b_df, y01 = b_y, x01 = b_x, fml = model_formula,
            exp_col = exposure_name, out_col = outcome_name,
            unexp_val = x_info$unexp, exp_val = x_info$exp,
            fit_binom = b_fit, warn = FALSE
          )
          b_p_cases_exp <- mean(b_x[b_cases_idx] == 1)
          if (is.finite(b_rr_res$rr) && b_rr_res$rr > 0) {
            boot_miettinen[b_i] <- (b_p_cases_exp * (b_rr_res$rr - 1)) / b_rr_res$rr
          }
        }, error = function(e) {
          boot_bruzzi[b_i] <<- NA_real_
          boot_miettinen[b_i] <<- NA_real_
        })
      }

      alpha <- 1 - conf_level
      b_fin <- boot_bruzzi[is.finite(boot_bruzzi)]
      m_fin <- boot_miettinen[is.finite(boot_miettinen)]
      boot_valid_attr <- c(bruzzi = length(b_fin), miettinen = length(m_fin))

      min_req <- min(n_boot, 20L)
      if (length(b_fin) < min_req || length(m_fin) < min_req) {
        warning(
          sprintf(
            "Only %d/%d (Bruzzi) and %d/%d (Miettinen) bootstrap replicates produced finite estimates.",
            length(b_fin), n_boot, length(m_fin), n_boot
          ),
          call. = FALSE
        )
      }

      ci_bruzzi <- if (length(b_fin) >= 2L) {
        unname(stats::quantile(b_fin, probs = c(alpha / 2, 1 - alpha / 2)))
      } else {
        c(NA_real_, NA_real_)
      }
      ci_miettinen <- if (length(m_fin) >= 2L) {
        unname(stats::quantile(m_fin, probs = c(alpha / 2, 1 - alpha / 2)))
      } else {
        c(NA_real_, NA_real_)
      }
    } else {
      ci_bruzzi <- c(NA_real_, NA_real_)
      ci_miettinen <- c(NA_real_, NA_real_)
    }

    miettinen_rr_label <- if (identical(rr_res$source, "modified_poisson")) {
      "modified Poisson RR"
    } else {
      "exposed-standardized RR"
    }

    results_list[[length(results_list) + 1L]] <- tibble::tibble(
      metric = "PAF (Adjusted - Bruzzi)",
      estimate = paf_bruzzi,
      conf_low = ci_bruzzi[1],
      conf_high = ci_bruzzi[2],
      method = paste0(
        "Bruzzi Model Standardization (Adjusted for ",
        paste(covariates, collapse = ", "), ")"
      )
    )

    results_list[[length(results_list) + 1L]] <- tibble::tibble(
      metric = "PAF (Adjusted - Miettinen)",
      estimate = paf_miettinen,
      conf_low = ci_miettinen[1],
      conf_high = ci_miettinen[2],
      method = paste0(
        "Miettinen Formula (p_cases * (RR_adj - 1) / RR_adj; ",
        miettinen_rr_label, ")"
      )
    )
  }

  res <- dplyr::bind_rows(results_list)
  if (!is.null(boot_valid_attr)) {
    attr(res, "boot_valid") <- boot_valid_attr
  }
  res
}
