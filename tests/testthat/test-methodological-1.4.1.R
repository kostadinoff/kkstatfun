library(dplyr)

# ==============================================================================
# Methodological fixes and improvements introduced in kkstatfun 1.4.1
# ==============================================================================

test_that("kk_paf Bruzzi bootstrap CI matches exact seeded replay for harmful and protective exposures", {
  set.seed(1411)
  n <- 1500
  conf <- rbinom(n, 1, 0.4)
  expo <- rbinom(n, 1, ifelse(conf == 1, 0.65, 0.25))
  # Harmful exposure (true RR = 2.0)
  y_harm <- rbinom(n, 1, pmin(0.95, 0.08 * (2.0 ^ expo) * (1.8 ^ conf)))
  d_harm <- data.frame(y = y_harm, expo = expo, conf = conf)

  set.seed(9001)
  res_h <- kk_paf(d_harm, outcome = y, exposure = expo, covariates = "conf", n_boot = 60)
  bruzzi_h <- res_h[res_h$metric == "PAF (Adjusted - Bruzzi)", ]
  miett_h <- res_h[res_h$metric == "PAF (Adjusted - Miettinen)", ]

  # Exact manual replay of seeded bootstrap draws for Bruzzi (1 - mean(p_unexp / p_orig))
  set.seed(9001)
  replay_b <- numeric(60)
  for (i in seq_len(60)) {
    idx <- sample.int(nrow(d_harm), replace = TRUE)
    bd <- d_harm[idx, ]
    bf <- stats::glm(y ~ expo + conf, data = bd, family = stats::binomial())
    bc <- bd[bd$y == 1, ]
    bcu <- bc; bcu$expo <- 0
    po <- stats::predict(bf, newdata = bc, type = "response")
    pu <- stats::predict(bf, newdata = bcu, type = "response")
    replay_b[i] <- 1 - mean(pu / po)
  }
  expect_equal(bruzzi_h$conf_low, unname(stats::quantile(replay_b, 0.025)), tolerance = 1e-12)
  expect_equal(bruzzi_h$conf_high, unname(stats::quantile(replay_b, 0.975)), tolerance = 1e-12)
  expect_equal(attr(res_h, "boot_valid", exact = TRUE), c(bruzzi = 60L, miettinen = 60L))

  expect_gt(bruzzi_h$estimate, 0.15)
  expect_lt(bruzzi_h$conf_low, bruzzi_h$estimate)
  expect_gt(bruzzi_h$conf_high, bruzzi_h$estimate)
  expect_gt(bruzzi_h$conf_low, 0)
  expect_lt(miett_h$conf_low, miett_h$estimate)
  expect_gt(miett_h$conf_high, miett_h$estimate)

  # Protective exposure (true RR = 0.5 -> negative PAF)
  y_prot <- rbinom(n, 1, pmin(0.95, 0.25 * (0.5 ^ expo) * (1.5 ^ conf)))
  d_prot <- data.frame(y = y_prot, expo = expo, conf = conf)

  res_p <- kk_paf(d_prot, outcome = y, exposure = expo, covariates = "conf", n_boot = 60)
  bruzzi_p <- res_p[res_p$metric == "PAF (Adjusted - Bruzzi)", ]
  af_p <- res_p[res_p$metric == "AF (Exposed)", ]
  crude_p <- res_p[res_p$metric == "PAF (Crude)", ]

  expect_lt(bruzzi_p$estimate, 0)
  expect_lt(bruzzi_p$conf_low, bruzzi_p$estimate)
  expect_gt(bruzzi_p$conf_high, bruzzi_p$estimate)

  # Crude AF_exp and PAF CIs must preserve negative limits (no artificial 0 clamp)
  expect_lt(af_p$conf_low, af_p$estimate)
  expect_gt(af_p$conf_high, af_p$estimate)
  expect_lt(crude_p$conf_low, crude_p$estimate)
  expect_gt(crude_p$conf_high, crude_p$estimate)
})

test_that("kk_paf Miettinen uses adjusted RR (not inflated OR) on common outcomes", {
  set.seed(1412)
  n <- 8000
  conf <- rbinom(n, 1, 0.4)
  expo <- rbinom(n, 1, ifelse(conf == 1, 0.6, 0.25))
  risk <- 0.20 * (2.0 ^ expo) * (1.8 ^ conf)
  y <- rbinom(n, 1, risk)
  d <- data.frame(y = y, expo = expo, conf = conf)

  res <- kk_paf(d, outcome = y, exposure = expo, covariates = "conf", n_boot = 0)
  paf_m <- res$estimate[res$metric == "PAF (Adjusted - Miettinen)"]
  paf_b <- res$estimate[res$metric == "PAF (Adjusted - Bruzzi)"]

  p_e_given_case <- mean(d$expo[d$y == 1])
  true_paf_miett <- p_e_given_case * (2.0 - 1) / 2.0

  fit_or <- stats::glm(y ~ expo + conf, data = d, family = stats::binomial())
  or_adj <- unname(exp(stats::coef(fit_or)["expo"]))
  biased_or_paf <- p_e_given_case * (or_adj - 1) / or_adj

  expect_lt(abs(paf_m - true_paf_miett), 0.03)
  expect_lt(abs(paf_b - true_paf_miett), 0.03)
  expect_gt(biased_or_paf - paf_m, 0.08)
  expect_match(res$method[res$metric == "PAF (Adjusted - Miettinen)"], "RR_adj")
})

test_that("kk_paf preserves supplied glm (link, interactions, transformed covariates) and exact Miettinen exposed-standardized PAF", {
  # Exact two-stratum effect-modification counterexample:
  # Equal strata (1000 each):
  #   Stratum 1: P(E=1)=0.1, P(D|E=0)=0.1, P(D|E=1)=0.5
  #   Stratum 2: P(E=1)=0.9, P(D|E=0)=0.6, P(D|E=1)=0.2
  # True removal PAF = 1 - 0.35 / 0.19 = -0.842105263157895
  # (Whole-population standardized RR would be 0.35 / 0.35 = 1 -> 0%!)
  make_cell <- function(c_val, e_val, n_cases, n_non) {
    data.frame(
      conf = rep(c_val, n_cases + n_non),
      expo = rep(e_val, n_cases + n_non),
      y = c(rep(1L, n_cases), rep(0L, n_non))
    )
  }
  d_em <- dplyr::bind_rows(
    make_cell("S1", "No",  90, 810), # 900 unexposed, 10% risk
    make_cell("S1", "Yes", 50,  50), # 100 exposed,   50% risk
    make_cell("S2", "No",  60,  40), # 100 unexposed, 60% risk
    make_cell("S2", "Yes", 180, 720) # 900 exposed,   20% risk
  )
  d_em$expo <- factor(d_em$expo, levels = c("No", "Yes"))
  d_em$conf <- factor(d_em$conf)
  d_em$age <- rep(seq(30, 70, length.out = 10), length.out = nrow(d_em))

  # Fit probit model with interaction AND transformed covariate log(age)
  fit_em <- stats::glm(y ~ expo * conf + log(age), data = d_em,
                       family = stats::binomial(link = "probit"))

  # Manual Bruzzi from original supplied probit glm
  cases_em <- d_em[d_em$y == 1L, ]
  cases_u <- cases_em
  cases_u$expo <- factor("No", levels = levels(d_em$expo))
  manual_bruzzi <- 1 - mean(
    stats::predict(fit_em, newdata = cases_u, type = "response") /
      stats::predict(fit_em, newdata = cases_em, type = "response")
  )

  expect_warning(
    res_em <- kk_paf(fit_em, exposure = "expo", n_boot = 0),
    "interacts with covariate"
  )
  paf_b <- res_em$estimate[res_em$metric == "PAF (Adjusted - Bruzzi)"]
  paf_m <- res_em$estimate[res_em$metric == "PAF (Adjusted - Miettinen)"]

  expect_equal(paf_b, manual_bruzzi, tolerance = 1e-12)
  expect_equal(paf_b, 1 - 0.35 / 0.19, tolerance = 1e-3)
  expect_equal(paf_m, 1 - 0.35 / 0.19, tolerance = 1e-3)
  expect_match(res_em$method[res_em$metric == "PAF (Adjusted - Miettinen)"], "exposed-standardized RR")

  # Reject unsupported fitted glm with prior weights or offsets, and non-integer n_boot
  fit_w <- suppressWarnings(
    stats::glm(y ~ expo + conf, data = d_em, family = stats::binomial(),
               weights = rep(2, nrow(d_em)))
  )
  expect_error(kk_paf(fit_w, exposure = "expo", n_boot = 0), "prior weights")
  fit_off <- stats::glm(y ~ expo + conf + offset(rep(0.1, nrow(d_em))),
                        data = d_em, family = stats::binomial())
  expect_error(kk_paf(fit_off, exposure = "expo", n_boot = 0), "offsets")
  expect_error(kk_paf(d_em, outcome = y, exposure = expo, n_boot = 10.5), "whole number")
  expect_error(kk_paf(d_em, outcome = y, exposure = expo, n_boot = Inf), "whole number")
})

test_that("kk_paf crude CI does not overflow integer arithmetic on large cohorts", {
  # 25,000 in each cell -> (c + d) * (a + c) = 2.5e9 > .Machine$integer.max (2.147e9)
  n_cell <- 25000L
  d_big <- data.frame(
    x = c(rep(1L, 2 * n_cell), rep(0L, 2 * n_cell)),
    y = c(rep(1L, n_cell), rep(0L, n_cell), rep(1L, n_cell), rep(0L, n_cell))
  )
  res_big <- kk_paf(d_big, outcome = y, exposure = x, n_boot = 0)
  crude_row <- res_big[res_big$metric == "PAF (Crude)", ]
  expect_true(is.finite(crude_row$conf_low))
  expect_true(is.finite(crude_row$conf_high))
  expect_lt(crude_row$conf_low, crude_row$estimate)
  expect_gt(crude_row$conf_high, crude_row$estimate)
})

test_that("kk_cluster_trial estimates within-arm ICC invariant to large treatment effects", {
  set.seed(30)
  k <- 20
  m <- 30
  icc_true <- 0.05
  cl <- data.frame(
    cluster = rep(seq_len(2 * k), each = m),
    arm = rep(0:1, each = k * m)
  )
  u <- rnorm(2 * k, 0, sqrt(icc_true))
  e <- rnorm(nrow(cl), 0, sqrt(1 - icc_true))
  cl$y_small <- 0.25 * cl$arm + u[cl$cluster] + e
  cl$y_huge <- 50.0 * cl$arm + u[cl$cluster] + e

  res_small <- kk_cluster_trial(cl, outcome = y_small, treatment = arm, cluster = cluster)
  res_huge <- kk_cluster_trial(cl, outcome = y_huge, treatment = arm, cluster = cluster)

  # Exact manual within-arm ANOVA ICC
  a <- stats::anova(stats::lm(y_small ~ factor(arm) + factor(cluster), data = cl))
  msb <- a["factor(cluster)", "Mean Sq"]
  msw <- a["Residuals", "Mean Sq"]
  icc_manual <- (msb - msw) / (msb + (m - 1) * msw)
  deff_manual <- 1 + (m - 1) * icc_manual

  expect_equal(res_small$icc, icc_manual, tolerance = 1e-12)
  expect_equal(res_small$deff, deff_manual, tolerance = 1e-12)
  expect_equal(res_small$effective_n, round(nrow(cl) / deff_manual))

  # Adding a +50 treatment effect must NOT change within-arm ICC, DEFF, or SEs
  expect_equal(res_huge$icc, res_small$icc, tolerance = 1e-12)
  expect_equal(res_huge$deff, res_small$deff, tolerance = 1e-12)
  expect_equal(res_huge$effective_n, res_small$effective_n)
  expect_equal(res_huge$se_cluster, res_small$se_cluster, tolerance = 1e-12)
  expect_equal(res_huge$estimate - res_small$estimate, 49.75, tolerance = 1e-12)

  # Legacy columns remain in positions 1:13 with `contrast` appended at 14
  expect_equal(
    names(res_small)[1:13],
    c("n_clusters", "n_patients", "estimate", "se_unadjusted", "se_cluster",
      "conf.low", "conf.high", "p.value", "icc", "deff", "effective_n",
      "method", "interpretation")
  )
  expect_equal(names(res_small)[14], "contrast")
})

test_that("kk_cluster_trial handles unequal arm/cluster sizes, crossed m0, arm labels, and sparse validation", {
  # Hand-verified unequal cluster sizes AND unequal arm cluster counts (3 vs 5 clusters)
  set.seed(1414)
  m_ctrl <- c(10, 15, 25)
  m_trt <- c(12, 18, 22, 30, 40)
  sizes <- c(m_ctrl, m_trt)
  K <- length(sizes)
  cluster_id <- rep(seq_len(K), times = sizes)
  arm_num <- rep(c(rep(0L, length(m_ctrl)), rep(1L, length(m_trt))), times = sizes)
  u <- rnorm(K, 0, sqrt(0.15))
  y <- 4.0 * arm_num + u[cluster_id] + rnorm(length(cluster_id), 0, sqrt(0.85))

  # Independent hand calculation of within-arm MS_B, MS_W, and nested m0
  a_tbl <- stats::anova(stats::lm(y ~ factor(arm_num) + factor(cluster_id)))
  msb <- a_tbl["factor(cluster_id)", "Mean Sq"]
  msw <- a_tbl["Residuals", "Mean Sq"]
  m0_hand <- ((sum(m_ctrl) - sum(m_ctrl^2) / sum(m_ctrl)) +
                (sum(m_trt) - sum(m_trt^2) / sum(m_trt))) / (K - 2)
  icc_hand <- max(0, (msb - msw) / (msb + (m0_hand - 1) * msw))
  deff_hand <- 1 + (sum(sizes^2) / sum(sizes) - 1) * icc_hand

  df <- tibble(
    cluster_id = cluster_id,
    y = y,
    arm_num = arm_num,
    arm_12 = arm_num + 1L,
    arm_log = as.logical(arm_num),
    arm_chr = ifelse(arm_num == 1L, "Intervention", "Control"),
    arm_fac = factor(ifelse(arm_num == 1L, "Intervention", "Control"),
                     levels = c("Control", "Intervention")),
    arm_rev = factor(ifelse(arm_num == 1L, "Intervention", "Control"),
                     levels = c("Intervention", "Control"))
  )

  r_num <- kk_cluster_trial(df, y, arm_num, cluster_id)
  r_12 <- kk_cluster_trial(df, y, arm_12, cluster_id)
  r_12_ref2 <- kk_cluster_trial(df, y, arm_12, cluster_id, reference = 2)
  r_log <- kk_cluster_trial(df, y, arm_log, cluster_id)
  r_chr <- kk_cluster_trial(df, y, arm_chr, cluster_id)
  r_fac <- kk_cluster_trial(df, y, arm_fac, cluster_id)
  r_rev <- kk_cluster_trial(df, y, arm_rev, cluster_id)

  expect_equal(r_num$icc, icc_hand, tolerance = 1e-12)
  expect_equal(r_num$deff, deff_hand, tolerance = 1e-12)

  for (r in list(r_12, r_log, r_chr, r_fac)) {
    expect_equal(r$estimate, r_num$estimate, tolerance = 1e-12)
    expect_equal(r$se_cluster, r_num$se_cluster, tolerance = 1e-12)
    expect_equal(r$icc, icc_hand, tolerance = 1e-12)
    expect_equal(r$deff, deff_hand, tolerance = 1e-12)
  }

  # Explicit reference override flips sign and updates contrast
  expect_equal(r_12_ref2$estimate, -r_12$estimate, tolerance = 1e-12)
  expect_equal(r_12_ref2$contrast, "1 vs 2")
  expect_equal(r_rev$estimate, -r_fac$estimate, tolerance = 1e-12)
  expect_equal(r_fac$contrast, "Intervention vs Control")
  expect_equal(r_rev$contrast, "Control vs Intervention")

  # Crossed cluster-arm design uses exact projection m0 = 2.638889 (not one-way 3.381)
  set.seed(14141)
  df_cross <- data.frame(
    cls = factor(rep(1:4, times = c(2, 3, 4, 5))),
    trt = c(0, 0, 0, 0, 0, 1, 1, 1, 1, 1, 1, 0, 0, 0)
  )
  df_cross$y <- c(10, 11, 20, 21, 22, 30, 31, 32, 33, 5, 6, 7, 8, 9)
  a_c <- stats::anova(stats::lm(y ~ factor(trt) + cls, data = df_cross))
  msb_c <- a_c["cls", "Mean Sq"]
  msw_c <- a_c["Residuals", "Mean Sq"]
  m0_exact <- 95 / 36 # exact tr[(P_{arm+cls} - P_{arm}) Z Z'] / 3 = 2.638888...
  icc_c_exact <- max(0, (msb_c - msw_c) / (msb_c + (m0_exact - 1) * msw_c))
  res_cross <- kk_cluster_trial(df_cross, y, trt, cls)
  expect_equal(res_cross$icc, icc_c_exact, tolerance = 1e-10)

  # Validation: < 2 clusters in one arm (1 vs 3) must error
  df_1v3 <- data.frame(
    cls = rep(1:4, each = 5),
    trt = c(rep(0, 5), rep(1, 15)),
    y = rnorm(20)
  )
  expect_error(kk_cluster_trial(df_1v3, y, trt, cls), "at least 2 clusters per arm")

  # Validation for != 2 arms
  df_one <- mutate(df, arm_one = "Control")
  df_three <- mutate(df, arm_three = rep(c("A", "B", "C"), length.out = n()))
  expect_error(kk_cluster_trial(df_one, y, arm_one, cluster_id), "exactly 2 distinct arms")
  expect_error(kk_cluster_trial(df_three, y, arm_three, cluster_id), "exactly 2 distinct arms")
})

test_that("kk_iptw supports continuous and binary outcomes, bootstrap SEs, diagnostics, and edge cases", {
  set.seed(1415)
  n <- 1200
  L1 <- rnorm(n)
  L2 <- rbinom(n, 1, 0.4)
  A <- rbinom(n, 1, plogis(-0.4 + 0.7 * L1 + 0.6 * L2))
  Y_cont <- 100 - 4.0 * A + 6.0 * L1 + 4.0 * L2 + rnorm(n, 0, 5)
  Y_bin <- rbinom(n, 1, plogis(-1.0 + log(0.65) * A + 0.6 * L1 + 0.5 * L2))
  d <- data.frame(A = A, Y_cont = Y_cont, Y_bin = Y_bin, L1 = L1, L2 = L2)

  # Continuous outcome (robust HC2 default)
  res_c <- kk_iptw(d, A, Y_cont, covariates = c("L1", "L2"), estimand = "ATE")
  expect_equal(nrow(res_c), 1L)
  expect_equal(res_c$metric, "Mean difference")
  expect_equal(res_c$se_method, "robust (HC2)")
  expect_lt(abs(res_c$estimate - (-4.0)), 1.0)
  expect_lt(res_c$conf.low, res_c$estimate)
  expect_gt(res_c$conf.high, res_c$estimate)

  # Matches manual stabilized weighted lm
  ps <- stats::fitted(stats::glm(A ~ L1 + L2, data = d, family = stats::binomial()))
  sw <- ifelse(A == 1, mean(A) / ps, (1 - mean(A)) / (1 - ps))
  manual_md <- unname(stats::coef(stats::lm(Y_cont ~ A, data = d, weights = sw))[["A"]])
  expect_equal(res_c$estimate, manual_md, tolerance = 1e-12)

  # ATT invariance to stabilize argument
  res_att_t <- kk_iptw(d, A, Y_cont, covariates = c("L1", "L2"), estimand = "ATT", stabilize = TRUE)
  res_att_f <- kk_iptw(d, A, Y_cont, covariates = c("L1", "L2"), estimand = "ATT", stabilize = FALSE)
  expect_equal(res_att_t$estimate, res_att_f$estimate, tolerance = 1e-12)
  expect_equal(attr(res_att_t, "weights", exact = TRUE), attr(res_att_f, "weights", exact = TRUE), tolerance = 1e-12)

  # Diagnostics attribute
  diag <- attr(res_c, "diagnostics", exact = TRUE)
  expect_s3_class(diag, "tbl_df")
  expect_equal(diag$group, c("Overall", "Treated", "Control"))
  expect_equal(diag$mean_weight[1], 1, tolerance = 0.05)
  expect_true(all(diag$ess > 0 & diag$ess <= diag$n))
  expect_true(all(diag$positivity_ok))

  # Continuous outcome with two-stage bootstrap
  res_cb <- kk_iptw(d, A, Y_cont, covariates = c("L1", "L2"),
                    se_method = "bootstrap", n_boot = 60)
  expect_equal(res_cb$estimate, res_c$estimate, tolerance = 1e-12)
  expect_equal(res_cb$se_method, "bootstrap (B=60)")
  expect_true(is.finite(res_cb$std.error) && res_cb$std.error > 0)
  expect_lt(res_cb$conf.low, res_cb$estimate)
  expect_gt(res_cb$conf.high, res_cb$estimate)

  # Binary outcome with robust and bootstrap SEs + ATT
  res_b <- kk_iptw(d, A, Y_bin, covariates = c("L1", "L2"), estimand = "ATE")
  expect_equal(res_b$metric, c("Risk difference", "Risk ratio"))
  expect_true(all(res_b$conf.low < res_b$estimate & res_b$estimate < res_b$conf.high))

  res_bb <- kk_iptw(d, A, Y_bin, covariates = c("L1", "L2"),
                    estimand = "ATT", se_method = "bootstrap", n_boot = 60)
  expect_equal(res_bb$estimand, c("ATT", "ATT"))
  expect_true(all(is.finite(res_bb$std.error) & res_bb$std.error > 0))
  expect_true(all(res_bb$conf.low < res_bb$estimate & res_bb$estimate < res_bb$conf.high))

  # Sparse binary boundary: 0 events in control arm retains all RD bootstrap draws
  # and withholds unidentified log-RR inference cleanly
  set.seed(1416)
  d_zero <- data.frame(
    L = rnorm(80),
    A = rep(c(0L, 1L), each = 40),
    Y = c(rep(0L, 40), rbinom(40, 1, 0.25))
  )
  expect_warning(
    res_z_rob <- kk_iptw(d_zero, A, Y, covariates = "L"),
    "Zero weighted event rate"
  )
  expect_true(is.finite(res_z_rob$estimate[1]) && is.finite(res_z_rob$std.error[1]))
  expect_equal(res_z_rob$estimate[2], Inf)
  expect_true(is.na(res_z_rob$std.error[2]) && is.na(res_z_rob$conf.low[2]))

  expect_warning(
    res_z_boot <- kk_iptw(d_zero, A, Y, covariates = "L", se_method = "bootstrap", n_boot = 40),
    "Zero weighted event rate"
  )
  bv_z <- attr(res_z_boot, "boot_valid", exact = TRUE)
  expect_equal(unname(bv_z["risk_difference"]), 40L)
  expect_equal(unname(bv_z["risk_ratio"]), 0L)
  expect_true(is.finite(res_z_boot$std.error[1]))
  expect_true(is.na(res_z_boot$std.error[2]))

  # Forced HC0 fallback when one observation has leverage = 1 (single unit in arm 1)
  d_lev <- data.frame(
    A = c(1, rep(0, 19)),
    Y = c(10, rnorm(19, 5, 1)),
    L = rnorm(20)
  )
  res_lev <- suppressWarnings(kk_iptw(d_lev, A, Y, covariates = "L"))
  expect_equal(res_lev$se_method, "robust (HC0)")

  # Practical positivity warning when propensity scores are extreme
  d_ext <- d
  d_ext$L_sep <- ifelse(d_ext$A == 1, rnorm(n, 3, 0.8), rnorm(n, -3, 0.8))
  expect_warning(
    res_ext <- kk_iptw(d_ext, A, Y_cont, covariates = c("L1", "L_sep")),
    "positivity"
  )
  expect_false(attr(res_ext, "diagnostics", exact = TRUE)$positivity_ok[1])

  # Missing values dropped cleanly with exact row_index and preserved propensity names
  d_na <- d
  rownames(d_na) <- paste0("id_", seq_len(n))
  d_na$L1[c(2, 5, 10)] <- NA
  res_na <- kk_iptw(d_na, A, Y_cont, covariates = c("L1", "L2"))
  expect_equal(attr(res_na, "row_index", exact = TRUE), setdiff(seq_len(n), c(2L, 5L, 10L)))
  expect_equal(names(attr(res_na, "propensity", exact = TRUE)), paste0("id_", setdiff(seq_len(n), c(2L, 5L, 10L))))

  # Reject treatment/outcome inside covariates and non-integer n_boot; allow outcome_type override
  expect_error(kk_iptw(d, A, Y_cont, covariates = c("A", "L1")), "must not contain")
  expect_error(kk_iptw(d, A, Y_cont, covariates = c("Y_cont", "L1")), "must not contain")
  expect_error(kk_iptw(d, A, Y_cont, covariates = "L1", se_method = "bootstrap", n_boot = 25.5), "whole number")
  d_all0 <- mutate(d, Y0 = 0)
  res_all0_c <- kk_iptw(d_all0, A, Y0, covariates = "L1", outcome_type = "continuous")
  expect_equal(res_all0_c$metric, "Mean difference")
  expect_equal(res_all0_c$estimate, 0)
})

test_that("kk_random_seq is identical to kk_runs_test and detects non-random sequences", {
  clustered <- c(rep("A", 12), rep("B", 12))
  r1 <- kk_random_seq(clustered)
  r2 <- kk_runs_test(clustered)
  expect_identical(r1, r2)
  expect_equal(r1$observed_runs, 2)
  expect_lt(r1$p_value, 0.001)

  alternating <- rep(c(0, 1), 12)
  r_alt <- kk_random_seq(alternating)
  expect_equal(r_alt$observed_runs, 24)
  expect_lt(r_alt$p_value, 0.001)
})
