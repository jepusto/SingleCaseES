context("Test logic of trunc_constant")

test_that("LRRi, LRRd, SMD, Tau and their standard errors are positive for count data.", {
  
  set.seed(20210323)
  
  A_dat <- rpois(10, 3)
  B_dat <- rep(0, 5)
  C_dat <- rep(10, 5)
  D_dat <- rpois(5, 3)
  E_dat <- rep(10, 10)
  F_dat <- rep(2, 5)
  G_dat <- rep(10, 5)
  
  
  ABd <- calc_ES(A_data = A_dat, B_data = B_dat, 
                 improvement = "decrease", scale = "count", 
                 ES = c("LRRd","LRRi","SMD","Tau")) %>% dplyr::select(-baseline_SD)
  ABd <- rbind(ABd, Tau(A_dat, B_dat, improvement = "decrease", SE = "Hanley"))
  ABi <- calc_ES(A_data = A_dat, B_data = B_dat, 
                 improvement = "increase", scale = "count", 
                 ES = c("LRRd","LRRi","SMD","Tau")) %>% dplyr::select(-baseline_SD)
  ABi <- rbind(ABi, Tau(A_dat, B_dat, improvement = "increase", SE = "Hanley"))
  
  expect_equal(ABd$Est, -ABi$Est)
  expect_equal(ABd$SE, ABi$SE)
  expect_equal(ABd$CI_lower, -ABi$CI_upper)
  expect_equal(ABd$CI_upper, -ABi$CI_lower)
  expect_true(all(ABd$SE > 0))
  
  CDd <- calc_ES(A_data = C_dat, B_data = D_dat, 
                 improvement = "decrease", scale = "count", std_dev = "pool",
                 ES = c("LRRd","LRRi","SMD","Tau")) %>% dplyr::select(-pooled_SD)
  CDd <- rbind(CDd, Tau(C_dat, D_dat, improvement = "decrease", SE = "Hanley"))
  CDi <- calc_ES(A_data = C_dat, B_data = D_dat, 
                 improvement = "increase", scale = "count", std_dev = "pool",
                 ES = c("LRRd","LRRi","SMD","Tau")) %>% dplyr::select(-pooled_SD)
  CDi <- rbind(CDi, Tau(C_dat, D_dat, improvement = "increase", SE = "Hanley"))
  
  
  expect_equal(CDd$Est, -CDi$Est)
  expect_equal(CDd$SE, CDi$SE)
  expect_equal(CDd$CI_lower, -CDi$CI_upper)
  expect_equal(CDd$CI_upper, -CDi$CI_lower)
  expect_true(all(CDd$SE > 0))
  expect_warning(SMD(A_data = C_dat, B_data = D_dat, std_dev = "baseline"))
  

  EFd <- calc_ES(A_data = E_dat, B_data = F_dat, 
                 improvement = "decrease", scale = "count", 
                 ES = c("LRRd","LRRi","Tau"))
  EFd <- rbind(EFd, Tau(E_dat, F_dat, improvement = "decrease", SE = "Hanley"))
  EFi <- calc_ES(A_data = E_dat, B_data = F_dat, 
                 improvement = "increase", scale = "count", 
                 ES = c("LRRd","LRRi","Tau"))
  EFi <- rbind(EFi, Tau(E_dat, F_dat, improvement = "increase", SE = "Hanley"))
  
  expect_equal(EFd$Est, -EFi$Est)
  expect_equal(EFd$SE, EFi$SE)
  expect_equal(EFd$CI_lower, -EFi$CI_upper)
  expect_equal(EFd$CI_upper, -EFi$CI_lower)
  expect_true(all(EFd$SE > 0))
  expect_warning(SMD(A_data = E_dat, B_data = F_dat, std_dev = "baseline"))
  expect_warning(SMD(A_data = E_dat, B_data = F_dat, std_dev = "pool"))
  
  EGd <- calc_ES(A_data = E_dat, B_data = G_dat, 
                 improvement = "decrease", scale = "count", 
                 ES = c("LRRd","LRRi","Tau"))
  EGd <- rbind(EGd, Tau(E_dat, G_dat, improvement = "decrease", SE = "Hanley"))
  EGd <- rbind(EGd, Tau(E_dat, G_dat, improvement = "decrease", SE = "null"))
  EGi <- calc_ES(A_data = E_dat, B_data = G_dat, 
                 improvement = "increase", scale = "count", 
                 ES = c("LRRd","LRRi","Tau"))
  EGi <- rbind(EGi, Tau(E_dat, G_dat, improvement = "increase", SE = "Hanley"))
  EGi <- rbind(EGi, Tau(E_dat, G_dat, improvement = "increase", SE = "null"))
  
  expect_equal(EGd$Est, -EGi$Est)
  expect_equal(EGd$SE, EGi$SE)
  expect_equal(EGd$CI_lower, -EGi$CI_upper)
  expect_equal(EGd$CI_upper, -EGi$CI_lower)
  expect_true(all(EGd$SE > 0))
  expect_warning(SMD(A_data = E_dat, B_data = G_dat, std_dev = "baseline"))
  expect_warning(SMD(A_data = E_dat, B_data = G_dat, std_dev = "pool"))
  
})

test_that("trunc_const() works for batched datasets.", {
  
  data("Schmidt2007")
  Schmidt2007$Metric <- ifelse(Schmidt2007$Metric == "count","Natural Count", "Percentage")
  
  expect_error(
    output_pkg <-
      batch_calc_ES(dat = Schmidt2007,
                    grouping = c(Behavior_type, Case_pseudonym, Phase_num),
                    condition = Condition,
                    outcome = Outcome,
                    session_number = Session_number,
                    baseline_phase = "A",
                    intervention_phase = "B",
                    ES = c("LRRd", "LRRi"),
                    improvement = direction,
                    pct_change = FALSE,
                    scale = Metric,
                    intervals = NA,
                    observation_length = NA,
                    D_const = NA,
                    std_dev = "baseline",
                    confidence = 0.95,
                    Kendall = FALSE,
                    pretest_trend = FALSE,
                    format = "long"
      )     
  )

})

test_that("trunc_constant() handles NULL, scalar, vector, and NA scale values.", {
  
  tc <- SingleCaseES:::trunc_constant
  
  null_or_na_scales <- list(
    NULL,
    NA,
    NA_character_,
    c(NA, NA),
    c(NA_character_, NA_character_),
    character(0)
  )
  
  numeric_inputs <- list(
    NULL,
    NA,
    NA_real_,
    numeric(0),
    15,
    c(10, 20),
    c(10, NA, 20),
    c(NA, NA)
  )
  
  expect_identical(tc(), Inf)
  
  for (sc in null_or_na_scales) {
    for (obs in numeric_inputs) {
      expect_identical(tc(scale = sc, observation_length = obs), Inf)
      expect_identical(tc(scale = sc, intervals = obs), Inf)
    }
    expect_identical(tc(scale = sc, observation_length = 10, intervals = 20), Inf)
  }
  
  count_scales <- list("count", "COUNT", "co", c("count", "count", "rate"), c("Count", "count", "rate"), c("count", NA))
  for (sc in count_scales) {
    for (obs in numeric_inputs) {
      expect_identical(tc(scale = sc, observation_length = obs), 1L)
      expect_identical(tc(scale = sc, intervals = obs), 1L)
    }
    expect_identical(tc(scale = sc, observation_length = 10, intervals = 20), 1L)
  }
  
  other_scales <- list("other", "OTHER", c("other", "other", "count"), c("other", NA))
  for (sc in other_scales) {
    for (obs in numeric_inputs) {
      expect_identical(tc(scale = sc, observation_length = obs), Inf)
      expect_identical(tc(scale = sc, intervals = obs), Inf)
    }
    expect_identical(tc(scale = sc, observation_length = 10, intervals = 20), Inf)
  }
  
  expect_error(tc(scale = "invalid"))
  expect_error(tc(scale = c("invalid", "unknown")))
  
})

test_that("trunc_constant() handles NULL, scalar, vector, and NA observation_length and intervals.", {
  
  tc <- SingleCaseES:::trunc_constant
  
  rate_scales <- list("rate", "RATE", c("rate", "rate", "count"), c("rate", NA))
  prop_scales <- list("proportion", "PROPORTION", "prop", c("proportion", "proportion", "count"), c("proportion", NA))
  pct_scales <- list("percentage", "PERCENTAGE", "perc", c("percentage", "percentage", "count"), c("percentage", NA))
  
  missing_vals <- list(NULL, NA, NA_real_, c(NA, NA), c(NA_real_, NA_real_), numeric(0))
  other_vals <- list(NULL, NA, 99, c(10, 30), c(10, NA, 30), c(NA, NA))
  
  for (sc in rate_scales) {
    for (mv in missing_vals) {
      expect_identical(tc(scale = sc, observation_length = mv), Inf)
      expect_identical(tc(scale = sc, observation_length = mv, intervals = 20), Inf)
    }
    for (iv in other_vals) {
      expect_equal(tc(scale = sc, observation_length = 15, intervals = iv), 15)
      expect_equal(tc(scale = sc, observation_length = c(10, 20, 30), intervals = iv), 20)
      expect_equal(tc(scale = sc, observation_length = c(10, NA, 30), intervals = iv), 20)
    }
  }
  
  for (sc in prop_scales) {
    for (mv in missing_vals) {
      expect_identical(tc(scale = sc, intervals = mv), Inf)
      expect_identical(tc(scale = sc, observation_length = 15, intervals = mv), Inf)
    }
    for (obs in other_vals) {
      expect_equal(tc(scale = sc, observation_length = obs, intervals = 20), 20)
      expect_equal(tc(scale = sc, observation_length = obs, intervals = c(10, 20, 30)), 20)
      expect_equal(tc(scale = sc, observation_length = obs, intervals = c(10, NA, 30)), 20)
    }
  }
  
  for (sc in pct_scales) {
    for (mv in missing_vals) {
      expect_identical(tc(scale = sc, intervals = mv), Inf)
      expect_identical(tc(scale = sc, observation_length = 15, intervals = mv), Inf)
    }
    for (obs in other_vals) {
      expect_equal(tc(scale = sc, observation_length = obs, intervals = 20), 0.2)
      expect_equal(tc(scale = sc, observation_length = obs, intervals = c(10, 20, 30)), 0.2)
      expect_equal(tc(scale = sc, observation_length = obs, intervals = c(10, NA, 30)), 0.2)
    }
  }
  
})

test_that("LOR, LRRd, and LRRi handle NULL and all-NA scale vectors consistently with NA.", {
  
  A <- c(1, 2, 3)
  B <- c(4, 5, 6)
  
  expect_warning(res_lor_na <- LOR(A, B, scale = NA))
  expect_warning(res_lor_null <- LOR(A, B, scale = NULL))
  expect_warning(res_lor_nas <- LOR(A, B, scale = c(NA, NA)))
  expect_equal(res_lor_null, res_lor_na)
  expect_equal(res_lor_nas, res_lor_na)
  
  for (imp in c("decrease", "increase")) {
    expect_equal(LRRd(A, B, improvement = imp, scale = NULL), LRRd(A, B, improvement = imp, scale = NA))
    expect_equal(LRRd(A, B, improvement = imp, scale = c(NA, NA)), LRRd(A, B, improvement = imp, scale = NA))
    expect_equal(LRRi(A, B, improvement = imp, scale = NULL), LRRi(A, B, improvement = imp, scale = NA))
    expect_equal(LRRi(A, B, improvement = imp, scale = c(NA, NA)), LRRi(A, B, improvement = imp, scale = NA))
  }
  
})
