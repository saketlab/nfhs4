skip_if_not_installed("survey")

test_that("nfhs4_svydesign detects individual, household, and pooled design columns", {
  df_ind <- data.frame(v005 = rep(1e6, 4), v021 = c(1, 1, 2, 2), v022 = rep(1, 4), y = c(1, 0, 1, 0))
  d1 <- suppressMessages(nfhs4_svydesign(df_ind))
  expect_s3_class(d1, "survey.design")
  expect_equal(unname(coef(survey::svymean(~y, d1))), 0.5)

  df_hh <- data.frame(hv005 = rep(1e6, 4), hv021 = c(1, 1, 2, 2), hv022 = rep(1, 4), y = c(1, 0, 1, 0))
  d2 <- suppressMessages(nfhs4_svydesign(df_hh))
  expect_s3_class(d2, "survey.design")

  df_pool <- data.frame(weight = c(1, 1, 1, 1), psu_pooled = c("R1_1", "R1_1", "R5_1", "R5_1"),
                        strata_pooled = c("R1_1", "R1_1", "R5_1", "R5_1"), y = c(1, 0, 1, 0))
  class(df_pool) <- c("nfhs_pooled", class(df_pool))
  d3 <- suppressMessages(nfhs4_svydesign(df_pool))
  expect_equal(unname(weights(d3)), c(1, 1, 1, 1))
})

test_that("nfhs4_svydesign gives beginner-friendly errors for lazy tbls, NA design cols, and missing cols", {
  expect_error(nfhs4_svydesign(data.frame(x = 1:3)), "design columns")
  df_na <- data.frame(v005 = c(1e6, NA, 1e6, 1e6), v021 = c(1, 1, 2, 2), v022 = 1, y = 1:4)
  expect_error(suppressMessages(nfhs4_svydesign(df_na)), "NA")
  con <- .nfhs4_test_fixture()
  expect_error(nfhs4_svydesign(nfhs4_table(con, "individual")), "collect")
})

test_that("nfhs4_svydesign handles men's recode and alternative weight", {
  df <- data.frame(mv005 = c(1e6, 2e6, 1e6, 3e6), mv021 = c(1, 1, 2, 2), mv022 = 1, x = 1:4)
  d <- suppressMessages(nfhs4_svydesign(df))
  expect_equal(unname(weights(d)), c(1, 2, 1, 3))
  df$d005 <- c(2e6, 2e6, 1e6, 1e6)
  d2 <- suppressMessages(nfhs4_svydesign(df, weight = "d005"))
  expect_equal(unname(weights(d2)), c(2, 2, 1, 1))
  expect_error(suppressMessages(nfhs4_svydesign(df, weight = "nope")), "nope")
})

test_that("nfhs4_svyby and nfhs4_weighted_mean produce matching weighted estimates", {
  df <- data.frame(v005 = rep(1e6, 8), v021 = rep(1:4, 2), v022 = 1, g = rep(1:2, each = 4), y = c(1, 0, 1, 1, 0, 0, 1, 0), z = 1)
  des <- suppressMessages(nfhs4_svydesign(df))
  one <- nfhs4_svyby(des, ~y, ~g)
  expect_named(one, c("g", "y", "se_y", "y_low", "y_high"))
  expect_equal(one$y, c(75, 25))
  expect_error(nfhs4_svyby(des, ~ factor(y), ~g), "bare column")
  wm <- nfhs4_weighted_mean(df, y = y, by = "g", scale = 100)
  expect_equal(wm$y, c(75, 25))
})

test_that("nfhs4_state_label and nfhs4_region cover all 36 NFHS-4 states", {
  expect_equal(nrow(.NFHS4_STATES), 36L)
  expect_false(anyDuplicated(.NFHS4_STATES$name) > 0)
  expect_false(anyNA(nfhs4_region(.NFHS4_STATES$code)))
  expect_equal(nfhs4_state_label(c("Orissa", "New Delhi", "[OR] Orissa", "INDIA")), c("Odisha", "Delhi", "Odisha", "India"))
  expect_warning(nfhs4_state_label("atlantis"), "atlantis")
})
