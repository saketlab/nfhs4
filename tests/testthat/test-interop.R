test_that("nfhs4_harmonize returns the shared cross-round columns", {
  con <- .nfhs4_test_fixture()
  for (dom in c("nutrition", "education", "wealth", "reproductive_health", "marriage", "births", "household")) {
    h <- nfhs4_harmonize(con, dom)
    expect_s3_class(h, "tbl_df")
    expect_gt(nrow(h), 0L)
    expect_identical(
      names(h)[1:9],
      c("round", "round_num", "survey_year", "state", "region", "residence", "weight", "psu", "strata")
    )
    expect_equal(unique(h$round), "NFHS-4")
    expect_identical(unique(h$round_num), 4L)
    expect_type(h$psu, "integer")
    expect_type(h$strata, "integer")
  }
  ha <- nfhs4_harmonize(con, "anemia")
  expect_equal(nrow(ha), 20L)
  expect_true("anemic" %in% names(ha))
  expect_true(all(ha$state %in% .NFHS4_STATES$name))
})

test_that("nfhs4_svydesign takes pooled data with weights already scaled", {
  skip_if_not_installed("survey")
  con <- .nfhs4_test_fixture()
  h <- nfhs4_harmonize(con, "anemia")
  h$psu_pooled <- 4e7 + h$psu
  h$strata_pooled <- 4e7 + h$strata
  pooled <- structure(h, class = c("nfhs_pooled", class(h)))
  des <- suppressMessages(nfhs4_svydesign(pooled))
  expect_equal(sum(stats::weights(des)), sum(h$weight))
  des_w <- suppressMessages(nfhs4_svydesign(pooled, weight = "weight"))
  expect_equal(sum(stats::weights(des_w)), sum(h$weight))
  est <- nfhs4_svyby(des, ~anemic, ~round)
  wm <- nfhs4_weighted_mean(pooled, anemic, by = "round", scale = 100)
  expect_equal(wm$anemic, est$anemic, tolerance = 1e-6)
})
