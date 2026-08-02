test_that("CMC helpers produce correct values", {
  expect_equal(nfhs4_cmc_year(1404), 2016L)
  expect_equal(nfhs4_cmc_month(1404), 12L)
  expect_equal(nfhs4_cmc_date(1404), as.Date("2016-12-01"))

  expect_equal(nfhs4_cmc_year(1405), 2017L)
  expect_equal(nfhs4_cmc_month(1405), 1L)

  expect_equal(nfhs4_cmc_year(1), 1900L)
  expect_equal(nfhs4_cmc_month(1), 1L)
})

test_that("CMC helpers handle NA", {
  expect_true(is.na(nfhs4_cmc_year(NA)))
  expect_true(is.na(nfhs4_cmc_month(NA)))
})

test_that("CMC helpers are vectorized", {
  cmcs <- c(1404, 1405, 1380)
  expect_equal(nfhs4_cmc_year(cmcs), c(2016L, 2017L, 2014L))
  expect_equal(nfhs4_cmc_month(cmcs), c(12L, 1L, 12L))
})
