test_that("nfhs4_decode works both in memory and lazily in DuckDB with harmonized state names", {
  con <- .nfhs4_test_fixture()

  # Lazy decode
  lazy_dec <- nfhs4_table(con, "individual") |>
    dplyr::select(caseid, v024, v025) |>
    nfhs4_decode(con, v024, table = "individual") |>
    nfhs4_decode(con, v025, table = "individual")
  expect_s3_class(lazy_dec, "tbl_lazy")
  df_lazy <- dplyr::collect(lazy_dec)
  expect_true(all(c("v024_label", "v025_label") %in% names(df_lazy)))
  expect_setequal(unique(df_lazy$v024_label), c("Andhra Pradesh", "Assam"))
  expect_setequal(unique(df_lazy$v025_label), c("Urban", "Rural"))

  # In-memory decode & overwrite guard
  df_mem <- dplyr::collect(dplyr::select(nfhs4_table(con, "individual"), caseid, v025))
  d1 <- nfhs4_decode(df_mem, con, v025, table = "individual")
  expect_equal(d1$v025_label, df_lazy$v025_label)
  expect_error(nfhs4_decode(d1, con, v025, table = "individual"), "overwrite")
  expect_no_error(nfhs4_decode(d1, con, v025, table = "individual", overwrite = TRUE))
  expect_error(nfhs4_decode(df_mem, con, not_a_col, table = "individual"), "not found")
})

test_that("label lookups fail clearly without labels.duckdb", {
  con <- .nfhs4_bare_con("SELECT 1 AS v024")
  expect_error(nfhs4_var_label(con, "v024"), "labels.duckdb is not attached")
  expect_error(nfhs4_val_labels(con, "v024"), "labels.duckdb is not attached")
})
