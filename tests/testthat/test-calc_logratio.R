test_that("clr output has row means close to zero", {

  mfd <- data.table::data.table(
    file_id = rep(c("s1", "s2"), each = 3),
    mf = rep(c("A", "B", "C"), times = 2),
    i_magnitude = c(1, 0, 2, 3, 4, 5)
  )

  res <- calc_logratio(
    mfd = mfd,
    method = "clr",
    zero = "min"
  )

  mat_clr <- as_ume_matrix(
    mfd = res,
    grp = "file_id",
    feature_col = "mf",
    value_col = "logratio_value"
  )

  expect_equal(
    unname(rowMeans(mat_clr)),
    rep(0, nrow(mat_clr)),
    tolerance = 1e-10
  )
})


test_that("calc_logratio works with mf_data_demo", {

  res <- calc_logratio(
    mfd = ume::mf_data_demo,
    grp = "file_id",
    feature_col = "mf",
    value_col = "i_magnitude",
    method = "clr",
    zero = "min"
  )

  expect_true(data.table::is.data.table(res))
  expect_true("logratio_type" %in% names(res))
  expect_true("logratio_value" %in% names(res))

  expect_false(anyNA(res$logratio_value))
  expect_true(all(is.finite(res$logratio_value)))

  expect_true(nrow(res) == nrow(ume::mf_data_demo))

  expect_true(all(
    res$logratio_type ==
      "clr; zero=min; zero_factor=0.65; reclosed"
  ))
})
