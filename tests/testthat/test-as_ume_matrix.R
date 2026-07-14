test_that("as_ume_matrix() converts peaklist_demo to a wide feature matrix", {

  mat <- as_ume_matrix(
    mfd = ume::peaklist_demo,
    grp = "file",
    feature_col = "mz",
    value_col = "i_magnitude",
    fun.aggregate = mean,
    fill = 0
  )

  expect_true(is.matrix(mat))
  expect_true(is.numeric(mat))

  expect_equal(
    nrow(mat),
    uniqueN(ume::peaklist_demo$file)
  )

  expect_true(all(rownames(mat) %in% unique(ume::peaklist_demo$file)))

  expect_equal(
    ncol(mat),
    uniqueN(ume::peaklist_demo$mz)
  )

  expect_true(all(is.finite(mat)))
  expect_true(any(mat == 0))
})

test_that("as_ume_matrix() reports missing feature column", {

  expect_error(
    as_ume_matrix(
      mfd = ume::peaklist_demo,
      grp = "file",
      value_col = "i_magnitude"
    ),
    "Missing required column"
  )
})
