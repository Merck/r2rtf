test_that("the operator %||% is defined in the package", {
  # It is part of base R only since 4.4.0
  expect_identical(environmentName(environment(r2rtf:::`%||%`)), "r2rtf")

  expect_identical(r2rtf:::`%||%`(NULL, 1), 1)
  expect_identical(r2rtf:::`%||%`(FALSE, 1), FALSE)
  expect_identical(r2rtf:::`%||%`(NA, 1), NA)
  expect_identical(r2rtf:::`%||%`(character(), "a"), character())
  # The default value is only evaluated if it is used
  expect_identical(r2rtf:::`%||%`(1, stop("not used")), 1)
})
