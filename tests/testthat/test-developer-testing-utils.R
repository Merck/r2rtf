test_that("%||% returns the fallback only when the left side is NULL", {
  expect_identical(NULL %||% "a", "a")
  expect_identical("b" %||% "a", "b")
  expect_identical(FALSE %||% TRUE, FALSE)
  expect_identical(NULL %||% NULL %||% "a", "a")
})

test_that("%||% is only defined internally when base R does not provide it", {
  expect_identical(
    exists("%||%", envir = asNamespace("r2rtf"), inherits = FALSE),
    getRversion() < "4.4.0"
  )
})
