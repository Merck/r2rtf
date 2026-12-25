df <- c("fig/fig1.png", "fig/fig2.png")
df <- df |> rtf_read_figure()

df1 <- df |> rtf_figure() # to test default values

# to check multiple values
df2 <- df |> rtf_figure(fig_width = c(4.5, 6.2), fig_height = c(5.5, 6.1))

test_that("figure width and height attributes", {
  # check default values
  expect_true(is.matrix(attr(df1, "fig_width")))
  expect_true(is.matrix(attr(df1, "fig_height")))
  expect_equal(attr(df1, "fig_width"), matrix(c(5, 5), nrow = 2, ncol = 1))
  expect_equal(attr(df1, "fig_height"), matrix(c(5, 5), nrow = 2, ncol = 1))


  # check with non-default values
  expect_equal(attr(df2, "fig_width"), matrix(c(4.5, 6.2), nrow = 2, ncol = 1))
  expect_equal(attr(df2, "fig_height"), matrix(c(5.5, 6.1), nrow = 2, ncol = 1))
  expect_error(df |> rtf_figure(fig_width = c(-4, 6.2)))
  expect_error(df |> rtf_figure(fig_height = c(-4, -6)))
})

test_that("a figure size is one value, or one value for each figure", {
  figure <- list(as.raw(1), as.raw(2), as.raw(3))
  size <- function(...) {
    x <- rtf_figure(figure, ..., fig_format = "png") |> rtf_encode(doc_type = "figure")
    regmatches(x$body, gregexpr("picwgoal[0-9]+.pichgoal[0-9]+", x$body))[[1]]
  }
  expect_equal(size(fig_width = 1, fig_height = 2), rep("picwgoal1440\\pichgoal2880", 3))
  expect_equal(size(fig_width = 1:3, fig_height = 1), paste0("picwgoal", 1:3 * 1440, "\\pichgoal1440"))

  for (arg in c("fig_width", "fig_height")) {
    call <- function(x) do.call(size, setNames(list(x), arg))
    message <- paste0("`", arg, "` must have length 1 or 3 \\(one value for each figure\\); got length ")
    expect_error(call(c(6, 3)), paste0(message, 2))
    expect_error(call(c(6, 3, 2, 1)), paste0(message, 4))
    expect_error(call("6"), paste0("`", arg, "`: The argument type did not match: integer/numeric; got character"))
  }
  expect_error(rtf_figure(figure, fig_format = c("png", "emf")), "`fig_format` must have length 1 or 3")
})

test_that("the type of the document matches the input", {
  figure <- list(as.raw(1), as.raw(2))
  tbl <- rtf_body(data.frame(a = 1))
  expect_error(rtf_encode(tbl, doc_type = "figure"), "`tbl` is a table; use `doc_type = \"table\"`")
  expect_error(rtf_encode(rtf_figure(figure, fig_format = "png")), "`tbl` is a figure; use `doc_type = \"figure\"`")
  message <- "`tbl` is not a figure; call `rtf_read_figure\\(\\)` and `rtf_figure\\(\\)`"
  expect_error(rtf_encode(figure, doc_type = "figure"), message)
  expect_error(rtf_encode(df, doc_type = "figure"), message)
  expect_error(rtf_encode(list(tbl, tbl), doc_type = "figure"), "`tbl` is a table; use `doc_type = \"table\"`")
})
