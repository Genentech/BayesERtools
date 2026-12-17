# Grouped-data test adapted from @ZiyanZhuang's report in #22
test_that("draws follow the original row order of grouped data", {
  data <- dplyr::tibble(group = c("b", "a", "b"), id = c(7L, 4L, 9L))
  mat <- matrix(seq_len(6), nrow = 2)

  out <- .pp_matrix_to_draws_tbl(dplyr::group_by(data, group), .value = mat)

  expect_identical(out$id, rep(data$id, each = 2))
  expect_identical(out$.row, rep(seq_len(3), each = 2))
  expect_identical(out$.draw, rep(seq_len(2), times = 3))
  expect_identical(out$.value, as.vector(mat))
  expect_identical(dplyr::group_vars(out), "group")
})

test_that("draws table is the same for data frames, tibbles and rowwise data", {
  data <- dplyr::tibble(group = c("b", "a", "b"), id = c(7L, 4L, 9L))
  mat_1 <- matrix(seq_len(6), nrow = 2)
  mat_2 <- matrix(seq_len(6) * 10, nrow = 2)

  expected <- dplyr::tibble(
    group = rep(data$group, each = 2),
    id = rep(data$id, each = 2),
    .row = rep(seq_len(3), each = 2),
    .chain = NA_integer_,
    .iteration = NA_integer_,
    .draw = rep(seq_len(2), times = 3),
    .a = as.vector(mat_1),
    .b = as.vector(mat_2)
  )

  for (d in list(data, as.data.frame(data), dplyr::rowwise(data))) {
    out <- .pp_matrix_to_draws_tbl(d, .a = mat_1, .b = mat_2)
    expect_identical(dplyr::as_tibble(out), expected)
  }
})

test_that("draws table checks matrix dimensions", {
  data <- dplyr::tibble(id = 1:3)
  expect_error(.pp_matrix_to_draws_tbl(data, .a = matrix(1:4, nrow = 2)))
  expect_error(.pp_matrix_to_draws_tbl(
    data,
    .a = matrix(1:6, nrow = 2), .b = matrix(1:9, nrow = 3)
  ))
})
