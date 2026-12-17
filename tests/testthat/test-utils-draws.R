test_that("draws follow the original row order of grouped data", {
  data <- dplyr::tibble(group = c("b", "a", "b"), id = c(7L, 4L, 9L))
  mat <- matrix(seq_len(6), nrow = 2)

  out <- .pp_matrix_to_draws_tbl(mat, dplyr::group_by(data, group), ".value")

  expect_identical(out$id, rep(data$id, each = 2))
  expect_identical(out$.row, rep(seq_len(3), each = 2))
  expect_identical(out$.draw, rep(seq_len(2), times = 3))
  expect_identical(out$.value, as.vector(mat))
})
