.posterior_draws <- function(fn, mod, newdata, n_draws, seed) {
  set.seed(seed)
  if (inherits(mod, c("stanemax", "stanemaxbin"))) {
    fn(mod, newdata = newdata, ndraws = n_draws)
  } else {
    fn(mod, newdata = newdata, draws = n_draws)
  }
}

# Convert draws x observations matrices into a long table with one row per
# observation and draw. Column j of each matrix corresponds to row j of
# `newdata`, so rows are repeated in place and the matrix values are placed
# by position. This does not depend on the grouping of `newdata`.
#
# `...` takes named matrices with the same dimensions, e.g.
# `.epred = mat_epred`, each becoming one column of the output.
.pp_matrix_to_draws_tbl <- function(newdata, ...) {
  mats <- list(...)
  n_draws <- nrow(mats[[1]])
  for (mat in mats) {
    stopifnot(
      nrow(mat) == n_draws,
      ncol(mat) == nrow(newdata)
    )
  }

  newdata |>
    tibble::add_column(.row = seq_len(nrow(newdata))) |>
    tidyr::uncount(n_draws, .id = ".draw") |>
    tibble::add_column(
      .chain = NA_integer_, .iteration = NA_integer_,
      .before = ".draw"
    ) |>
    tibble::add_column(!!!lapply(mats, as.vector))
}
