# Two locations, two nowcast dates, one target date each. Model C misses
# location "B" on the second nowcast date, so that unit drops out of the
# common set.
make_scores <- function() {
  unit_grid <- expand.grid(
    location = c("A", "B"),
    nowcast_date = as.Date(c("2025-01-01", "2025-01-08")),
    stringsAsFactors = FALSE
  )
  unit_grid$target_date <- unit_grid$nowcast_date
  scores <- rbind(
    cbind(unit_grid, model = "Hub-baseline", brier_score = 1),
    cbind(unit_grid, model = "M1", brier_score = 0.5),
    cbind(unit_grid, model = "C", brier_score = c(2, 2, 2, NA))
  )
  scores$energy_score <- NA_real_
  scores
}

test_that("get_common_set_scores keeps only units scored by every model", {
  common <- get_common_set_scores(
    make_scores(), c("Hub-baseline", "M1", "C"), "brier_score"
  )
  expect_identical(nrow(common), 9L)
  expect_false(any(
    common$location == "B" & common$nowcast_date == as.Date("2025-01-08")
  ))
})

test_that("get_common_set_scores keeps all units for models that cover them", {
  common <- get_common_set_scores(
    make_scores(), c("Hub-baseline", "M1"), "brier_score"
  )
  expect_identical(nrow(common), 8L)
})

test_that("get_common_set_scores errors on unknown models", {
  expect_error(
    get_common_set_scores(make_scores(), c("Hub-baseline", "X"), "brier_score"),
    "not found"
  )
})

test_that("get_mean_score_ratio divides each mean by the baseline's", {
  out <- get_mean_score_ratio(make_scores(), "brier_score")
  ratio <- setNames(out$estimate, out$model)
  expect_identical(ratio[["Hub-baseline"]], 1)
  expect_identical(ratio[["M1"]], 0.5)
  expect_identical(ratio[["C"]], 2)
})

test_that("get_common_set_comparison reports the set and intervals", {
  scores <- make_scores()
  boot_dates <- data.frame(
    boot_id = rep(1:3, each = 2),
    position = rep(1:2, times = 3),
    nowcast_date = as.Date(c(
      "2025-01-01", "2025-01-08",
      "2025-01-01", "2025-01-01",
      "2025-01-08", "2025-01-08"
    ))
  )
  out <- get_common_set_comparison(
    scores,
    models = c("Hub-baseline", "M1", "C"),
    score_type = "brier_score",
    boot_dates = boot_dates,
    alpha = 0.05,
    region = "test"
  )
  expect_identical(nrow(out), 3L)
  expect_true(all(out$n_units == 3L))
  expect_true(all(out$n_nowcast_dates == 2L))
  expect_true(all(out$n_locations == 2L))
  # Constant ratios across resamples give zero-width intervals
  m1 <- out[out$model == "M1", ]
  expect_equal(m1$ratio, 0.5)
  expect_equal(c(m1$ci_lower, m1$ci_upper), c(0.5, 0.5))
  # The baseline has no interval
  expect_true(is.na(out$ci_lower[out$model == "Hub-baseline"]))
  expect_identical(out$n_comparisons[out$model == "M1"], 2L)
})
