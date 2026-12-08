test_that("get_pairwise_overlap counts units scored for both models", {
  nowcast <- as.Date("2025-01-01")
  unit <- function(model, location, target_offsets, energy = TRUE) {
    data.frame(
      model = model,
      location = location,
      nowcast_date = nowcast,
      target_date = nowcast + target_offsets,
      brier_score = 0.1,
      energy_score = if (energy) 1 else NA_real_,
      stringsAsFactors = FALSE
    )
  }
  scores <- rbind(
    unit("A", "NY", -2:2),
    unit("A", "MN", -2:2),
    unit("B", "NY", 0:3),
    unit("C", "NY", -1:1, energy = FALSE),
    # A row with no Brier score is not a scored unit
    transform(unit("C", "MN", 0), brier_score = NA_real_)
  )

  out <- get_pairwise_overlap(scores, region = "test")

  expect_identical(out$model_1, c("A", "A", "B"))
  expect_identical(out$model_2, c("B", "C", "C"))
  expect_identical(out$n_units, c(3L, 3L, 2L))
  expect_identical(out$n_horizons, c(3L, 3L, 2L))
  expect_identical(out$n_target_dates, c(3L, 3L, 2L))
  expect_identical(out$n_locations, c(1L, 1L, 1L))
  expect_identical(out$n_nowcast_dates, c(1L, 1L, 1L))
  expect_identical(
    out$scores, c("Brier and energy", "Brier only", "Brier only")
  )
  expect_identical(unique(out$region), "test")
})

test_that("get_pairwise_overlap errors when energy overlap is partial", {
  nowcast <- as.Date("2025-01-01")
  scores <- data.frame(
    model = c("A", "A", "B", "B"),
    location = "NY",
    nowcast_date = nowcast,
    target_date = nowcast + c(0, 1, 0, 1),
    brier_score = 0.1,
    energy_score = c(1, NA, 1, 1),
    stringsAsFactors = FALSE
  )
  expect_error(get_pairwise_overlap(scores, region = "test"), "only some")
})
