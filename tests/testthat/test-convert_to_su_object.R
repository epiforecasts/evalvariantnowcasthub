test_that("rescored rows are compared with other models' rows", {
  nowcast <- as.Date("2025-04-23")
  scores <- data.frame(
    location = "CA",
    target_date = nowcast + rep(0:2, times = 3),
    nowcast_date = nowcast,
    model_id = rep(c("Hub-baseline", "A", "B"), each = 3),
    energy = NA_real_,
    brier_point = c(0.2, 0.2, 0.2, 0.1, 0.1, 0.1, 0.3, 0.3, 0.3),
    brier_dist = NA_real_,
    scored = TRUE,
    status = rep(c("success", "rescored", "success"), each = 3),
    stringsAsFactors = FALSE
  )

  su <- convert_to_su_object(scores)

  expect_false("status" %in% names(su))
  pairwise <- scoringutils::get_pairwise_comparisons(
    su[!is.na(su$brier_score), ],
    baseline = "Hub-baseline", metric = "brier_score"
  )
  # The rescored model A is compared on all 3 units, so its ratio to the
  # baseline is 0.1 / 0.2
  ratio <- pairwise$mean_scores_ratio[
    pairwise$model == "A" & pairwise$compare_against == "Hub-baseline"
  ]
  expect_equal(ratio, 0.5)
})
