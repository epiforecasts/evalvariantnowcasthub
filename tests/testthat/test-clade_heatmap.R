test_that("get_tree_clades lists clades at every depth of the tree", {
  node <- function(clade = NULL, children = NULL) {
    out <- list()
    if (!is.null(clade)) {
      out$node_attrs <- list(clade_membership = list(value = clade))
    }
    if (!is.null(children)) out$children <- children
    out
  }
  tree <- node("19A", list(
    node("20A", list(node("24A", list(node("25A"))), node())),
    node("20A")
  ))
  expect_identical(get_tree_clades(tree), c("19A", "20A", "24A", "25A"))
})

test_that("prepare_clade_heatmap_data classifies clades on each date", {
  dates <- as.Date(c("2025-01-01", "2025-01-08", "2025-01-15"))
  modelled <- data.frame(
    nowcast_date = dates[c(1, 1, 1, 2, 2, 2, 3, 3, 3, 3)],
    clade = c(
      "24A", "recombinant", "other",
      "24A", "recombinant", "other",
      "24A", "25A", "recombinant", "other"
    ),
    dataset_version = "v1",
    stringsAsFactors = FALSE
  )
  # 25A is first released in v2, between the first and second nowcast dates,
  # and is modelled from the third
  releases <- data.frame(
    dataset_version = c("v1", "v2"),
    released = as.Date(c("2024-12-20", "2025-01-05")),
    stringsAsFactors = FALSE
  )
  dataset <- data.frame(
    dataset_version = c("v1", "v1", "v1", "v2", "v2", "v2", "v2"),
    clade = c("19A", "24A", "recombinant", "19A", "24A", "25A", "recombinant"),
    stringsAsFactors = FALSE
  )

  parents <- data.frame(
    clade = c("24A", "25A"), parent = c("23I", "24A"),
    stringsAsFactors = FALSE
  )

  out <- prepare_clade_heatmap_data(modelled, dataset, releases, parents)

  # 19A is in the dataset but never modelled, so is left out; Hub
  # categories come last
  expect_identical(levels(out$clade), c("24A", "25A", "recombinant", "other"))
  expect_identical(nrow(out), 12L)
  status <- function(date, clade) {
    as.character(out$status[out$nowcast_date == date & out$clade == clade])
  }
  expect_identical(status(dates[1], "25A"), "Not yet in Nextclade dataset")
  expect_identical(
    status(dates[2], "25A"), "In Nextclade dataset, not modelled"
  )
  expect_identical(status(dates[3], "25A"), "Modelled by the Hub")
  expect_identical(status(dates[1], "other"), "Modelled by the Hub")
  # Only clades first modelled after the first nowcast date are flagged
  first <- out[out$first_modelled, ]
  expect_identical(as.character(first$clade), "25A")
  expect_identical(first$nowcast_date, dates[3])
  # Parent given only for clades first released during the period
  expect_identical(unique(out$parent[out$clade == "25A"]), "24A")
  expect_true(all(is.na(out$parent[out$clade != "25A"])))
})

test_that("prepare_clade_heatmap_data marks available but unmodelled clades", {
  dates <- as.Date(c("2025-01-01", "2025-01-08"))
  modelled <- data.frame(
    nowcast_date = dates[c(1, 1, 2)],
    clade = c("24A", "24B", "24A"),
    dataset_version = "v1",
    stringsAsFactors = FALSE
  )
  releases <- data.frame(
    dataset_version = "v1", released = as.Date("2024-12-20"),
    stringsAsFactors = FALSE
  )
  dataset <- data.frame(
    dataset_version = "v1", clade = c("24A", "24B"),
    stringsAsFactors = FALSE
  )
  parents <- data.frame(
    clade = character(), parent = character(), stringsAsFactors = FALSE
  )
  out <- prepare_clade_heatmap_data(modelled, dataset, releases, parents)
  dropped <- out[out$nowcast_date == dates[2] & out$clade == "24B", ]
  expect_identical(
    as.character(dropped$status), "In Nextclade dataset, not modelled"
  )
})
