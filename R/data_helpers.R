#' Get vector of clades
#'
#' @param nowcast_dates Vector of nowcast dates to be evaluated
#' @param clades_by_nowcast_date_dir Character string indicating the directory
#'   of the clades
#'
#' @returns Character string of all clades used during the nowcast dates
#' @autoglobal
get_clade_list <- function(nowcast_dates,
                           clades_by_nowcast_date_dir) {
  clades <- c() # nolint
  for (i in seq_along(nowcast_dates)) {
    json_url <- glue::glue("{clades_by_nowcast_date_dir}{nowcast_dates[i]}.json") # nolint
    clade_list <- suppressWarnings(rjson::fromJSON(
      paste(readLines(json_url), collapse = "")
    ))
    clades_i <- clade_list$clades
    clades <- unique(c(clades, clades_i))
  }
  return(clades)
}

#' Get clade display name
#'
#' @param url URL to yaml mapping clade to pangolineage clade name
#'
#' @returns Tibble with clade and clade with pangolineage name next to it
#' @autoglobal
get_clade_display_name <- function(url = "https://raw.githubusercontent.com/nextstrain/ncov/refs/heads/master/defaults/clade_display_names.yml") { # nolint
  clades_w_pango <- suppressWarnings(yaml::read_yaml(url))
  nextstrain_clades <- tibble(
    clade = names(clades_w_pango),
    display_name = unlist(clades_w_pango)
  ) |>
    mutate(
      variant = stringr::str_extract(display_name, "(?<=\\().*(?=\\))"),
      display_name_short = stringr::str_remove(display_name, " \\(.*\\)")
    ) |>
    select(clade, display_name)

  return(nextstrain_clades)
}

#' Extract nowcasts from S3 bucket
#'
#' @param nowcast_dates Nowcast date(s) to extract
#' @param states Locations(s) to extract
#' @param bucket_name Name of the S3 bucket
#'
#' @returns Raw nowcast outputs as a table for the selected locations and
#'   nowcast dates
#' @autoglobal
extract_nowcasts <- function(nowcast_dates,
                             states,
                             bucket_name,
                             clades_w_display_name) {
  hub_bucket <- arrow::s3_bucket(bucket_name)
  hub_con <- hubData::connect_hub(hub_bucket,
    file_format = "parquet",
    skip_checks = TRUE
  )
  nowcast_data <- hub_con |>
    dplyr::filter(
      location %in% states,
      nowcast_date %in% nowcast_dates
    ) |>
    hubData::collect_hub() |>
    left_join(clades_w_display_name,
      by = "clade"
    ) |>
    mutate(clade = ifelse(!is.na(display_name),
      display_name,
      clade
    )) |>
    select(-display_name)
  return(nowcast_data)
}

#' Extract oracle output data which will be used for evaluation
#'
#' @param hub_path Character string of hub path url
#' @param nowcast_dates Vector of character strings of dates to extract
#' @param states Vector of character strings of locations to extract
#'
#' @returns Data.frame of sequence counts by location, date, and clade
#'   as of 90 days after each nowcast date, for evaluating that nowcast date.
#' @autoglobal
get_oracle_output <- function(hub_path,
                              nowcast_dates,
                              states = NULL) {
  all_oracle_data <- data.frame()
  for (i in seq_along(nowcast_dates)) {
    oracle_file <- paste0("nowcast_date=", nowcast_dates[i])
    oracle_path <- file.path(
      hub_path, "target-data", "oracle-output",
      oracle_file, "oracle.parquet"
    )
    oracle_data <- arrow::read_parquet(oracle_path)
    all_oracle_data <- rbind(all_oracle_data, oracle_data)
  }

  if (is.null(states)) {
    return(all_oracle_data)
  } else {
    subset_oracle_data <- dplyr::filter(all_oracle_data, location %in% states)
    return(subset_oracle_data)
  }
}

#' Extract target data output so we have what would have been available
#'   to teams as of the nowcast date
#'
#' @param hub_path Character string of hub path url
#' @param nowcast_dates Vector of character strings of dates to extract
#' @param states Vector of character strings of locations to extract
#'
#' @returns Data.frame of sequence counts by location, date, and clade
#'   as of the nowcast date.
#' @autoglobal
get_target_data <- function(hub_path,
                            nowcast_dates,
                            states = NULL) {
  all_target_data <- data.frame()
  for (i in seq_along(nowcast_dates)) {
    ts_date <- as.character(ymd(nowcast_dates[i]) - days(1))
    target_data_folder <- paste0("as_of=", ts_date)
    nowcast_date_folder <- paste0("nowcast_date=", nowcast_dates[i])
    target_data_path <- file.path(
      hub_path, "target-data", "time-series",
      target_data_folder,
      nowcast_date_folder,
      "timeseries.parquet"
    )
    target_data <- arrow::read_parquet(target_data_path)
    all_target_data <- rbind(all_target_data, target_data)
  }

  if (is.null(states)) {
    return(all_target_data)
  } else {
    subset_target_data <- dplyr::filter(all_target_data, location %in% states)
    return(subset_target_data)
  }
}

#' Get the clades modelled by the Hub on each nowcast date
#'
#' Reads the Hub's modelled-clades file for each nowcast date, which lists
#' the clades teams were asked to nowcast and the version of the Nextclade
#' dataset the Hub used to assign sequences to clades.
#'
#' @inheritParams get_clade_list
#'
#' @returns Data.frame with one row per nowcast date and modelled clade and
#'   columns nowcast_date (Date), clade and dataset_version.
#' @autoglobal
get_modelled_clades_by_date <- function(nowcast_dates,
                                        clades_by_nowcast_date_dir) {
  purrr::map(nowcast_dates, function(nowcast_date) {
    json_url <- glue::glue("{clades_by_nowcast_date_dir}{nowcast_date}.json")
    clade_list <- rjson::fromJSON(
      paste(readLines(json_url, warn = FALSE), collapse = "")
    )
    data.frame(
      nowcast_date = as.Date(nowcast_date),
      clade = clade_list$clades,
      dataset_version = clade_list$meta$ncov$nextclade_dataset_version,
      stringsAsFactors = FALSE
    )
  }) |>
    purrr::list_rbind()
}

#' Get the parent of each Nextstrain clade
#'
#' Reads Nextstrain's clade definitions, in which each clade is defined by
#' its parent clade plus defining mutations.
#'
#' @param url Character string, URL of the Nextstrain ncov clades.tsv file.
#'
#' @returns Data.frame with columns clade and parent.
#' @autoglobal
get_nextstrain_clade_parents <- function(
  url = file.path(
    "https://raw.githubusercontent.com/nextstrain/ncov/master",
    "defaults", "clades.tsv"
  )
) {
  defs <- utils::read.delim(
    url,
    header = FALSE, comment.char = "#", stringsAsFactors = FALSE,
    col.names = c("clade", "gene", "site", "alt")
  )
  parents <- defs[defs$gene == "clade", c("clade", "site")]
  names(parents) <- c("clade", "parent")
  rownames(parents) <- NULL
  parents
}

#' Get the Nextclade dataset releases covering the nowcast dates
#'
#' Reads the release times of the Nextclade SARS-CoV-2 dataset from its
#' changelog and keeps the releases from the last one on or before the first
#' nowcast date to the last nowcast date. Each release time corresponds to a
#' tag of the nextclade_data repository.
#'
#' @param nowcast_dates Vector of nowcast dates.
#' @param changelog_url Character string, URL of the dataset's changelog.
#'
#' @returns Data.frame with columns dataset_version (the release tag, e.g.
#'   "2025-01-28--16-39-09Z") and released (Date of release, UTC).
#' @autoglobal
get_nextclade_dataset_releases <- function(
  nowcast_dates,
  changelog_url = file.path(
    "https://raw.githubusercontent.com/nextstrain/nextclade_data/master",
    "data", "nextstrain", "sars-cov-2", "wuhan-hu-1", "orfs", "CHANGELOG.md"
  )
) {
  changelog <- readLines(changelog_url, warn = FALSE)
  # Release headers, e.g. "## 2025-01-28T16:39:09Z"
  pattern <- paste0(
    "^## ([0-9]{4}-[0-9]{2}-[0-9]{2})",
    "T([0-9]{2}):([0-9]{2}):([0-9]{2})Z"
  )
  headers <- unique(grep(pattern, changelog, value = TRUE))
  parts <- regmatches(headers, regexec(pattern, headers))
  releases <- data.frame(
    dataset_version = vapply(parts, function(x) {
      paste0(x[2], "--", x[3], "-", x[4], "-", x[5], "Z")
    }, character(1)),
    released = as.Date(vapply(parts, `[`, character(1), 2)),
    stringsAsFactors = FALSE
  )
  nowcast_dates <- as.Date(nowcast_dates)
  first_release <- max(
    releases$released[releases$released <= min(nowcast_dates)]
  )
  releases <- releases[
    releases$released >= first_release &
      releases$released <= max(nowcast_dates),
  ]
  releases <- releases[order(releases$released), ]
  rownames(releases) <- NULL
  releases
}

#' Get the Nextstrain clades in each version of the Nextclade dataset
#'
#' Downloads the reference tree of each version of the Nextclade SARS-CoV-2
#' dataset and lists the clades assigned to its nodes, i.e. the clades that
#' sequences could be assigned to with that version.
#'
#' @param dataset_versions Character vector of Nextclade dataset versions,
#'   which are tags of the nextclade_data repository, e.g.
#'   "2025-01-28--16-39-09Z".
#' @param base_url Character string, URL of the nextclade_data repository's
#'   raw files.
#' @param dataset_path Character string, path of the dataset within the
#'   repository.
#'
#' @returns Data.frame with columns dataset_version and clade.
#' @autoglobal
get_nextclade_dataset_clades <- function(
  dataset_versions,
  base_url = "https://raw.githubusercontent.com/nextstrain/nextclade_data",
  dataset_path = file.path(
    "data", "nextstrain", "sars-cov-2", "wuhan-hu-1", "orfs"
  )
) {
  purrr::map(unique(dataset_versions), function(version) {
    tree_url <- file.path(base_url, version, dataset_path, "tree.json")
    tree <- rjson::fromJSON(
      paste(readLines(tree_url, warn = FALSE), collapse = "")
    )
    data.frame(
      dataset_version = version,
      clade = get_tree_clades(tree$tree),
      stringsAsFactors = FALSE
    )
  }) |>
    purrr::list_rbind()
}

#' List the clades assigned to the nodes of a Nextstrain tree
#'
#' Walks the tree iteratively, as it is too deep to recurse.
#'
#' @param tree List, the root node of a Nextstrain (Auspice) JSON tree.
#'
#' @returns Sorted character vector of unique clade_membership values.
get_tree_clades <- function(tree) {
  to_visit <- list(tree)
  clades <- character()
  while (length(to_visit) > 0) {
    node <- to_visit[[length(to_visit)]]
    to_visit[[length(to_visit)]] <- NULL
    clades <- c(clades, node$node_attrs$clade_membership$value)
    to_visit <- c(to_visit, node$children)
  }
  sort(unique(clades))
}
