# Published-snapshot tests (09_consolidation_rules.qmd).
#
# The expected values live in data/id/snapshot_expected.csv, the single
# source of truth shared with the chapter's own fail-fast check. Update the
# CSV after an intentional, documented change of the published snapshot.

has_csv <- file.exists(repo_path("data", "id", "snapshot_expected.csv"))
has_d <- file.exists(repo_path("data", "dynamic_wdpa.rds"))
if (has_d) {
  dw <- load_dynamic_wdpa()
}

expected_value <- function(metric) {
  exp <- readr::read_csv(
    repo_path("data", "id", "snapshot_expected.csv"),
    col_types = "ci",
    show_col_types = FALSE
  )
  exp$value[exp$metric == metric]
}

test_that("snapshot counts match the published expectation", {
  skip_if_not(has_csv, "data/id/snapshot_expected.csv missing")
  skip_if_not(has_d, "data/dynamic_wdpa.rds not built yet")
  expect_equal(nrow(dw), expected_value("rows"), label = "rows")
  expect_equal(
    dplyr::n_distinct(dw$state_id),
    expected_value("state_ids"),
    label = "state_ids"
  )
  expect_equal(
    dplyr::n_distinct(dw$WDPAID),
    expected_value("wdpaids"),
    label = "wdpaids"
  )
})

test_that("every baseline site is represented in the output", {
  skip_if_not(has_csv)
  skip_if_not(has_d)
  bl <- load_baseline_mdg()
  expect_equal(
    sum(unique(bl$WDPAID) %in% unique(dw$WDPAID)),
    expected_value("baseline_represented"),
    label = "baseline_represented"
  )
})

test_that("the three export formats carry identical state keys", {
  skip_if_not(has_d)
  skip_if_not(
    file.exists(repo_path("data", "dynamic_wdpa.gpkg")),
    "GeoPackage export missing"
  )
  skip_if_not(
    file.exists(repo_path("data", "dynamic_wdpa.parquet")),
    "Parquet export missing"
  )
  key_fields <- c(
    "state_id",
    "WDPAID",
    "valid_from",
    "valid_to",
    "zone_type",
    "zone_name"
  )
  key_string <- function(x) {
    x <- as.character(x)
    x[is.na(x)] <- "<NA>"
    x
  }
  keys_of <- function(df) {
    if (inherits(df, "sf")) {
      df <- sf::st_drop_geometry(df)
    }
    cols <- lapply(key_fields, function(f) key_string(df[[f]]))
    sort(do.call(paste, c(cols, sep = "\u001f")))
  }
  k_rds <- keys_of(readRDS(repo_path("data", "dynamic_wdpa.rds")))
  k_gpkg <- keys_of(sf::st_read(
    repo_path("data", "dynamic_wdpa.gpkg"),
    quiet = TRUE
  ))
  k_parquet <- keys_of(arrow::read_parquet(repo_path(
    "data",
    "dynamic_wdpa.parquet"
  )))
  expect_identical(k_rds, k_gpkg, label = "RDS vs GeoPackage state keys")
  expect_identical(k_rds, k_parquet, label = "RDS vs Parquet state keys")
})
