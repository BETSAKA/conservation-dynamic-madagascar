# Stage tests for the YAML amendment registry (07_curation.qmd).
#
# Scope: structure and internal coherence of data/amendments/*.yml, freshly
# exported by the chapter before this chunk runs. The open-temporary-protection
# check is the testthat port of the fail-fast validation of
# 09_consolidation_rules.qmd, which holds the same whitelist constant.

has_am <- length(list.files(
  repo_path("data", "amendments"),
  pattern = "\\.yml$"
)) >
  0
if (has_am) {
  am <- load_amendments()
}

test_that("every amendment file parses and carries the required fields", {
  skip_if_not(has_am, "no YAML amendments in data/amendments")
  expect_gt(nrow(am), 0L)
  expect_true(all(am$parsed_ok), label = "YAML files that fail to parse")
  for (col in c("amendment_id", "wdpaid", "amendment_kind", "amendment_type")) {
    expect_false(any(is.na(am[[col]])), label = paste("missing", col))
  }
})

test_that("amendment ids are unique and match their file names", {
  skip_if_not(has_am)
  expect_equal(
    dplyr::n_distinct(am$amendment_id),
    nrow(am),
    label = "duplicate amendment_id"
  )
  expect_equal(am$amendment_id, tools::file_path_sans_ext(am$file))
})

test_that("file names follow the MDG-{wdpaid}-{year|NODATE}-{type}-{seq} convention", {
  skip_if_not(has_am)
  m <- stringr::str_match(
    am$file,
    "^MDG-(\\d+)-(\\d{4}|NODATE)-([a-z_]+)-(\\d{3})\\.yml$"
  )
  expect_false(any(is.na(m[, 1])), label = "file names off-convention")
  expect_equal(m[, 2], as.character(am$wdpaid), label = "wdpaid token")
  # Date token, mirroring generate_amendment_id() in 07_curation.qmd: the
  # valid_from year for temporary protections, otherwise the valid_to year,
  # else NODATE. Locking the scheme protects the published amendment ids.
  expected_year <- dplyr::if_else(
    am$amendment_type == "temporary_protection" & !is.na(am$valid_from),
    format(am$valid_from, "%Y"),
    dplyr::if_else(is.na(am$valid_to), "NODATE", format(am$valid_to, "%Y"))
  )
  expect_equal(m[, 3], expected_year, label = "year token")
  expect_equal(m[, 4], am$amendment_type, label = "type token")
})

test_that("temporal bounds are coherent", {
  skip_if_not(has_am)
  both <- am |>
    dplyr::filter(!is.na(valid_from), !is.na(valid_to))
  expect_true(all(both$valid_from <= both$valid_to))
})

test_that("attribute amendments carry a non-empty attribute block", {
  skip_if_not(has_am)
  att <- am |>
    dplyr::filter(amendment_kind == "attribute")
  expect_gt(nrow(att), 0L)
  expect_true(
    all(att$has_attributes),
    label = "attribute amendments without an attributes block"
  )
  expect_true(all(att$n_attributes > 0))
})

test_that("open temporary protections match the documented pending list", {
  skip_if_not(has_am)
  # An open-ended temporary protection (no valid_to) on a site that the
  # baseline records as Designated at or after the start of the protection
  # almost always betrays a permanent decree that is missing or mislinked to
  # another site. The whitelist must stay in sync with
  # pending_permanent_decree in 09_consolidation_rules.qmd.
  pending_permanent_decree <- numeric(0)
  open <- am |>
    dplyr::filter(amendment_type == "temporary_protection", is.na(valid_to)) |>
    dplyr::group_by(wdpaid) |>
    dplyr::summarise(temp_from = max(valid_from), .groups = "drop")
  bl <- load_baseline_mdg() |>
    dplyr::transmute(
      wdpaid = as.numeric(WDPAID),
      baseline_status = STATUS,
      baseline_status_yr = suppressWarnings(as.numeric(STATUS_YR))
    )
  bad <- open |>
    dplyr::inner_join(bl, by = "wdpaid") |>
    dplyr::filter(
      baseline_status == "Designated",
      !is.na(baseline_status_yr),
      baseline_status_yr >= lubridate::year(temp_from),
      !wdpaid %in% pending_permanent_decree
    )
  expect_equal(
    nrow(bad),
    0L,
    label = "open temporary protections on Designated baselines"
  )
})
