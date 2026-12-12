# Shared helpers for the render-time test suite of the consolidation pipeline.
#
# The suite runs:
# - at render time, from one test chunk at the end of each producing chapter
#   (03_legal_docs.qmd, 07_curation.qmd, 09_consolidation_rules.qmd);
# - standalone, via tests/run_tests.R (also usable on the compute box).
#
# Tests read the artifacts from disk with paths relative to the repository
# root, so the same assertions apply in both contexts. A missing artifact
# causes a skip, not a failure: the suite stays runnable on a fresh checkout,
# and a render always writes its own artifact before reaching its test chunk.

`%||%` <- function(x, y) if (is.null(x)) y else x

# Repository root, resolved robustly: testthat runs the test files with the
# test directory as working directory, while chapter chunks and
# tests/run_tests.R run from the repository root.
REPO_ROOT <- (function() {
  candidates <- c(
    file.path(getwd(), "..", ".."),
    getwd(),
    file.path(getwd(), "..")
  )
  hit <- candidates[file.exists(file.path(candidates, "_quarto.yml"))]
  if (length(hit) == 0) {
    stop(
      "Repository root not found (no _quarto.yml above the current directory)."
    )
  }
  normalizePath(hit[[1]], winslash = "/")
})()

repo_path <- function(...) file.path(REPO_ROOT, ...)

# ---- artifact loaders -------------------------------------------------------

load_legal_texts <- function(
  path = repo_path("data", "id", "legal_texts.rds")
) {
  if (!file.exists(path)) {
    testthat::skip(paste0(
      "Artifact not built yet (run 03_legal_docs.qmd): ",
      path
    ))
  }
  readr::read_rds(path)
}

load_dynamic_wdpa <- function(path = repo_path("data", "dynamic_wdpa.rds")) {
  if (!file.exists(path)) {
    testthat::skip(paste0(
      "Artifact not built yet (run 09_consolidation_rules.qmd): ",
      path
    ))
  }
  readRDS(path)
}

# Lightweight parse of the YAML amendment registry. Mirrors the registry
# reader of 09_consolidation_rules.qmd with only the fields the tests need.
load_amendments <- function(dir = repo_path("data", "amendments")) {
  files <- list.files(dir, pattern = "\\.yml$", full.names = TRUE)
  if (length(files) == 0) {
    testthat::skip(paste0("No YAML amendments found in ", dir))
  }
  purrr::map_dfr(files, function(f) {
    a <- tryCatch(yaml::read_yaml(f), error = function(e) NULL)
    tibble::tibble(
      file = basename(f),
      parsed_ok = !is.null(a),
      amendment_id = a$amendment_id %||% NA_character_,
      wdpaid = suppressWarnings(as.numeric(a$wdpaid %||% NA)),
      amendment_kind = a$amendment_kind %||% NA_character_,
      amendment_type = a$amendment_type %||% NA_character_,
      valid_from = if (!is.null(a$valid_from)) {
        as.Date(a$valid_from)
      } else {
        as.Date(NA)
      },
      valid_to = if (!is.null(a$valid_to)) as.Date(a$valid_to) else as.Date(NA),
      legal_number = a$legal_instrument$number %||% NA_character_,
      has_attributes = !is.null(a$attributes),
      n_attributes = if (!is.null(a$attributes)) length(a$attributes) else 0L
    )
  })
}

# WDPA baseline (November 2025 Madagascar extract), read exactly as the
# chapters do (wdpar::wdpa_read) and cached for the lifetime of the process.
.baseline_cache <- new.env(parent = emptyenv())

load_baseline_mdg <- function(
  path = repo_path("data", "WDPA_WDOECM_Nov2025_Public_MDG.zip")
) {
  if (!file.exists(path)) {
    testthat::skip(paste0("WDPA baseline zip not available: ", path))
  }
  if (is.null(.baseline_cache$mdg)) {
    .baseline_cache$mdg <- wdpar::wdpa_read(path) |>
      sf::st_drop_geometry() |>
      tibble::as_tibble() |>
      dplyr::mutate(WDPAID = as.character(WDPAID))
  }
  .baseline_cache$mdg
}

# ---- render-time runner -----------------------------------------------------

# Run one stage of the suite from a knitr chunk. Any failed expectation or
# error raises in the chunk, and _quarto.yml sets execute: error: false, so
# the render aborts at the earliest failing stage.
run_stage_tests <- function(filter) {
  if (!dir.exists(repo_path("tests", "testthat"))) {
    stop(
      "Test suite not found under 'tests/testthat'. ",
      "Chapter chunks and tests/run_tests.R must run from the repository root."
    )
  }
  res <- testthat::test_dir(
    repo_path("tests", "testthat"),
    filter = filter,
    reporter = "summary",
    stop_on_failure = TRUE
  )
  df <- as.data.frame(res)
  cat(sprintf(
    "[render-time tests, stage '%s'] %d expectations: %d failed, %d errored, %d skipped\n",
    filter,
    nrow(df),
    sum(df$failed),
    sum(df$error),
    sum(df$skipped)
  ))
  invisible(res)
}
