#!/usr/bin/env Rscript
# Run the full render-time test suite against the artifacts on disk, without
# rendering anything. Usable locally and on the compute box:
#
#   Rscript tests/run_tests.R
#
# Exits non-zero when any expectation fails or errors.

script_dir <- (function() {
  cmd <- commandArgs(FALSE)
  file_arg <- grep("^--file=", cmd, value = TRUE)
  if (length(file_arg) > 0) {
    dirname(normalizePath(sub("^--file=", "", file_arg[[1]])))
  } else {
    getwd()
  }
})()

# The script sits in tests/, one level below the repository root; when sourced
# interactively from the repository root, the root is the working directory.
repo_root <- if (file.exists(file.path(script_dir, "_quarto.yml"))) {
  script_dir
} else {
  dirname(script_dir)
}
if (!file.exists(file.path(repo_root, "_quarto.yml"))) {
  stop(
    "Could not locate the repository root from ",
    script_dir,
    ". Run this script as: Rscript tests/run_tests.R"
  )
}
setwd(repo_root)

cat("Running the consolidation test suite from", getwd(), "\n")
res <- testthat::test_dir(
  "tests/testthat",
  reporter = "summary",
  stop_on_failure = TRUE
)
df <- as.data.frame(res)
cat(sprintf(
  "[test suite] %d expectations: %d failed, %d errored, %d skipped\n",
  nrow(df),
  sum(df$failed),
  sum(df$error),
  sum(df$skipped)
))
