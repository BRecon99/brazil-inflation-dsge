# Standalone local validation of the repository-organization PR.
# Run ONLY from a disposable checkout/worktree of the organization branch.
# The caller must supply the original local IGPC CSV. No Git writes or pushes.
local({
  check <- function(ok, msg) {
    if (!isTRUE(ok)) stop("FAIL: ", msg, call. = FALSE)
    cat("PASS: ", msg, "\n", sep = "")
  }
  read <- function(p) read.csv(p, stringsAsFactors = FALSE, check.names = FALSE,
                              na.strings = c("", "NA"), fileEncoding = "UTF-8")
  reg <- "docs/parameter_registry.csv"
  shock <- "output/estimates/script99/shock_scale_crosswalk.csv"
  igpc <- "data/processed/brazil_igpc_quarterly.csv"
  raw <- "data/raw/IGPC_ipeadata.csv"
  model <- "dynare/baseline/brazil_1964_1980_final_v1.mod"
  required <- c(reg, shock, igpc, raw, model, "R/run_all.R")
  check(all(file.exists(required)), paste("Required files; missing:",
        paste(required[!file.exists(required)], collapse = ", ")))
  check(identical(Sys.getenv("PAPER1_DISPOSABLE_TEST"), "YES"),
        "Explicit disposable-test environment flag")
  check(requireNamespace("readxl", quietly = TRUE), "readxl installed")
  a <- read(reg); b <- read(shock); p <- read(igpc)
  check(nrow(a) == 49L && sum(is.finite(a$research_value)) == 42L &&
        !anyDuplicated(a$dynare_name), "Original 49/42 registry checkpoint")
  check(nrow(b) == 9L && !anyDuplicated(b$shock), "Original nine shock candidates")
  check(max(p$year) == 1979L, "Original IGPC vintage ends in 1979")
  protected <- c(raw, model)
  hashes <- tools::md5sum(protected)
  # Existing pipeline contains rm(list=ls()); isolate its namespace.
  sys.source("R/run_all.R", envir = new.env(parent = globalenv()))
  compare <- function(before, after, key, fields, tolerance = 1e-9) {
    check(!anyDuplicated(before[[key]]) && !anyDuplicated(after[[key]]) &&
          setequal(before[[key]], after[[key]]), paste(key, "keys preserved"))
    after <- after[match(before[[key]], after[[key]]), , drop = FALSE]
    for (field in fields) {
      x <- before[[field]]; y <- after[[field]]
      check(identical(is.na(x), is.na(y)), paste(field, "missingness preserved"))
      keep <- !is.na(x)
      check(all(is.finite(x[keep])) && all(is.finite(y[keep])) &&
            all(abs(x[keep] - y[keep]) <= tolerance * pmax(1, abs(x[keep]))),
            paste(field, "values reproduced"))
    }
  }
  compare(a, read(reg), "dynare_name",
          c("baseline_value", "research_value", "shock_sd", "standard_error"))
  compare(b, read(shock), "shock", c("candidate_sd", "old_model_sd"))
  compare(p, read(igpc), "quarter", c("igpc_end", "gross_quarterly", "inflation_quarterly", "n_months"))
  check(identical(hashes, tools::md5sum(protected)), "IGPC raw file and frozen model unchanged")
  check(!dir.exists("outputs"), "No legacy outputs directory regenerated")
  cat("\nREPOSITORY ORGANIZATION VALIDATION PASSED\n")
  print(sessionInfo())
})
