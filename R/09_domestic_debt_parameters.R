# =============================================================================
# 09_domestic_debt_parameters.R
# =============================================================================
#
# PURPOSE
# -------
# Calibrate the domestic/internal public-debt parameters used by the Brazilian
# DSGE model from the historical database constructed by Script 009.
#
# LIVE MODEL PARAMETERS PRODUCED HERE
# -----------------------------------
#   bbar      = steady-state domestic public debt / GDP
#   rdom_ss   = steady-state quarterly real return on domestic public debt
#
# This script does NOT:
#   - rebuild the historical source database;
#   - update docs/parameter_registry.csv;
#   - modify the Dynare .mod file;
#   - calibrate seigniorage;
#   - add an ORTN/LTN composition parameter to the baseline model.
#
# Script 99 remains the sole writer of docs/parameter_registry.csv.
#
# BASELINE DECISIONS
# ------------------
# 1) bbar:
#    Primary concept = MAFHOLA/IBGE consolidated domestic public debt / GDP.
#
#    Baseline sample = 1968-1972.
#
#    Rationale:
#      - matches the pre-oil steady-state calibration window used elsewhere;
#      - is broader than federal securities alone;
#      - excludes the conceptual error of treating only Treasury marketable
#        securities as the entire domestic public-debt stock.
#
#    Baseline estimator:
#      arithmetic mean of annual domestic-debt/GDP ratios.
#
# 2) rdom_ss:
#    Historical return observations come from Script 009's audited return bridge:
#
#      1968-1969:
#        Syvrud (1972), real ORTN investor return.
#
#      1970-1972:
#        World Bank Annex 7 ORTN/LTN yields combined with Tesouro instrument
#        weights, converted to ex-post real returns with the Fisher formula.
#
#    Baseline annual estimator:
#      geometric mean of annual gross real returns over 1968-1972.
#
#    Quarterly model conversion:
#      rdom_ss = (1 + rdom_annual_geomean)^(1/4) - 1
#
# IMPORTANT ACCOUNTING RULE
# -------------------------
# We do NOT infer rdom_ss from:
#
#   MAFHOLA domestic interest payments / MAFHOLA domestic debt stock
#
# because the early-period stock and interest-payment series come from
# different source constructions.
#
# ROBUSTNESS
# ----------
# bbar:
#   - mean 1970-1972
#   - median 1968-1972
#   - 1972 endpoint / historical initial-condition candidate
#   - narrower federal internal debt held by public is preserved as a source
#     concept but is NOT mechanically treated as comparable to the broad
#     MAFHOLA ratio unless a common GDP denominator is explicitly constructed.
#
# rdom_ss:
#   - 1970-1972 geometric mean using only World Bank/Tesouro portfolio returns
#   - 1968-1972 median annual real return, converted to quarterly equivalent
#   - arithmetic-mean annual real return, converted to quarterly equivalent
#
# OUTPUTS
# -------
#   output/estimates/domestic_debt_parameters.csv
#   output/estimates/domestic_debt_robustness.csv
#   output/estimates/domestic_debt_baseline_sample.csv
#   outputs/domestic_debt/domestic_debt_dynare_candidates.txt
#   docs/parameter_domestic_debt.md
#
# =============================================================================

rm(list = ls())

options(stringsAsFactors = FALSE)

# =============================================================================
# 0. PATHS
# =============================================================================

processed_dir <- file.path(
  "data",
  "processed"
)

estimate_dir <- file.path(
  "output",
  "estimates"
)

dynare_output_dir <- file.path(
  "outputs",
  "domestic_debt"
)

docs_dir <- "docs"

for (d in c(
  estimate_dir,
  dynare_output_dir,
  docs_dir
)) {
  if (!dir.exists(d)) {
    dir.create(
      d,
      recursive = TRUE
    )
  }
}

master_file <- file.path(
  processed_dir,
  "brazil_domestic_debt_master_1960_1980.csv"
)

return_bridge_file <- file.path(
  processed_dir,
  "domestic_debt_return_bridge_1965_1974.csv"
)

composition_file <- file.path(
  processed_dir,
  "domestic_debt_instrument_composition_1970_1980.csv"
)

required_files <- c(
  master_file,
  return_bridge_file,
  composition_file
)

missing_files <- required_files[
  !file.exists(
    required_files
  )
]

if (length(missing_files) > 0) {
  stop(
    "Missing Script 009 output file(s):\n - ",
    paste(
      missing_files,
      collapse = "\n - "
    ),
    "\nRun R/009_build_domestic_debt_database.R first."
  )
}

# =============================================================================
# 1. HELPERS
# =============================================================================

read_project_csv <- function(path) {
  read.csv(
    path,
    stringsAsFactors = FALSE,
    check.names = FALSE,
    na.strings = c("", "NA")
  )
}

finite_numeric_vector <- function(
    x,
    label
) {
  
  value <- suppressWarnings(
    as.numeric(x)
  )
  
  if (
    length(value) == 0 ||
    any(!is.finite(value))
  ) {
    stop(
      label,
      " contains missing or non-finite values."
    )
  }
  
  value
}

annual_geometric_mean_return <- function(r) {
  
  r <- finite_numeric_vector(
    r,
    "Annual real-return vector"
  )
  
  if (any(1 + r <= 0)) {
    stop(
      "Cannot compute geometric mean: at least one gross real return is non-positive."
    )
  }
  
  exp(
    mean(
      log(
        1 + r
      )
    )
  ) - 1
}

annual_to_quarterly_effective <- function(r_annual) {
  
  r_annual <- suppressWarnings(
    as.numeric(r_annual)
  )
  
  if (
    length(r_annual) != 1 ||
    !is.finite(r_annual) ||
    1 + r_annual <= 0
  ) {
    stop(
      "Annual rate cannot be converted to a quarterly effective rate."
    )
  }
  
  (
    1 +
      r_annual
  )^(1 / 4) - 1
}

assert_close <- function(
    observed,
    expected,
    tolerance,
    label
) {
  
  if (
    length(observed) != 1 ||
    !is.finite(observed) ||
    abs(observed - expected) > tolerance
  ) {
    stop(
      label,
      " validation failed. Observed=",
      format(observed, digits = 16),
      "; expected=",
      format(expected, digits = 16),
      "."
    )
  }
}

# =============================================================================
# 2. READ SCRIPT 009 OUTPUTS
# =============================================================================

master <- read_project_csv(
  master_file
)

return_bridge <- read_project_csv(
  return_bridge_file
)

composition <- read_project_csv(
  composition_file
)

required_master_columns <- c(
  "year",
  "mfhola_domestic_debt_gdp_pct"
)

missing_master_columns <- setdiff(
  required_master_columns,
  names(master)
)

if (length(missing_master_columns) > 0) {
  stop(
    "Domestic-debt master is missing required column(s): ",
    paste(
      missing_master_columns,
      collapse = ", "
    )
  )
}

required_return_columns <- c(
  "year",
  "selected_real_return_annual",
  "selected_real_return_pct",
  "source_selection",
  "coverage"
)

missing_return_columns <- setdiff(
  required_return_columns,
  names(return_bridge)
)

if (length(missing_return_columns) > 0) {
  stop(
    "Domestic return bridge is missing required column(s): ",
    paste(
      missing_return_columns,
      collapse = ", "
    )
  )
}

master$year <- as.integer(
  master$year
)

return_bridge$year <- as.integer(
  return_bridge$year
)

# =============================================================================
# 3. bbar BASELINE
# =============================================================================

bbar_sample <- master[
  master$year >= 1968 &
    master$year <= 1972,
  c(
    "year",
    "mfhola_domestic_debt_gdp_pct"
  ),
  drop = FALSE
]

if (
  nrow(bbar_sample) != 5 ||
  !identical(
    bbar_sample$year,
    1968:1972
  )
) {
  stop(
    "bbar baseline sample must contain exactly 1968-1972."
  )
}

bbar_sample$mfhola_domestic_debt_gdp_pct <-
  finite_numeric_vector(
    bbar_sample$mfhola_domestic_debt_gdp_pct,
    "MAFHOLA domestic debt/GDP baseline sample"
  )

bbar_sample$domestic_debt_gdp_ratio <-
  bbar_sample$mfhola_domestic_debt_gdp_pct / 100

bbar <- mean(
  bbar_sample$domestic_debt_gdp_ratio
)

# Accepted value implied by Script 009.
assert_close(
  bbar,
  0.0456441062,
  1e-10,
  "bbar"
)

# =============================================================================
# 4. bbar ROBUSTNESS
# =============================================================================

bbar_1970_1972_sample <- master[
  master$year >= 1970 &
    master$year <= 1972,
  ,
  drop = FALSE
]

bbar_1970_1972 <- mean(
  finite_numeric_vector(
    bbar_1970_1972_sample$mfhola_domestic_debt_gdp_pct,
    "1970-1972 MAFHOLA domestic debt/GDP"
  ) / 100
)

bbar_median_1968_1972 <- median(
  bbar_sample$domestic_debt_gdp_ratio
)

bbar_1972_endpoint <- bbar_sample$domestic_debt_gdp_ratio[
  bbar_sample$year == 1972
]

# =============================================================================
# 5. rdom_ss BASELINE HISTORICAL RETURNS
# =============================================================================

rdom_sample <- return_bridge[
  return_bridge$year >= 1968 &
    return_bridge$year <= 1972,
  ,
  drop = FALSE
]

if (
  nrow(rdom_sample) != 5 ||
  !identical(
    rdom_sample$year,
    1968:1972
  )
) {
  stop(
    "rdom_ss baseline sample must contain exactly 1968-1972."
  )
}

rdom_sample$selected_real_return_annual <-
  finite_numeric_vector(
    rdom_sample$selected_real_return_annual,
    "1968-1972 domestic real-return sample"
  )

# Hard historical-source checks.
expected_return_pct <- c(
  5.30000000,
  1.70000000,
  3.93964795,
  6.00270067,
  3.80683677
)

if (
  max(
    abs(
      100 *
      rdom_sample$selected_real_return_annual -
      expected_return_pct
    )
  ) > 1e-7
) {
  stop(
    "1968-1972 domestic return bridge differs from the validated Script 009 sequence."
  )
}

rdom_annual_geomean <- annual_geometric_mean_return(
  rdom_sample$selected_real_return_annual
)

rdom_ss <- annual_to_quarterly_effective(
  rdom_annual_geomean
)

assert_close(
  rdom_annual_geomean,
  0.0413930875,
  1e-10,
  "1968-1972 annual geometric mean domestic real return"
)

assert_close(
  rdom_ss,
  0.0101914133,
  1e-10,
  "rdom_ss"
)

# =============================================================================
# 6. rdom_ss ROBUSTNESS
# =============================================================================

# A. 1970-1972:
#    common World Bank/Tesouro methodology only.

rdom_1970_1972 <- return_bridge[
  return_bridge$year >= 1970 &
    return_bridge$year <= 1972,
  ,
  drop = FALSE
]

rdom_annual_geo_1970_1972 <- annual_geometric_mean_return(
  rdom_1970_1972$selected_real_return_annual
)

rdom_q_1970_1972 <- annual_to_quarterly_effective(
  rdom_annual_geo_1970_1972
)

# B. Median annual real return, 1968-1972.

rdom_annual_median_1968_1972 <- median(
  rdom_sample$selected_real_return_annual
)

rdom_q_median_1968_1972 <- annual_to_quarterly_effective(
  rdom_annual_median_1968_1972
)

# C. Arithmetic mean annual real return, 1968-1972.

rdom_annual_mean_1968_1972 <- mean(
  rdom_sample$selected_real_return_annual
)

rdom_q_mean_1968_1972 <- annual_to_quarterly_effective(
  rdom_annual_mean_1968_1972
)

# =============================================================================
# 7. BASELINE SAMPLE OUTPUT
# =============================================================================

baseline_sample <- merge(
  bbar_sample,
  rdom_sample[
    ,
    c(
      "year",
      "selected_real_return_annual",
      "selected_real_return_pct",
      "source_selection",
      "coverage"
    )
  ],
  by = "year",
  all = TRUE,
  sort = TRUE
)

baseline_sample$baseline_role <- rep(
  "1968-1972 pre-oil steady-state calibration window",
  nrow(baseline_sample)
)

write.csv(
  baseline_sample,
  file.path(
    estimate_dir,
    "domestic_debt_baseline_sample.csv"
  ),
  row.names = FALSE,
  na = ""
)

# =============================================================================
# 8. PARAMETER OUTPUT
# =============================================================================
#
# Compact machine-readable output for Script 99.
#
# No direct registry writing occurs here.

parameter_output <- data.frame(
  dynare_name = c(
    "bbar",
    "rdom_ss"
  ),
  symbol = c(
    "b_bar",
    "r_dom_ss"
  ),
  estimate = c(
    bbar,
    rdom_ss
  ),
  annual_counterpart = c(
    NA_real_,
    rdom_annual_geomean
  ),
  classification = c(
    "Calibrated",
    "Calibrated"
  ),
  sample = c(
    "1968-1972",
    "1968-1972"
  ),
  method = c(
    paste(
      "Arithmetic mean of annual MAFHOLA/IBGE consolidated",
      "domestic public debt/GDP ratios"
    ),
    paste(
      "Geometric mean of annual gross real domestic-government-security",
      "returns, converted to quarterly effective rate"
    )
  ),
  raw_or_primary_data = c(
    paste(
      "data/processed/mfhola_domestic_debt_1960_1980.csv;",
      "derived from BrazilBudgetAccouting.xlsx"
    ),
    paste(
      "data/processed/domestic_debt_return_bridge_1965_1974.csv;",
      "Syvrud (1968-69) + World Bank/Tesouro (1970-72)"
    )
  ),
  source_or_literature = c(
    paste(
      "Ayres, Garcia, Guillen & Kehoe / MAFHOLA;",
      "underlying early-period domestic-debt construction from IBGE historical public-finance series"
    ),
    paste(
      "Syvrud (1972), Tables 3-4;",
      "World Bank (1976), Annex 7 / Central Bank;",
      "Tesouro Nacional, Table A.4.3"
    )
  ),
  status = c(
    "CALIBRATION COMPLETE",
    "CALIBRATION COMPLETE"
  ),
  notes = c(
    paste(
      "Broad consolidated domestic-debt concept.",
      "Federal debt held by public is retained as a narrower composition/cross-check series."
    ),
    paste(
      "Real market-return calibration.",
      "Do not infer from MAFHOLA interest-payments/debt ratio.",
      "1968-69 use Syvrud real ORTN returns;",
      "1970-72 use World Bank/Tesouro portfolio returns."
    )
  ),
  stringsAsFactors = FALSE
)

write.csv(
  parameter_output,
  file.path(
    estimate_dir,
    "domestic_debt_parameters.csv"
  ),
  row.names = FALSE,
  na = ""
)

# =============================================================================
# 9. ROBUSTNESS OUTPUT
# =============================================================================

robustness <- data.frame(
  parameter = c(
    "bbar",
    "bbar",
    "bbar",
    "bbar",
    "rdom_ss",
    "rdom_ss",
    "rdom_ss",
    "rdom_ss"
  ),
  specification = c(
    "BASELINE mean MAFHOLA domestic debt/GDP 1968-1972",
    "Mean MAFHOLA domestic debt/GDP 1970-1972",
    "Median MAFHOLA domestic debt/GDP 1968-1972",
    "MAFHOLA domestic debt/GDP 1972 endpoint",
    "BASELINE 1968-1972 annual geometric mean -> quarterly effective",
    "1970-1972 common World Bank/Tesouro methodology -> quarterly effective",
    "1968-1972 median annual real return -> quarterly effective",
    "1968-1972 arithmetic mean annual real return -> quarterly effective"
  ),
  value = c(
    bbar,
    bbar_1970_1972,
    bbar_median_1968_1972,
    bbar_1972_endpoint,
    rdom_ss,
    rdom_q_1970_1972,
    rdom_q_median_1968_1972,
    rdom_q_mean_1968_1972
  ),
  annual_reference_value = c(
    NA_real_,
    NA_real_,
    NA_real_,
    NA_real_,
    rdom_annual_geomean,
    rdom_annual_geo_1970_1972,
    rdom_annual_median_1968_1972,
    rdom_annual_mean_1968_1972
  ),
  role = c(
    "baseline",
    "sample robustness",
    "estimator robustness",
    "historical initial condition",
    "baseline",
    "common-source-method robustness",
    "estimator robustness",
    "estimator robustness"
  ),
  stringsAsFactors = FALSE
)

write.csv(
  robustness,
  file.path(
    estimate_dir,
    "domestic_debt_robustness.csv"
  ),
  row.names = FALSE,
  na = ""
)

# =============================================================================
# 10. DYNARE CANDIDATE FILE
# =============================================================================
#
# Candidate values only.
# The Dynare model itself is NOT modified here.

dynare_lines <- c(
  "// ================================================================",
  "// Domestic debt - Script 09 calibrated candidates",
  "// ================================================================",
  "",
  sprintf(
    "bbar = %.12f; // MAFHOLA/IBGE consolidated domestic debt/GDP, mean 1968-1972",
    bbar
  ),
  sprintf(
    "rdom_ss = %.12f; // quarterly real domestic-debt return, 1968-1972",
    rdom_ss
  ),
  "",
  "// IMPORTANT:",
  "// - candidates only; .mod file not modified by Script 09",
  "// - Script 99 remains the sole registry writer",
  "// - seigniorage is reserved for 010/10",
  "// - full model/budget-constraint review occurs after parameter estimation"
)

writeLines(
  dynare_lines,
  file.path(
    dynare_output_dir,
    "domestic_debt_dynare_candidates.txt"
  )
)

# =============================================================================
# 11. DOCUMENTATION
# =============================================================================

documentation <- c(
  "# Domestic-debt parameter calibration",
  "",
  "## Architecture",
  "",
  "Script 009 builds the historical domestic-debt database. Script 09 selects the model-facing steady-state parameters.",
  "",
  "Script 09 does not modify the parameter registry or Dynare model.",
  "",
  "## bbar",
  "",
  paste0(
    "Baseline bbar = ",
    sprintf("%.12f", bbar),
    "."
  ),
  "",
  paste0(
    "It is the arithmetic mean of the MAFHOLA/IBGE consolidated domestic-debt/GDP ratio over 1968-1972."
  ),
  "",
  "The broad MAFHOLA concept is preferred to federal marketable debt alone because the model government block is broader than the federal Treasury securities market.",
  "",
  "## rdom_ss",
  "",
  paste0(
    "Baseline annual geometric mean real return = ",
    sprintf("%.12f", rdom_annual_geomean),
    "."
  ),
  "",
  paste0(
    "Quarterly effective rdom_ss = ",
    sprintf("%.12f", rdom_ss),
    "."
  ),
  "",
  "The baseline real-return bridge uses:",
  "",
  "- 1968-1969: Syvrud (1972) real ORTN investor returns;",
  "- 1970-1972: World Bank Annex 7 ORTN/LTN yields plus Tesouro instrument weights.",
  "",
  "The annual gross returns are geometrically averaged, then converted to a quarterly effective rate.",
  "",
  "## Why not interest payments divided by debt?",
  "",
  "The early MAFHOLA domestic-interest-payment and domestic-debt-stock series are reconstructed from different underlying sources. Script 09 therefore does not infer a domestic interest rate by dividing one by the other.",
  "",
  "## Robustness",
  "",
  paste0(
    "- bbar 1970-1972 mean: ",
    sprintf("%.12f", bbar_1970_1972)
  ),
  paste0(
    "- bbar 1968-1972 median: ",
    sprintf("%.12f", bbar_median_1968_1972)
  ),
  paste0(
    "- bbar 1972 endpoint: ",
    sprintf("%.12f", bbar_1972_endpoint)
  ),
  paste0(
    "- rdom_ss 1970-1972 common-source-method robustness: ",
    sprintf("%.12f", rdom_q_1970_1972)
  ),
  paste0(
    "- rdom_ss median-return robustness: ",
    sprintf("%.12f", rdom_q_median_1968_1972)
  ),
  paste0(
    "- rdom_ss arithmetic-mean-return robustness: ",
    sprintf("%.12f", rdom_q_mean_1968_1972)
  ),
  "",
  "## Deferred model questions",
  "",
  "The ORTN/LTN composition is retained as historical evidence but is not added as a separate baseline state or parameter yet.",
  "",
  "Seigniorage and the full government/household budget-constraint design are reserved for 010/10.",
  "",
  "After all parameter estimations are completed, the full model must be reviewed equation by equation using the institutional evidence learned during the calibration process.",
  ""
)

writeLines(
  documentation,
  file.path(
    docs_dir,
    "parameter_domestic_debt.md"
  )
)

# =============================================================================
# 12. CONSOLE REPORT
# =============================================================================

cat(
  "\n============================================================\n"
)

cat(
  "SCRIPT 09: DOMESTIC-DEBT PARAMETER CALIBRATION COMPLETE\n"
)

cat(
  "============================================================\n\n"
)

cat(
  "------------------------------------------------------------\n"
)

cat(
  "BASELINE PARAMETERS\n"
)

cat(
  "------------------------------------------------------------\n"
)

print(
  parameter_output[
    ,
    c(
      "dynare_name",
      "estimate",
      "annual_counterpart",
      "classification",
      "sample"
    )
  ],
  row.names = FALSE,
  digits = 12
)

cat(
  "\n------------------------------------------------------------\n"
)

cat(
  "bbar BASELINE SAMPLE\n"
)

cat(
  "------------------------------------------------------------\n"
)

print(
  bbar_sample,
  row.names = FALSE,
  digits = 12
)

cat(
  "\n------------------------------------------------------------\n"
)

cat(
  "rdom_ss BASELINE RETURN SAMPLE\n"
)

cat(
  "------------------------------------------------------------\n"
)

print(
  rdom_sample[
    ,
    c(
      "year",
      "selected_real_return_pct",
      "source_selection",
      "coverage"
    )
  ],
  row.names = FALSE,
  digits = 10
)

cat(
  sprintf(
    "\nAnnual geometric mean real return = %.12f\n",
    rdom_annual_geomean
  )
)

cat(
  sprintf(
    "Quarterly rdom_ss = %.12f\n",
    rdom_ss
  )
)

cat(
  "\n------------------------------------------------------------\n"
)

cat(
  "ROBUSTNESS\n"
)

cat(
  "------------------------------------------------------------\n"
)

print(
  robustness,
  row.names = FALSE,
  digits = 12
)

cat(
  "\nDynare candidate values:\n\n"
)

cat(
  sprintf(
    "bbar = %.12f;\n",
    bbar
  )
)

cat(
  sprintf(
    "rdom_ss = %.12f;\n",
    rdom_ss
  )
)

cat(
  "\nFiles created:\n"
)

cat(
  " - output/estimates/domestic_debt_parameters.csv\n"
)

cat(
  " - output/estimates/domestic_debt_robustness.csv\n"
)

cat(
  " - output/estimates/domestic_debt_baseline_sample.csv\n"
)

cat(
  " - outputs/domestic_debt/domestic_debt_dynare_candidates.txt\n"
)

cat(
  " - docs/parameter_domestic_debt.md\n"
)

cat(
  "\nRegistry NOT modified. Script 99 remains the sole registry writer.\n"
)

cat(
  "Dynare .mod file NOT modified.\n"
)

cat(
  "Seigniorage NOT calibrated here; reserved for 010/10.\n"
)

cat(
  paste(
    "Full model / budget-constraint review remains deferred until",
    "all parameter estimations are complete."
  )
)

cat(
  "\n\n============================================================\n"
)
