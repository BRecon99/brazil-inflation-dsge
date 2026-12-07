# =============================================================================
# 10_money_and_seigniorage_parameters.R
# =============================================================================
#
# PURPOSE
# -------
# Calibrate:
#
#   1) the model-facing steady-state monetary-base/output ratio, mbar;
#   2) the pre-oil Brazilian balanced-growth gross rate, GammaY_ss;
#
# and derive the steady-state monetary-financing / seigniorage implication of
# the explicit-money architecture.
#
# BASELINE ARCHITECTURE DECISION
# ------------------------------
# The project adopts explicit money in the household and consolidated-government
# budget constraints.
#
# Government monetary financing comes from:
#
#   M_t - M_{t-1}
#
# It is NOT supplemented by a second independent MAFHOLA-seigniorage transfer.
#
# Therefore:
#
#   - mbar is calibrated from the monetary base / output ratio;
#   - GammaY_ss is estimated from the pre-oil Brazilian real-GDP trend;
#   - steady-state seigniorage is DERIVED from mbar, Pi_ss and GammaY_ss;
#   - MAFHOLA seigniorage is an accounting/historical validation target;
#   - Cysne inflation tax is an independent historical decomposition/check.
#
# IMPORTANT
# ---------
# This script does NOT yet calibrate chi_m or nu in the MIU block.
#
# The baseline MIU architecture is Galí-style separable CRRA utility in real
# money balances:
#
#   chi_m * [ (M_t/P_t)^(1-nu) - 1 ] / (1-nu)
#
# mbar is unaffected by the choice of nu. chi_m is solved later from the
# steady-state money-demand FOC once sigma, nu, the nominal opportunity cost
# and the final consumption normalization are fixed.
#
# =============================================================================
# BASELINE mbar
# =============================================================================
#
# Definition in the quarterly DSGE:
#
#   mbar = M / (P * Y_quarter)
#
# Script 010 / MAFHOLA report:
#
#   M / (P * Y_annual)
#
# Since Y_annual = 4 * Y_quarter in steady state with equal quarterly flows:
#
#   mbar_quarterly = 4 * mean[M/(P*Y_annual)]
#
# Baseline mbar window:
#
#   1968-1972
#
# =============================================================================
# BASELINE BALANCED-GROWTH RATE
# =============================================================================
#
# The Brazilian real-GDP LEVEL already exists in Script 010 output:
#
#   data/processed/mfhola_monetary_financing_1960_1980.csv
#
# No new database and no change to Script 010 are required.
#
# Baseline trend estimator:
#
#   log(Y_t) = a + gamma*t + cycle_t
#
# estimated over the full pre-oil window:
#
#   1960-1972
#
# The baseline gross trend-growth rates are:
#
#   GammaY_ss_annual    = exp(gamma)
#   GammaY_ss_quarterly = exp(gamma/4)
#
# The model-facing parameter is:
#
#   GammaY_ss = GammaY_ss_quarterly
#
# Why not estimate the trend using only 1968-1972?
# Because the Brazilian "miracle" years contain an unusually strong cyclical /
# catch-up component. A five-observation trend fit would largely relabel the
# boom itself as permanent balanced growth.
#
# Robustness trend windows:
#
#   1964-1972
#   1967-1972
#   1968-1972
#
# =============================================================================
# DERIVED STEADY-STATE MONETARY FINANCING
# =============================================================================
#
# Baseline balanced-growth implication:
#
#   seig_ss_baseline
#     = (1 - 1/(Pi_ss * GammaY_ss)) * mbar
#
# Two diagnostics are retained:
#
#   seig_ss_no_growth
#     = (1 - 1/Pi_ss) * mbar
#
#   seig_ss_actual_growth
#     = (1 - 1/(Pi_ss * g_actual_1968_1972_q)) * mbar
#
# The second uses actual 1968-1972 geometric real-GDP growth and is retained as
# a historical-accounting comparison, NOT as the structural trend parameter.
#
# =============================================================================
# OUTPUTS
# =============================================================================
#
#   output/estimates/money_parameters.csv
#   output/estimates/seigniorage_derived_measures.csv
#   output/estimates/money_seigniorage_robustness.csv
#   output/estimates/money_baseline_sample.csv
#   output/estimates/domestic_output_trend_baseline.csv
#   output/estimates/domestic_output_trend_robustness.csv
#   outputs/money/money_dynare_candidates.txt
#   docs/parameter_money_seigniorage.md
#
# REGISTRY
# --------
# Script 10 does NOT write docs/parameter_registry.csv.
# Script 99 remains the sole registry writer.
#
# DYNARE
# ------
# Script 10 does NOT modify the .mod file.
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
  "money"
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

mfhola_file <- file.path(
  processed_dir,
  "mfhola_monetary_financing_1960_1980.csv"
)

model_decomp_file <- file.path(
  processed_dir,
  "monetary_financing_model_decomposition_1961_1980.csv"
)

cysne_file <- file.path(
  processed_dir,
  "annual_inflation_tax_reconstruction_1960_1980.csv"
)

period_summary_file <- file.path(
  processed_dir,
  "monetary_financing_period_summary.csv"
)

pi_file <- file.path(
  estimate_dir,
  "Pi_ss_calibration.csv"
)

required_files <- c(
  mfhola_file,
  model_decomp_file,
  cysne_file,
  period_summary_file,
  pi_file
)

missing_files <- required_files[
  !file.exists(
    required_files
  )
]

if (length(missing_files) > 0) {
  stop(
    "Missing required upstream output file(s):\n - ",
    paste(
      missing_files,
      collapse = "\n - "
    ),
    "\nRun Scripts 03 and 010 first."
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

finite_scalar <- function(
    x,
    label
) {
  
  value <- suppressWarnings(
    as.numeric(x)
  )
  
  if (
    length(value) != 1 ||
    !is.finite(value)
  ) {
    stop(
      label,
      " is not one finite numeric value."
    )
  }
  
  value
}

finite_vector <- function(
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
      " contains missing/non-finite observations."
    )
  }
  
  value
}

assert_close <- function(
    observed,
    expected,
    tolerance,
    label
) {
  
  observed <- finite_scalar(
    observed,
    label
  )
  
  if (
    abs(
      observed -
      expected
    ) > tolerance
  ) {
    stop(
      label,
      " validation failed. Observed=",
      format(
        observed,
        digits = 16
      ),
      "; expected=",
      format(
        expected,
        digits = 16
      ),
      "."
    )
  }
}

annual_geometric_mean_growth <- function(gross_growth) {
  
  gross_growth <- finite_vector(
    gross_growth,
    "Gross annual real-GDP growth"
  )
  
  if (any(gross_growth <= 0)) {
    stop(
      "Gross annual real-GDP growth must be positive."
    )
  }
  
  exp(
    mean(
      log(
        gross_growth
      )
    )
  )
}


estimate_log_linear_trend <- function(
    df,
    start_year,
    end_year,
    label
) {
  
  sample <- df[
    df$year >= start_year &
      df$year <= end_year,
    c(
      "year",
      "real_gdp"
    ),
    drop = FALSE
  ]
  
  expected_years <- start_year:end_year
  
  if (
    nrow(sample) != length(expected_years) ||
    !identical(
      as.integer(sample$year),
      expected_years
    )
  ) {
    stop(
      label,
      " must contain one observation for every year ",
      start_year,
      "-",
      end_year,
      "."
    )
  }
  
  sample$real_gdp <- finite_vector(
    sample$real_gdp,
    paste0(label, " real GDP")
  )
  
  if (any(sample$real_gdp <= 0)) {
    stop(
      label,
      " real GDP must be strictly positive."
    )
  }
  
  sample$trend_index <- seq_len(
    nrow(sample)
  ) - 1
  
  sample$log_real_gdp <- log(
    sample$real_gdp
  )
  
  fit <- lm(
    log_real_gdp ~ trend_index,
    data = sample
  )
  
  intercept <- finite_scalar(
    coef(fit)[1],
    paste0(label, " trend intercept")
  )
  
  gamma_log_annual <- finite_scalar(
    coef(fit)[2],
    paste0(label, " trend slope")
  )
  
  sample$log_trend <- predict(
    fit,
    newdata = sample
  )
  
  sample$trend_real_gdp <- exp(
    sample$log_trend
  )
  
  sample$log_cycle <- with(
    sample,
    log_real_gdp -
      log_trend
  )
  
  gross_annual <- exp(
    gamma_log_annual
  )
  
  gross_quarterly <- exp(
    gamma_log_annual / 4
  )
  
  list(
    label = label,
    start_year = start_year,
    end_year = end_year,
    n = nrow(sample),
    intercept = intercept,
    gamma_log_annual = gamma_log_annual,
    gross_annual = gross_annual,
    gross_quarterly = gross_quarterly,
    annual_pct = 100 * (gross_annual - 1),
    quarterly_pct = 100 * (gross_quarterly - 1),
    r_squared = summary(fit)$r.squared,
    sample = sample
  )
}

# =============================================================================
# 2. LOAD SCRIPT 010 OUTPUTS
# =============================================================================

mfhola <- read_project_csv(
  mfhola_file
)

model_decomp <- read_project_csv(
  model_decomp_file
)

cysne <- read_project_csv(
  cysne_file
)

period_summary <- read_project_csv(
  period_summary_file
)

pi_table <- read_project_csv(
  pi_file
)

required_mfhola_columns <- c(
  "year",
  "real_gdp",
  "m0_eop_real_output_ratio",
  "gross_real_gdp_growth",
  "mfhola_real_monetary_base_change_gdp",
  "mfhola_seigniorage_gdp",
  "mfhola_total_money_financing_gdp"
)

missing_mfhola_columns <- setdiff(
  required_mfhola_columns,
  names(mfhola)
)

if (length(missing_mfhola_columns) > 0) {
  stop(
    "Script 010 MAFHOLA output is missing required column(s): ",
    paste(
      missing_mfhola_columns,
      collapse = ", "
    )
  )
}

# =============================================================================
# 3. READ Pi_ss FROM SCRIPT 03
# =============================================================================

if ("recommended_baseline" %in% names(pi_table)) {
  
  pi_row <- pi_table[
    toupper(
      trimws(
        as.character(
          pi_table$recommended_baseline
        )
      )
    ) == "YES",
    ,
    drop = FALSE
  ]
  
} else {
  
  pi_row <- pi_table[
    trimws(
      as.character(
        pi_table$sample
      )
    ) == "1968Q1-1972Q4",
    ,
    drop = FALSE
  ]
}

if (nrow(pi_row) != 1) {
  stop(
    "Could not identify exactly one Script 03 baseline Pi_ss row."
  )
}

Pi_ss <- finite_scalar(
  pi_row$Pi_ss,
  "Pi_ss"
)

assert_close(
  Pi_ss,
  1.048995251092,
  1e-10,
  "Pi_ss"
)

# =============================================================================
# 4. BASELINE 1968-1972 MONEY-STOCK SAMPLE
# =============================================================================

baseline <- mfhola[
  mfhola$year >= 1968 &
    mfhola$year <= 1972,
  ,
  drop = FALSE
]

if (
  nrow(baseline) != 5 ||
  !identical(
    as.integer(
      baseline$year
    ),
    1968:1972
  )
) {
  stop(
    "Money baseline sample must contain exactly 1968-1972."
  )
}

baseline$m0_eop_real_output_ratio <-
  finite_vector(
    baseline$m0_eop_real_output_ratio,
    "1968-1972 M0 / annual-GDP ratio"
  )

# Annual-GDP denominator ratio.
mbar_annual_gdp_ratio <- mean(
  baseline$m0_eop_real_output_ratio
)

# Quarterly DSGE stock/flow ratio.
#
# If quarterly GDP is one quarter of annual GDP in steady state:
#
#   M/(P*Y_q) = 4 * M/(P*Y_annual)
#
mbar <- 4 *
  mbar_annual_gdp_ratio

assert_close(
  mbar_annual_gdp_ratio,
  0.062351857972157,
  1e-10,
  "Mean annual-denominator monetary-base/output ratio"
)

assert_close(
  mbar,
  0.249407431888628,
  1e-10,
  "Quarterly mbar"
)

# =============================================================================
# =============================================================================
# 5. BRAZILIAN PRE-OIL REAL-GDP TREND -> GammaY_ss
# =============================================================================
#
# Baseline:
#
#   log(Y_t) = a + gamma*t + cycle_t
#
# estimated over 1960-1972.
#
# The level normalization of real GDP is irrelevant for gamma because the trend
# is estimated in logs.
#

trend_baseline <- estimate_log_linear_trend(
  mfhola,
  1960,
  1972,
  "BASELINE 1960-1972 log-linear real-GDP trend"
)

GammaY_ss_annual <- trend_baseline$gross_annual

GammaY_ss <- trend_baseline$gross_quarterly

gammaY_log_annual <- trend_baseline$gamma_log_annual

gammaY_log_quarterly <- gammaY_log_annual / 4

if (
  GammaY_ss <= 1 ||
  GammaY_ss >= 1.05
) {
  stop(
    paste(
      "Estimated quarterly GammaY_ss is outside a broad plausible range:",
      format(GammaY_ss, digits = 12)
    )
  )
}

# Save baseline trend decomposition.
trend_baseline_output <- trend_baseline$sample

trend_baseline_output$sample_role <- rep(
  "BASELINE deterministic log-linear pre-oil GDP trend",
  nrow(trend_baseline_output)
)

write.csv(
  trend_baseline_output,
  file.path(
    estimate_dir,
    "domestic_output_trend_baseline.csv"
  ),
  row.names = FALSE,
  na = ""
)

# -----------------------------------------------------------------------------
# Trend-window robustness.
# -----------------------------------------------------------------------------

trend_windows <- list(
  list(
    start = 1960,
    end = 1972,
    label = "BASELINE 1960-1972"
  ),
  list(
    start = 1964,
    end = 1972,
    label = "Robustness 1964-1972"
  ),
  list(
    start = 1967,
    end = 1972,
    label = "Robustness 1967-1972"
  ),
  list(
    start = 1968,
    end = 1972,
    label = "Robustness 1968-1972"
  )
)

trend_robustness <- do.call(
  rbind,
  lapply(
    trend_windows,
    function(w) {
      
      tr <- estimate_log_linear_trend(
        mfhola,
        w$start,
        w$end,
        w$label
      )
      
      data.frame(
        specification = w$label,
        start_year = w$start,
        end_year = w$end,
        n = tr$n,
        gamma_log_annual = tr$gamma_log_annual,
        gross_annual_growth = tr$gross_annual,
        annual_trend_growth_pct = tr$annual_pct,
        gross_quarterly_growth = tr$gross_quarterly,
        quarterly_trend_growth_pct = tr$quarterly_pct,
        r_squared = tr$r_squared,
        stringsAsFactors = FALSE
      )
    }
  )
)

write.csv(
  trend_robustness,
  file.path(
    estimate_dir,
    "domestic_output_trend_robustness.csv"
  ),
  row.names = FALSE,
  na = ""
)

# =============================================================================
# 6. DERIVED BASELINE + GROWTH DIAGNOSTIC SEIGNIORAGE
# =============================================================================
#
# BASELINE:
#
#   seig_ss_baseline
#     = (1 - 1/(Pi_ss * GammaY_ss)) * mbar
#
# where GammaY_ss is the 1960-1972 PRE-OIL TREND growth rate.
#

seig_ss_baseline <- (
  1 -
    1 /
    (
      Pi_ss *
        GammaY_ss
    )
) *
  mbar

# -----------------------------------------------------------------------------
# No-growth robustness.
# -----------------------------------------------------------------------------

GammaY_no_growth <- 1

seig_ss_no_growth <- (
  1 -
    1 /
    (
      Pi_ss *
        GammaY_no_growth
    )
) *
  mbar

assert_close(
  seig_ss_no_growth,
  0.011649032478339,
  1e-10,
  "No-growth derived seigniorage"
)

# -----------------------------------------------------------------------------
# Historical ACTUAL-growth diagnostic, 1968-1972.
# -----------------------------------------------------------------------------

gross_growth_baseline <- finite_vector(
  baseline$gross_real_gdp_growth,
  "1968-1972 gross annual real-GDP growth"
)

g_actual_annual <- annual_geometric_mean_growth(
  gross_growth_baseline
)

g_actual_quarterly <- g_actual_annual^(1 / 4)

seig_ss_actual_growth <- (
  1 -
    1 /
    (
      Pi_ss *
        g_actual_quarterly
    )
) *
  mbar

assert_close(
  g_actual_annual,
  1.105763261782109,
  1e-10,
  "1968-1972 geometric mean gross annual real-GDP growth"
)

assert_close(
  g_actual_quarterly,
  1.025452478673658,
  1e-10,
  "Quarterly-equivalent actual historical growth"
)

assert_close(
  seig_ss_actual_growth,
  0.017550369416254,
  1e-10,
  "Actual-growth derived seigniorage"
)

# Add seigniorage implied by each trend-window robustness estimate.
trend_robustness$derived_seigniorage_gdp <-
  (
    1 -
      1 /
      (
        Pi_ss *
          trend_robustness$gross_quarterly_growth
      )
  ) *
  mbar

write.csv(
  trend_robustness,
  file.path(
    estimate_dir,
    "domestic_output_trend_robustness.csv"
  ),
  row.names = FALSE,
  na = ""
)

# 7. HISTORICAL VALIDATION MEASURES
# =============================================================================

mean_mfhola_seigniorage <- mean(
  finite_vector(
    baseline$mfhola_seigniorage_gdp,
    "1968-1972 MAFHOLA seigniorage"
  )
)

mean_mfhola_real_base_change <- mean(
  finite_vector(
    baseline$mfhola_real_monetary_base_change_gdp,
    "1968-1972 MAFHOLA real monetary-base change"
  )
)

mean_mfhola_total_money_financing <- mean(
  finite_vector(
    baseline$mfhola_total_money_financing_gdp,
    "1968-1972 MAFHOLA total monetary financing"
  )
)

assert_close(
  mean_mfhola_seigniorage,
  0.0170070561723,
  1e-10,
  "Mean MAFHOLA seigniorage"
)

assert_close(
  mean_mfhola_real_base_change,
  -0.00257946202148,
  1e-10,
  "Mean MAFHOLA real monetary-base change"
)

assert_close(
  mean_mfhola_total_money_financing,
  0.0144275941508,
  1e-10,
  "Mean MAFHOLA total monetary financing"
)

# -----------------------------------------------------------------------------
# Model-consistent pure inflation tax.
# -----------------------------------------------------------------------------

model_baseline <- model_decomp[
  model_decomp$year >= 1968 &
    model_decomp$year <= 1972,
  ,
  drop = FALSE
]

mean_model_pure_inflation_tax <- mean(
  finite_vector(
    model_baseline$model_pure_inflation_tax_gdp,
    "1968-1972 model pure inflation tax"
  )
)

assert_close(
  mean_model_pure_inflation_tax,
  0.00967313491797,
  1e-10,
  "Mean model-consistent pure inflation tax"
)

# -----------------------------------------------------------------------------
# Monthly Cysne-style reconstruction.
# -----------------------------------------------------------------------------

cysne_baseline <- cysne[
  cysne$year >= 1968 &
    cysne$year <= 1972,
  ,
  drop = FALSE
]

mean_cysne_reconstructed_ii <- mean(
  finite_vector(
    cysne_baseline$cysne_inflation_tax_m0_gdp,
    "1968-1972 reconstructed Cysne M0 inflation tax"
  )
)

mean_cysne_published_ii <- mean(
  finite_vector(
    cysne_baseline$published_ii_gdp,
    "1968-1972 published Cysne inflation tax"
  )
)

mean_cysne_reconstructed_tit <- mean(
  finite_vector(
    cysne_baseline$cysne_total_m1_transfer_gdp,
    "1968-1972 reconstructed total M1 transfer"
  )
)

mean_cysne_published_tit <- mean(
  finite_vector(
    cysne_baseline$published_tit_gdp,
    "1968-1972 published total inflationary transfer"
  )
)

assert_close(
  mean_cysne_reconstructed_ii,
  0.00949483106185,
  1e-10,
  "Mean reconstructed Cysne M0 inflation tax"
)

# =============================================================================
# 8. MONEY-STOCK ROBUSTNESS
# =============================================================================

mbar_median <- 4 *
  median(
    baseline$m0_eop_real_output_ratio
  )

mbar_1970_1972 <- 4 *
  mean(
    mfhola$m0_eop_real_output_ratio[
      mfhola$year >= 1970 &
        mfhola$year <= 1972
    ]
  )

mbar_1972_endpoint <- 4 *
  mfhola$m0_eop_real_output_ratio[
    mfhola$year == 1972
  ]

# Derived BASELINE trend-growth monetary financing under each alternative mbar.
seig_trend_median <- (
  1 -
    1 /
    (
      Pi_ss *
        GammaY_ss
    )
) *
  mbar_median

seig_trend_1970_1972 <- (
  1 -
    1 /
    (
      Pi_ss *
        GammaY_ss
    )
) *
  mbar_1970_1972

seig_trend_1972_endpoint <- (
  1 -
    1 /
    (
      Pi_ss *
        GammaY_ss
    )
) *
  mbar_1972_endpoint

# =============================================================================
# 9. BASELINE SAMPLE OUTPUT
# =============================================================================

baseline_sample <- baseline[
  ,
  c(
    "year",
    "real_gdp",
    "m0_eop_real_output_ratio",
    "gross_real_gdp_growth",
    "mfhola_real_monetary_base_change_gdp",
    "mfhola_seigniorage_gdp",
    "mfhola_total_money_financing_gdp"
  ),
  drop = FALSE
]

baseline_sample$m0_quarterly_output_ratio <-
  4 *
  baseline_sample$m0_eop_real_output_ratio

baseline_sample$baseline_role <- rep(
  "1968-1972 pre-oil steady-state calibration window",
  nrow(
    baseline_sample
  )
)

write.csv(
  baseline_sample,
  file.path(
    estimate_dir,
    "money_baseline_sample.csv"
  ),
  row.names = FALSE,
  na = ""
)

# =============================================================================
# 10. COMPACT LIVE PARAMETER OUTPUT
# =============================================================================
#
# Live model-facing calibrations produced by Script 10:
#
#   mbar
#   GammaY_ss
#
# Seigniorage remains DERIVED, not independently calibrated.
#

money_parameters <- data.frame(
  dynare_name = c(
    "mbar",
    "GammaY_ss"
  ),
  symbol = c(
    "m_bar",
    "Gamma_Y_ss"
  ),
  estimate = c(
    mbar,
    GammaY_ss
  ),
  classification = c(
    "Calibrated",
    "Estimated"
  ),
  sample = c(
    "1968-1972",
    "1960-1972 trend window"
  ),
  method = c(
    paste(
      "Arithmetic mean of annual end-of-period monetary-base / annual real-output",
      "ratios, multiplied by four to convert the stock/annual-flow ratio to the",
      "quarterly stock/quarterly-flow ratio used by the DSGE"
    ),
    paste(
      "Deterministic OLS log-linear trend log(Y_t)=a+gamma*t+cycle_t",
      "on annual Brazilian real GDP over the full pre-oil 1960-1972 window;",
      "GammaY_ss=exp(gamma/4)"
    )
  ),
  raw_or_primary_data = c(
    paste(
      "data/processed/mfhola_monetary_financing_1960_1980.csv;",
      "underlying BCB SGS 1788 + MAFHOLA price/output accounting"
    ),
    paste(
      "data/processed/mfhola_monetary_financing_1960_1980.csv;",
      "underlying MAFHOLA/IBGE real-GDP construction"
    )
  ),
  source_or_literature = c(
    paste(
      "BCB SGS 1788;",
      "Ayres, Garcia, Guillen & Kehoe / MAFHOLA"
    ),
    paste(
      "Ayres, Garcia, Guillen & Kehoe / MAFHOLA;",
      "underlying IBGE real GDP"
    )
  ),
  status = c(
    "CALIBRATION COMPLETE",
    "TREND CALIBRATION COMPLETE"
  ),
  notes = c(
    paste(
      "Primary empirical money-stock primitive for explicit-money baseline.",
      "Steady-state seigniorage is derived from mbar, Pi_ss and GammaY_ss."
    ),
    paste(
      "Quarterly gross balanced-growth parameter.",
      "1964-1972, 1967-1972 and 1968-1972 log-trend windows retained",
      "as robustness. Actual 1968-1972 geometric growth is a diagnostic,",
      "not the structural trend parameter."
    )
  ),
  stringsAsFactors = FALSE
)

write.csv(
  money_parameters,
  file.path(
    estimate_dir,
    "money_parameters.csv"
  ),
  row.names = FALSE,
  na = ""
)

# =============================================================================
# 11. DERIVED SEIGNIORAGE MEASURES
# =============================================================================

derived_measures <- data.frame(
  measure = c(
    "seig_ss_baseline_trend_growth",
    "GammaY_ss_annual",
    "GammaY_ss_quarterly",
    "gammaY_log_annual",
    "gammaY_log_quarterly",
    "seig_ss_no_growth",
    "g_actual_annual_1968_1972",
    "g_actual_quarterly_1968_1972",
    "seig_ss_actual_growth_1968_1972",
    "mean_mfhola_seigniorage",
    "mean_mfhola_real_base_change",
    "mean_mfhola_total_money_financing",
    "mean_model_pure_inflation_tax",
    "mean_cysne_reconstructed_ii",
    "mean_cysne_published_ii",
    "mean_cysne_reconstructed_tit",
    "mean_cysne_published_tit"
  ),
  value = c(
    seig_ss_baseline,
    GammaY_ss_annual,
    GammaY_ss,
    gammaY_log_annual,
    gammaY_log_quarterly,
    seig_ss_no_growth,
    g_actual_annual,
    g_actual_quarterly,
    seig_ss_actual_growth,
    mean_mfhola_seigniorage,
    mean_mfhola_real_base_change,
    mean_mfhola_total_money_financing,
    mean_model_pure_inflation_tax,
    mean_cysne_reconstructed_ii,
    mean_cysne_published_ii,
    mean_cysne_reconstructed_tit,
    mean_cysne_published_tit
  ),
  role = c(
    "BASELINE derived balanced-growth monetary financing",
    "baseline annual trend-growth diagnostic",
    "LIVE quarterly balanced-growth parameter",
    "trend-estimation diagnostic",
    "trend-estimation diagnostic",
    "zero-trend-growth robustness",
    "historical actual-growth diagnostic",
    "historical actual-growth diagnostic",
    "historical-accounting seigniorage diagnostic",
    "MAFHOLA accounting validation",
    "MAFHOLA accounting validation",
    "MAFHOLA accounting validation",
    "model-consistent inflation-tax diagnostic",
    "monthly-data inflation-tax diagnostic",
    "published-literature comparison",
    "monthly-data banking-system diagnostic",
    "published-literature comparison"
  ),
  live_dynare_parameter = c(
    FALSE,
    FALSE,
    TRUE,
    FALSE,
    FALSE,
    FALSE,
    FALSE,
    FALSE,
    FALSE,
    FALSE,
    FALSE,
    FALSE,
    FALSE,
    FALSE,
    FALSE,
    FALSE,
    FALSE
  ),
  stringsAsFactors = FALSE
)

write.csv(
  derived_measures,
  file.path(
    estimate_dir,
    "seigniorage_derived_measures.csv"
  ),
  row.names = FALSE,
  na = ""
)

# =============================================================================
# 12. ROBUSTNESS OUTPUT
# =============================================================================

robustness <- data.frame(
  object = c(
    "mbar",
    "mbar",
    "mbar",
    "mbar",
    "GammaY_ss",
    "GammaY_ss",
    "GammaY_ss",
    "GammaY_ss",
    "derived_seigniorage",
    "derived_seigniorage",
    "derived_seigniorage",
    "historical_validation",
    "historical_validation",
    "historical_validation"
  ),
  specification = c(
    "BASELINE mbar mean 1968-1972, annual-GDP ratio converted to quarterly GDP",
    "mbar median 1968-1972, converted to quarterly GDP",
    "mbar mean 1970-1972, converted to quarterly GDP",
    "mbar 1972 endpoint, converted to quarterly GDP",
    "BASELINE log-linear GDP trend 1960-1972",
    "Log-linear GDP trend 1964-1972",
    "Log-linear GDP trend 1967-1972",
    "Log-linear GDP trend 1968-1972",
    "BASELINE: Pi_ss + mbar + 1960-1972 trend GammaY_ss",
    "No-growth robustness: GammaY=1",
    "Actual-growth diagnostic: geometric mean 1968-1972",
    "MAFHOLA accounting mean 1968-1972",
    "Model-consistent pure inflation-tax mean 1968-1972",
    "Monthly reconstructed Cysne M0 inflation-tax mean 1968-1972"
  ),
  value = c(
    mbar,
    mbar_median,
    mbar_1970_1972,
    mbar_1972_endpoint,
    trend_robustness$gross_quarterly_growth[
      trend_robustness$specification == "BASELINE 1960-1972"
    ],
    trend_robustness$gross_quarterly_growth[
      trend_robustness$specification == "Robustness 1964-1972"
    ],
    trend_robustness$gross_quarterly_growth[
      trend_robustness$specification == "Robustness 1967-1972"
    ],
    trend_robustness$gross_quarterly_growth[
      trend_robustness$specification == "Robustness 1968-1972"
    ],
    seig_ss_baseline,
    seig_ss_no_growth,
    seig_ss_actual_growth,
    mean_mfhola_seigniorage,
    mean_model_pure_inflation_tax,
    mean_cysne_reconstructed_ii
  ),
  role = c(
    "baseline",
    "estimator robustness",
    "sample robustness",
    "historical endpoint",
    "baseline balanced-growth calibration",
    "trend-window robustness",
    "trend-window robustness",
    "trend-window robustness",
    "baseline derived model implication",
    "growth robustness",
    "historical accounting diagnostic",
    "historical accounting benchmark",
    "inflation-tax diagnostic",
    "independent monthly-data diagnostic"
  ),
  stringsAsFactors = FALSE
)

write.csv(
  robustness,
  file.path(
    estimate_dir,
    "money_seigniorage_robustness.csv"
  ),
  row.names = FALSE,
  na = ""
)

# =============================================================================
# 13. VALIDATION INTERPRETATION
# =============================================================================
#
# A. Trend-growth baseline seigniorage is compared with MAFHOLA accounting.
#
# B. Actual-growth seigniorage is retained as a historical-accounting check.
#
# C. Model pure inflation tax is compared with the independently reconstructed
#    monthly M0 inflation tax.
#
# These are validation comparisons, NOT equality restrictions.

trend_vs_mfhola_gap <-
  seig_ss_baseline -
  mean_mfhola_seigniorage

actual_growth_vs_mfhola_gap <-
  seig_ss_actual_growth -
  mean_mfhola_seigniorage

inflation_tax_crosscheck_gap <-
  mean_model_pure_inflation_tax -
  mean_cysne_reconstructed_ii

if (
  abs(
    trend_vs_mfhola_gap
  ) > 0.003
) {
  warning(
    paste(
      "Trend-growth baseline seigniorage differs from the",
      "MAFHOLA 1968-1972 mean by more than 0.3 percentage point of GDP."
    )
  )
}

if (
  abs(
    inflation_tax_crosscheck_gap
  ) > 0.002
) {
  warning(
    paste(
      "Model-consistent pure inflation tax differs from the",
      "monthly reconstructed M0 inflation tax by more than",
      "0.2 percentage point of GDP."
    )
  )
}

# =============================================================================
# 14. DYNARE CANDIDATE FILE
# =============================================================================
#
# Live candidates:
#
#   mbar
#   GammaY_ss
#
# seig_ss_baseline is a DERIVED steady-state implication and should not be
# declared as an independent parameter alongside explicit money.

dynare_lines <- c(
  "// ================================================================",
  "// Money / growth / seigniorage - Script 10 candidates",
  "// ================================================================",
  "",
  sprintf(
    "mbar = %.12f; // quarterly M/(P*Y_q), mean 1968-1972",
    mbar
  ),
  sprintf(
    "GammaY_ss = %.12f; // quarterly gross real-GDP trend growth, 1960-1972",
    GammaY_ss
  ),
  "",
  sprintf(
    "// BASELINE derived trend-growth seigniorage/GDP = %.12f",
    seig_ss_baseline
  ),
  sprintf(
    "// No-growth robustness                        = %.12f",
    seig_ss_no_growth
  ),
  sprintf(
    "// Actual 1968-1972 growth diagnostic          = %.12f",
    seig_ss_actual_growth
  ),
  sprintf(
    "// MAFHOLA historical mean                     = %.12f",
    mean_mfhola_seigniorage
  ),
  "",
  "// IMPORTANT:",
  "// seigniorage is NOT an independent live parameter under explicit money;",
  "// government monetary revenue comes from M_t - M_{t-1};",
  "// MIU baseline is Galí-style separable CRRA money utility;",
  "// nu and chi_m remain deferred to the household/preference block;",
  "// Script 99 remains the sole registry writer;",
  "// Dynare .mod file is NOT modified by Script 10."
)

writeLines(
  dynare_lines,
  file.path(
    dynare_output_dir,
    "money_dynare_candidates.txt"
  )
)

# =============================================================================
# 15. DOCUMENTATION
# =============================================================================

documentation <- c(
  "# Money, balanced growth, and seigniorage parameter calibration",
  "",
  "## Baseline structural decision",
  "",
  "The baseline model uses explicit money in the household and consolidated-government budget constraints.",
  "",
  "Government monetary financing is generated by M_t - M_{t-1}. MAFHOLA seigniorage is not added as a second independent government resource.",
  "",
  "The household money block is planned as Galí-style separable CRRA MIU. The choice of nu does not affect the historical calibration of mbar or the government accounting identity.",
  "",
  "## mbar",
  "",
  paste0(
    "The calibrated quarterly monetary-base/output ratio is mbar = ",
    sprintf("%.12f", mbar),
    "."
  ),
  "",
  paste0(
    "The underlying annual-GDP-denominator mean is ",
    sprintf("%.12f", mbar_annual_gdp_ratio),
    "."
  ),
  "",
  "Because money is a stock and GDP is a flow, the annual-denominator ratio is multiplied by four when mapped to a quarterly steady-state model.",
  "",
  "## Brazilian pre-oil balanced-growth trend",
  "",
  "The real-GDP level used here already exists in Script 010's MAFHOLA output, so no new database is required.",
  "",
  "The baseline trend is estimated from 1960-1972 using log(Y_t)=a+gamma*t+cycle_t.",
  "",
  paste0(
    "The estimated annual log trend slope is ",
    sprintf("%.12f", gammaY_log_annual),
    "."
  ),
  "",
  paste0(
    "This implies annual gross trend growth GammaY_ss_annual = ",
    sprintf("%.12f", GammaY_ss_annual),
    " (",
    sprintf("%.6f", 100 * (GammaY_ss_annual - 1)),
    " percent per year)."
  ),
  "",
  paste0(
    "The quarterly model-facing gross growth parameter is GammaY_ss = ",
    sprintf("%.12f", GammaY_ss),
    " (",
    sprintf("%.6f", 100 * (GammaY_ss - 1)),
    " percent per quarter)."
  ),
  "",
  "The 1964-1972, 1967-1972 and 1968-1972 deterministic trend windows are retained as robustness checks.",
  "",
  "## Baseline derived seigniorage",
  "",
  paste0(
    "Using Pi_ss = ",
    sprintf("%.12f", Pi_ss),
    ", mbar = ",
    sprintf("%.12f", mbar),
    ", and GammaY_ss = ",
    sprintf("%.12f", GammaY_ss),
    ", baseline derived monetary financing/seigniorage is ",
    sprintf("%.12f", seig_ss_baseline),
    " of GDP."
  ),
  "",
  paste0(
    "The no-growth robustness is ",
    sprintf("%.12f", seig_ss_no_growth),
    "."
  ),
  "",
  paste0(
    "Using actual geometric 1968-1972 GDP growth instead gives ",
    sprintf("%.12f", seig_ss_actual_growth),
    "; this is retained as a historical-accounting diagnostic, not the structural trend."
  ),
  "",
  paste0(
    "The MAFHOLA accounting mean over 1968-1972 is ",
    sprintf("%.12f", mean_mfhola_seigniorage),
    "."
  ),
  "",
  paste0(
    "The baseline trend-growth gap relative to MAFHOLA is ",
    sprintf("%.12f", trend_vs_mfhola_gap),
    "."
  ),
  "",
  paste0(
    "The actual-growth diagnostic gap relative to MAFHOLA is ",
    sprintf("%.12f", actual_growth_vs_mfhola_gap),
    "."
  ),
  "",
  "## Inflation-tax cross-check",
  "",
  paste0(
    "The model-consistent pure inflation-tax mean is ",
    sprintf("%.12f", mean_model_pure_inflation_tax),
    "."
  ),
  "",
  paste0(
    "The independent monthly BCB/IGP-DI reconstruction gives ",
    sprintf("%.12f", mean_cysne_reconstructed_ii),
    "."
  ),
  "",
  paste0(
    "Their difference is ",
    sprintf("%.12f", inflation_tax_crosscheck_gap),
    "."
  ),
  "",
  "The published Cysne M0 inflation-tax series remains a literature robustness comparison because its historical monetary-base concept and timing differ from the modern downloadable SGS reconstruction.",
  "",
  "## MIU parameters deferred",
  "",
  "mbar is identified from the historical data and is unchanged by moving from log money utility to Galí's 1-nu CRRA specification.",
  "",
  "nu and chi_m belong to the household/preference block. chi_m will be solved from the steady-state money-demand FOC after sigma, nu, the nominal opportunity cost and the consumption normalization are fixed.",
  "",
  "## Deferred full-model review",
  "",
  "After all empirical parameter blocks are complete, the project must revisit balanced-growth stationarization, the household budget constraint, government budget constraint, MIU specification, Treasury-Central-Bank consolidation, Banco do Brasil treatment, indexed domestic debt, external debt, and monetary/fiscal policy regime together before the Dynare model is frozen.",
  ""
)

writeLines(
  documentation,
  file.path(
    docs_dir,
    "parameter_money_seigniorage.md"
  )
)

# =============================================================================
# 16. CONSOLE REPORT
# =============================================================================

cat(
  "\n============================================================\n"
)

cat(
  "SCRIPT 10: MONEY / GROWTH / SEIGNIORAGE CALIBRATION COMPLETE\n"
)

cat(
  "============================================================\n\n"
)

cat(
  "LIVE MODEL-FACING CALIBRATIONS\n"
)

cat(
  "------------------------------------------------------------\n"
)

print(
  money_parameters[
    ,
    c(
      "dynare_name",
      "estimate",
      "classification",
      "sample"
    )
  ],
  row.names = FALSE,
  digits = 12
)

cat(
  "\n1968-1972 annual-denominator M0/output observations:\n\n"
)

print(
  baseline_sample[
    ,
    c(
      "year",
      "m0_eop_real_output_ratio",
      "m0_quarterly_output_ratio"
    )
  ],
  row.names = FALSE,
  digits = 12
)

cat(
  sprintf(
    "\nMean annual-denominator ratio = %.12f\n",
    mbar_annual_gdp_ratio
  )
)

cat(
  sprintf(
    "Quarterly DSGE mbar          = %.12f\n",
    mbar
  )
)

cat(
  "\n------------------------------------------------------------\n"
)

cat(
  "BRAZILIAN PRE-OIL REAL-GDP TREND\n"
)

cat(
  "------------------------------------------------------------\n"
)

cat(
  sprintf(
    "Baseline trend window              = 1960-1972\n"
  )
)

cat(
  sprintf(
    "Annual log trend slope             = %.12f\n",
    gammaY_log_annual
  )
)

cat(
  sprintf(
    "Annual gross trend growth          = %.12f\n",
    GammaY_ss_annual
  )
)

cat(
  sprintf(
    "Annual trend growth                = %.6f%%\n",
    100 * (GammaY_ss_annual - 1)
  )
)

cat(
  sprintf(
    "Quarterly gross GammaY_ss          = %.12f\n",
    GammaY_ss
  )
)

cat(
  sprintf(
    "Quarterly trend growth             = %.6f%%\n",
    100 * (GammaY_ss - 1)
  )
)

cat(
  sprintf(
    "Baseline trend R-squared           = %.6f\n",
    trend_baseline$r_squared
  )
)

cat(
  "\nTrend-window robustness:\n\n"
)

print(
  trend_robustness,
  row.names = FALSE,
  digits = 12
)

cat(
  "\n------------------------------------------------------------\n"
)

cat(
  "DERIVED STEADY-STATE / HISTORICAL SEIGNIORAGE\n"
)

cat(
  "------------------------------------------------------------\n"
)

cat(
  sprintf(
    "Pi_ss                                  = %.12f\n",
    Pi_ss
  )
)

cat(
  sprintf(
    "BASELINE trend-growth seigniorage/GDP  = %.12f\n",
    seig_ss_baseline
  )
)

cat(
  sprintf(
    "No-growth robustness                   = %.12f\n",
    seig_ss_no_growth
  )
)

cat(
  sprintf(
    "Actual 1968-1972 annual gross growth   = %.12f\n",
    g_actual_annual
  )
)

cat(
  sprintf(
    "Actual 1968-1972 quarterly gross growth= %.12f\n",
    g_actual_quarterly
  )
)

cat(
  sprintf(
    "Actual-growth seigniorage diagnostic   = %.12f\n",
    seig_ss_actual_growth
  )
)

cat(
  sprintf(
    "MAFHOLA mean seigniorage/GDP            = %.12f\n",
    mean_mfhola_seigniorage
  )
)

cat(
  sprintf(
    "MAFHOLA total monetary financing        = %.12f\n",
    mean_mfhola_total_money_financing
  )
)

cat(
  "\n------------------------------------------------------------\n"
)

cat(
  "INFLATION-TAX CROSS-CHECK\n"
)

cat(
  "------------------------------------------------------------\n"
)

cat(
  sprintf(
    "Model pure inflation tax mean      = %.12f\n",
    mean_model_pure_inflation_tax
  )
)

cat(
  sprintf(
    "Monthly reconstructed M0 tax mean  = %.12f\n",
    mean_cysne_reconstructed_ii
  )
)

cat(
  sprintf(
    "Published Cysne M0 tax mean        = %.12f\n",
    mean_cysne_published_ii
  )
)

cat(
  sprintf(
    "Reconstructed total M1 transfer    = %.12f\n",
    mean_cysne_reconstructed_tit
  )
)

cat(
  sprintf(
    "Published total M1 transfer        = %.12f\n",
    mean_cysne_published_tit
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
  "\nDynare candidates:\n\n"
)

cat(
  sprintf(
    "mbar = %.12f;\n",
    mbar
  )
)

cat(
  sprintf(
    "GammaY_ss = %.12f;\n",
    GammaY_ss
  )
)

cat(
  "\nDerived, NOT independent Dynare parameter:\n"
)

cat(
  sprintf(
    " baseline seigniorage/GDP = %.12f\n",
    seig_ss_baseline
  )
)

cat(
  "\nFiles created:\n"
)

cat(
  " - output/estimates/money_parameters.csv\n"
)

cat(
  " - output/estimates/seigniorage_derived_measures.csv\n"
)

cat(
  " - output/estimates/money_seigniorage_robustness.csv\n"
)

cat(
  " - output/estimates/money_baseline_sample.csv\n"
)

cat(
  " - output/estimates/domestic_output_trend_baseline.csv\n"
)

cat(
  " - output/estimates/domestic_output_trend_robustness.csv\n"
)

cat(
  " - outputs/money/money_dynare_candidates.txt\n"
)

cat(
  " - docs/parameter_money_seigniorage.md\n"
)

cat(
  "\nRegistry NOT modified. Script 99 remains the sole registry writer.\n"
)

cat(
  "Dynare .mod file NOT modified.\n"
)

cat(
  "MIU nu and chi_m NOT calibrated here; they belong to the next household/preference stage.\n"
)

cat(
  "\n============================================================\n"
)

