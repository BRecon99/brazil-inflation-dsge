# =============================================================================
# 010_build_seigniorage_and_monetary_financing_database.R
# =============================================================================
#
# PURPOSE
# -------
# Build the historical monetary-financing / seigniorage / inflation-tax
# database used by the Brazil DSGE project.
#
# This is a DATABASE / SOURCE-CONSTRUCTION script only.
#
# It does NOT:
#   - choose a final seigniorage parameter for Dynare;
#   - decide the final government budget constraint;
#   - decide whether the model will contain explicit money demand;
#   - decide whether the model should use money financing, seigniorage,
#     inflation tax, or a money-stock ratio as the structural object;
#   - update docs/parameter_registry.csv;
#   - modify the Dynare .mod file.
#
# Those decisions are deliberately reserved for Script 10, after the historical
# measures produced here have been reviewed.
#
# =============================================================================
# ECONOMIC OBJECTS CONSTRUCTED
# =============================================================================
#
# A. MAFHOLA / government-budget-accounting measures
#
# Let:
#   M_t       = end-of-year nominal monetary base
#   P_t^eop   = end-of-period price index
#   P_t^avg   = average annual price index
#   Y_t       = annual real GDP
#
# End-of-period real monetary-base/output ratio:
#
#   m_t = M_t / (P_t^eop * Y_t)
#
# Change in real monetary base:
#
#   Delta m_t = m_t - m_{t-1}
#
# Total monetary financing valued at the average annual price:
#
#   MF_t = (M_t - M_{t-1}) / (P_t^avg * Y_t)
#
# MAFHOLA seigniorage / dilution component:
#
#   SEIG_t = MF_t - Delta m_t
#
# Therefore:
#
#   MF_t = Delta m_t + SEIG_t
#
# This reproduces the exact accounting formulas used in the uploaded
# BrazilBudgetAccouting workbook.
#
# -----------------------------------------------------------------------------
#
# B. Model-consistent end-of-period decomposition
#
# Define:
#
#   Pi_t = P_t^eop / P_{t-1}^eop
#   g_t  = Y_t / Y_{t-1}
#
# Then:
#
#   MF_model_t = m_t - m_{t-1}/(Pi_t*g_t)
#
# which decomposes exactly into:
#
#   Delta m_t
#   + growth_dilution_t
#   + pure_inflation_tax_t
#
# where:
#
#   growth_dilution_t
#     = (1 - 1/g_t) * m_{t-1}
#
#   pure_inflation_tax_t
#     = (1/g_t) * (1 - 1/Pi_t) * m_{t-1}
#
# and:
#
#   dilution_model_t
#     = growth_dilution_t + pure_inflation_tax_t
#     = (1 - 1/(Pi_t*g_t)) * m_{t-1}
#
# This decomposition is kept SEPARATE from the MAFHOLA accounting measure
# because MAFHOLA values nominal issuance at the average annual price while
# the model identity uses end-of-period stocks/prices.
#
# -----------------------------------------------------------------------------
#
# C. Cysne-Coimbra-Lisboa monthly inflation-tax measures
#
# For monthly monetary aggregate A_t and price index P_t:
#
#   transfer_t(A)
#     = A_t * (P_{t+1} - P_t) / P_{t+1}
#     = A_t * (1 - P_t/P_{t+1})
#
# Three monetary aggregates are used:
#
#   A_t = M0                 -> inflation tax (II)
#   A_t = M1 - M0            -> transfer to commercial banks (TI)
#   A_t = M1                 -> total inflationary transfer (TIT)
#
# Annual ratios are obtained by summing the twelve monthly nominal transfers
# and dividing by annual nominal GDP.
#
# IMPORTANT HISTORICAL TIMING NOTE:
# Cysne & Coimbra-Lisboa (2004) use end-of-period money balances through 1979.
# From 1980 onward they use monthly averages of daily balances and a revised
# monetary-base concept. The BCB SGS historical downloads supplied to this
# project are treated as monthly observations, so the 1960-1979 reconstruction
# is the cleanest direct comparison. The 1980 observation is retained but
# explicitly flagged as not an exact timing replication.
#
# =============================================================================
# CORE SOURCES
# =============================================================================
#
# 1) Banco Central do Brasil (BCB), SGS 1788
#      Monetary base, monthly.
#      Uploaded file: bcdata.sgs.1788.csv
#
# 2) Banco Central do Brasil (BCB), SGS 1827
#      Historical M1, monthly.
#      Uploaded file: bcdata.sgs.1827.csv
#
# 3) IPEADATA / FGV
#      IGP-DI monthly level index.
#      Series code: IGP12_IGPDI12
#      IPEADATA series id: 33593
#
#      Script 010 first attempts to retrieve the series through the official
#      IPEADATA OData API. If that fails and a local cache exists, it uses the
#      cache. If the API fails and no cache exists, it attempts to parse the
#      official public series page.
#
# 4) Ayres, Garcia, Guillen & Kehoe / MAFHOLA
#      BrazilBudgetAccouting.xlsx
#      BrazilFigures.xlsx
#
#      The workbook is used to reproduce and validate annual government-budget
#      accounting measures.
#
# 5) Banco Central do Brasil
#      Sintese dos Padroes Monetarios Brasileiros
#
#      Used to normalize the 1967 currency redenomination correctly:
#
#        Cr$ 1,000 = NCr$ 1   beginning in February 1967 monthly data.
#
#      The May 1970 change:
#
#        NCr$ 1 = Cr$ 1
#
#      is a renaming, not another rescaling.
#
# 6) Cysne & Coimbra-Lisboa (2004)
#      "Imposto inflacionario e transferencias inflacionarias no Brasil:
#       1947-2003"
#
#      Published Table 1 is transcribed for 1960-1980 and used only as an
#      external validation target.
#
# =============================================================================
# OUTPUTS
# =============================================================================
#
# Raw / source audit:
#
#   data/raw/historical_monetary_financing/
#     ipeadata_igpdi_monthly_1959_1981.csv
#     cysne_coimbra_lisboa_2004_reference_1960_1980.csv
#     source_registry.csv
#
# Processed:
#
#   data/processed/
#     monetary_aggregates_monthly_1960_1980.csv
#     igpdi_monthly_1959_1981.csv
#     monthly_inflation_tax_1960_1980.csv
#     annual_inflation_tax_reconstruction_1960_1980.csv
#     mfhola_monetary_financing_1960_1980.csv
#     monetary_financing_model_decomposition_1961_1980.csv
#     brazil_monetary_financing_master_1960_1980.csv
#     monetary_financing_data_quality_flags.csv
#
# Documentation:
#
#   docs/seigniorage_monetary_financing_database_methodology.md
#
# =============================================================================

rm(list = ls())

options(stringsAsFactors = FALSE)

# =============================================================================
# 0. PACKAGE CHECK
# =============================================================================

if (!requireNamespace("readxl", quietly = TRUE)) {
  stop(
    "Package 'readxl' is required by Script 010.\n",
    "Install it once with: install.packages('readxl')"
  )
}

# jsonlite is preferred for the official IPEADATA OData API, but it is not
# strictly required because the script also includes an official-page fallback.
jsonlite_available <- requireNamespace(
  "jsonlite",
  quietly = TRUE
)

# =============================================================================
# 1. DIRECTORIES
# =============================================================================

raw_dir <- file.path(
  "data",
  "raw"
)

historical_dir <- file.path(
  raw_dir,
  "historical_monetary_financing"
)

source_dir <- file.path(
  historical_dir,
  "sources"
)

processed_dir <- file.path(
  "data",
  "processed"
)

docs_dir <- "docs"

for (d in c(
  historical_dir,
  source_dir,
  processed_dir,
  docs_dir
)) {
  if (!dir.exists(d)) {
    dir.create(
      d,
      recursive = TRUE
    )
  }
}

# =============================================================================
# 2. HELPERS
# =============================================================================

normalize_name <- function(x) {
  
  x <- iconv(
    x,
    from = "",
    to = "ASCII//TRANSLIT"
  )
  
  x <- tolower(x)
  
  x <- gsub(
    "[^a-z0-9]+",
    "_",
    x
  )
  
  x <- gsub(
    "^_|_$",
    "",
    x
  )
  
  x
}

find_column <- function(
    df,
    candidates,
    label
) {
  
  normalized_names <- normalize_name(
    names(df)
  )
  
  normalized_candidates <- normalize_name(
    candidates
  )
  
  idx <- which(
    normalized_names %in%
      normalized_candidates
  )
  
  if (length(idx) != 1) {
    stop(
      "Could not uniquely identify ",
      label,
      ". Matches found: ",
      length(idx),
      ".\nAvailable columns:\n - ",
      paste(
        names(df),
        collapse = "\n - "
      )
    )
  }
  
  names(df)[idx]
}

find_existing_file <- function(
    candidates,
    required = FALSE,
    label = "file"
) {
  
  existing <- candidates[
    file.exists(candidates)
  ]
  
  if (length(existing) == 0) {
    
    if (required) {
      stop(
        "Could not find required ",
        label,
        ". Tried:\n - ",
        paste(
          candidates,
          collapse = "\n - "
        )
      )
    }
    
    return(NA_character_)
  }
  
  existing[1]
}

safe_md5 <- function(path) {
  
  if (
    length(path) != 1 ||
    is.na(path) ||
    !file.exists(path)
  ) {
    return(NA_character_)
  }
  
  unname(
    tools::md5sum(path)
  )
}

assert_close <- function(
    observed,
    expected,
    tolerance,
    label
) {
  
  observed <- suppressWarnings(
    as.numeric(observed)
  )
  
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

assert_relative_close <- function(
    observed,
    expected,
    rel_tolerance,
    label
) {
  
  observed <- suppressWarnings(
    as.numeric(observed)
  )
  
  scale <- max(
    abs(expected),
    1e-30
  )
  
  if (
    length(observed) != 1 ||
    !is.finite(observed) ||
    abs(observed - expected) / scale > rel_tolerance
  ) {
    stop(
      label,
      " validation failed. Observed=",
      format(observed, scientific = TRUE, digits = 10),
      "; expected approximately=",
      format(expected, scientific = TRUE, digits = 10),
      "."
    )
  }
}

parse_bcb_monthly_csv <- function(
    path,
    series_name
) {
  
  x <- read.csv(
    path,
    sep = ";",
    dec = ",",
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  
  if (
    !all(
      c(
        "data",
        "valor"
      ) %in%
      names(x)
    )
  ) {
    stop(
      series_name,
      " CSV must contain columns 'data' and 'valor'."
    )
  }
  
  x$date <- as.Date(
    x$data,
    format = "%d/%m/%Y"
  )
  
  x$value_thousand_local_currency <- suppressWarnings(
    as.numeric(
      x$valor
    )
  )
  
  if (
    any(
      is.na(x$date)
    ) ||
    any(
      !is.finite(
        x$value_thousand_local_currency
      )
    )
  ) {
    stop(
      "Could not parse dates/values in ",
      series_name,
      "."
    )
  }
  
  x <- x[
    order(
      x$date
    ),
    c(
      "date",
      "value_thousand_local_currency"
    ),
    drop = FALSE
  ]
  
  row.names(x) <- NULL
  
  x
}

# -----------------------------------------------------------------------------
# Currency-standard normalization
# -----------------------------------------------------------------------------
#
# BCB SGS 1788/1827 are reported in THOUSANDS of the local currency unit.
#
# For our 1960-1980 window:
#
#   through Jan-1967:
#     old Cruzeiro (Cr$)
#     conversion to eventual R$:
#       1 / (1000^4 * 2750)
#
#   from Feb-1967 onward:
#     Cruzeiro Novo / later Cruzeiro
#     conversion to eventual R$:
#       1 / (1000^3 * 2750)
#
# The monthly BCB observations show February 1967 already in the new currency
# scale, so the break is implemented between Jan-1967 and Feb-1967.
#
# To convert:
#
#   raw value = thousands of local currency
#
#   R$ millions
#     = raw * 1000 * conversion_factor / 1e6
#     = raw * conversion_factor / 1000
#

currency_factor_to_real <- function(date) {
  
  ifelse(
    date <= as.Date("1967-01-01"),
    1 / (1000^4 * 2750),
    1 / (1000^3 * 2750)
  )
}

normalize_bcb_money <- function(
    df,
    prefix
) {
  
  factor <- currency_factor_to_real(
    df$date
  )
  
  out <- data.frame(
    date = df$date,
    stringsAsFactors = FALSE
  )
  
  out[[paste0(
    prefix,
    "_raw_thousand_lcu"
  )]] <- df$value_thousand_local_currency
  
  out[[paste0(
    prefix,
    "_currency_factor_to_real"
  )]] <- factor
  
  out[[paste0(
    prefix,
    "_r_million"
  )]] <- (
    df$value_thousand_local_currency *
      factor /
      1000
  )
  
  out
}

month_number <- function(label) {
  
  key <- substr(
    label,
    1,
    3
  )
  
  mapping <- c(
    Jan = 1,
    Feb = 2,
    Mar = 3,
    Apr = 4,
    May = 5,
    Jun = 6,
    Jul = 7,
    Aug = 8,
    Sep = 9,
    Oct = 10,
    Nov = 11,
    Dec = 12
  )
  
  unname(
    mapping[key]
  )
}

# =============================================================================
# 3. LOCATE LOCAL SOURCES
# =============================================================================

m0_file <- find_existing_file(
  c(
    file.path(
      historical_dir,
      "bcdata.sgs.1788.csv"
    ),
    file.path(
      raw_dir,
      "bcdata.sgs.1788.csv"
    ),
    "bcdata.sgs.1788.csv"
  ),
  required = TRUE,
  label = "BCB SGS 1788 monetary-base CSV"
)

m1_file <- find_existing_file(
  c(
    file.path(
      historical_dir,
      "bcdata.sgs.1827.csv"
    ),
    file.path(
      raw_dir,
      "bcdata.sgs.1827.csv"
    ),
    "bcdata.sgs.1827.csv"
  ),
  required = TRUE,
  label = "BCB SGS 1827 M1 CSV"
)

budget_file <- find_existing_file(
  c(
    file.path(
      historical_dir,
      "BrazilBudgetAccouting.xlsx"
    ),
    file.path(
      raw_dir,
      "BrazilBudgetAccouting.xlsx"
    ),
    file.path(
      raw_dir,
      "BrazilBudgetAccouting(1).xlsx"
    ),
    "BrazilBudgetAccouting.xlsx",
    "BrazilBudgetAccouting(1).xlsx"
  ),
  required = TRUE,
  label = "MAFHOLA BrazilBudgetAccouting.xlsx"
)

figures_file <- find_existing_file(
  c(
    file.path(
      historical_dir,
      "BrazilFigures.xlsx"
    ),
    file.path(
      raw_dir,
      "BrazilFigures.xlsx"
    ),
    "BrazilFigures.xlsx"
  ),
  required = TRUE,
  label = "MAFHOLA BrazilFigures.xlsx"
)

currency_history_file <- find_existing_file(
  c(
    file.path(
      source_dir,
      "SintesePadroesMonetariosBrasileiros.pdf"
    ),
    file.path(
      raw_dir,
      "SintesePadroesMonetariosBrasileiros.pdf"
    ),
    "SintesePadroesMonetariosBrasileiros.pdf"
  ),
  required = FALSE
)

budget_description_file <- find_existing_file(
  c(
    file.path(
      source_dir,
      "BrazilBudgetAccouting.pdf"
    ),
    file.path(
      raw_dir,
      "BrazilBudgetAccouting.pdf"
    ),
    "BrazilBudgetAccouting.pdf"
  ),
  required = FALSE
)

message(
  "BCB SGS 1788: ",
  m0_file
)

message(
  "BCB SGS 1827: ",
  m1_file
)

message(
  "MAFHOLA budget workbook: ",
  budget_file
)

message(
  "MAFHOLA figures workbook: ",
  figures_file
)

# =============================================================================
# 4. BCB MONTHLY MONETARY AGGREGATES
# =============================================================================

m0_raw <- parse_bcb_monthly_csv(
  m0_file,
  "BCB SGS 1788"
)

m1_raw <- parse_bcb_monthly_csv(
  m1_file,
  "BCB SGS 1827"
)

m0 <- normalize_bcb_money(
  m0_raw,
  "m0"
)

m1 <- normalize_bcb_money(
  m1_raw,
  "m1"
)

money_monthly <- merge(
  m0,
  m1,
  by = "date",
  all = TRUE,
  sort = TRUE
)

money_monthly <- money_monthly[
  money_monthly$date >= as.Date("1960-01-01") &
    money_monthly$date <= as.Date("1980-12-01"),
  ,
  drop = FALSE
]

if (
  nrow(money_monthly) != 252
) {
  stop(
    "Expected exactly 252 monthly monetary observations from ",
    "1960-01 through 1980-12; found ",
    nrow(money_monthly),
    "."
  )
}

if (
  any(
    !is.finite(
      money_monthly$m0_r_million
    )
  ) ||
  any(
    !is.finite(
      money_monthly$m1_r_million
    )
  )
) {
  stop(
    "Missing/non-finite M0 or M1 values in the 1960-1980 monthly sample."
  )
}

money_monthly$year <- as.integer(
  format(
    money_monthly$date,
    "%Y"
  )
)

money_monthly$month <- as.integer(
  format(
    money_monthly$date,
    "%m"
  )
)

money_monthly$bank_deposit_component_r_million <-
  money_monthly$m1_r_million -
  money_monthly$m0_r_million

# The broader M1 stock should not be below M0 in this historical sample.
if (
  any(
    money_monthly$bank_deposit_component_r_million < -1e-14
  )
) {
  warning(
    "M1-M0 is negative in one or more monthly observations. ",
    "This may indicate a concept break and should be reviewed."
  )
}

# -----------------------------------------------------------------------------
# Validate the 1967 redenomination normalization.
# -----------------------------------------------------------------------------

jan_1967_m0 <- money_monthly$m0_r_million[
  money_monthly$date == as.Date("1967-01-01")
]

feb_1967_m0 <- money_monthly$m0_r_million[
  money_monthly$date == as.Date("1967-02-01")
]

if (
  length(jan_1967_m0) != 1 ||
  length(feb_1967_m0) != 1
) {
  stop(
    "Could not identify Jan/Feb 1967 monetary-base observations."
  )
}

redenomination_ratio <- feb_1967_m0 / jan_1967_m0

if (
  !is.finite(redenomination_ratio) ||
  redenomination_ratio < 0.5 ||
  redenomination_ratio > 2
) {
  stop(
    paste(
      "Currency normalization failed around the February 1967 redenomination.",
      "Normalized Feb/Jan M0 ratio=",
      format(redenomination_ratio, digits = 8)
    )
  )
}

write.csv(
  money_monthly,
  file.path(
    processed_dir,
    "monetary_aggregates_monthly_1960_1980.csv"
  ),
  row.names = FALSE,
  na = ""
)

# =============================================================================
# 5. MAFHOLA ANNUAL DATA + EXACT ACCOUNTING RECONSTRUCTION
# =============================================================================

mfhola_data <- readxl::read_excel(
  budget_file,
  sheet = "Data"
)

mfhola_calc <- readxl::read_excel(
  budget_file,
  sheet = "Calculations"
)

# Data-sheet columns.
data_year_col <- find_column(
  mfhola_data,
  "year",
  "MAFHOLA Data year"
)

data_gdp_col <- find_column(
  mfhola_data,
  "nominal gdp",
  "MAFHOLA nominal GDP"
)

data_m0_col <- find_column(
  mfhola_data,
  "monetary base",
  "MAFHOLA monetary base"
)

data_inflation_col <- find_column(
  mfhola_data,
  "inflation rate",
  "MAFHOLA inflation rate"
)

data_primary_deficit_col <- find_column(
  mfhola_data,
  c(
    "primary defict",
    "primary deficit"
  ),
  "MAFHOLA primary deficit"
)

data_interest_dom_col <- find_column(
  mfhola_data,
  "interest on domestic debt",
  "MAFHOLA domestic interest payments"
)

data_interest_ext_col <- find_column(
  mfhola_data,
  "interest on external debt",
  "MAFHOLA external interest payments"
)

# Calculation-sheet columns.
calc_year_col <- find_column(
  mfhola_calc,
  "year",
  "MAFHOLA Calculations year"
)

calc_dom_change_col <- find_column(
  mfhola_calc,
  "domestic debt change",
  "MAFHOLA domestic debt change"
)

calc_ext_change_col <- find_column(
  mfhola_calc,
  "external debt change",
  "MAFHOLA external debt change"
)

calc_price_eop_col <- find_column(
  mfhola_calc,
  "price index (end-of-period)",
  "MAFHOLA end-of-period price index"
)

calc_price_avg_col <- find_column(
  mfhola_calc,
  "price index (average)",
  "MAFHOLA average price index"
)

calc_real_gdp_col <- find_column(
  mfhola_calc,
  "real GDP",
  "MAFHOLA real GDP"
)

calc_real_m0_change_col <- find_column(
  mfhola_calc,
  "real monetary base change",
  "MAFHOLA real monetary-base change"
)

calc_seigniorage_col <- find_column(
  mfhola_calc,
  "seigniorage",
  "MAFHOLA seigniorage"
)

annual_data <- data.frame(
  year = as.integer(
    mfhola_data[[data_year_col]]
  ),
  nominal_gdp_r_million = suppressWarnings(
    as.numeric(
      mfhola_data[[data_gdp_col]]
    )
  ),
  mfhola_monetary_base_r_million = suppressWarnings(
    as.numeric(
      mfhola_data[[data_m0_col]]
    )
  ),
  mfhola_inflation_pct = suppressWarnings(
    as.numeric(
      mfhola_data[[data_inflation_col]]
    )
  ),
  primary_deficit_gdp = suppressWarnings(
    as.numeric(
      mfhola_data[[data_primary_deficit_col]]
    )
  ) / 100,
  interest_domestic_gdp = suppressWarnings(
    as.numeric(
      mfhola_data[[data_interest_dom_col]]
    )
  ) / 100,
  interest_external_gdp = suppressWarnings(
    as.numeric(
      mfhola_data[[data_interest_ext_col]]
    )
  ) / 100,
  stringsAsFactors = FALSE
)

annual_calc <- data.frame(
  year = as.integer(
    mfhola_calc[[calc_year_col]]
  ),
  domestic_debt_financing_gdp = suppressWarnings(
    as.numeric(
      mfhola_calc[[calc_dom_change_col]]
    )
  ),
  external_debt_financing_gdp = suppressWarnings(
    as.numeric(
      mfhola_calc[[calc_ext_change_col]]
    )
  ),
  price_index_eop = suppressWarnings(
    as.numeric(
      mfhola_calc[[calc_price_eop_col]]
    )
  ),
  price_index_average = suppressWarnings(
    as.numeric(
      mfhola_calc[[calc_price_avg_col]]
    )
  ),
  real_gdp = suppressWarnings(
    as.numeric(
      mfhola_calc[[calc_real_gdp_col]]
    )
  ),
  mfhola_real_monetary_base_change_gdp = suppressWarnings(
    as.numeric(
      mfhola_calc[[calc_real_m0_change_col]]
    )
  ),
  mfhola_seigniorage_gdp = suppressWarnings(
    as.numeric(
      mfhola_calc[[calc_seigniorage_col]]
    )
  ),
  stringsAsFactors = FALSE
)

annual <- merge(
  annual_data,
  annual_calc,
  by = "year",
  all = FALSE,
  sort = TRUE
)

annual <- annual[
  annual$year >= 1960 &
    annual$year <= 1980,
  ,
  drop = FALSE
]

if (
  !identical(
    annual$year,
    1960:1980
  )
) {
  stop(
    "MAFHOLA annual extraction must contain exactly 1960-1980."
  )
}

# -----------------------------------------------------------------------------
# BCB December M0 versus MAFHOLA annual monetary base.
# -----------------------------------------------------------------------------

dec_m0 <- money_monthly[
  money_monthly$month == 12,
  c(
    "year",
    "m0_r_million"
  ),
  drop = FALSE
]

names(dec_m0)[
  names(dec_m0) == "m0_r_million"
] <- "bcb_december_m0_r_million"

annual <- merge(
  annual,
  dec_m0,
  by = "year",
  all.x = TRUE,
  sort = TRUE
)

annual$m0_source_difference_r_million <-
  annual$bcb_december_m0_r_million -
  annual$mfhola_monetary_base_r_million

annual$m0_source_relative_error <- with(
  annual,
  ifelse(
    abs(mfhola_monetary_base_r_million) > 0,
    m0_source_difference_r_million /
      mfhola_monetary_base_r_million,
    NA_real_
  )
)

# Exact historical checks already verified against the uploaded workbook.
assert_close(
  annual$bcb_december_m0_r_million[
    annual$year == 1968
  ],
  3.1342181818181816e-09,
  1e-20,
  "Normalized BCB Dec-1968 M0"
)

assert_close(
  annual$bcb_december_m0_r_million[
    annual$year == 1969
  ],
  3.8688e-09,
  1e-20,
  "Normalized BCB Dec-1969 M0"
)

# BCB December levels should reproduce the MAFHOLA annual monetary-base input.
valid_m0_match <- is.finite(
  annual$m0_source_relative_error
)

if (
  max(
    abs(
      annual$m0_source_relative_error[
        valid_m0_match
      ]
    ),
    na.rm = TRUE
  ) > 1e-10
) {
  stop(
    paste(
      "Normalized BCB December M0 does not reproduce the MAFHOLA monetary-base",
      "series closely enough. Check currency conversion and units."
    )
  )
}

# -----------------------------------------------------------------------------
# Reconstruct MAFHOLA accounting from source columns.
# -----------------------------------------------------------------------------

annual$m0_eop_real_output_ratio <- with(
  annual,
  mfhola_monetary_base_r_million /
    (
      price_index_eop *
        real_gdp
    )
)

annual$m0_average_price_output_ratio <- with(
  annual,
  mfhola_monetary_base_r_million /
    (
      price_index_average *
        real_gdp
    )
)

annual$lag_m0_eop_real_output_ratio <- c(
  NA_real_,
  head(
    annual$m0_eop_real_output_ratio,
    -1
  )
)

annual$lag_m0_r_million <- c(
  NA_real_,
  head(
    annual$mfhola_monetary_base_r_million,
    -1
  )
)

annual$reconstructed_real_m0_change_gdp <-
  annual$m0_eop_real_output_ratio -
  annual$lag_m0_eop_real_output_ratio

annual$reconstructed_total_money_financing_gdp <- with(
  annual,
  (
    mfhola_monetary_base_r_million -
      lag_m0_r_million
  ) /
    (
      price_index_average *
        real_gdp
    )
)

annual$reconstructed_mfhola_seigniorage_gdp <-
  annual$reconstructed_total_money_financing_gdp -
  annual$reconstructed_real_m0_change_gdp

annual$mfhola_money_financing_identity_error <- with(
  annual,
  reconstructed_total_money_financing_gdp -
    (
      reconstructed_real_m0_change_gdp +
        reconstructed_mfhola_seigniorage_gdp
    )
)

annual$real_m0_reconstruction_error <- with(
  annual,
  reconstructed_real_m0_change_gdp -
    mfhola_real_monetary_base_change_gdp
)

annual$seigniorage_reconstruction_error <- with(
  annual,
  reconstructed_mfhola_seigniorage_gdp -
    mfhola_seigniorage_gdp
)

valid_accounting_rows <- annual$year >= 1961

if (
  max(
    abs(
      annual$real_m0_reconstruction_error[
        valid_accounting_rows
      ]
    ),
    na.rm = TRUE
  ) > 1e-12
) {
  stop(
    "Failed to reproduce MAFHOLA real monetary-base change."
  )
}

if (
  max(
    abs(
      annual$seigniorage_reconstruction_error[
        valid_accounting_rows
      ]
    ),
    na.rm = TRUE
  ) > 1e-12
) {
  stop(
    "Failed to reproduce MAFHOLA seigniorage measure."
  )
}

annual$mfhola_total_money_financing_gdp <-
  annual$mfhola_real_monetary_base_change_gdp +
  annual$mfhola_seigniorage_gdp

# =============================================================================
# 6. MODEL-CONSISTENT ANNUAL DECOMPOSITION
# =============================================================================

annual$gross_eop_inflation <- c(
  NA_real_,
  annual$price_index_eop[-1] /
    annual$price_index_eop[-nrow(annual)]
)

annual$gross_real_gdp_growth <- c(
  NA_real_,
  annual$real_gdp[-1] /
    annual$real_gdp[-nrow(annual)]
)

annual$model_delta_m_gdp <-
  annual$reconstructed_real_m0_change_gdp

annual$model_growth_dilution_gdp <- with(
  annual,
  (
    1 -
      1 / gross_real_gdp_growth
  ) *
    lag_m0_eop_real_output_ratio
)

annual$model_pure_inflation_tax_gdp <- with(
  annual,
  (
    1 / gross_real_gdp_growth
  ) *
    (
      1 -
        1 / gross_eop_inflation
    ) *
    lag_m0_eop_real_output_ratio
)

annual$model_dilution_component_gdp <- with(
  annual,
  model_growth_dilution_gdp +
    model_pure_inflation_tax_gdp
)

annual$model_money_financing_gdp <- with(
  annual,
  model_delta_m_gdp +
    model_dilution_component_gdp
)

annual$model_direct_identity_gdp <- with(
  annual,
  m0_eop_real_output_ratio -
    lag_m0_eop_real_output_ratio /
    (
      gross_eop_inflation *
        gross_real_gdp_growth
    )
)

annual$model_identity_error <- with(
  annual,
  model_money_financing_gdp -
    model_direct_identity_gdp
)

if (
  max(
    abs(
      annual$model_identity_error[
        valid_accounting_rows
      ]
    ),
    na.rm = TRUE
  ) > 1e-12
) {
  stop(
    "Model-consistent money-financing decomposition identity failed."
  )
}

write.csv(
  annual[
    ,
    c(
      "year",
      "m0_eop_real_output_ratio",
      "gross_eop_inflation",
      "gross_real_gdp_growth",
      "model_delta_m_gdp",
      "model_growth_dilution_gdp",
      "model_pure_inflation_tax_gdp",
      "model_dilution_component_gdp",
      "model_money_financing_gdp",
      "model_direct_identity_gdp",
      "model_identity_error"
    )
  ],
  file.path(
    processed_dir,
    "monetary_financing_model_decomposition_1961_1980.csv"
  ),
  row.names = FALSE,
  na = ""
)

# =============================================================================
# 7. IPEADATA IGP-DI: API + LOCAL CACHE + PUBLIC-PAGE FALLBACK
# =============================================================================

igp_series_code <- "IGP12_IGPDI12"

igp_api_url <- paste0(
  "https://www.ipeadata.gov.br/api/odata4/",
  "ValoresSerie(SERCODIGO='",
  igp_series_code,
  "')"
)

igp_page_url <- paste0(
  "https://www.ipeadata.gov.br/ExibeSerie.aspx?",
  "module=M&serid=33593"
)

igp_cache_file <- file.path(
  historical_dir,
  "ipeadata_igpdi_monthly_1959_1981.csv"
)

parse_ipeadata_api <- function() {
  
  if (!jsonlite_available) {
    return(NULL)
  }
  
  obj <- tryCatch(
    jsonlite::fromJSON(
      igp_api_url
    ),
    error = function(e) NULL
  )
  
  if (
    is.null(obj) ||
    is.null(obj$value) ||
    !is.data.frame(obj$value)
  ) {
    return(NULL)
  }
  
  d <- obj$value
  
  if (
    !all(
      c(
        "VALDATA",
        "VALVALOR"
      ) %in%
      names(d)
    )
  ) {
    return(NULL)
  }
  
  dates <- as.Date(
    substr(
      as.character(
        d$VALDATA
      ),
      1,
      10
    )
  )
  
  values <- suppressWarnings(
    as.numeric(
      d$VALVALOR
    )
  )
  
  data.frame(
    date = dates,
    igpdi_index = values,
    retrieval_method = "IPEADATA OData API",
    stringsAsFactors = FALSE
  )
}

parse_ipeadata_public_page <- function() {
  
  html <- tryCatch(
    readLines(
      igp_page_url,
      warn = FALSE,
      encoding = "UTF-8"
    ),
    error = function(e) NULL
  )
  
  if (is.null(html)) {
    return(NULL)
  }
  
  txt <- paste(
    html,
    collapse = " "
  )
  
  txt <- gsub(
    "<[^>]+>",
    " ",
    txt
  )
  
  txt <- gsub(
    "&nbsp;",
    " ",
    txt,
    fixed = TRUE
  )
  
  txt <- gsub(
    "\\s+",
    " ",
    txt
  )
  
  pattern <- paste0(
    "([12][0-9]{3}\\.[0-9]{2})",
    "\\s+",
    "([0-9]+,[0-9]+E[-+]?[0-9]+)"
  )
  
  matches <- gregexpr(
    pattern,
    txt,
    perl = TRUE
  )
  
  hits <- regmatches(
    txt,
    matches
  )[[1]]
  
  if (
    length(hits) == 0 ||
    identical(
      hits,
      character(0)
    )
  ) {
    return(NULL)
  }
  
  date_string <- sub(
    paste0(
      pattern,
      ".*"
    ),
    "\\1",
    hits,
    perl = TRUE
  )
  
  value_string <- sub(
    pattern,
    "\\2",
    hits,
    perl = TRUE
  )
  
  values <- suppressWarnings(
    as.numeric(
      gsub(
        ",",
        ".",
        value_string,
        fixed = TRUE
      )
    )
  )
  
  dates <- as.Date(
    paste0(
      date_string,
      ".01"
    ),
    format = "%Y.%m.%d"
  )
  
  data.frame(
    date = dates,
    igpdi_index = values,
    retrieval_method = "IPEADATA public series page",
    stringsAsFactors = FALSE
  )
}

validate_igp <- function(d) {
  
  if (
    is.null(d) ||
    !all(
      c(
        "date",
        "igpdi_index"
      ) %in%
      names(d)
    )
  ) {
    return(FALSE)
  }
  
  d <- d[
    !is.na(d$date) &
      is.finite(
        d$igpdi_index
      ),
    ,
    drop = FALSE
  ]
  
  d <- d[
    order(
      d$date
    ),
    ,
    drop = FALSE
  ]
  
  d <- d[
    !duplicated(
      d$date
    ),
    ,
    drop = FALSE
  ]
  
  sample <- d[
    d$date >= as.Date("1959-12-01") &
      d$date <= as.Date("1981-01-01"),
    ,
    drop = FALSE
  ]
  
  # Dec-1959 + 252 months 1960-1980 + Jan-1981 = 254 observations.
  if (nrow(sample) != 254) {
    return(FALSE)
  }
  
  # Public IPEADATA page validation points.
  checks <- data.frame(
    date = as.Date(
      c(
        "1968-01-01",
        "1970-12-01",
        "1972-12-01",
        "1980-12-01"
      )
    ),
    expected = c(
      2.2657e-11,
      3.9167e-11,
      5.4149e-11,
      1.1597e-09
    ),
    stringsAsFactors = FALSE
  )
  
  for (i in seq_len(nrow(checks))) {
    
    observed <- sample$igpdi_index[
      sample$date == checks$date[i]
    ]
    
    if (length(observed) != 1) {
      return(FALSE)
    }
    
    if (
      abs(
        observed -
        checks$expected[i]
      ) /
      abs(
        checks$expected[i]
      ) > 1e-4
    ) {
      return(FALSE)
    }
  }
  
  TRUE
}

igp_raw <- NULL
igp_source_used <- NA_character_

# 1) Prefer a previously validated local cache.
if (file.exists(igp_cache_file)) {
  
  cached <- tryCatch(
    read.csv(
      igp_cache_file,
      stringsAsFactors = FALSE,
      check.names = FALSE
    ),
    error = function(e) NULL
  )
  
  if (
    !is.null(cached) &&
    all(
      c(
        "date",
        "igpdi_index"
      ) %in%
      names(cached)
    )
  ) {
    
    cached$date <- as.Date(
      cached$date
    )
    
    cached$igpdi_index <- suppressWarnings(
      as.numeric(
        cached$igpdi_index
      )
    )
    
    if (validate_igp(cached)) {
      igp_raw <- cached
      igp_source_used <- "validated local IPEADATA cache"
    }
  }
}

# 2) Official OData API.
if (is.null(igp_raw)) {
  
  api_data <- parse_ipeadata_api()
  
  if (
    !is.null(api_data) &&
    validate_igp(api_data)
  ) {
    igp_raw <- api_data
    igp_source_used <- "IPEADATA OData API"
  }
}

# 3) Official public page fallback.
if (is.null(igp_raw)) {
  
  page_data <- parse_ipeadata_public_page()
  
  if (
    !is.null(page_data) &&
    validate_igp(page_data)
  ) {
    igp_raw <- page_data
    igp_source_used <- "IPEADATA public series page"
  }
}

if (is.null(igp_raw)) {
  stop(
    paste(
      "Could not retrieve or validate IPEADATA IGP-DI series",
      igp_series_code,
      ".",
      "Check internet access and rerun Script 010.",
      "Once successfully retrieved, the script will cache the validated",
      "1959-12 to 1981-01 data locally."
    )
  )
}

igp <- igp_raw[
  igp_raw$date >= as.Date("1959-12-01") &
    igp_raw$date <= as.Date("1981-01-01"),
  c(
    "date",
    "igpdi_index"
  ),
  drop = FALSE
]

igp <- igp[
  order(
    igp$date
  ),
  ,
  drop = FALSE
]

igp <- igp[
  !duplicated(
    igp$date
  ),
  ,
  drop = FALSE
]

igp$year <- as.integer(
  format(
    igp$date,
    "%Y"
  )
)

igp$month <- as.integer(
  format(
    igp$date,
    "%m"
  )
)

igp$gross_monthly_inflation <- c(
  NA_real_,
  igp$igpdi_index[-1] /
    igp$igpdi_index[-nrow(igp)]
)

igp$monthly_inflation <- with(
  igp,
  gross_monthly_inflation - 1
)

igp$retrieval_method <- igp_source_used

write.csv(
  igp,
  igp_cache_file,
  row.names = FALSE,
  na = ""
)

write.csv(
  igp,
  file.path(
    processed_dir,
    "igpdi_monthly_1959_1981.csv"
  ),
  row.names = FALSE,
  na = ""
)

# =============================================================================
# 8. CYSNE-STYLE MONTHLY INFLATION TAX / TRANSFERS
# =============================================================================

monthly_tax <- merge(
  money_monthly,
  igp[
    ,
    c(
      "date",
      "igpdi_index"
    )
  ],
  by = "date",
  all.x = TRUE,
  sort = TRUE
)

if (
  any(
    !is.finite(
      monthly_tax$igpdi_index
    )
  )
) {
  stop(
    "Missing IGP-DI values after merging with monetary aggregates."
  )
}

# Need P_{t+1}; append from the IGP series.
next_price <- data.frame(
  date = igp$date - 31,
  stringsAsFactors = FALSE
)

# Avoid using calendar-day subtraction for month alignment; build explicitly.
next_price <- data.frame(
  date = igp$date[-1],
  igpdi_index_next = igp$igpdi_index[-1],
  stringsAsFactors = FALSE
)

# Shift the NEXT month's date back to the current month using year/month logic.
next_price$current_year <- as.integer(
  format(
    next_price$date,
    "%Y"
  )
)

next_price$current_month <- as.integer(
  format(
    next_price$date,
    "%m"
  )
) - 1

roll_idx <- next_price$current_month == 0

next_price$current_month[
  roll_idx
] <- 12

next_price$current_year[
  roll_idx
] <- next_price$current_year[
  roll_idx
] - 1

next_price$current_date <- as.Date(
  sprintf(
    "%04d-%02d-01",
    next_price$current_year,
    next_price$current_month
  )
)

next_price <- next_price[
  ,
  c(
    "current_date",
    "igpdi_index_next"
  )
]

names(next_price)[
  names(next_price) == "current_date"
] <- "date"

monthly_tax <- merge(
  monthly_tax,
  next_price,
  by = "date",
  all.x = TRUE,
  sort = TRUE
)

if (
  any(
    !is.finite(
      monthly_tax$igpdi_index_next
    )
  )
) {
  stop(
    "Missing next-month IGP-DI value. Jan-1981 is required to compute Dec-1980 tax."
  )
}

monthly_tax$inflation_loss_factor <- with(
  monthly_tax,
  1 -
    igpdi_index /
    igpdi_index_next
)

monthly_tax$cysne_inflation_tax_m0_r_million <- with(
  monthly_tax,
  m0_r_million *
    inflation_loss_factor
)

monthly_tax$cysne_bank_transfer_r_million <- with(
  monthly_tax,
  bank_deposit_component_r_million *
    inflation_loss_factor
)

monthly_tax$cysne_total_m1_transfer_r_million <- with(
  monthly_tax,
  m1_r_million *
    inflation_loss_factor
)

monthly_tax$cysne_identity_error_r_million <- with(
  monthly_tax,
  cysne_total_m1_transfer_r_million -
    (
      cysne_inflation_tax_m0_r_million +
        cysne_bank_transfer_r_million
    )
)

if (
  max(
    abs(
      monthly_tax$cysne_identity_error_r_million
    ),
    na.rm = TRUE
  ) > 1e-18
) {
  stop(
    "Monthly Cysne identity TIT = II + TI failed."
  )
}

monthly_tax$timing_comparability <- ifelse(
  monthly_tax$year <= 1979,
  "Cysne-comparable: end-of-period monetary stock",
  paste(
    "1980 retained as diagnostic;",
    "Cysne uses monthly-average daily balances from 1980"
  )
)

write.csv(
  monthly_tax,
  file.path(
    processed_dir,
    "monthly_inflation_tax_1960_1980.csv"
  ),
  row.names = FALSE,
  na = ""
)

# =============================================================================
# 9. ANNUAL CYSNE RECONSTRUCTION
# =============================================================================

annual_tax_nominal <- aggregate(
  cbind(
    cysne_inflation_tax_m0_r_million,
    cysne_bank_transfer_r_million,
    cysne_total_m1_transfer_r_million
  ) ~ year,
  data = monthly_tax,
  FUN = sum,
  na.rm = TRUE
)

annual_tax <- merge(
  annual_tax_nominal,
  annual[
    ,
    c(
      "year",
      "nominal_gdp_r_million"
    )
  ],
  by = "year",
  all.x = TRUE,
  sort = TRUE
)

annual_tax$cysne_inflation_tax_m0_gdp <- with(
  annual_tax,
  cysne_inflation_tax_m0_r_million /
    nominal_gdp_r_million
)

annual_tax$cysne_bank_transfer_gdp <- with(
  annual_tax,
  cysne_bank_transfer_r_million /
    nominal_gdp_r_million
)

annual_tax$cysne_total_m1_transfer_gdp <- with(
  annual_tax,
  cysne_total_m1_transfer_r_million /
    nominal_gdp_r_million
)

annual_tax$timing_comparability <- ifelse(
  annual_tax$year <= 1979,
  "direct historical timing comparison",
  "1980 diagnostic only: Cysne uses monthly-average balances"
)

# =============================================================================
# 10. CYSNE & COIMBRA-LISBOA (2004) PUBLISHED REFERENCE TABLE
# =============================================================================
#
# Table 1 columns:
#   inflation
#   II/PIB  = inflation tax / GDP
#   TI/PIB  = transfer to commercial banks / GDP
#   TIT/PIB = total inflationary transfers / GDP
#
# Values are PERCENT OF GDP in the publication.
#

cysne_reference <- data.frame(
  year = 1960:1980,
  published_inflation_pct = c(
    30.6,
    47.7,
    51.4,
    81.3,
    91.9,
    34.5,
    38.2,
    24.9,
    25.5,
    20.1,
    19.3,
    19.5,
    15.7,
    15.5,
    34.5,
    29.4,
    46.3,
    38.8,
    40.8,
    77.2,
    110.2
  ),
  published_ii_gdp_pct = c(
    2.39,
    4.04,
    4.35,
    5.40,
    4.75,
    2.84,
    2.46,
    1.78,
    1.72,
    1.41,
    1.36,
    1.27,
    1.02,
    1.08,
    1.81,
    1.50,
    1.89,
    1.63,
    1.83,
    3.03,
    2.46
  ),
  published_ti_gdp_pct = c(
    2.17,
    3.21,
    3.28,
    3.63,
    3.09,
    2.02,
    1.67,
    1.26,
    1.34,
    1.22,
    1.30,
    1.26,
    1.04,
    1.32,
    2.14,
    2.06,
    2.48,
    1.58,
    1.63,
    2.48,
    3.81
  ),
  published_tit_gdp_pct = c(
    4.56,
    7.25,
    7.63,
    9.03,
    7.84,
    4.86,
    4.13,
    3.04,
    3.06,
    2.63,
    2.66,
    2.53,
    2.06,
    2.40,
    3.96,
    3.56,
    4.37,
    3.20,
    3.46,
    5.52,
    6.27
  ),
  source = rep(
    paste(
      "Cysne & Coimbra-Lisboa (2004),",
      "Table 1, Revista de Economia Politica 24(4)"
    ),
    21
  ),
  stringsAsFactors = FALSE
)

cysne_reference$published_ii_gdp <-
  cysne_reference$published_ii_gdp_pct / 100

cysne_reference$published_ti_gdp <-
  cysne_reference$published_ti_gdp_pct / 100

cysne_reference$published_tit_gdp <-
  cysne_reference$published_tit_gdp_pct / 100

write.csv(
  cysne_reference,
  file.path(
    historical_dir,
    "cysne_coimbra_lisboa_2004_reference_1960_1980.csv"
  ),
  row.names = FALSE,
  na = ""
)

annual_tax <- merge(
  annual_tax,
  cysne_reference[
    ,
    c(
      "year",
      "published_ii_gdp",
      "published_ti_gdp",
      "published_tit_gdp"
    )
  ],
  by = "year",
  all.x = TRUE,
  sort = TRUE
)

annual_tax$ii_difference_gdp <- with(
  annual_tax,
  cysne_inflation_tax_m0_gdp -
    published_ii_gdp
)

annual_tax$ti_difference_gdp <- with(
  annual_tax,
  cysne_bank_transfer_gdp -
    published_ti_gdp
)

annual_tax$tit_difference_gdp <- with(
  annual_tax,
  cysne_total_m1_transfer_gdp -
    published_tit_gdp
)

# The literature series uses some historical monetary definitions/timing that
# need not match the modern downloadable SGS series perfectly. Treat deviations
# as diagnostics, not as hard failures.
pre1980 <- annual_tax$year <= 1979

max_ii_diff_pre1980 <- max(
  abs(
    annual_tax$ii_difference_gdp[
      pre1980
    ]
  ),
  na.rm = TRUE
)

if (
  is.finite(max_ii_diff_pre1980) &&
  max_ii_diff_pre1980 > 0.01
) {
  warning(
    paste(
      "Reconstructed M0 inflation-tax/GDP differs from the published",
      "Cysne series by more than 1 percentage point in at least one pre-1980 year.",
      "This is a diagnostic warning, not a failure; inspect monetary concepts/timing."
    )
  )
}

write.csv(
  annual_tax,
  file.path(
    processed_dir,
    "annual_inflation_tax_reconstruction_1960_1980.csv"
  ),
  row.names = FALSE,
  na = ""
)

# =============================================================================
# 11. MAFHOLA FIGURES CROSS-CHECKS
# =============================================================================

# -----------------------------------------------------------------------------
# Figure 5b: rolling/figure seigniorage series.
# -----------------------------------------------------------------------------

fig5_raw <- readxl::read_excel(
  figures_file,
  sheet = "Figure 5b",
  col_names = FALSE
)

fig5 <- fig5_raw[
  4:nrow(fig5_raw),
  1:3
]

names(fig5) <- c(
  "month_label",
  "figure5b_seigniorage_pct_gdp",
  "figure5b_inflation_log"
)

fig5 <- fig5[
  !is.na(
    fig5$month_label
  ),
  ,
  drop = FALSE
]

fig5$month_label <- as.character(
  fig5$month_label
)

fig5$month <- month_number(
  fig5$month_label
)

fig5$year <- suppressWarnings(
  as.integer(
    sub(
      "^[A-Za-z]{3}-",
      "",
      fig5$month_label
    )
  )
)

fig5$figure5b_seigniorage_pct_gdp <- suppressWarnings(
  as.numeric(
    fig5$figure5b_seigniorage_pct_gdp
  )
)

fig5$figure5b_inflation_log <- suppressWarnings(
  as.numeric(
    fig5$figure5b_inflation_log
  )
)

fig5 <- fig5[
  is.finite(
    fig5$year
  ) &
    fig5$year >= 1960 &
    fig5$year <= 1980,
  ,
  drop = FALSE
]

fig5_december <- fig5[
  fig5$month == 12,
  c(
    "year",
    "figure5b_seigniorage_pct_gdp"
  ),
  drop = FALSE
]

fig5_december$figure5b_seigniorage_gdp <-
  fig5_december$figure5b_seigniorage_pct_gdp / 100

annual <- merge(
  annual,
  fig5_december[
    ,
    c(
      "year",
      "figure5b_seigniorage_gdp"
    )
  ],
  by = "year",
  all.x = TRUE,
  sort = TRUE
)

annual$figure5b_minus_annual_seigniorage <- with(
  annual,
  figure5b_seigniorage_gdp -
    mfhola_seigniorage_gdp
)

# Figure 5b is rounded for plotting, so allow 0.15 percentage point.
if (
  max(
    abs(
      annual$figure5b_minus_annual_seigniorage
    ),
    na.rm = TRUE
  ) > 0.0015
) {
  warning(
    paste(
      "MAFHOLA Figure 5b December seigniorage differs from the annual",
      "Calculations-sheet measure by more than 0.15 percentage point",
      "in at least one year."
    )
  )
}

# -----------------------------------------------------------------------------
# Figure 13dtsh: Bank of Brazil accounts versus M0 variation.
# -----------------------------------------------------------------------------

fig13_raw <- readxl::read_excel(
  figures_file,
  sheet = "Figure 13dtsh",
  col_names = FALSE
)

fig13 <- fig13_raw[
  4:nrow(fig13_raw),
  1:3
]

names(fig13) <- c(
  "year",
  "bb_accounts_variation_pct_gdp",
  "figure_variation_m0_pct_gdp"
)

fig13$year <- suppressWarnings(
  as.integer(
    fig13$year
  )
)

fig13$bb_accounts_variation_gdp <- suppressWarnings(
  as.numeric(
    fig13$bb_accounts_variation_pct_gdp
  )
) / 100

fig13$figure_variation_m0_gdp <- suppressWarnings(
  as.numeric(
    fig13$figure_variation_m0_pct_gdp
  )
) / 100

fig13 <- fig13[
  is.finite(
    fig13$year
  ) &
    fig13$year >= 1960 &
    fig13$year <= 1980,
  c(
    "year",
    "bb_accounts_variation_gdp",
    "figure_variation_m0_gdp"
  ),
  drop = FALSE
]

annual <- merge(
  annual,
  fig13,
  by = "year",
  all.x = TRUE,
  sort = TRUE
)

# =============================================================================
# 12. GOVERNMENT FINANCING IDENTITY / RESIDUAL
# =============================================================================
#
# Sources:
#   domestic debt financing
#   external debt financing
#   change in real monetary base
#   seigniorage
#
# Uses before residual:
#   interest on domestic debt
#   interest on external debt
#   primary deficit
#
# Residual transfer:
#
#   transfers_residual
#     = sources - known uses
#
# This follows the MAFHOLA accounting architecture and is retained as a
# historical residual rather than forced to zero.
#

annual$total_financing_sources_gdp <- with(
  annual,
  ifelse(
    is.finite(
      domestic_debt_financing_gdp
    ),
    domestic_debt_financing_gdp,
    0
  ) +
    ifelse(
      is.finite(
        external_debt_financing_gdp
      ),
      external_debt_financing_gdp,
      0
    ) +
    mfhola_real_monetary_base_change_gdp +
    mfhola_seigniorage_gdp
)

annual$known_uses_before_residual_gdp <- with(
  annual,
  ifelse(
    is.finite(
      interest_domestic_gdp
    ),
    interest_domestic_gdp,
    0
  ) +
    ifelse(
      is.finite(
        interest_external_gdp
      ),
      interest_external_gdp,
      0
    ) +
    primary_deficit_gdp
)

annual$transfers_residual_gdp <- with(
  annual,
  total_financing_sources_gdp -
    known_uses_before_residual_gdp
)

annual$financing_identity_error <- with(
  annual,
  total_financing_sources_gdp -
    (
      known_uses_before_residual_gdp +
        transfers_residual_gdp
    )
)

if (
  max(
    abs(
      annual$financing_identity_error
    ),
    na.rm = TRUE
  ) > 1e-12
) {
  stop(
    "Government financing identity residual construction failed."
  )
}

# =============================================================================
# 13. BUILD MASTER DATABASE
# =============================================================================

master <- merge(
  annual,
  annual_tax[
    ,
    c(
      "year",
      "cysne_inflation_tax_m0_gdp",
      "cysne_bank_transfer_gdp",
      "cysne_total_m1_transfer_gdp",
      "published_ii_gdp",
      "published_ti_gdp",
      "published_tit_gdp",
      "ii_difference_gdp",
      "ti_difference_gdp",
      "tit_difference_gdp",
      "timing_comparability"
    )
  ],
  by = "year",
  all.x = TRUE,
  sort = TRUE
)

master$baseline_1968_1972_flag <- with(
  master,
  year >= 1968 &
    year <= 1972
)

master$post_oil_1973_1980_flag <- with(
  master,
  year >= 1973 &
    year <= 1980
)

write.csv(
  master,
  file.path(
    processed_dir,
    "brazil_monetary_financing_master_1960_1980.csv"
  ),
  row.names = FALSE,
  na = ""
)

write.csv(
  annual,
  file.path(
    processed_dir,
    "mfhola_monetary_financing_1960_1980.csv"
  ),
  row.names = FALSE,
  na = ""
)

# =============================================================================
# 14. DATA-QUALITY FLAGS
# =============================================================================

quality <- data.frame(
  year = master$year,
  bcb_m0_matches_mfhola = abs(
    master$m0_source_relative_error
  ) <= 1e-10,
  mfhola_real_base_reproduced = abs(
    master$real_m0_reconstruction_error
  ) <= 1e-12,
  mfhola_seigniorage_reproduced = abs(
    master$seigniorage_reconstruction_error
  ) <= 1e-12,
  mfhola_money_identity_ok = abs(
    master$mfhola_money_financing_identity_error
  ) <= 1e-12,
  model_money_identity_ok = ifelse(
    is.finite(
      master$model_identity_error
    ),
    abs(
      master$model_identity_error
    ) <= 1e-12,
    NA
  ),
  cysne_ii_difference_gdp = master$ii_difference_gdp,
  cysne_tit_difference_gdp = master$tit_difference_gdp,
  cysne_exact_timing_comparison = master$year <= 1979,
  financing_identity_error = master$financing_identity_error,
  stringsAsFactors = FALSE
)

write.csv(
  quality,
  file.path(
    processed_dir,
    "monetary_financing_data_quality_flags.csv"
  ),
  row.names = FALSE,
  na = ""
)

# =============================================================================
# 15. SOURCE REGISTRY
# =============================================================================

source_registry <- data.frame(
  source_id = c(
    "BCB_SGS_1788",
    "BCB_SGS_1827",
    "IPEADATA_IGPDI",
    "MAFHOLA_BUDGET_ACCOUNTING",
    "MAFHOLA_FIGURES",
    "BCB_MONETARY_STANDARDS",
    "CYSNE_COIMBRA_LISBOA_2004"
  ),
  source_type = c(
    "downloaded CSV",
    "downloaded CSV",
    "official online series + local cache",
    "downloaded workbook",
    "downloaded workbook",
    "official BCB reference PDF",
    "audited manual transcription of published table"
  ),
  file_or_url = c(
    m0_file,
    m1_file,
    igp_api_url,
    budget_file,
    figures_file,
    ifelse(
      is.na(currency_history_file),
      "not archived locally",
      currency_history_file
    ),
    "https://www.scielo.br/j/rep/a/fFLPSd4bLmm45CZYQYQbQ4R/?format=pdf&lang=pt"
  ),
  coverage_used = c(
    "1960-1980 monthly",
    "1960-1980 monthly",
    "1959-12 through 1981-01 monthly",
    "1960-1980 annual",
    "1960-1980 relevant figure series",
    "currency reforms relevant to 1960-1980",
    "1960-1980 published reference rows"
  ),
  role = c(
    "baseline monetary-base source",
    "M1 / banking-system robustness source",
    "monthly price level for inflation-tax reconstruction",
    "annual government budget accounting and GDP",
    "MAFHOLA figure/Bank-of-Brazil cross-checks",
    "currency redenomination normalization",
    "external validation of inflation-tax reconstruction"
  ),
  md5_if_local = c(
    safe_md5(m0_file),
    safe_md5(m1_file),
    safe_md5(igp_cache_file),
    safe_md5(budget_file),
    safe_md5(figures_file),
    safe_md5(currency_history_file),
    safe_md5(
      file.path(
        historical_dir,
        "cysne_coimbra_lisboa_2004_reference_1960_1980.csv"
      )
    )
  ),
  notes = c(
    paste(
      "BCB SGS 1788; raw values are thousands of local currency units.",
      "Normalized across Feb-1967 redenomination."
    ),
    "BCB SGS 1827 historical M1.",
    paste(
      "Series IGP12_IGPDI12, IPEADATA id 33593, source FGV.",
      "Official page/API validation points embedded in Script 010."
    ),
    paste(
      "Reproduces real monetary-base change and seigniorage formulas",
      "from Calculations sheet."
    ),
    paste(
      "Figure 5b seigniorage cross-check;",
      "Figure 13dtsh Bank of Brazil accounts diagnostic."
    ),
    paste(
      "Cr$1,000=NCr$1 in Feb-1967 monthly data;",
      "NCr$1=Cr$1 in May-1970 without rescaling."
    ),
    paste(
      "Published II, TI and TIT ratios used as validation only;",
      "not substituted for project calculations."
    )
  ),
  stringsAsFactors = FALSE
)

write.csv(
  source_registry,
  file.path(
    historical_dir,
    "source_registry.csv"
  ),
  row.names = FALSE,
  na = ""
)

# =============================================================================
# 16. DESCRIPTIVE PERIOD STATISTICS
# =============================================================================

baseline <- master[
  master$baseline_1968_1972_flag,
  ,
  drop = FALSE
]

post_oil <- master[
  master$post_oil_1973_1980_flag,
  ,
  drop = FALSE
]

period_summary <- data.frame(
  period = c(
    "1968-1972",
    "1973-1980"
  ),
  mean_real_m0_change_gdp = c(
    mean(
      baseline$mfhola_real_monetary_base_change_gdp,
      na.rm = TRUE
    ),
    mean(
      post_oil$mfhola_real_monetary_base_change_gdp,
      na.rm = TRUE
    )
  ),
  mean_mfhola_seigniorage_gdp = c(
    mean(
      baseline$mfhola_seigniorage_gdp,
      na.rm = TRUE
    ),
    mean(
      post_oil$mfhola_seigniorage_gdp,
      na.rm = TRUE
    )
  ),
  mean_total_money_financing_gdp = c(
    mean(
      baseline$mfhola_total_money_financing_gdp,
      na.rm = TRUE
    ),
    mean(
      post_oil$mfhola_total_money_financing_gdp,
      na.rm = TRUE
    )
  ),
  mean_model_pure_inflation_tax_gdp = c(
    mean(
      baseline$model_pure_inflation_tax_gdp,
      na.rm = TRUE
    ),
    mean(
      post_oil$model_pure_inflation_tax_gdp,
      na.rm = TRUE
    )
  ),
  mean_cysne_reconstructed_ii_gdp = c(
    mean(
      baseline$cysne_inflation_tax_m0_gdp,
      na.rm = TRUE
    ),
    mean(
      post_oil$cysne_inflation_tax_m0_gdp,
      na.rm = TRUE
    )
  ),
  stringsAsFactors = FALSE
)

write.csv(
  period_summary,
  file.path(
    processed_dir,
    "monetary_financing_period_summary.csv"
  ),
  row.names = FALSE,
  na = ""
)

# =============================================================================
# 17. DOCUMENTATION
# =============================================================================

baseline_seigniorage_mean <- mean(
  baseline$mfhola_seigniorage_gdp,
  na.rm = TRUE
)

baseline_real_base_change_mean <- mean(
  baseline$mfhola_real_monetary_base_change_gdp,
  na.rm = TRUE
)

baseline_total_money_financing_mean <- mean(
  baseline$mfhola_total_money_financing_gdp,
  na.rm = TRUE
)

baseline_model_inflation_tax_mean <- mean(
  baseline$model_pure_inflation_tax_gdp,
  na.rm = TRUE
)

documentation <- c(
  "# Seigniorage and monetary-financing database methodology",
  "",
  "## Script role",
  "",
  "Script 010 is a source/database builder. It does not choose a final DSGE seigniorage parameter and does not modify the registry or Dynare model.",
  "",
  "## Monetary-base source and currency normalization",
  "",
  "BCB SGS 1788 and historical M1 SGS 1827 are monthly series reported in thousands of the contemporaneous local currency.",
  "",
  "The February 1967 monthly observations are already expressed in Cruzeiro Novo. The script therefore converts observations through January 1967 using the old-Cruzeiro scale and observations from February 1967 onward using the post-redenomination scale.",
  "",
  "The May 1970 change from Cruzeiro Novo to Cruzeiro is a name change at one-for-one parity and therefore introduces no additional scaling.",
  "",
  "The normalized December monetary-base observations are required to reproduce the annual monetary-base series in the MAFHOLA workbook.",
  "",
  "## MAFHOLA annual accounting",
  "",
  "Script 010 reproduces the workbook's annual accounting formulas exactly:",
  "",
  "m_t = M_t / (P_eop_t * Y_t)",
  "",
  "Delta m_t = m_t - m_{t-1}",
  "",
  "MF_t = (M_t - M_{t-1}) / (P_avg_t * Y_t)",
  "",
  "SEIG_t = MF_t - Delta m_t.",
  "",
  paste0(
    "For 1968-1972 the descriptive mean MAFHOLA seigniorage component is ",
    sprintf("%.12f", baseline_seigniorage_mean),
    " of GDP."
  ),
  "",
  paste0(
    "The descriptive mean change in the real monetary-base/output ratio is ",
    sprintf("%.12f", baseline_real_base_change_mean),
    "."
  ),
  "",
  paste0(
    "Therefore descriptive total monetary financing is ",
    sprintf("%.12f", baseline_total_money_financing_mean),
    " of GDP."
  ),
  "",
  "These are database diagnostics only. Script 10 must decide which structural object is appropriate for the DSGE.",
  "",
  "## Model-consistent decomposition",
  "",
  "A separate end-of-period identity decomposes monetary financing into change in real balances, real-growth dilution and pure inflation taxation.",
  "",
  paste0(
    "The 1968-1972 descriptive mean pure-inflation-tax component from this model identity is ",
    sprintf("%.12f", baseline_model_inflation_tax_mean),
    " of GDP."
  ),
  "",
  "This object is not identical to the MAFHOLA seigniorage measure because MAFHOLA values nominal issuance using the average annual price while the model identity uses end-of-period stock accounting.",
  "",
  "## Cysne-Coimbra-Lisboa monthly reconstruction",
  "",
  "For monetary aggregate A_t, the monthly inflationary transfer is:",
  "",
  "transfer_t = A_t * (1 - P_t/P_{t+1}).",
  "",
  "A=M0 gives the inflation tax; A=M1-M0 gives the commercial-bank transfer; A=M1 gives total inflationary transfers.",
  "",
  "Monthly values are summed within each year and divided by annual nominal GDP.",
  "",
  "The published 1960-1980 Cysne-Coimbra-Lisboa Table 1 is stored as an independent reference series. Differences are diagnostics rather than forced equalities because historical definitions and monthly timing are not identical in every year.",
  "",
  "## IPEADATA IGP-DI",
  "",
  paste0(
    "The official IPEADATA series ",
    igp_series_code,
    " is retrieved online when no validated local cache exists. "
  ),
  "",
  "The script retains December 1959 through January 1981 so that all monthly 1960-1980 inflation-tax observations have the necessary next-month price level.",
  "",
  "## Banco do Brasil",
  "",
  "MAFHOLA Figure 13dtsh is retained as a diagnostic for changes in Bank of Brazil accounts and monetary-base variation. These quasi-fiscal/accounting flows are not converted into a structural parameter in Script 010.",
  "",
  "## Deferred Script-10 decision",
  "",
  "Before calibrating Script 10, the project must explicitly compare possible government/household budget constraints.",
  "",
  "At minimum Script 10 must decide between:",
  "",
  "1. Explicit money in the budget constraint, where money issuance is endogenous and a steady-state money/output ratio may be the primitive calibration;",
  "2. A reduced-form monetary-financing/seigniorage flow in the government budget constraint;",
  "3. Whether pure inflation tax is a decomposition/diagnostic or a separately modelled object.",
  "",
  "The full DSGE specification must be reviewed again after all parameter-estimation stages are complete.",
  ""
)

writeLines(
  documentation,
  file.path(
    docs_dir,
    "seigniorage_monetary_financing_database_methodology.md"
  )
)

# =============================================================================
# 18. CONSOLE REPORT
# =============================================================================

cat(
  "\n============================================================\n"
)

cat(
  "SCRIPT 010: SEIGNIORAGE / MONETARY-FINANCING DATABASE COMPLETE\n"
)

cat(
  "============================================================\n\n"
)

cat(
  "No DSGE seigniorage parameter has been calibrated.\n"
)

cat(
  "Registry NOT modified. Dynare NOT modified.\n\n"
)

cat(
  "IGP-DI source used: ",
  igp_source_used,
  "\n\n",
  sep = ""
)

cat(
  "------------------------------------------------------------\n"
)

cat(
  "CURRENCY NORMALIZATION CHECK\n"
)

cat(
  "------------------------------------------------------------\n"
)

cat(
  sprintf(
    "Normalized Feb-1967 / Jan-1967 M0 ratio = %.8f\n",
    redenomination_ratio
  )
)

cat(
  "BCB December M0 reproduces MAFHOLA annual monetary base.\n"
)

cat(
  "\n------------------------------------------------------------\n"
)

cat(
  "1968-1972 MAFHOLA MONETARY-FINANCING ACCOUNTING\n"
)

cat(
  "------------------------------------------------------------\n"
)

print(
  baseline[
    ,
    c(
      "year",
      "mfhola_real_monetary_base_change_gdp",
      "mfhola_seigniorage_gdp",
      "mfhola_total_money_financing_gdp",
      "primary_deficit_gdp"
    )
  ],
  row.names = FALSE,
  digits = 12
)

cat(
  "\n1968-1972 descriptive means:\n"
)

cat(
  sprintf(
    " real monetary-base change / GDP = %.12f\n",
    baseline_real_base_change_mean
  )
)

cat(
  sprintf(
    " MAFHOLA seigniorage / GDP       = %.12f\n",
    baseline_seigniorage_mean
  )
)

cat(
  sprintf(
    " total monetary financing / GDP  = %.12f\n",
    baseline_total_money_financing_mean
  )
)

cat(
  "\n------------------------------------------------------------\n"
)

cat(
  "1968-1972 MODEL-CONSISTENT DECOMPOSITION\n"
)

cat(
  "------------------------------------------------------------\n"
)

print(
  baseline[
    ,
    c(
      "year",
      "model_delta_m_gdp",
      "model_growth_dilution_gdp",
      "model_pure_inflation_tax_gdp",
      "model_money_financing_gdp"
    )
  ],
  row.names = FALSE,
  digits = 12
)

cat(
  "\n------------------------------------------------------------\n"
)

cat(
  "1968-1972 CYSNE MONTHLY INFLATION-TAX RECONSTRUCTION\n"
)

cat(
  "------------------------------------------------------------\n"
)

print(
  baseline[
    ,
    c(
      "year",
      "cysne_inflation_tax_m0_gdp",
      "published_ii_gdp",
      "ii_difference_gdp",
      "cysne_bank_transfer_gdp",
      "cysne_total_m1_transfer_gdp"
    )
  ],
  row.names = FALSE,
  digits = 12
)

cat(
  "\n------------------------------------------------------------\n"
)

cat(
  "PERIOD COMPARISON\n"
)

cat(
  "------------------------------------------------------------\n"
)

print(
  period_summary,
  row.names = FALSE,
  digits = 12
)

cat(
  "\n------------------------------------------------------------\n"
)

cat(
  "FILES CREATED\n"
)

cat(
  "------------------------------------------------------------\n"
)

cat(
  " - data/raw/historical_monetary_financing/ipeadata_igpdi_monthly_1959_1981.csv\n"
)

cat(
  " - data/raw/historical_monetary_financing/cysne_coimbra_lisboa_2004_reference_1960_1980.csv\n"
)

cat(
  " - data/raw/historical_monetary_financing/source_registry.csv\n"
)

cat(
  " - data/processed/monetary_aggregates_monthly_1960_1980.csv\n"
)

cat(
  " - data/processed/igpdi_monthly_1959_1981.csv\n"
)

cat(
  " - data/processed/monthly_inflation_tax_1960_1980.csv\n"
)

cat(
  " - data/processed/annual_inflation_tax_reconstruction_1960_1980.csv\n"
)

cat(
  " - data/processed/mfhola_monetary_financing_1960_1980.csv\n"
)

cat(
  " - data/processed/monetary_financing_model_decomposition_1961_1980.csv\n"
)

cat(
  " - data/processed/brazil_monetary_financing_master_1960_1980.csv\n"
)

cat(
  " - data/processed/monetary_financing_data_quality_flags.csv\n"
)

cat(
  " - data/processed/monetary_financing_period_summary.csv\n"
)

cat(
  " - docs/seigniorage_monetary_financing_database_methodology.md\n"
)

cat(
  "\nIMPORTANT NEXT STEP\n"
)

cat(
  paste(
    "Review the three distinct monetary-fiscal measures:",
    "(1) MAFHOLA seigniorage/accounting,",
    "(2) model-consistent pure inflation tax, and",
    "(3) Cysne monthly inflation tax.",
    "Only after that should Script 10 decide the budget-constraint architecture",
    "and the model-facing parameter(s)."
  )
)

cat(
  "\n\n============================================================\n"
)
