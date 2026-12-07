# =============================================================================
# 009_build_domestic_debt_database.R
# =============================================================================
#
# PURPOSE
# -------
# Build the historical domestic/internal public-debt database used by the
# Brazilian DSGE project.
#
# This is a DATABASE / SOURCE-CONSTRUCTION script only.
#
# It does NOT:
#   - calibrate bbar;
#   - calibrate rdom_ss;
#   - choose a final domestic-debt definition for the Dynare model;
#   - update docs/parameter_registry.csv;
#   - modify the Dynare .mod file;
#   - calibrate seigniorage.
#
# Script 09 will perform parameter calibration after the source concepts and
# historical series produced here have been reviewed.
#
# CORE SOURCES
# ------------
# 1) Ayres, Garcia, Guillen & Kehoe / MAFHOLA Brazil Budget Accounting workbook
#    Uploaded file:
#      BrazilBudgetAccouting.xlsx
#
#    For the 1960-1981 period, their domestic-debt concept is the consolidated
#    stock assembled from:
#      - federal government debt securities outside the Central Bank;
#      - state and municipal debt securities;
#      - divida publica fundada.
#
#    The workbook's "Data" sheet reports domestic debt as percent of GDP.
#
# 2) Tesouro Nacional, "Divida Publica: a experiencia brasileira",
#    Statistical Appendix, Table A.4.3:
#      Divida Publica Federal Interna em Poder do Publico, 1970-2008.
#
#    This is a NARROWER federal/public-held debt concept than the MAFHOLA
#    consolidated domestic-debt concept. It is used here primarily for:
#      - instrument composition;
#      - ORTN/OTN-indexed-security versus LTN shares;
#      - historical cross-checks.
#
#    IMPORTANT:
#      The retrospective Treasury table labels its indexed-security column
#      "OTN". For the Paper-I years 1970-1980, the historical instrument was
#      the ORTN-era indexed Treasury security. We preserve the source's printed
#      label and separately record the historical interpretation. We do not
#      silently rewrite the source.
#
# 3) Donald Syvrud (1972),
#    "Estrutura e politica de juros no Brasil - 1960/70",
#    Revista Brasileira de Economia 26(1).
#
#    Tables 3 and 4 provide nominal and real returns to ORTN investors.
#
# 4) World Bank (1976), Brazil: Appraisal of a Development Banking Project,
#    Report 932a-BR, Annex 7.
#
#    Annex 7 reports:
#      - average yearly ORTN yields, 1970-1974;
#      - average yearly LTN yields, 1971-1974;
#      - year-end price inflation, 1970-1974.
#
#    Footnotes identify:
#      - ORTN as two-year securities with 5% coupon plus monetary correction;
#      - LTN as three-month Treasury bills reinvested.
#
# OUTPUT ARCHITECTURE
# -------------------
# Raw/audited transcriptions:
#   data/raw/historical_domestic_debt/
#     source_registry.csv
#     tesouro_a4_3_federal_internal_debt_public_1970_1980.csv
#     syvrud_1972_ortn_returns_1965_1970.csv
#     world_bank_1976_annex7_government_security_yields_1970_1974.csv
#
# Processed:
#   data/processed/
#     mfhola_domestic_debt_1960_1980.csv
#     domestic_debt_instrument_composition_1970_1980.csv
#     domestic_debt_return_inputs_1965_1974.csv
#     domestic_debt_return_bridge_1965_1974.csv
#     brazil_domestic_debt_master_1960_1980.csv
#     domestic_debt_data_quality_flags.csv
#
# Documentation:
#   docs/domestic_debt_database_methodology.md
#
# DESIGN PRINCIPLES
# -----------------
# - Preserve source concepts separately.
# - Do not splice conceptually different debt stocks silently.
# - Do not infer an interest rate by dividing MAFHOLA interest payments by
#   MAFHOLA debt stock for 1960-1981: the authors explicitly warn that those
#   series originate from different source constructions.
# - Keep market-yield evidence separate from fiscal interest-payment accounting.
# - Preserve information relevant to later Script 10 (seigniorage / financing
#   mix) conceptually, but do not calibrate seigniorage here.
#
# =============================================================================

rm(list = ls())

options(stringsAsFactors = FALSE)

# =============================================================================
# 0. PACKAGE CHECK
# =============================================================================

if (!requireNamespace("readxl", quietly = TRUE)) {
  stop(
    "Package 'readxl' is required by Script 009.\n",
    "Install it once with: install.packages('readxl')"
  )
}

# =============================================================================
# 1. DIRECTORIES
# =============================================================================

raw_dir <- file.path("data", "raw")

historical_dir <- file.path(
  raw_dir,
  "historical_domestic_debt"
)

source_pdf_dir <- file.path(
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
  source_pdf_dir,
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

finite_numeric <- function(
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

safe_md5 <- function(path) {
  
  if (!file.exists(path)) {
    return(NA_character_)
  }
  
  unname(
    tools::md5sum(path)
  )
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

assert_close <- function(
    observed,
    expected,
    tolerance,
    label
) {
  
  if (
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
# 3. LOCATE MAFHOLA WORKBOOK
# =============================================================================

mfhola_candidates <- c(
  file.path(
    historical_dir,
    "BrazilBudgetAccouting.xlsx"
  ),
  file.path(
    raw_dir,
    "BrazilBudgetAccouting.xlsx"
  ),
  "BrazilBudgetAccouting.xlsx"
)

mfhola_file <- find_existing_file(
  mfhola_candidates,
  required = TRUE,
  label = "MAFHOLA BrazilBudgetAccouting.xlsx workbook"
)

message(
  "MAFHOLA workbook found: ",
  mfhola_file
)

# Optional archival source PDFs.
# They are NOT required to execute the script because the relevant historical
# tables are transcribed below with source/table/page metadata.

syvrud_pdf <- find_existing_file(
  c(
    file.path(
      source_pdf_dir,
      "admin,+Estrutura+e+politica+de+juros+no+Brasil+-+1960-70.pdf"
    ),
    file.path(
      source_pdf_dir,
      "admin,+Estrutura+e+política+de+juros+no+Brasil+-+1960-70.pdf"
    ),
    file.path(
      raw_dir,
      "admin,+Estrutura+e+politica+de+juros+no+Brasil+-+1960-70.pdf"
    ),
    file.path(
      raw_dir,
      "admin,+Estrutura+e+política+de+juros+no+Brasil+-+1960-70.pdf"
    )
  ),
  required = FALSE
)

world_bank_pdf <- find_existing_file(
  c(
    file.path(
      source_pdf_dir,
      "World bank - multi-page.pdf"
    ),
    file.path(
      raw_dir,
      "World bank - multi-page.pdf"
    )
  ),
  required = FALSE
)

tesouro_pdf <- find_existing_file(
  c(
    file.path(
      source_pdf_dir,
      "24-Anexo_Estatistico.pdf"
    ),
    file.path(
      raw_dir,
      "24-Anexo_Estatistico.pdf"
    )
  ),
  required = FALSE
)

# =============================================================================
# 4. EXTRACT MAFHOLA DOMESTIC-DEBT SERIES
# =============================================================================

mfhola_raw <- readxl::read_excel(
  mfhola_file,
  sheet = "Data"
)

year_col <- find_column(
  mfhola_raw,
  "year",
  "MAFHOLA year column"
)

nominal_gdp_col <- find_column(
  mfhola_raw,
  "nominal gdp",
  "MAFHOLA nominal GDP"
)

inflation_col <- find_column(
  mfhola_raw,
  "inflation rate",
  "MAFHOLA inflation rate"
)

total_debt_col <- find_column(
  mfhola_raw,
  "total debt",
  "MAFHOLA total debt"
)

external_debt_col <- find_column(
  mfhola_raw,
  "external debt",
  "MAFHOLA external debt"
)

domestic_debt_col <- find_column(
  mfhola_raw,
  "domestic debt",
  "MAFHOLA domestic debt"
)

interest_domestic_col <- find_column(
  mfhola_raw,
  "interest on domestic debt",
  "MAFHOLA interest on domestic debt"
)

monetary_base_col <- find_column(
  mfhola_raw,
  "monetary base",
  "MAFHOLA monetary base"
)

mfhola <- data.frame(
  year = as.integer(
    mfhola_raw[[year_col]]
  ),
  mfhola_nominal_gdp_source_units = suppressWarnings(
    as.numeric(
      mfhola_raw[[nominal_gdp_col]]
    )
  ),
  mfhola_inflation_pct = suppressWarnings(
    as.numeric(
      mfhola_raw[[inflation_col]]
    )
  ),
  mfhola_total_debt_gdp_pct = suppressWarnings(
    as.numeric(
      mfhola_raw[[total_debt_col]]
    )
  ),
  mfhola_external_debt_gdp_pct = suppressWarnings(
    as.numeric(
      mfhola_raw[[external_debt_col]]
    )
  ),
  mfhola_domestic_debt_gdp_pct = suppressWarnings(
    as.numeric(
      mfhola_raw[[domestic_debt_col]]
    )
  ),
  mfhola_interest_domestic_debt_gdp_pct = suppressWarnings(
    as.numeric(
      mfhola_raw[[interest_domestic_col]]
    )
  ),
  mfhola_monetary_base_source_units = suppressWarnings(
    as.numeric(
      mfhola_raw[[monetary_base_col]]
    )
  ),
  stringsAsFactors = FALSE
)

mfhola <- mfhola[
  !is.na(mfhola$year) &
    mfhola$year >= 1960 &
    mfhola$year <= 1980,
  ,
  drop = FALSE
]

mfhola <- mfhola[
  order(mfhola$year),
  ,
  drop = FALSE
]

row.names(mfhola) <- NULL

if (!identical(
  mfhola$year,
  1960:1980
)) {
  stop(
    "MAFHOLA extraction must contain exactly annual observations 1960-1980."
  )
}

# Deterministic source-value checks.
mfhola_1968 <- mfhola[
  mfhola$year == 1968,
  ,
  drop = FALSE
]

mfhola_1972 <- mfhola[
  mfhola$year == 1972,
  ,
  drop = FALSE
]

assert_close(
  mfhola_1968$mfhola_domestic_debt_gdp_pct,
  2.778486338595698,
  1e-10,
  "MAFHOLA 1968 domestic debt/GDP"
)

assert_close(
  mfhola_1972$mfhola_domestic_debt_gdp_pct,
  6.614587523195537,
  1e-10,
  "MAFHOLA 1972 domestic debt/GDP"
)

# Accounting identity check where total and external debt are available.
mfhola$mfhola_total_debt_identity_error_pct <- with(
  mfhola,
  mfhola_total_debt_gdp_pct -
    (
      mfhola_external_debt_gdp_pct +
        mfhola_domestic_debt_gdp_pct
    )
)

identity_rows <- which(
  is.finite(
    mfhola$mfhola_total_debt_gdp_pct
  ) &
    is.finite(
      mfhola$mfhola_external_debt_gdp_pct
    ) &
    is.finite(
      mfhola$mfhola_domestic_debt_gdp_pct
    )
)

if (
  length(identity_rows) > 0 &&
  max(
    abs(
      mfhola$mfhola_total_debt_identity_error_pct[
        identity_rows
      ]
    ),
    na.rm = TRUE
  ) > 1e-8
) {
  warning(
    "MAFHOLA total debt != external + domestic debt for one or more rows. ",
    "See the data-quality output."
  )
}

write.csv(
  mfhola,
  file.path(
    processed_dir,
    "mfhola_domestic_debt_1960_1980.csv"
  ),
  row.names = FALSE,
  na = ""
)

# =============================================================================
# 5. TESOURO TABLE A.4.3 — FEDERAL INTERNAL DEBT HELD BY THE PUBLIC
# =============================================================================
#
# Source table:
#   Divida Publica: a experiencia brasileira
#   Statistical Appendix
#   Table A.4.3
#   "Divida Publica Federal Interna em Poder do Publico - 1970 a 2008"
#
# For 1970-1980 the source reports values in Cr$ millions.
#
# The table's printed indexed-security heading is "OTN".
# We preserve that label in the raw transcription. For historical Paper-I
# interpretation, 1970-1980 belongs to the ORTN-era indexed-security regime.

tesouro <- data.frame(
  year = 1970:1980,
  indexed_security_reported_label = rep(
    "OTN",
    11
  ),
  indexed_security_stock_cr_million = c(
    9389,
    11511,
    15892,
    20804,
    32969,
    58432,
    80945,
    97386,
    151811,
    233384,
    448157
  ),
  ltn_stock_cr_million = c(
    496,
    2070,
    8054,
    12612,
    14404,
    22136,
    64750,
    106179,
    161940,
    163853,
    172773
  ),
  federal_internal_debt_public_total_cr_million = c(
    9885,
    13581,
    23946,
    33416,
    47373,
    80568,
    145695,
    203565,
    313751,
    397237,
    620930
  ),
  historical_interpretation = rep(
    paste(
      "Source table prints OTN;",
      "Paper-I years are interpreted as the ORTN-era indexed Treasury-security lineage."
    ),
    11
  ),
  source_table = rep(
    "Tesouro Nacional statistical appendix, Table A.4.3",
    11
  ),
  stringsAsFactors = FALSE
)

tesouro$component_identity_error_cr_million <- with(
  tesouro,
  federal_internal_debt_public_total_cr_million -
    (
      indexed_security_stock_cr_million +
        ltn_stock_cr_million
    )
)

if (
  any(
    tesouro$component_identity_error_cr_million != 0
  )
) {
  stop(
    "Tesouro A.4.3 transcription fails indexed-security + LTN = total identity."
  )
}

tesouro$indexed_security_share <- with(
  tesouro,
  indexed_security_stock_cr_million /
    federal_internal_debt_public_total_cr_million
)

tesouro$ltn_share <- with(
  tesouro,
  ltn_stock_cr_million /
    federal_internal_debt_public_total_cr_million
)

assert_close(
  tesouro$ltn_share[
    tesouro$year == 1972
  ],
  8054 / 23946,
  1e-12,
  "Tesouro 1972 LTN share"
)

tesouro_raw_file <- file.path(
  historical_dir,
  "tesouro_a4_3_federal_internal_debt_public_1970_1980.csv"
)

write.csv(
  tesouro,
  tesouro_raw_file,
  row.names = FALSE,
  na = ""
)

write.csv(
  tesouro[
    ,
    c(
      "year",
      "indexed_security_stock_cr_million",
      "ltn_stock_cr_million",
      "federal_internal_debt_public_total_cr_million",
      "indexed_security_share",
      "ltn_share",
      "historical_interpretation"
    )
  ],
  file.path(
    processed_dir,
    "domestic_debt_instrument_composition_1970_1980.csv"
  ),
  row.names = FALSE,
  na = ""
)

# =============================================================================
# 6. SYVRUD (1972) — ORTN INVESTOR RETURNS
# =============================================================================
#
# Table 3:
#   nominal annual return to ORTN investors.
#
# Table 4:
#   real annual return to ORTN investors.
#
# 1970 observation is reported through May and should NOT be treated as a
# full-year observation when a full-year alternative is available.

syvrud <- data.frame(
  year = 1965:1970,
  ortn_nominal_return_pct = c(
    53.8,
    46.4,
    30.1,
    30.8,
    22.9,
    22.8
  ),
  ortn_real_return_pct = c(
    -1.9,
    6.1,
    1.4,
    5.3,
    1.7,
    2.0
  ),
  coverage = c(
    "annual",
    "annual",
    "annual",
    "annual",
    "annual",
    "through_May"
  ),
  source_table_nominal = rep(
    "Syvrud (1972), Table 3",
    6
  ),
  source_table_real = rep(
    "Syvrud (1972), Table 4",
    6
  ),
  stringsAsFactors = FALSE
)

assert_close(
  syvrud$ortn_real_return_pct[
    syvrud$year == 1968
  ],
  5.3,
  1e-12,
  "Syvrud 1968 real ORTN return"
)

assert_close(
  syvrud$ortn_real_return_pct[
    syvrud$year == 1969
  ],
  1.7,
  1e-12,
  "Syvrud 1969 real ORTN return"
)

syvrud_raw_file <- file.path(
  historical_dir,
  "syvrud_1972_ortn_returns_1965_1970.csv"
)

write.csv(
  syvrud,
  syvrud_raw_file,
  row.names = FALSE,
  na = ""
)

# =============================================================================
# 7. WORLD BANK (1976) ANNEX 7 — ORTN / LTN YIELDS
# =============================================================================

world_bank <- data.frame(
  year = 1970:1974,
  ortn_nominal_yield_pct = c(
    24.0,
    27.1,
    19.6,
    17.1,
    39.5
  ),
  ltn_nominal_yield_pct = c(
    NA,
    24.3,
    21.1,
    17.6,
    19.4
  ),
  price_inflation_pct = c(
    19.3,
    19.5,
    15.7,
    15.5,
    34.5
  ),
  ortn_definition = rep(
    "Two-year ORTN with 5% coupon interest plus monetary correction",
    5
  ),
  ltn_definition = rep(
    "Three-month LTN reinvested",
    5
  ),
  source = rep(
    "World Bank (1976), Report 932a-BR, Annex 7; source in annex: Central Bank",
    5
  ),
  stringsAsFactors = FALSE
)

world_bank$ortn_real_return_fisher <- with(
  world_bank,
  (
    1 +
      ortn_nominal_yield_pct / 100
  ) /
    (
      1 +
        price_inflation_pct / 100
    ) -
    1
)

world_bank$ltn_real_return_fisher <- with(
  world_bank,
  ifelse(
    is.finite(
      ltn_nominal_yield_pct
    ),
    (
      1 +
        ltn_nominal_yield_pct / 100
    ) /
      (
        1 +
          price_inflation_pct / 100
      ) -
      1,
    NA_real_
  )
)

assert_close(
  world_bank$ortn_nominal_yield_pct[
    world_bank$year == 1972
  ],
  19.6,
  1e-12,
  "World Bank 1972 ORTN yield"
)

assert_close(
  world_bank$ltn_nominal_yield_pct[
    world_bank$year == 1972
  ],
  21.1,
  1e-12,
  "World Bank 1972 LTN yield"
)

world_bank_raw_file <- file.path(
  historical_dir,
  "world_bank_1976_annex7_government_security_yields_1970_1974.csv"
)

write.csv(
  world_bank,
  world_bank_raw_file,
  row.names = FALSE,
  na = ""
)

# =============================================================================
# 8. BUILD 1970-1974 PORTFOLIO RETURN INPUTS
# =============================================================================
#
# Weight ORTN/indexed-security and LTN yields using the Tesouro federal-public
# stock composition.
#
# 1970:
#   World Bank reports no LTN yield.
#   Since LTN represented only about 5% of the federal/public-held stock,
#   retain the observed ORTN yield as the 1970 portfolio return input and flag
#   the missing LTN yield explicitly.
#
# 1971-1974:
#   use stock-weighted ORTN/LTN nominal return.
#
# Convert nominal portfolio return into ex-post real return using:
#
#   r_real = (1 + i_nominal) / (1 + inflation) - 1
#
# This is DATA CONSTRUCTION, not the rdom_ss calibration.

return_inputs <- merge(
  world_bank,
  tesouro[
    tesouro$year <= 1974,
    c(
      "year",
      "indexed_security_stock_cr_million",
      "ltn_stock_cr_million",
      "federal_internal_debt_public_total_cr_million",
      "indexed_security_share",
      "ltn_share"
    )
  ],
  by = "year",
  all.x = TRUE,
  sort = TRUE
)

return_inputs$portfolio_nominal_return_pct <- NA_real_
return_inputs$portfolio_return_method <- NA_character_

for (i in seq_len(nrow(return_inputs))) {
  
  if (
    return_inputs$year[i] == 1970 &&
    is.na(
      return_inputs$ltn_nominal_yield_pct[i]
    )
  ) {
    
    return_inputs$portfolio_nominal_return_pct[i] <-
      return_inputs$ortn_nominal_yield_pct[i]
    
    return_inputs$portfolio_return_method[i] <-
      paste(
        "ORTN yield used because World Bank reports no 1970 LTN yield;",
        "LTN stock share is retained as a diagnostic."
      )
    
  } else {
    
    return_inputs$portfolio_nominal_return_pct[i] <-
      return_inputs$indexed_security_share[i] *
      return_inputs$ortn_nominal_yield_pct[i] +
      return_inputs$ltn_share[i] *
      return_inputs$ltn_nominal_yield_pct[i]
    
    return_inputs$portfolio_return_method[i] <-
      "Stock-weighted ORTN/indexed-security and LTN nominal yields"
  }
}

return_inputs$portfolio_real_return <- with(
  return_inputs,
  (
    1 +
      portfolio_nominal_return_pct / 100
  ) /
    (
      1 +
        price_inflation_pct / 100
    ) -
    1
)

return_inputs$portfolio_real_return_pct <-
  100 *
  return_inputs$portfolio_real_return

write.csv(
  return_inputs,
  file.path(
    processed_dir,
    "domestic_debt_return_inputs_1965_1974.csv"
  ),
  row.names = FALSE,
  na = ""
)

# =============================================================================
# 9. BUILD RETURN-SOURCE BRIDGE, 1965-1974
# =============================================================================
#
# The bridge records a preferred OBSERVATION source for each historical year.
#
# It is NOT yet a parameter estimate.
#
# Selection rule:
#   1965-1969 -> Syvrud real ORTN return.
#   1970-1974 -> World Bank/Tesouro portfolio calculation.
#
# Why switch in 1970?
#   - Syvrud's 1970 value is only through May.
#   - World Bank Annex 7 provides full-year 1970-1974 observations.
#   - Tesouro provides instrument stocks needed to account for the growing
#     importance of LTN from 1970 onward.

return_bridge <- data.frame(
  year = 1965:1974,
  selected_real_return_annual = NA_real_,
  selected_real_return_pct = NA_real_,
  source_selection = NA_character_,
  coverage = NA_character_,
  baseline_1968_1972_flag = FALSE,
  stringsAsFactors = FALSE
)

for (i in seq_len(nrow(return_bridge))) {
  
  y <- return_bridge$year[i]
  
  if (y <= 1969) {
    
    row <- syvrud[
      syvrud$year == y,
      ,
      drop = FALSE
    ]
    
    return_bridge$selected_real_return_annual[i] <-
      row$ortn_real_return_pct / 100
    
    return_bridge$selected_real_return_pct[i] <-
      row$ortn_real_return_pct
    
    return_bridge$source_selection[i] <-
      "Syvrud (1972), Table 4, real ORTN investor return"
    
    return_bridge$coverage[i] <-
      row$coverage
    
  } else {
    
    row <- return_inputs[
      return_inputs$year == y,
      ,
      drop = FALSE
    ]
    
    return_bridge$selected_real_return_annual[i] <-
      row$portfolio_real_return
    
    return_bridge$selected_real_return_pct[i] <-
      row$portfolio_real_return_pct
    
    return_bridge$source_selection[i] <-
      paste(
        "World Bank (1976) Annex 7 yields +",
        "Tesouro Table A.4.3 instrument weights"
      )
    
    return_bridge$coverage[i] <-
      "annual"
  }
  
  return_bridge$baseline_1968_1972_flag[i] <-
    y >= 1968 &&
    y <= 1972
}

if (
  any(
    !is.finite(
      return_bridge$selected_real_return_annual
    )
  )
) {
  stop(
    "Return bridge contains non-finite selected real returns."
  )
}

write.csv(
  return_bridge,
  file.path(
    processed_dir,
    "domestic_debt_return_bridge_1965_1974.csv"
  ),
  row.names = FALSE,
  na = ""
)

# =============================================================================
# 10. BUILD MASTER DATABASE, 1960-1980
# =============================================================================

master <- merge(
  mfhola,
  tesouro[
    ,
    c(
      "year",
      "indexed_security_stock_cr_million",
      "ltn_stock_cr_million",
      "federal_internal_debt_public_total_cr_million",
      "indexed_security_share",
      "ltn_share"
    )
  ],
  by = "year",
  all.x = TRUE,
  sort = TRUE
)

master <- merge(
  master,
  return_bridge[
    ,
    c(
      "year",
      "selected_real_return_annual",
      "selected_real_return_pct",
      "source_selection",
      "coverage",
      "baseline_1968_1972_flag"
    )
  ],
  by = "year",
  all.x = TRUE,
  sort = TRUE
)

master$domestic_debt_concept <- rep(
  paste(
    "MAFHOLA/IBGE consolidated domestic debt:",
    "federal securities outside Central Bank +",
    "state/municipal securities + divida publica fundada"
  ),
  nrow(master)
)

master$federal_composition_concept <- ifelse(
  is.finite(
    master$federal_internal_debt_public_total_cr_million
  ),
  paste(
    "Tesouro federal internal debt held by the public;",
    "narrower than MAFHOLA consolidated domestic debt"
  ),
  NA_character_
)

master$return_concept <- ifelse(
  is.finite(
    master$selected_real_return_annual
  ),
  paste(
    "Historical real return input from market security yields;",
    "not inferred from fiscal interest-payment/debt ratio"
  ),
  NA_character_
)

write.csv(
  master,
  file.path(
    processed_dir,
    "brazil_domestic_debt_master_1960_1980.csv"
  ),
  row.names = FALSE,
  na = ""
)

# =============================================================================
# 11. DATA-QUALITY FLAGS
# =============================================================================

quality <- data.frame(
  year = master$year,
  mfhola_debt_available = is.finite(
    master$mfhola_domestic_debt_gdp_pct
  ),
  mfhola_identity_error_pct = master$mfhola_total_debt_identity_error_pct,
  tesouro_composition_available = is.finite(
    master$federal_internal_debt_public_total_cr_million
  ),
  tesouro_component_identity_error_cr_million = ifelse(
    is.finite(
      master$federal_internal_debt_public_total_cr_million
    ),
    master$federal_internal_debt_public_total_cr_million -
      master$indexed_security_stock_cr_million -
      master$ltn_stock_cr_million,
    NA_real_
  ),
  selected_real_return_available = is.finite(
    master$selected_real_return_annual
  ),
  stringsAsFactors = FALSE
)

write.csv(
  quality,
  file.path(
    processed_dir,
    "domestic_debt_data_quality_flags.csv"
  ),
  row.names = FALSE,
  na = ""
)

# =============================================================================
# 12. SOURCE REGISTRY
# =============================================================================

source_registry <- data.frame(
  source_id = c(
    "MAFHOLA_BRAZIL_BUDGET_ACCOUNTING",
    "TESOURO_A4_3",
    "SYVRUD_1972_TABLES_3_4",
    "WORLD_BANK_1976_ANNEX_7"
  ),
  source_type = c(
    "downloaded workbook",
    "audited manual transcription from PDF table",
    "audited manual transcription from PDF tables",
    "audited manual transcription from PDF annex"
  ),
  file_or_reference = c(
    mfhola_file,
    ifelse(
      is.na(tesouro_pdf),
      "24-Anexo_Estatistico.pdf not archived locally",
      tesouro_pdf
    ),
    ifelse(
      is.na(syvrud_pdf),
      "Syvrud PDF not archived locally",
      syvrud_pdf
    ),
    ifelse(
      is.na(world_bank_pdf),
      "World Bank PDF not archived locally",
      world_bank_pdf
    )
  ),
  coverage = c(
    "1960-1980 retained from workbook",
    "1970-1980 retained from Table A.4.3",
    "1965-1970",
    "1970-1974"
  ),
  principal_variables = c(
    paste(
      "domestic debt/GDP; total debt/GDP; external debt/GDP;",
      "domestic interest payments/GDP; monetary base; inflation"
    ),
    paste(
      "federal internal debt held by public;",
      "indexed-security stock; LTN stock; instrument shares"
    ),
    "ORTN nominal and real investor returns",
    "ORTN yield; LTN yield; year-end price inflation"
  ),
  role_in_009 = c(
    "primary domestic-debt stock concept",
    "instrument composition and narrower federal cross-check",
    "pre-1970 real-return evidence",
    "1970-1974 market-yield evidence"
  ),
  md5_if_local = c(
    safe_md5(mfhola_file),
    ifelse(
      is.na(tesouro_pdf),
      NA_character_,
      safe_md5(tesouro_pdf)
    ),
    ifelse(
      is.na(syvrud_pdf),
      NA_character_,
      safe_md5(syvrud_pdf)
    ),
    ifelse(
      is.na(world_bank_pdf),
      NA_character_,
      safe_md5(world_bank_pdf)
    )
  ),
  citation = c(
    paste(
      "Ayres, Garcia, Guillen & Kehoe, Monetary and Fiscal History of Brazil;",
      "Brazil Budget Accounting workbook"
    ),
    paste(
      "Tesouro Nacional, Divida Publica: a experiencia brasileira,",
      "Statistical Appendix, Table A.4.3"
    ),
    paste(
      "Donald Syvrud (1972), Estrutura e politica de juros no Brasil - 1960/70,",
      "RBE 26(1), Tables 3-4"
    ),
    paste(
      "World Bank (1976), Brazil: Appraisal of a Development Banking Project,",
      "Report 932a-BR, Annex 7; underlying source: Central Bank"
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
# 13. DOCUMENTATION
# =============================================================================

baseline_debt_descriptive <- mean(
  mfhola$mfhola_domestic_debt_gdp_pct[
    mfhola$year >= 1968 &
      mfhola$year <= 1972
  ],
  na.rm = TRUE
)

baseline_return_rows <- return_bridge[
  return_bridge$baseline_1968_1972_flag,
  ,
  drop = FALSE
]

baseline_return_annual_geomean <- exp(
  mean(
    log(
      1 +
        baseline_return_rows$selected_real_return_annual
    )
  )
) - 1

baseline_return_quarterly_equivalent <- (
  1 +
    baseline_return_annual_geomean
)^(1 / 4) - 1

methodology <- c(
  "# Domestic debt database methodology",
  "",
  "## Script role",
  "",
  "Script 009 is a source/database builder. It does not calibrate bbar or rdom_ss and does not write the parameter registry.",
  "",
  "## Primary debt-stock concept",
  "",
  paste0(
    "The primary stock series is taken from the MAFHOLA Brazil Budget Accounting workbook. ",
    "For the 1960-1981 historical construction, domestic debt is treated as a broader consolidated concept: ",
    "federal government debt securities outside the Central Bank, state and municipal debt securities, ",
    "and divida publica fundada."
  ),
  "",
  paste0(
    "The workbook reports domestic debt as percent of GDP. ",
    "The 1968-1972 arithmetic mean is ",
    sprintf("%.10f", baseline_debt_descriptive / 100),
    " when expressed as a GDP ratio. ",
    "This number is printed only as a descriptive diagnostic in Script 009; Script 09 must make the actual calibration decision."
  ),
  "",
  "## Tesouro federal/public-held series",
  "",
  paste0(
    "Tesouro Table A.4.3 is a narrower concept: federal internal debt held by the public. ",
    "It is retained separately and is not substituted for the MAFHOLA consolidated debt stock. ",
    "Its principal use in Script 009 is instrument composition."
  ),
  "",
  paste0(
    "The retrospective Tesouro table labels the indexed-security column OTN. ",
    "For 1970-1980 the historical regime is the ORTN-era indexed Treasury-security regime. ",
    "The database preserves the source label and records the historical interpretation separately."
  ),
  "",
  "## Domestic return evidence",
  "",
  paste0(
    "Syvrud Tables 3-4 provide ORTN nominal and real investor returns for 1965-1970. ",
    "The 1970 value is only through May, so the return bridge uses Syvrud through 1969."
  ),
  "",
  paste0(
    "World Bank Annex 7 provides full-year ORTN yields for 1970-1974, LTN yields for 1971-1974, ",
    "and year-end inflation. Tesouro instrument stocks are used to build a stock-weighted nominal return ",
    "for 1971-1974. The 1970 World Bank return uses ORTN only because the annex does not report a 1970 LTN yield; ",
    "the missing LTN yield is explicitly flagged."
  ),
  "",
  "The nominal return is converted to an ex-post real return using:",
  "",
  "r_real = (1 + i_nominal) / (1 + inflation) - 1.",
  "",
  paste0(
    "For the 1968-1972 observation window, the geometric mean of the selected annual real-return observations is ",
    sprintf("%.10f", baseline_return_annual_geomean),
    ", whose quarterly equivalent is ",
    sprintf("%.10f", baseline_return_quarterly_equivalent),
    ". These are descriptive diagnostics only; Script 09 must decide the final rdom_ss calibration and robustness design."
  ),
  "",
  "## Important non-combination rule",
  "",
  paste0(
    "Do not estimate a domestic interest rate by dividing MAFHOLA domestic interest payments by the MAFHOLA debt stock ",
    "for the early period. The underlying historical reconstruction explicitly warns that the interest-payment and debt-stock ",
    "series come from different source constructions."
  ),
  "",
  "## Relationship to Script 10",
  "",
  paste0(
    "The MAFHOLA workbook also contains monetary-base and seigniorage/fiscal-financing information. ",
    "Script 009 intentionally does not calibrate seigniorage. That block is reserved for 010/10, where the government ",
    "budget constraint and the distinction between actual seigniorage and the inflation tax must be reviewed explicitly."
  ),
  "",
  "## Outputs",
  "",
  "- data/processed/mfhola_domestic_debt_1960_1980.csv",
  "- data/processed/domestic_debt_instrument_composition_1970_1980.csv",
  "- data/processed/domestic_debt_return_inputs_1965_1974.csv",
  "- data/processed/domestic_debt_return_bridge_1965_1974.csv",
  "- data/processed/brazil_domestic_debt_master_1960_1980.csv",
  "- data/processed/domestic_debt_data_quality_flags.csv",
  "- data/raw/historical_domestic_debt/source_registry.csv",
  ""
)

writeLines(
  methodology,
  file.path(
    docs_dir,
    "domestic_debt_database_methodology.md"
  )
)

# =============================================================================
# 14. CONSOLE REPORT
# =============================================================================

cat(
  "\n============================================================\n"
)

cat(
  "SCRIPT 009: DOMESTIC-DEBT DATABASE BUILD COMPLETE\n"
)

cat(
  "============================================================\n\n"
)

cat(
  "No DSGE parameter has been calibrated.\n"
)

cat(
  "Registry NOT modified. Dynare NOT modified.\n\n"
)

cat(
  "------------------------------------------------------------\n"
)

cat(
  "MAFHOLA DOMESTIC DEBT / GDP, BASELINE-WINDOW OBSERVATIONS\n"
)

cat(
  "------------------------------------------------------------\n"
)

print(
  mfhola[
    mfhola$year >= 1968 &
      mfhola$year <= 1972,
    c(
      "year",
      "mfhola_domestic_debt_gdp_pct"
    )
  ],
  row.names = FALSE,
  digits = 10
)

cat(
  sprintf(
    "\n1968-1972 arithmetic mean, descriptive only: %.10f of GDP\n",
    baseline_debt_descriptive / 100
  )
)

cat(
  "\n------------------------------------------------------------\n"
)

cat(
  "TESOURO FEDERAL/PUBLIC-HELD INSTRUMENT COMPOSITION\n"
)

cat(
  "------------------------------------------------------------\n"
)

print(
  tesouro[
    tesouro$year >= 1970 &
      tesouro$year <= 1974,
    c(
      "year",
      "indexed_security_stock_cr_million",
      "ltn_stock_cr_million",
      "federal_internal_debt_public_total_cr_million",
      "indexed_security_share",
      "ltn_share"
    )
  ],
  row.names = FALSE,
  digits = 8
)

cat(
  "\n------------------------------------------------------------\n"
)

cat(
  "DOMESTIC REAL-RETURN BRIDGE\n"
)

cat(
  "------------------------------------------------------------\n"
)

print(
  return_bridge[
    return_bridge$year >= 1968 &
      return_bridge$year <= 1974,
    c(
      "year",
      "selected_real_return_pct",
      "source_selection",
      "coverage",
      "baseline_1968_1972_flag"
    )
  ],
  row.names = FALSE,
  digits = 8
)

cat(
  sprintf(
    "\n1968-1972 annual geometric mean, descriptive only: %.10f\n",
    baseline_return_annual_geomean
  )
)

cat(
  sprintf(
    "Quarterly equivalent, descriptive only: %.10f\n",
    baseline_return_quarterly_equivalent
  )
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
  " - data/raw/historical_domestic_debt/source_registry.csv\n"
)

cat(
  " - data/raw/historical_domestic_debt/tesouro_a4_3_federal_internal_debt_public_1970_1980.csv\n"
)

cat(
  " - data/raw/historical_domestic_debt/syvrud_1972_ortn_returns_1965_1970.csv\n"
)

cat(
  " - data/raw/historical_domestic_debt/world_bank_1976_annex7_government_security_yields_1970_1974.csv\n"
)

cat(
  " - data/processed/mfhola_domestic_debt_1960_1980.csv\n"
)

cat(
  " - data/processed/domestic_debt_instrument_composition_1970_1980.csv\n"
)

cat(
  " - data/processed/domestic_debt_return_inputs_1965_1974.csv\n"
)

cat(
  " - data/processed/domestic_debt_return_bridge_1965_1974.csv\n"
)

cat(
  " - data/processed/brazil_domestic_debt_master_1960_1980.csv\n"
)

cat(
  " - data/processed/domestic_debt_data_quality_flags.csv\n"
)

cat(
  " - docs/domestic_debt_database_methodology.md\n"
)

cat(
  "\nIMPORTANT NEXT STEP\n"
)

cat(
  paste(
    "Review the source definitions and the 009 console tables.",
    "Only after that should Script 09 select the bbar concept/sample,",
    "select the rdom_ss transformation, and write compact parameter outputs."
  )
)

cat(
  "\n\n============================================================\n"
)
