# Domestic debt database methodology

## Script role

Script 009 is a source/database builder. It does not calibrate bbar or rdom_ss and does not write the parameter registry.

## Primary debt-stock concept

The primary stock series is taken from the MAFHOLA Brazil Budget Accounting workbook. For the 1960-1981 historical construction, domestic debt is treated as a broader consolidated concept: federal government debt securities outside the Central Bank, state and municipal debt securities, and divida publica fundada.

The workbook reports domestic debt as percent of GDP. The 1968-1972 arithmetic mean is 0.0456441062 when expressed as a GDP ratio. This number is printed only as a descriptive diagnostic in Script 009; Script 09 must make the actual calibration decision.

## Tesouro federal/public-held series

Tesouro Table A.4.3 is a narrower concept: federal internal debt held by the public. It is retained separately and is not substituted for the MAFHOLA consolidated debt stock. Its principal use in Script 009 is instrument composition.

The retrospective Tesouro table labels the indexed-security column OTN. For 1970-1980 the historical regime is the ORTN-era indexed Treasury-security regime. The database preserves the source label and records the historical interpretation separately.

## Domestic return evidence

Syvrud Tables 3-4 provide ORTN nominal and real investor returns for 1965-1970. The 1970 value is only through May, so the return bridge uses Syvrud through 1969.

World Bank Annex 7 provides full-year ORTN yields for 1970-1974, LTN yields for 1971-1974, and year-end inflation. Tesouro instrument stocks are used to build a stock-weighted nominal return for 1971-1974. The 1970 World Bank return uses ORTN only because the annex does not report a 1970 LTN yield; the missing LTN yield is explicitly flagged.

The nominal return is converted to an ex-post real return using:

r_real = (1 + i_nominal) / (1 + inflation) - 1.

For the 1968-1972 observation window, the geometric mean of the selected annual real-return observations is 0.0413930875, whose quarterly equivalent is 0.0101914133. These are descriptive diagnostics only; Script 09 must decide the final rdom_ss calibration and robustness design.

## Important non-combination rule

Do not estimate a domestic interest rate by dividing MAFHOLA domestic interest payments by the MAFHOLA debt stock for the early period. The underlying historical reconstruction explicitly warns that the interest-payment and debt-stock series come from different source constructions.

## Relationship to Script 10

The MAFHOLA workbook also contains monetary-base and seigniorage/fiscal-financing information. Script 009 intentionally does not calibrate seigniorage. That block is reserved for 010/10, where the government budget constraint and the distinction between actual seigniorage and the inflation tax must be reviewed explicitly.

## Outputs

- data/processed/mfhola_domestic_debt_1960_1980.csv
- data/processed/domestic_debt_instrument_composition_1970_1980.csv
- data/processed/domestic_debt_return_inputs_1965_1974.csv
- data/processed/domestic_debt_return_bridge_1965_1974.csv
- data/processed/brazil_domestic_debt_master_1960_1980.csv
- data/processed/domestic_debt_data_quality_flags.csv
- data/raw/historical_domestic_debt/source_registry.csv

