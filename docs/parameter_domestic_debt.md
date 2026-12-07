# Domestic-debt parameter calibration

## Architecture

Script 009 builds the historical domestic-debt database. Script 09 selects the model-facing steady-state parameters.

Script 09 does not modify the parameter registry or Dynare model.

## bbar

Baseline bbar = 0.045644106189.

It is the arithmetic mean of the MAFHOLA/IBGE consolidated domestic-debt/GDP ratio over 1968-1972.

The broad MAFHOLA concept is preferred to federal marketable debt alone because the model government block is broader than the federal Treasury securities market.

## rdom_ss

Baseline annual geometric mean real return = 0.041393087475.

Quarterly effective rdom_ss = 0.010191413285.

The baseline real-return bridge uses:

- 1968-1969: Syvrud (1972) real ORTN investor returns;
- 1970-1972: World Bank Annex 7 ORTN/LTN yields plus Tesouro instrument weights.

The annual gross returns are geometrically averaged, then converted to a quarterly effective rate.

## Why not interest payments divided by debt?

The early MAFHOLA domestic-interest-payment and domestic-debt-stock series are reconstructed from different underlying sources. Script 09 therefore does not infer a domestic interest rate by dividing one by the other.

## Robustness

- bbar 1970-1972 mean: 0.054342429320
- bbar 1968-1972 median: 0.047783660944
- bbar 1972 endpoint: 0.066145875232
- rdom_ss 1970-1972 common-source-method robustness: 0.011254213306
- rdom_ss median-return robustness: 0.009706868101
- rdom_ss arithmetic-mean-return robustness: 0.010216944533

## Deferred model questions

The ORTN/LTN composition is retained as historical evidence but is not added as a separate baseline state or parameter yet.

Seigniorage and the full government/household budget-constraint design are reserved for 010/10.

After all parameter estimations are completed, the full model must be reviewed equation by equation using the institutional evidence learned during the calibration process.

