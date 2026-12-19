# Script 08.5 | Does external vulnerability predict Brazil's loan spread?

## Decision proposed for structural review

Keep A as the net-debt stationarity benchmark with its existing calibration. Take D (log gross external debt over reserves) to simulation as the parsimonious alternative, E as the incremental CA test, and reserves over debt service as a liquidity diagnostic. Keep CA endogenous in the balance of payments in every case. No structural coefficient, shock or trend is selected here. Do not stack A and D without checking the long-run closure. D alone may leave scale undetermined if debt and reserves grow together. Check steady state, stationarity and determinacy under each reserve rule.

## Reproduction

From repository root run `python3 R/08e_rp5_tests.py` with numpy, pandas and scipy (tested on 2.3.5, 2.2.3 and 1.17.0 respectively). This standalone audit uses committed 08.3–4 panels and the raw annual snapshot. See [08.3](script08_rp5_historical_extension.md) and [08.4](script08_rp5_benchmark_bridge.md) for definitions and original sources. No live pipeline changes.

[Scores](../output/estimates/script08/rp5_tests/scores.csv), [coefficients](../output/estimates/script08/rp5_tests/coefficients.csv), [predictions](../output/estimates/script08/rp5_tests/predictions.csv) and [annual omissions](../output/estimates/script08/rp5_tests/influence.csv) include 646 specifications, counting repeated controls across robustness exercises. They are dependent comparisons. Selected p-values are exploratory, unadjusted for model search. OLS intervals use Student t under classical errors. HC3 and Bartlett HAC standard errors (one annual or three quarterly lags with residual df correction) are sensitivity measures. Neither resolves tiny samples, simultaneous determination, near-unit-root persistence or source error.

## Annual screening

Target is new-loan margin in annual percentage points. Predictors lag one year, stocks and surplus-positive CA in percent of GDP. ServiceX uses service as percent of exports. Cover uses end-year reserves divided by service that year. Mean is intercept only. Errors below are RMSE in basis points. Leave-one-out (LOO) includes future years in training. Hold79 freezes coefficients through 1978 and updates observed predictors, so 1980 uses 1979 information. Relative means Brazil minus the All LDCs average, with a potentially overlapping country composition.

| Model | Direct LOO | Direct hold79 | Relative LOO | Relative hold79 |
|---|---:|---:|---:|---:|
| Mean | 38.85 | 55.03 | 16.64 | 11.20 |
| A net | 55.34 | 99.10 | 13.73 | 16.20 |
| B net and CA | 60.57 | 95.07 | 14.06 | 20.18 |
| C gross, reserves and CA | 20.98 | 31.11 | 11.92 | 34.47 |
| D log gross/reserves | 41.55 | 67.46 | 15.49 | 5.23 |
| E D and CA | 41.20 | 66.80 | 10.31 | 7.14 |
| GrossRes | 17.35 | 14.27 | 18.14 | 75.66 |
| ServiceX | 33.09 | 64.39 | 14.86 | 47.49 |
| Cover | 45.92 | 71.19 | 13.38 | 3.31 |
| CoverCA | 43.86 | 71.96 | 8.75 | 5.91 |

Direct margin outcomes cover seven years, with partial 1974. GrossRes fits well but yields −8.34 bp per extra point of gross debt/GDP and −18.03 bp per point of reserves/GDP. Both remain negative across single deletions and Sachs/Fishlow. Current-year timing flips the reserve slope. In C the equal-and-opposite restriction has p=.019 and CA has p=.874. ServiceX has a negative slope even controlling for reserves. Avoid interpreting favorable fits as structural borrowing schedules.

Subtracting the common spread makes GrossRes slopes positive for debt and negative for reserves, but performance deteriorates. Estimating the contemporaneous LDC loading freely restores a negative gross slope. The free_LDC comparison is conditional on contemporaneous data. The loading is 0.87 alone and 0.91 with Cover. Cover's relative slope is −20.5 bp per unit (classical p=.051) and stays negative under each omission. Relative E improves LOO over D but its CA slope is positive (+6.4 bp per point of surplus), including with OECD and Bresser alternatives. No evidence here for treating a surplus as a causal risk increase.

### 1979 transition

With a preselected 1979 intercept shift, direct D has log-ratio coefficient 0.609 pp (classical 95% interval 0.021 to 1.197, HC3 SE 0.364), shift −66.6 bp and LOO 21.85 bp versus E 22.35 and reserves alone 18.06. Sachs/Fishlow gives 1.020 and −59.2 bp. Relative D gives 0.260 and +2.3 bp (shift p=.872). Common repricing is plausible. Neither a formal slope regime nor a causal petrodollar shock can be identified with two later years. A shift cannot be forecast from pre-1979 observations alone.

The provisional 1968–80 splice reverses D's slope with the shift (−0.146). Without the shift E gives CA −0.143 pp (p=.021) and log ratio 0.021 (p=.894). Six flat early observations can dominate. The extension does not validate a structural coefficient. The nonfinancial and effective-cost targets have distinct populations and pricing concepts. Do not pool them.

## Quarterly diagnostic

FGV 1974Q2–1979Q2 has 21 spreads, 20 dynamic observations. No matching quarterly reserve panel. With an intercept, previous spread and lagged trailing four-quarter CA divided by prior annual GDP, a one percentage point larger deficit predicts 6.23 bp higher spread (classical interval 3.2–9.3 bp). The lagged spread coefficient is 1.039, interval 0.880–1.198. Do not infer a stationary long-run multiplier. The change regression gives 6.0 bp. A second information lag, the 1978Q3 alternative, Resolution 63 and Law 4131 preserve the direction.

Expanding forecasts use 1977Q1–1979Q2, ten dates. Adding CA reduces AR(1) RMSE from 17.25 to 13.09 bp versus 14.21 for no change. AR(2) goes from 14.01 to 13.81 and a linear trend specification worsens from 14.21 to 15.80. Excluding 1978Q3–Q4 from scoring only yields 8.15 with CA versus 6.45 for no change. The frozen 1979 two-quarter comparison improves for Law 4131 but worsens for Resolution 63. The predictive signal is sensitive to the dynamic benchmark and dates.

## Reading the files

Annual forward starts in 1978, quarterly forward in 1977Q1. Date codes use year or year times ten plus quarter. Rank-deficient or saturated training windows are skipped. Compare only identical dates and inspect counts, especially for break terms and C. lag_break adds a common intercept change within each regression. lag_exports replaces the GDP denominator by exports. lag_no74 drops partial 1974. In lag_AR, AR2, trend and related quarterly variants Mean includes the indicated controls. diff predicts spread changes with drift. AR_delay uses CA lagged twice. AR_flow annualizes one quarter. NoChange predictions are in the predictions file. All exercises use revised observations. Publication lags and real-time vintages remain unresolved.
