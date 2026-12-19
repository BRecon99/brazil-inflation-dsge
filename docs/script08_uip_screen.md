# Script 08.7 | Quarterly reserve evidence and a preliminary UIP comparison

D/F is the approved preferred candidate for structural testing. Use the lagged log ratio of external face debt to official reserves, centered at steady state. With one-period discount bonds the same ratio measures gross redemption due relative to opening reserves. Preserve A as closure benchmark and E as the direct CA experiment. No change to live parameters. Historical registered gross debt approximates the model stock. The empirical equivalence does not extend to actual multi-maturity service.

## Reproduction and boundaries

Run `python3 R/08g_uip_screen.py` from root with pandas, numpy and scipy. [Tables](../output/estimates/script08/uip_screen) include matched data, first-stage estimates, forecast paths and scores. [BCB SGS 3546](https://www3.bcb.gov.br/sgspub/consultarvalores/consultarValoresSeries.do?method=consultarSeries&series=3546) supplies 121 monthly total reserve observations in USD millions from December 1970 through December 1980. Convert Brazilian thousands separators and sample quarter ends. All eleven December values match the Serra snapshot. Align with registered debt SGS 3563 and OECD four-quarter surplus-positive CA over previous annual GDP from 08.3. This fills the quarterly reserve gap in 08.3–6.

The interest differential is the domestic log return less one quarter of log(1 + (Eurodollar quote + predicted Brazilian margin)/100). This uses the Script 01 legacy conversion. The last monthly Eurodollar deposit quote is a proxy with unresolved contractual basis. The domestic proxy projects the last month's overnight quote over a quarter. Check quarterly average and provisional LTN returns separately. These are different instruments with potentially different borrowers, credit exposure and market access. No matched tradable arbitrage pair or measured expectations are assumed.

## Spread test

On 20 matched quarters (1974Q3–1979Q2) the estimated slope of the annual quoted FGV margin on lagged log debt/reserves is 0.842 pp, classical 95% interval 0.416 to 1.269. With the prior margin included it is −0.014 (−0.416 to 0.388). In ten expanding forecasts from 1977Q1, spread RMSE in bp was 31.05 for D, 31.80 for E, 17.25 for AR(1), 18.70 for AR plus D, 13.09 for AR plus CA and 14.39 for AR plus E. Check alternate 1978Q3 and loan types in incremental.csv. Serial persistence and shared trends can explain level correlations. The current account's incremental evidence remains sensitive to lag order in 08.5.

## FX test

At each origin t estimate a margin using quotes through t−1 only. Use t−1 external stocks or delay them one more quarter. Start with eight spreads from 1974Q2. After 1979Q2 freeze coefficients and recursively project missing AR lags. Keep synthetic forecasts separate from observations. Use four prior FX outcomes to initialize the adaptive rules. Score next-quarter log depreciation from 1977Q3 through 1980Q4. The spread_window ends at origin 1979Q2. First-stage coefficients change recursively, but uncertainty intervals for generated regressors remain open. Revised data make these pseudo-out-of-sample diagnostics.

Plain uses no margin. D and E use fitted margins including intercept. Bias adds the historical mean prediction error through the origin. Blend estimates a weight in [0,1] on the parity differential relative to the trailing four-quarter average depreciation rate. The weight minimizes prior squared errors and does not identify capital mobility. The crawl proxy is backward looking. A structural crawl target and model expectations remain open.

| FX rule | Full RMSE | Pre-1979 | Omitting 1979Q4 from scoring |
|---|---:|---:|---:|
| Plain parity | 847.47 | 262.85 | 406.48 |
| D parity | 862.68 | 234.29 | 420.44 |
| Four-quarter crawl | 784.49 | 148.02 | 446.67 |
| Plain blend | 767.45 | 160.30 | 413.57 |
| D blend | 773.30 | 178.58 | 425.14 |

Units are basis points of quarterly log depreciation. Six targets precede 1979. Omitting the large devaluation changes rankings and leaves the observation in later information sets. No unconditional winner. D does not reliably improve FX forecasts. Strict UIP may hold for a particular investor's expected returns while a loan spread measures borrower costs. In the structural comparison keep D/F in foreign funding costs. Test pass-through to FX separately against plain UIP and a crawl rule. Avoid charging the same spread twice or imposing independent exact equations for both the crawl and parity without a clearing instrument. Require joint fit of reserves, financing costs, FX, monetary quantities and inflation before adopting an additional friction. Defer real-time expectations, matched instruments, identification and full equilibrium tests to the external and policy review.
