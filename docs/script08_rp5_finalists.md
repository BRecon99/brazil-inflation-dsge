# Script 08.6 | Debt service, zero-coupon debt and the final RP5 screen

## Recommended close of the predictive screen

Carry D into structural review. Use E as the incremental CA experiment. Keep observed service coverage F and its logarithmic version as historical validation targets. Keep A for the stationarity comparison. No new maturity choice, firm optimization, additional RP coefficient or live calibration. The data do not establish a robust winner for the full quoted margin. Stationarity, the reserve rule and consistency of the consolidated external balance still belong to the DSGE review.

## Timing and cash flows

Define positive gross foreign face debt B* at the end of t, due at t+1. Q* is its issue price in foreign currency per unit face. Net borrowing cash at t is Q*_t B*_t − B*_{t−1}. Service due at t is B*_{t−1}. Of this, Q*_{t−1} B*_{t−1} represents original proceeds and (1−Q*_{t−1}) B*_{t−1} the discount earned. Never add interest again to face. If the state is issue proceeds L*_t instead, next payment is L*_t / Q*_t. Do not substitute debt net of reserves for gross debt due.

At the opening of t the known coverage ratio is R*_{t−1}/B*_{t−1}. Its negative log equals D exactly when D uses face debt. Around steady state coverage in levels is also equivalent to first order after changing slope and sign. A rise in rates reduces new proceeds per unit of face and can force higher future face issuance for fixed funding needs. It cannot reprice already fixed payments. Gross redemption and net cash after refinancing must be kept separate.

For historical annual data, service is the reported flow during the year and reserves are an end-year stock. The lagged F regression uses the last completed year. It cannot be read as prospective payments due. The historical identity log(service/reserves) = log(gross/reserves) + log(service/gross) separates the extra variation. Annual service relative to end-year gross debt rose from 15.1% in 1974 to 24.2% in 1980. It mixes rates, repayment schedules, stock timing and composition. A fixed repayment share merely shifts the intercept in logs. Avoid scaling a quarterly one-period redemption by four to mimic historical amortization. Use the model's actual contractual cash flows for accounting.

[Serra Table 7](https://new.scielo.br/j/rep/a/7W3DvrjDrCmkNCPqwD5jtbk/abstract/?ilang=es&lang=en) separates net interest and service. [BCB Table 8](https://www.bcb.gov.br/conteudo/cmn/AtasCmn/Ata_0383_CMN.pdf#page=85) agrees to rounding in 1979–80. Gross interest and contractual principal schedules are not separately verified from these observations. Subtracting net interest from service would not establish gross amortization. No quarterly coverage was fabricated.

## Results

New-loan spreads in annual percentage points. Primary years 1974–80 with partial 1974. One-year lag. Rolling estimates re-fit through the preceding year for 1978, 1979 and 1980. Frozen estimates train through 1978 and use updated lagged predictors for 1979–80. LOO is leave-one-year-out and permits future years in training. These are retrospective exercises on previously explored data. LDC is the All LDCs comparator and may contain Brazil. A forecast of the gap does not supply a forecast of the common spread.

| Model | Direct rolling | Gap rolling | Gap frozen | Gap LOO | Full spread with prior LDC rolling |
|---|---:|---:|---:|---:|---:|
| Mean | 41.97 | 15.26 | 11.20 | 16.64 | 21.96 |
| D log debt/reserves | 53.47 | 10.45 | 5.23 | 15.49 | 22.75 |
| E D plus surplus-positive CA/GDP | 52.98 | 7.11 | 7.14 | 10.31 | 32.33 |
| F reserves/service | 56.56 | 7.14 | 3.31 | 13.38 | 25.79 |
| Stock reserves/gross debt | 53.13 | 10.95 | 6.37 | 19.22 | 23.37 |
| LogF log service/reserves | 57.88 | 6.77 | 2.74 | 12.35 | 25.44 |

All errors are RMSE in basis points. Final column adds last year's LDC quote to the predicted gap. Mean there uses the expanding mean gap. Carrying Brazil's own quote forward gives 36.83 bp. No live market forecast is assumed.

- Relative LogF has slope 0.326 pp, classical 95% interval −0.004 to 0.657. All single-year deletions retain a positive slope. Sachs/Fishlow minus the same LDC comparator gives 0.787 and rolling RMSE 31.21 versus D 36.98 and E 36.92. Absolute magnitudes are source-sensitive. The direct LogF slope is 0.120 with p=.800 and reverses under some deletions. The provisional flat early extensions reverse its sign.
- Estimating D and log(service/gross) separately gives an incremental relative slope 0.787 with interval −0.233 to 1.806. Standalone incremental information remains uncertain. The relative F plus CA diagnostic gives 5.88 rolling but its surplus slope is positive, also true in E. No causal CA loading adopted.
- Without 1974, relative LOO favors F over D and narrowly over E. At two lags D beats both. Including a 1979 level shift gives direct LOO 21.85 for D, 22.35 for E and 25.96 for F. A later shift cannot be trained pre-1979. No slope break inferred from two years.
- The sample is seven direct observations with only three rolling forecast errors. Classical OLS intervals ignore model selection. Use economic restrictions, sign stability and common dates. No formal superiority claim.

## Replication

Run `python3 R/08f_rp5_finalists.py` from root with numpy, pandas and scipy after 08.5. The script validates the log decomposition, checks explicit leave-one-out predictions against the leverage identity and matches six primary 08.5 results for both LOO and frozen forecasts. See [results](../output/estimates/script08/rp5_finalists). Inputs are unlagged. Predictions contain actual and fitted annual spreads. Scores include MAE and counts. Slopes include single-deletion ranges. Market carry stores forecasts and errors, with the 1978 market frozen for both frozen evaluations. Current and free_market use contemporaneous data and are conditional diagnostics. Compare counts before ranking variants. AF and splices use provisional early data. FGV covers a different borrower population.
