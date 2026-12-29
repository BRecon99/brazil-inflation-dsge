# 11.4B | Money multiplier and the 1975 reversal

Run `python R/11e_multiplier.py` after 11d with pandas and numpy. [Annual bridge](../output/estimates/script11/multiplier_annual.csv) · [scores](../output/estimates/script11/multiplier_scores.csv) · [forecast errors](../output/estimates/script11/multiplier_forecasts.csv) · [source transcription](../data/raw/historical_monetary_financing/11e_multiplier.csv).

## Measurement

Compute k = M1/H for each quarter using final monthly stocks or the ratio of quarterly average stocks. Annual mult_avg uses annual averages. Distinguish these from December endpoints. The 52% increase between annual averages in 1968 and 1975 belongs to the project series only.

[World Bank memorandum](https://documents1.worldbank.org/curated/en/253331468226757982/pdf/Brazil-Country-economic-memorandum.pdf#page=374), Tables 6.5–6.6, reports December stocks in billions of cruzeiros, published multipliers and indexed savings accounts in thousands. Use the published ratios because stocks are rounded. Table 6.5 and our project series peak in December 1975 among 1970–80 year ends and reach a subsequent minimum in 1979. Project ratio falls 36.5%, World Bank ratio 22.8%. This compares peak and trough years selected after observation.

The Script 013 archive base agrees with Table 6.5 to the nearest billion in every December from 1970 through 1976. In December 1975, M1 and H are 179.922 and 49.955 in project data versus 172 and 74 in Table 6.5. Using archive H of 73.934 with project M1 gives 2.434. This mixed series isolates denominator sensitivity. Do not splice vintages or infer the exact reason for the gap. Reconcile institutional coverage and revisions against Script 10 before fixing a level or reinterpreting seigniorage.

## Forecast design

Estimate expanding one-quarter-ahead log forecasts. Training begins 1968Q2 or 1974Q2 to allow a first lag. Evaluate 1973–76 and 1979–80 respectively. The archive base stops in 1976. Each row in the 960 forecasts is a model and measurement combination, with only 16 and 8 distinct evaluation quarters. Inputs are historical revisions. No publication-lag guarantees. Forecast errors equal 100 times predicted minus actual log multiplier. RMSE and MAE summarize these errors. Year omissions drop one evaluation year from the score without refitting.

Fixed re-estimates a geometric mean each quarter. Last and year_ago carry levels forward. AR_plain includes intercept and one lag. AR adds quarter effects. Other regressions include an intercept and quarter effects. Rates use lagged log opportunity cost as in 11d. Rate coefficient extrema cover the sequence of fitted models. Letters of exchange help early project RMSE, but worsen endpoint MAE and archive RMSE. Overnight helps late RMSE only modestly. No causal interpretation.

Development adds previous calendar year's log growth of indexed savings account counts to AR. Policy adds a step from 1976Q3, motivated by [CMN 382 of July 1976](https://www.bcb.gov.br/estabilidadefinanceira/exibenormativo?numero=382&tipo=RESOLU%C3%87%C3%83O), raising the stated rate from 33 to 35 percent. The step tests a break and does not assume an unchanged statutory rate. Both combines those controls. Full adds overnight. Nearby break dates are timing checks. A 1976Q4 step beats 1976Q3 on both late RMSE measures. The controls cannot identify an effective reserve response. Account growth has few independent annual observations and can proxy a trend.

## Reserve feasibility

For public cash per deposit c and monetary reserves per deposit r, k = (1+c)/(c+r) requires compatible definitions. Back out c at the initial project endpoint and hold it constant. [Table 47](https://documents1.worldbank.org/curated/en/647331468228255818/pdf/multi0page.pdf#page=143) supplies compulsory plus voluntary cash ratios for commercial banks in 1964, 1968 and 1971. Exclude May 1972. The fall from 21.7% to 15.2% gives 2.829 versus observed 2.788 in 1971. This is an illustration using imperfectly matched deposits.

[Table 6.1](https://documents1.worldbank.org/curated/en/253331468226757982/pdf/Brazil-Country-economic-memorandum.pdf#page=368) includes securities in gross compulsory reserves and public and financial deposits in the denominator. Multiply that gross ratio by the currency fraction in billions to isolate compulsory cash. This partial measure excludes voluntary reserves. Re-anchor separately in 1978. It predicts 2.530 versus 2.289 in 1979, missing the direction. Never concatenate these short series or interpolate observations. A structural reserve model requires comparable quarterly cash, deposits and eligible reserves.

## Structural review decision

Keep H as the monetary liability and use log M1 = log H + log k as an observation equation. Benchmark constant k against persistence and seasonal measurement effects. For projections distinguish observed lagged k from a simulated state. If k is exogenous to the household, log(kH/P) has marginal utility 1/H with respect to H. Under general CRRA the derivative includes k^(1-nu). Re-derive the household FOC and consolidate any deposit claims before treating k as a transmission channel. Do not add a bank, a new policy coefficient or M1 issuance to fiscal financing. Revisit at Script 13 with the balance-sheet B and C comparison. Registry and Dynare unchanged.
