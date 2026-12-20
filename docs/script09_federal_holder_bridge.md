# Scripts 09.2 and 09.3 | Federal securities, holders and monetary effects

## Decision proposed

Use federal securities outside the BCB as the empirical counterpart for the model's aggregated outside-sector bond. Include financial intermediaries in that aggregation and avoid claims about direct household ownership. Keep MAFHOLA as a broader public-sector check. Treasury liabilities require a separate gross measure. When date, scope and valuation match, B_G = B_H + B_CB. Consolidation eliminates B_CB. Reconcile market value Q times face with the model's redemption amount before promotion. No live calibration change.

## Valuation bridge

[The History of Brazil, data appendix](https://pkehoe.people.stanford.edu/sites/g/files/sbiybj30446/files/media/file/the_history_of_brazil.pdf#page=50) describes end-period prices for stocks. It includes federal securities outside the central bank, state and municipal securities and funded debt. For the [09.1 data](script09_domestic_debt_screen.md), divide each IPEA federal closing stock in millions by annual real GDP times the end-period price index from Calculations in BrazilBudgetAccouting.xlsx, scaled by 2.75 trillion to contemporaneous currency millions. The workbook's Data nominal GDP is a separate denominator. This retrospective construction uses a geometric price convention with future price information. Do not use that convention for real-time forecasts.

1968–72 arithmetic means, annual output units

| Measure | Percent |
|---|---:|
| Outside proxy using Data nominal GDP | 4.792979 |
| Outside proxy using end-period prices | 4.533692 |
| MAFHOLA broader ratio | 4.564411 |
| BCB federal securities asset | 1.030595 |
| Conditional outside plus BCB | 5.564287 |
| Conta de Movimento claim | 3.629957 |

With aligned valuation the broad minus federal gap averages +0.030719 percentage point. The 1972 residual remains −0.021259 point. Preserve differences across vintages and coverage. The residual does not identify the BCB portfolio. The pre-1970 outside series is a proxy. The sum is conditional on consistent coverage and book values, not verified total issuance. Quarterly GDP normalization needs its own conversion. Keep the workbook hash warning in 09.1.

## BCB accounts and operating evidence

[Source inventory](../data/raw/historical_domestic_debt/bcb_federal_assets.csv) records statement dates and direct links. BCB asset data cover 1968–77. The 1968–69 totals include special obligations and other instruments. The reported totals cannot all be assumed saleable. The 1972 and 1977 dates are December 29 and 30. The last three rows are approximate readings under a changed operations heading and excluded from the matched series. September 1980 does not substitute for December.

[1979 Treasury annex, PDF page 9](https://periodicos.fgv.br/rce/article/download/72571/69836/150450#page=9) separately presents roughly Cr$395.5bn of circulating securities and Cr$126bn in the BCB portfolio, with a total near Cr$521bn. Treat these as rounded scan evidence. The [BCB asset heading on page 8](https://periodicos.fgv.br/rce/article/download/72571/69836/150450#page=8) is approximately Cr$124.5bn. The scope and basis require checking against original instrument schedules. No forced matching to the IPEA or Treasury retrospective table. Gross face issuance, valuation changes, maturities and net financing are distinct. A complete matched issue and redemption series remains open.

The 1972 balance sheet separately shows federal securities of Cr$2.249bn and a Banco do Brasil Conta de Movimento claim of Cr$12.928bn. Keep that credit claim distinct from Treasury securities. In a combined monetary authority it cancels with Banco do Brasil's corresponding obligation. Track the underlying outside credit once. Do not infer that all such credit financed SOEs or that changes equal money creation. BCB-only and combined authority accounts require different boundaries.

[Peri Agostinho da Silva, RBE 1981, Table 7](https://periodicos.fgv.br/rbe/article/download/268/7730/19443#page=17) separates ORTN/LTN debt cash effects from open-market operations. The transcription preserves reported aggregates. Positive denotes injection. In 1973 the contraction components sum to 96,231 against printed 96,234. Components yield the reported net −2,408. Table 6 also differs from Table 7 for 1977 sales. Use Table 7 internally. In 1977 the debt channel injected 67,470 and open-market operations absorbed 66,797, leaving +673 million. In 1976 the combined effect was −21,055 million. Neither estimates an FX sterilization coefficient. [Contemporary evidence for partial sterilization in 1972](https://periodicos.fgv.br/rce/article/download/69550/67146/145166#page=3) motivates a separate test matching exchange purchases, domestic credit, deposits and base flows.

## Reproduction and follow-up

Run `python3 R/09a_domestic_audit.py` then `python3 R/09b_federal_holder_bridge.py` from repository root with pandas, numpy and openpyxl. Review [holders](../output/estimates/script09/federal_holder_bridge.csv) and [cash effects](../output/estimates/script09/federal_cash_effects.csv). For 09.4 use [D04](paper1_master_claims.csv) and [13-R1 through 13-R4](paper1_monetary_external_review_register.md). The pointer in Script 13 is a comment. The test remains open and results should feed back into Script 09 before registry selection.
