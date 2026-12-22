# Script 10.5 | Resolution 432 and the B/C comparison

B is the preferred baseline. Keep C as a historically motivated alternative until simulation and validation. No change to the live model. Run `python R/10e_deposit_bridge.py` from the repository root with pandas and NumPy. [Annual inputs](../data/raw/historical_monetary_financing/10e_registered_fx.csv), [valuation](../output/estimates/script10/deposit_bridge.csv), [five cases](../output/estimates/script10/deposit_cases.csv).

## Read CMN meeting 328, 7 December 1979

- [PDF 9–10, printed 6–7](https://www.bcb.gov.br/conteudo/cmn/AtasCmn/Ata_0328_CMN.pdf#page=9). Delfim Netto on withdrawals, monetary endogeneity, the interest differential and four policy areas. Evidence of policymakers' beliefs.
- [PDF 23–25, printed 20–22](https://www.bcb.gov.br/conteudo/cmn/AtasCmn/Ata_0328_CMN.pdf#page=23). About USD 4.5 billion under 432 and 1.4 billion under Circular 230 at the meeting. Distinct programs. Approval of 588 and 589. See also [PDF 44–45](https://www.bcb.gov.br/conteudo/cmn/AtasCmn/Ata_0328_CMN.pdf#page=44).
- [Circular 349](https://normativos.bcb.gov.br/Lists/Normativos/Attachments/40756/Circ_0349_v1_O.pdf), items 7–9 and 13–15, versus [Resolution 588](https://normativos.bcb.gov.br/Lists/Normativos/Attachments/40470/Res_0588_v1_O.pdf). Code eligibility from June 1977 and restrict discretionary release from December 1979. Allow scheduled servicing and identify exceptions. Do not apply 432 rules to Circular 230. Treat both transition quarters separately.

## Valuation screen

[BCB CMN 433, liabilities, December 1978–83](https://www.bcb.gov.br/conteudo/cmn/AtasCmn/Ata_0433_CMN.pdf#page=135) supplies December registered FX deposits in Cr$ billions. [INE exchange table 4.2](https://www.ine.es/inebaseweb/pdfDispacher.do?td=126442) supplies Cr$/USD. Annual rate changes match the compounded quarterly Script 013 rates. These aggregate stocks have wider coverage than 432. Do not splice the meeting balances into them or replace Script 10.4 flows.

For the all-USD approximation U = local stock / E, split the change in local stock into opening U times change in E and closing E times change in U. Translation accounts for 73.4% and 74.9% in 1979 and 1980. Assigning the interaction to translation instead gives 86.9% and 83.7%. Neither method identifies actual placements. Other currencies, interest, timing and reclassification remain. Only two changes are available. No regression of program demand on expected depreciation, rates or debt is identified. Obtain matched monthly program balances by currency, placements, domestic releases and servicing before estimation.

## Paired design

B uses F minus Dfx on the monetary authority balance sheet. Retain gross F for reserve adequacy. In B keep the deposit path common across policy counterfactuals, using an observed scenario when available and a zero-deviation benchmark otherwise. C adds a behavioral response for eligible 432 deposits. Keep other deposits common. No separate bank agent or firm borrowing optimization.

Let A be new placements, W discretionary domestic releases and S direct external settlements, all in foreign units. Ignoring interest and valuation in foreign units, D' = D + A − W − S and F' = F + external inflows net of other payments − S. A drains domestic liquidity and W adds it. S cancels from the net position when paid out of reserves against the deposit. Record the associated external debt reduction once. Revaluation enters net worth. Test gross reserves separately even when H agrees. A matched-flow B/C pair must give identical base changes, as in the five accounting examples.

For a parsimonious C sensitivity experiment, set a target share of eligible debt equal to a common reference share plus a slope times the expected excess domestic return on covered deposits (contractual deposit rate plus expected depreciation less domestic opportunity rate, in consistent log units). Bound the share between zero and one. After scheduled settlements, place the target shortfall subject to funds and eligibility. Release excess subject to legal limits, maturity and the pre-reform waiting period. With no direct eligible stock, use stated sensitivity scenarios and do not estimate the slope from aggregate balances. Implement bounds in nonlinear tests or check the validity of each local regime. Set the slope to zero and match initial stocks and common flows to recover the benchmark. Match all other shocks, RP, sterilization and fiscal rules. The 1979 maxi-devaluation and reforms coincide, so comparisons are conditional, not a natural experiment.

## Selection after validation

First compare forecasts and impulse responses for reserves, settlement money, rates, FX, inflation, output and wages under common shocks. Check deposit movements independently where possible. Preserve failed tests and sensitivity to 1979. Then shortlist three or four mechanisms for the paper using historical importance, incremental predictive performance, statistical uncertainty, robustness and originality. Keep credible unselected mechanisms in the appendix. No advance selection based on the desired inflation narrative.
