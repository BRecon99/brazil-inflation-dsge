# Script 10.2 | How much base expansion financed public spending?

Run `python R/10b_fiscal_financing.py` from the repository root after Scripts 008/08, 09b, 010 and 013 with pandas installed. [Annual results](../output/estimates/script10/fiscal_financing.csv) are decimal ratios. Blank means unavailable. No estimated pass-through or change to live parameters.

## Fiscal requirement

Use Script 010 and the BrazilBudgetAccouting workbook Calculations columns M + K + L − B − E. The reported primary deficit plus interest less domestic and external debt changes gives the gap before transfers and other residual items. The workbook uses changes in debt ratios including an external valuation adjustment. These need not equal net cash proceeds. External interest and financing are missing before 1973. Do not zero-fill them.

Base is the nominal change in M0 divided by average-price real output (G times H in the workbook). The separate nominal GDP series gives a different denominator, especially in 1979 (2.85% versus 3.73%). Keep the workbook convention for replication. The difference between base and gap reproduces the Script 010 transfers residual by construction. This is an arithmetic check, with no independent observation of transfers. The gap/base ratio can be negative or above one and cannot measure an earmarked share.

The gap is negative in 1973–75, small and positive in 1976–77, then 1.95%, 4.00% and 6.57% in 1978–80. Of the 1979–80 rise, about 2.24 percentage points come from lower debt financing. Reported interest falls while the primary deficit rises. Check debt valuation, perimeter and transfers before interpreting this as rollover stress.

## Monetary counterparts

Use the Script 09b conversion of 2.75 trillion to express workbook currency in contemporary millions. Compare nominal flows to the same G times H denominator. These columns are parallel diagnostics. Never sum them into a fiscal allocation.

- BB change uses December Conta de Movimento stock differences, 1969–77. Exclude the 1978 label break and September 1980. Four changes exceed net issuance. In 1975 the ratio is 2.54. Internal claims cancel when consolidating the monetary authorities. The final borrower and spending purpose remain unknown.
- Debt cash and OMO use Silva Table 7 via Script 09b for 1968–78. Positive denotes expansion. Preserve the 1973 gross discrepancy described in [09b](script09_federal_holder_bridge.md). The net drain of 1.96% in 1975 illustrates offsetting flows. The motive for sales is unidentified.
- FX proxy multiplies Script 08 annual USD reserve changes by the mean of four archival quarter-end exchange rates through 1976. This excludes the mechanical revaluation of opening USD balances in domestic currency but retains other valuation, income and borrowing effects. It cannot identify BCB intervention. The proxy switches from +3.08% in 1973 to −1.28% in 1974 as the base continues to grow.

## Next evidence and model implication

Seek matched monetary-authority factors of base variation and Treasury cash accounts. Separate net Treasury advances and deposits, primary purchases, remittances, onward BB lending by final beneficiary, FX transactions and secondary operations. Reconcile dates and eliminate internal transfers. Distinguish net Treasury support from wider directed credit and never count the same bond twice. Keep issuance and public investment distinct in the DSGE. No BB agent required.
