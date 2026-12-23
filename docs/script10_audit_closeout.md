# Script 10 | Research audit closed 23 December 2026

Run `python R/10f_verify_audit.py` from the repository root with pandas and NumPy. The verifier runs the five Python audits in an isolated directory, compares seven tables to the tracked results and checks the research registry against independent calculations. All passed. Original R scripts 010 and 10 were not rerun in this environment. This verifies the processed-data audit only. No change to live parameters, the R pipeline or Dynare.

## Accounting results

- [10.1](script10_price_bridge.md) reproduced 1968–72 mean monetary financing of 1.4428% of annual output using average prices and 1.3268% using end prices. End-price inflation tax averaged 0.9673%. Use the matching denominator for each comparison.
- The quarterly base/output candidate is 0.249407431889. The 1960–72 log output trend gives quarterly gross growth 1.015823808392. With gross inflation 1.048995251092 these imply 1.5353% of quarterly output in balanced-growth monetary financing. This is derived. The growth input must still pass the household Euler and detrending review. Research status in the registry governs even where legacy output labels say live.
- [10.2](script10_fiscal_financing.md) cannot identify a share of monetary issuance reaching the Treasury or SOEs. Separate debt revaluation, transfers, directed credit and FX operations. Keep Banco do Brasil consolidated and exclude internal claims.
- [10.3](script10_monetary_counterparts.md) and [10.4](script10_fx_liquidity.md) preserve competing historical base definitions and the petroleum financing channel. The 16 offset specifications do not identify a policy coefficient. Keep fuel weights in Z. Treat credit, subsidy and public investment separately.
- [10.5](script10_deposit_comparison.md) verifies five matched accounting cases. Use B as the preferred baseline and C as a behavioral challenger. Keep gross reserves distinct from the net FX position. Neither the aggregate deposit series nor the five examples estimate a deposit response.

## Handoff

Script 011/11 covers household and price-setting parameters. Reconcile the MIU liquidity measure with base money, the consumption trend with the Euler return, and indexation timing with the price and wage blocks. Script 13 retains the crawl versus inflation response, sterilization and indexed debt questions. Obtain program-specific deposits and releases before estimating C. Validate under common shocks before selecting three or four paper contributions. See [claims](paper1_master_claims.csv) and [register](paper1_monetary_external_review_register.md).
