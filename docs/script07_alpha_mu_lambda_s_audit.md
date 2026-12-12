# Script 07 — structural openness and marginal-cost audit

Status: CORE VALIDATION PASSED; local R execution completed successfully on 2026-12-12. Parent: Script 06 audit commit 78adbf6. Standalone `R/07_alpha_mu_lambda_s_audit.R`; output directory `output/estimates/script07/`. No canonical estimates, original scripts, registry or Dynare edits. All inputs are relative to repository root. Run validated Script 06 first if its ignored output files are absent. The new audit checks the Script 06 input manifest against actual upstream hashes.

## Sources and interpretation

Miebach, A. D. and Marquetti, A. A. (2022), *A distribuição funcional da renda no Brasil: 1947-2019*, Nova Economia 32(3), DOI [10.1590/0103-6351/7434](https://doi.org/10.1590/0103-6351/7434), Tables 10 and 12, section 4.2. Published HTML consulted 2026-12-12: https://new.scielo.br/j/neco/a/G6JtYFZHRjzPqJktDyXgxdD/?format=html&ilang=pt_BR&lang=pt . The new CSV transcribes 17 years and four data columns from these tables. Preserve the original 1967–72 raw v1 and processed series. Table 10 reports employee compensation relative to factor-cost and consumer-price GDP, and mixed income/employee compensation; Table 12 reports labor compensation including the authors' allocated part of mixed income, relative to factor-cost GDP. The estimates are historical reconstructions with varying source coverage, not all directly observed national-account wages. Do not confuse a labor income share with real wage growth or wage indexation.

The allocation rule described in section 4.2 implies L_fc = W_fc / (1 - W_fc * mixed_income_to_W). The displayed data reproduce Table 12 through 1979 within a 0.00006 share tolerance consistent with published decimal precision. In 1980, reconstructed minus published = +0.0021336214 (0.21336214 percentage points). Retain the original 0.4417, flag the gap, and do not assert a cause. This is outside the calibration sample.

## Parameter reconstruction

- Alpha = cf_y / observed household C/Y; baseline mean annual ratios 1968–72 = 0.0151301777615144. The import composition bridge applies merchandise categories to national accounts goods/services imports, not an exact measurement. A steady-state expenditure share is the first-order CES weight; the level distribution parameter equals it only under appropriate normalization/parameterization.
- Original mu = z_y / (adjusted labor share at factor cost + z_y) = 0.0682787275040418. Preserve as reproducible legacy benchmark, not a denominator-consistent cost estimate.
- Within-source conversion: factor-cost GDP / consumer-price GDP = Table 10 employee share pc / employee share fc, conditional on the same numerator. Adjusted labor share pc = Table 12 adjusted share fc times this ratio. Mean annual mu = 0.07924498405379823; lambda_s = 0.09317617111987034. This removes the explicit valuation mismatch using the authors' denominator bridge, conditional on comparability to Script06 national-account GDP. It does not establish the representative firm's actual marginal cost share.
- IBGE cross-source diagnostic: use I.2.1 row 5 factor-cost GDP / row 11 market GDP, preserve reconciliation with indirect taxes (row 8) and subsidies (row 9). The ratio differs modestly from the authors' ratio; do not force agreement or splice. Conditional mean mu = 0.07978387510889484; lambda_s = 0.09370690865750925. Mixing vintages/source definitions remains a limitation. Prefer within-source conversion for candidate testing, not final promotion.
- Employee-only mu = 0.09198459609147011; preserve as robustness, not a proven upper bound. All original five robustness cases reproduced; corrected sample, median and ratio-of-means cases added. No quarterly labor data fabricated.

Under Cobb-Douglas, two variable inputs and cost minimization, mu = P_Z Z / (WN + P_Z Z), not imported intermediates / GDP or / gross revenue. Aggregate labor includes government and other sectors, self-employment allocation and factor incomes; imported inputs may not cover the same institutional perimeter. Markup, input coverage, valuation, factor costs and production scope must be reconciled jointly in the model's level accounts. The conditional gross revenue bridge is 1 + z_y only under the simplified one-sector assumptions. The resulting implied markup diagnostic is not a historical markup estimate and must not be used as an independent target without evidence.

## Marginal cost and fuel module

Under flexible intratemporal labor supply, first-order Cobb-Douglas costs and the stated price normalization, mc = (1-mu)(sigma*c + varphi*n) - a + mu*s_Z + (1-mu)*alpha*s_C. Common wedge s_Z=s_C gives lambda_s = mu+(1-mu)*alpha. Original lambda_s = .0823758359810901; legacy direct/indirect coefficients 82.88684% / 17.11316%; corrected MM direct/indirect 85.04855% / 14.95145%. These are algebraic contributions to a partial derivative, not historical inflation shares or full-equilibrium impulse responses. Wage indexation changes the labor-cost derivation; the flexible-wage reduction is a special case, not the final wage equation.

Approved cross-paper architecture: omega_fuel=.21432101923182997 remains exclusively in the optional definition of Z and its consistent dual price P_Z. Core uses aggregate Z/P_Z. Illustrative normalized Cobb-Douglas fuel/nonfuel subaggregate gives log P_Z=omega*log P_f+(1-omega)*log P_nf. A CES alternative requires separate elasticity and benchmark price normalization. Decomposition of input coefficient is diagnostic only; never hard-code omega in core expressions. When disaggregation is disabled in later papers, use an aggregate Z price, not omega=0. Avoid double-counting petroleum in broad price proxies. Fuel expenditure share is neither crude-only weight nor substitution elasticity.

## Structural review and competing claims

- H02: compare consumption substitution under normalized CES with historical restrictions; observed total C vs residual C must reconcile.
- T01/T02: Cobb-Douglas/CES and common/separate input price wedges; check import/output/cost fit and algebra before IRFs.
- P01: broad imported inflation vs specific fuel prices; preserve matched innovations and avoid petroleum double count.
- A01/A02/G02: mandatory GDP/gross production, expenditure/income/financing consistency; no-capital expenditure extension is not a long-run capacity model.
- W01: annual adjusted and employee labor shares retained as distributional benchmarks; acquire actual wage adjustment series and legislation separately. Compare flexible and indexed wages, with monetary accommodation on/off; distributive conflict and monetary explanations may coexist. Labor shares alone do not identify either causal mechanism. Source lead: Miebach & Marquetti (2022) sections 2 and 4.2; Gollin (2002), mixed income allocation; verify independent wage series before structural testing.
- X03: no selection by inflation fit alone. Accounting, nonlinear steady state and BK conditions first; multi-observable tests and competing literature matrix later.

Approved structural-review requirements retained in `docs/paper1_structural_review_decisions.md`. Update master claims after successful local validation; do not set `actual_result` or `final_decision` to structural-test results not yet run.

## Completion gate

Run local R audit: all nine CSVs, source comparisons, original estimates/robustness, independent corrected anchors, fuel composition, hash protection and complete CSV read-back must pass. The 1980 source gap and IBGE valuation differences are diagnostics, not parameters or shocks. No final structural candidate is promoted. Local R runtime verification completed successfully.

## Final local validation - 2026-12-12

All Script 07 core validation tests passed.

- All 68 published Table 10/12 cells reproduced.
- All 12 original labor-share observations reproduced.
- Exact annual labor-share calendar 1964-1980.
- All five original robustness specifications reproduced.
- Eleven calibration scenarios validated.
- All nine audit CSV files generated and read back.
- All protected upstream hashes unchanged.
- Canonical calibration, registry and model unchanged.

### Final calibration candidates

| Specification | alpha | mu | lambda_s |
|---|---:|---:|---:|
| Original | .01513018 | .06827873 | .08237584 |
| MM corrected | .01513018 | .07924498 | .09317617 |
| IBGE cross-source | .01513018 | .07978388 | .09370691 |
| Employee only | .01513018 | .09198460 | .10572303 |

Original values remain reproducible legacy benchmarks.
MM conversion is the preferred conditional candidate.
IBGE conversion is a cross-source diagnostic.
No canonical parameter promotion.

### Marginal-cost diagnostics

Original direct coefficient share: 82.88684 percent.
Corrected direct coefficient share: 85.04855 percent.
These are algebraic common-price coefficient shares.
They are not historical inflation attribution estimates.

### Structural review requirements

- Reconcile labor costs and the representative firm perimeter.
- Derive GDP and gross production in consistent level accounts.
- Re-derive marginal cost with historical wage indexation.
- Preserve separate consumption and imported-input price wedges.
- Keep omega_fuel exclusively in the optional Z composite module.
- Preserve the unresolved 1980 published labor-share discrepancy.
- Use labor shares as distributional benchmarks, not wage-indexation measures.
- Retain all competing economic hypotheses.
- Script 07 data audit closed; structural tests remain pending.
