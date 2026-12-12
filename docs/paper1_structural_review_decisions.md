# Plano Real research agenda — approved structural review decisions

**Decision date:** 12 December 2026
**Scope:** Paper I (Brazil, 1964–1980), with compatibility across Papers II and III.
**Status:** Research requirements and approved design direction; not implemented or structurally tested.
**Suggested repository location:** `docs/paper1_structural_review_decisions.md`.

## 1. Accounting and measurement: mandatory acceptance gates

- Preserve original historical fiscal and trade GDP denominators. The factor-of-1,000 conversion reconciles all 17 Paper I years and all five 1968–1972 calibration years. Eleven pre-1964 differences remain documented (maximum relative discrepancy 0.05599104%). Their cause is not established.
- Preserve the original IBGE I.2.1 expenditure components and statistical reconciliation residual. The largest component discrepancy is 0.001640804% of GDP (1965); published expenditure GDP and published GDP agree in all 17 Paper I years. Do not adjust raw observations or interpret the discrepancy as a structural shock.
- Derive a model-consistent social accounting matrix and stock-flow accounts before accepting any structural specification. Require consistent production/value added, expenditure, income, household, firm, government/SOE, external and financial accounts; reconcile counterparties, valuation, timing, units and consolidation. Document missing empirical income-side evidence rather than fabricate it.
- Distinguish gross production Q from GDP/value added Y. Under a simplified one-sector model with imported intermediates as the only intermediate consumption and no additional valuation wedges, nominal GDP = P_H Q - P_Z Z. Derive the real GDP observation equation separately, with a stated deflation convention. Do not equate a terms-of-trade loss automatically with a decline in real GDP.
- Derive nonlinear levels and steady state first, then log-linearize; accounting identities must hold exactly in the theoretical economy (up to numerical precision in implementation). Validate residuals, steady state and Blanchard–Kahn conditions before IRFs and historical simulations.

## 2. Resource constraint, trade and investment

- Preserve the original calibration as a reproducible benchmark, not an endorsement of its accounting interpretation: x_y=.0668556457, cf_y=.0104582740, z_y=.0358535630, cH_y=.7781620666 (residual).
- Direct IBGE household C/GDP=.6907413764; conditional domestic consumption bridge=.6802831024. Original residual exceeds the bridge by .097878964 of GDP. Conditional SOE inclusion leaves .071183987; common 1969–1972 window leaves about .073779. Do not label these gaps as pure private investment.
- Reconstruct total investment from observed fixed capital formation and inventory changes; preserve signed inventory movements. Evaluate domestic versus imported investment demand, ordinary government versus SOE versus private investment, other imports, inventory allocation, and the institutional financing perimeter. Avoid double counting; do not assign all capital imports to SOEs.
- Capital and other import bridges=.0289694011 and .0005994085 of GDP. Represented NX=.0205438088 versus national-accounts NX=-.0090250009. These are level diagnostics, not predicted model balances; merchandise-composition to national-account import mapping is approximate. Reconcile trade and external debt, distinguishing economy-wide balance from public external debt.
- Retain the no-capital-accumulation benchmark. Investment expenditure can affect demand, imports and financing without a capital stock; it cannot establish long-run capacity effects. SOE candidate isoe_y=.0266949768 (1969–1972), not a canonical parameter yet. Preserve missing 1966–1968 SOE observations, common-window comparisons and separate financing alternatives.
- Under the simplified production-account assumptions only, gross output/GDP=1+z_y=1.035853563. Re-derive expenditure weights on consistent denominators; derive mu from firm cost minimization, taking account of markups, rather than equating it mechanically to Z/GDP or Z/gross revenue. Re-derive alpha and lambda_s, including the previously reported direct/indirect cost transmission decomposition. Consider separate export competitiveness, consumer import prices and input prices rather than forcing all to share one relative-price wedge.

## 3. Approved modular fuel definition — cross-paper architecture

- The user approves introducing omega_fuel into the definition of the imported intermediate composite Z, not into the common core equations. Core production, firm cost minimization, marginal cost, resource/trade accounting and price-setting blocks should use Z and its consistent dual price P_Z (or its relative price s_Z) rather than repeatedly hard-coding fuel weights.
- Preferred Paper I nominal expenditure-weight candidate: omega_fuel=.2143210192 (1968–1972 mean of within-source fuel/(fuel+raw materials)). Robustness: .2130762358 (ratio of mean GDP bridges), .2201305734 (exclude 1972), .2241656184 (cross-source diagnostic only). Conditional decomposition of original z_y: fuel=.0076841722, nonfuel=.0281693908. These are bridges, not pure crude oil weights or technological elasticities.
- Illustrative unit-normalized Cobb–Douglas composite: Z=(Z_f/omega)^omega (Z_nf/(1-omega))^(1-omega) and dual P_Z=P_f^omega P_nf^(1-omega), for 0<omega<1, same currency and valuation. This is an illustrative candidate; derive an internally consistent CES alternative if needed, with separate substitution elasticity and calibration of distribution parameters to steady-state expenditure shares. Do not assume the empirical expenditure weight identifies the elasticity.
- With constant benchmark weights, log-linear composite inflation is pi_Z=omega*pi_f+(1-omega)*pi_nf for the illustrative Cobb–Douglas price index (also the first-order cost-share relation for a compatible CES around its steady state). Use consistent exchange-rate conversion and relative prices. Never double-count petroleum by treating an unadjusted broad import-price proxy as a clean nonfuel index.
- Papers II/III may use an aggregate imported-input price and composite Z directly, switch off explicit decomposition, or retain it if evidence warrants. Turning off disaggregation is NOT setting historical fuel consumption to zero. Keep fuel module optional and documented, with comparable core equations and no unintended structural breaks. Do not change weights mechanically with contemporaneous nominal expenditure shares; independently calibrate era-specific weights if the module is retained.
- Preserve fuel versus crude-only classification changes, FGV/IEA petroleum vintage differences, and distinction between price, quantity and value shares. Oil shock identification must be separate from expenditure exposure; compare oil-specific and broad foreign-price alternatives without assuming all oil-price innovations are supply shocks.

## 4. Previously approved structural-review commitments retained

- Preserve orthodox, structuralist, developmentalist and inertial explanations as competing or complementary hypotheses, not predetermined conclusions. Maintain and update the mechanisms and literature comparison matrix across all three papers, including claims P01, H02, T01, T02, A01, A02, G02, X02 and the other existing claims. Record predictions, literature, evidence, equations, tests, outcomes, rejected alternatives and identification limitations.
- Include historical nominal wage indexation and wage dynamics in Paper I now, with an indexation-off benchmark; distinguish wage from price indexation and avoid duplicated persistence. Preserve 2x2 wage indexation on/off x monetary accommodation experiments, including interaction effects and admissible policy/fiscal closures. Distinguish DSGE contrasts from historical causal regression evidence.
- Preserve 2x2 oil shock on/off x II PND on/off experiments, matched shocks, financing assumptions and initial conditions. Compare historical 1973–74 and 1979–80 episodes separately. Evaluate imported investment and SOE financing without prejudging inflation effects.
- Preserve candidate Cobb–Douglas/CES x common/input-specific price-wedge design; retain original parameters, robustness cases and rejected specifications in reproducible records. Maintain debt, seigniorage, monetary/fiscal regime, exchange-rate and external financing questions in their respective blocks.
- Keep risk-premium baseline direction rp=phiD*d+eps_rp, with small positive closure parameter and sensitivity, distinct from a causal historical spread estimate; reconcile debt and asset perimeters. Retain original benchmark while auditing.
- Model selection: accounting and equilibrium hard gates first, then IRFs and historical simulations with observed innovations, then predeclared multi-observable fit (inflation, output/GDP, wages, consumption, investment, external balance, debt, exchange rate, rates, money as available). No inflation-only selection; report coverage, failed specifications and tradeoffs. No causal historical claim based solely on simulated regressions.

## 5. Implementation order and unresolved items

1. Finish parameter audits, beginning with Script 07; no premature promotion to the canonical model.
2. Review full model in levels, with institutional and valuation accounts and modular definitions. Derive the price index, input demand and marginal cost jointly; check identification and data coverage.
3. Establish balanced steady state, exact accounting identities, valid linearization and determinacy; compare the original and corrected specifications with transparently documented changes.
4. Run IRFs, historical simulations and factorial counterfactuals; update the master claims matrix with actual results and decisions; compile bibliography and writing plan.

The specific Z aggregator functional form, price proxies, substitution elasticities, investment closure, empirical income-account coverage and final parameter values remain open. The fuel module is approved as an architectural change, but its numerical calibration and full structural implementation remain subject to the above gates. No GitHub, canonical registry or Dynare modification is implied by this record.

## 6. Validated Script 07 evidence

Local Script 07 core validation completed on 2026-12-12.

- Original alpha, mu and lambda_s retained as legacy benchmarks.
- Preferred conditional mu: .07924498405379823.
- Preferred conditional common-price lambda_s: .09317617111987034.
- Independent IBGE mu diagnostic: .07978387510889484.
- Eleven calibration scenarios retained.
- Aggregate labor income and firm-level costs must be reconciled.
- Re-derive marginal cost after introducing wage indexation.
- Annual labor shares are distributional benchmarks, not direct wage-indexation observations.
- Fuel module architecture validated; no omega_fuel in core expressions.
- All previously approved social accounting and model-selection gates remain mandatory.
- No final parameter promotion or completed structural experiments.
