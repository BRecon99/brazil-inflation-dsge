# Script 11: household preferences and price setting

Literature calibration, not new econometric estimation. Source evidence comes from revised 011; original definitions and limitations are retained. No registry or Dynare edits.

## Selected candidates
- beta = 0.980000000: Rounded literature judgment; no pooling Evidence: H41;H34;H45;H46;H49. Primitive quarterly subjective discount factor, not SAMBA effective beta or debt yield.
- sigma = 1.300000000: SAMBA posterior mean; prior-sensitive Evidence: H28;H16;H18;H50. Requires growth-compatible labor utility if household consumption grows and hours are stationary; no habit in historical baseline.
- varphi = 1.000000000: SAMBA calibrated inverse labor elasticity Evidence: H29;H17;H19;H51. No historical micro identification; conditional on labor utility specification.
- nu = 1.300000000: nu=sigma, unit scale elasticity conditional on C/Y and monetary aggregate Evidence: M01;M02;M03. Not direct estimate of structural curvature; equal curvature preserves proportional growth under constant opportunity cost.
- theta = 0.541343375: Monthly nonreset probability cubed; equivalent quarterly hazard Evidence: P03;P01;P14;P20. Keep previous candidate for controlled comparison; not a 1970s estimate. Independent monthly hazard conversion is conditional. Revisit jointly with indexation.
- epsilon = 6.000000000: CES differentiated domestic goods benchmark Evidence: P21;P18;P19. Differentiated domestic goods, NOT Armington eta or export eta_x.
- gammaI = 0.330000000: SAMBA lagged CPI weight; complement on constant domestic trend Evidence: P15;P02. Modern Brazil prior, not a 1970s estimate. CPI lag, not automatically domestic price lag. Full steady-state indexation conditional on common inflation trends.

## Conditional steady-state diagnostics
- Aggregate gross GDP trend: 1.015823808392. CPI gross inflation: 1.048995251092. M0/GDP quarterly: 0.249407431889.
- Assuming consumption growth equals aggregate GDP trend, household real rate = 4.144857% quarterly, compared with government debt return 1.019141%. This is a diagnostic, not a solved return or calibrated wedge.
- Hybrid baseline: gammaI 0.33; relative reset price 1.000000; dispersion 1.000000. Unindexed counterfactual dispersion 1.038010.
- Wage laws and interval inputs: see wage_indexation_institutions.csv. Aggregate indexation intensity, coverage, wage contract timing and transition require structural mapping.
- Gross desired markup is epsilon/(epsilon-1); this is not necessarily the realized aggregate markup under trend inflation.
- Household utility trend scaling is an option for review, not an implemented model. No money utility weight or generalized Phillips curve slope selected.

## Model review decisions
- **Household growth and labor**: Use growth-compatible utility or explicitly trend-scaled labor disutility. Aggregate GDP growth is not established per-capita consumption growth. A possible deterministic trend Z scales labor disutility by Z^(1-sigma); derive Euler and labor FOCs consistently.
- **MIU growth compatibility**: nu=sigma permits proportional consumption and money growth with fixed money weight and constant opportunity cost. Alternative nu requires e.g. deterministic Z^(nu-sigma) money-weight scaling; not an unchanged primitive preference specification.
- **Household asset return and UIP**: Do not equate broad government real debt return with household marginal Euler return. Reconcile assets, risk premium, nominal rates and UIP; no wedge chosen here.
- **Household monetary aggregate**: mbar is M0 per quarterly GDP for government accounting. Household liquidity could differ; do not calculate chi_m without a justified money concept and normalization.
- **Positive trend pricing**: Hybrid indexed Calvo baseline, with common CPI/domestic trend and no steady-state price dispersion. Derive reset pricing, growth-adjusted discounting, dispersion and the CPI-lag inflation equation. Unindexed counterfactual requires generalized positive-trend pricing.
- **Indexation history**: Historical baseline includes price and wage indexation; wage timing from laws (4 then 2 quarters), coverage and wage-weighted intensity unresolved. Explicitly derive staggered wage cohorts and replace flexible-wage closure. FX indexation belongs to policy block. Do not infer Calvo wage probability from fixed contract length.
- **Stock-flow normalization**: mbar uses quarterly GDP denominator; bbar and dbar use annual GDP ratios. Reconcile denominators, real versus nominal debt, and growth dilution in consolidated budget before Dynare.
- **Remaining calibrations**: eta and eta_x, monetary rule rhoi/phiPi/phiE or revised rule, rhoa and relevant shock sizes, plus any steady-state closure parameters.
- **Literature gaps**: Direct 1960-80 Calvo not established; Cardoso exact regression tables unavailable. SAMBA prior-sensitive; Costa modern frequency conversion conditional; no estimate pooled across models.

## Source audit
See household_price_calibration_evidence.csv for evidence IDs, source definitions, links and verification. Revised 011 verification queue remains unchanged. Source limitations must survive the paper write-up.

## Integration
Script 99 and run_all.R remain unchanged. Add this output only after the remaining blocks and model review; do not copy all diagnostic quantities into Dynare.
