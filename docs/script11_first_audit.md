# Script 011/11 | First audit of household and pricing candidates

Run `python R/11a_household_price_audit.py` from the repository root with pandas and NumPy after producing the existing 011, 11 and 09–10 tables. No registry or Dynare updates. This independent check uses committed CSVs. It does not rerun R or establish source validity for every literature observation.

## Traceability

92 evidence rows link to 27 registered sources. All 25 selected links match the evidence IDs, object, source and native value. Seven registry candidates agree with Script 11. Checked 16 household scenarios, 120 pricing cases and seven indexation rows. The [011 verification queue](../data/processed/household_price_literature_verification_queue.csv) remains in force.

- Quarterly beta 0.98 is a judgment. Sigma 1.3 and inverse Frisch 1 are transferred benchmarks. The former comes from a richer household model with habit. Nu 1.3 follows from the conditional unit money scale elasticity and equal growth assumption. Recheck labor trend scaling when consumption grows and hours remain stationary. Keep productivity trend notation separate from imported input Z.
- [Costa, Table 2](https://www.bcb.gov.br/content/publicacoes/WorkingPaperSeries/wps434.pdf#page=36) reports a monthly price nonreset mode of 0.815. Cubing gives 0.541343375 for survival across three months under a constant conditional hazard. This conversion does not reproduce all quarterly pricing dynamics.
- [SAMBA, Table 3](https://periodicos.fgv.br/bre/article/download/57573/56084/122031#page=39) reports 0.74 and 0.33 for freely set consumer price stickiness and indexation. [Pricing equation](https://periodicos.fgv.br/bre/article/download/57573/56084/122031#page=20) uses past overall CPI and the target. Mapping that target to constant domestic trend is a project assumption. Epsilon 6 implies desired gross markup 1.2. These are comparison values, not 1970s estimates.

## Return consistency

For deterministic CRRA growth, gross real marginal return equals consumption growth raised to sigma divided by beta. [Growth diagnostics](../output/estimates/script11/euler_growth.csv) add illustrative spreads to the realized government return only to show sensitivity. Imposing the 1.01914% quarterly proxy with beta 0.98 implies about −3.05% annual consumption growth. Even zero growth requires 2.0408% quarterly. Keep the difference unidentified. Locate real household consumption per person and a maturity-matched ex ante return, reconcile the growth convention, then test beta and opportunity cost jointly. Do not infer a structural premium or MIU weight from this comparison.

## Counterfactual design

Under the common CPI and domestic inflation trend assumption, let G equal gross inflation divided by gross automatic price adjustment. Finite Calvo dispersion requires theta times G raised to epsilon strictly below one. With no automatic adjustment and epsilon 6, 0.75 is just below 0.750514 in 1968–72 but above 0.745493 in 1967–72. The benchmark 0.541343 passes all four [windows](../output/estimates/script11/inflation_windows.csv). Thirteen of 30 literal unindexed cases fail. Blanks indicate no finite dispersion under this test. A finite value does not demonstrate equilibrium determinacy. See [dispersion limits](../output/estimates/script11/dispersion_limits.csv).

Propose trend-only versus hybrid for the lagged price feedback experiment. Both share steady-state dispersion of one under common trends. Keep nominally fixed nonreset prices as a separate experiment with its own steady state and validity checks. Keep wage indexation as an independent switch in the wage-by-policy design. Verify institutional timing and the 1980 amendment separately. No preference or rigidity selected on numerical feasibility alone.
