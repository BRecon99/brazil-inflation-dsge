# Script 012: trade elasticities and relative-price evidence

## Scope
Historical evidence database for Paper I-III. The seven previously calibrated household/pricing parameters are unchanged. No live parameter selection or registry/Dynare edits.

## Evidence conventions
Source-native elasticities and horizons are preserved. Aggregate import-demand, Armington, export supply, export demand and production substitution are not interchangeable. Do not pool companion versions. Conditional export sign reversal assumes a comparable price denominator. No annual-to-quarterly exponentiation for elasticities.

## Relative-price mechanism
Maintain st = e + pFstar - pH for broad foreign consumption goods; sZ = st + omegaZ, where omegaZ = pZstar - pFstar. Same currency and comparable price definitions are essential. Export demand uses st only under a common foreign competitor price and domestic export-price assumption. If needed later, introduce distinct export competitiveness measurement rather than assume it equals conventional ToT. Conventional historical ToT is export/import; the GM convention is inverse only under matched baskets. Cardoso-Fishlow Table 4.7 and Serra Table 5 are annual diagnostics, not direct quarterly st or omegaZ series. Source-native percentage changes and inverse sign-aligned log changes are both retained. Correlations use annual changes, no significance claims; two-observation windows intentionally return NA.

## CES architecture
Normalized CES production is accepted for full candidate model; eta_z=1 nests Cobb-Douglas. eta_z=0.3 remains a proposed literature-informed scenario, not a Brazilian estimate. Preserve steady cost shares and derive factor demands, price dispersion and accounting consistently. At fixed wages/output, first-order marginal-cost sensitivity to input prices equals the input cost share; substitution changes quantity and external-bill response. Distinguish gross output from GDP value added.

## Four experiments
A common price + Cobb-Douglas; B input wedge + Cobb-Douglas; C common price + CES; D input wedge + CES. Interaction D-C-B+A. Compare identical historical inputs and consistent steady states. No double counting foreign-price innovations. Report inflation, GDP, imports, exports, trade balance and debt; retain null findings.

## Cross-paper application
Collor trade opening and Plano Real can change tariffs, import availability, exposure and effective landed prices. Do not represent liberalization mechanically as eta_z changes. Tariff-inclusive prices affect private choices; tariff revenue is domestic fiscal income, not external import payment. Separate these wedges before simulating later plans.

## Limitations
Primary table screenshots unavailable for several PDFs; final Bodenstein et al. Table 2 verified in extracted text (0.40 oil and 1.1 nonoil); transcriptions labeled. Historical direct estimates of household Armington and imported-intermediate CES elasticity not established. Zini and Abreu-Horta original tables pending. 012 does not construct a quarterly wedge; this needs a broad foreign price comparator and a suitable input series. Do not reinterpret B639 as pure oil or pure intermediates; Script 05 may need revised measurement and innovations before historical simulations.

## Outputs
- data/processed/trade_elasticity_literature_evidence.csv
- data/processed/trade_relative_price_history.csv
- data/processed/trade_relative_price_episode_diagnostics.csv
- data/processed/trade_relative_price_correlations.csv
- data/processed/trade_mechanisms_matrix.csv
- data/processed/trade_literature_verification_queue.csv
- data/processed/trade_optional_datasets.csv
- data/processed/trade_model_experiment_design.csv
- data/processed/trade_calibration_decision_queue.csv
- data/raw/trade_elasticity_literature/{sources,evidence,cf,serra}.csv
