# Script 06 — targeted trade, fuel and expenditure accounting audit

## Scope and Git history
Standalone R/06_trade_fuel_accounting_audit.R; generated files output/estimates/script06/. Combines completed Script04/04.1 and Script05 branches using their exact final commits as parents; canonical baseline, registry and original scripts untouched. Local upstream audit outputs needed; regenerate 04i/05 using existing scripts if absent. Local R execution and binary workbook inspection completed. No capital accumulation introduced.

## Sources
IBGE I.2.1 nominal GDP, goods/services exports/imports and household/private consumption. Direct label and numerical matching to committed 1964–80 trade data and 1967–72 Script07 consumption anchors; fiscal denominator matches at factor 1000. Attempt uniquely labelled general government consumption, fixed capital formation, inventory changes and total capital formation on same workbook. Preserve label/row inventory and report ambiguity or missing series; no residual labelled as observed investment. If government consumption label unavailable, explicit fiscal workbook bridge. Directly check expenditure identity when total investment available; historical discrepancies remain diagnostics rather than silently adjusted.

Doellinger, Faria and Cavalcanti (1974), A política brasileira de comércio exterior e seus efeitos: 1967/73, Table VI.2, printed p119, PDF p129: https://repositorio.ipea.gov.br/server/api/core/bitstreams/ff8e3f83-fe3c-41e3-925b-ed6d585cdaeb/content#page=129. All 36 original table cells visually reconciled; percentages in FOB USD merchandise imports; underlying Comércio Exterior do Brasil — Importação 1967/71 and CACEX 1972. Applying composition to national-account imports of goods and services is an approximation, not exact identity. Preserve original x_y=.0668556457243049, cf_y=.0104582739749032, z_y=.035853562993291, cH_y=.778162066628834 (derived residual). Total m_y=.0758806466278141; capital bridge=.0289694011121473, other=.0005994085474726, omitted=.0295688096596199. Modeled categories 61.0325% of aggregate imports. Net-export level arithmetic x-cf-z=.0205438087561107 versus x-m=-.0090250009035092; neither is a predicted steady-state balance from the deviation equation. Original sample and median sensitivity preserved.

IPEA 1978 energy dossier, existing source transcription and processed comparison; 1960–75 separate fuel and raw materials, 1976–77 crude oil only and combined other categories. Published discrepancies 1967 +3pp, 1972 -.9pp; retain source data, no normalization or interpolation. 1968–72 omega_fuel=mean(fuel/(fuel+raw))=.21432101923183; ratio of mean GDP bridges .213076235754358; excluding 1972 .220130573402845; cross-source fuel/Doellinger intermediate .224165618414968 diagnostic only. IPEA direct composition bridge fuel/GDP .00802853083208026, raw/GDP .0296506162753234, combined .0376791471074036, differs from original Doellinger z_y. Conditional original-z split z_fuel_y=.00768417216381475 and z_nonfuel_y=.0281693908294762. These are nominal expenditure weights, not physical import dependency, not oil production elasticity or pure crude weight. Fuel price proxy and nonfuel price proxy must be independently compatible, B639 not automatically nonfuel. Do not mechanically apply time-varying nominal expenditure weights as exogenous parameters.

IEA (1983), Quadro 1, printed p5, PDF p8, https://iea.agricultura.sp.gov.br/ftpiea/RP/1983/relat-1183.pdf#page=8, visually checked 2026-12-11. Source FGV Conjuntura Econômica diverse issues, USD million. Petroleum and derivatives, not crude only. Preserve 1972–81 table including original trade balance/current account/debt/reserves for context only; do not automatically use debt values in Script08. 1980 petroleum 9405/22960=40.96254% merchandise imports. FGV April1977 archive separate vintage: overlap 1972–76, differences notably 1975/76; compare published totals and sums of monthly values, no splice. Source differences may be revised estimates or classification, not established. 1981 retained in raw evidence only outside Paper I. Annual IEA petroleum/GDP bridge uses national-account M/Y and is not direct measured petroleum/GDP. Existing Script05 annual oil prices reused; value share is not oil price or volume.

## Structural accounting
Keep original benchmark but its cH_y residual may include private investment, inventories, other omitted demand and valuation differences. Compare observed household C/GDP (Script07 independently extracted) and conditional domestic household C/GDP=C/GDP-cf_y bridge. Do not infer omitted private investment from residual difference alone. Reuse Script04.1 validated isoe_y=.026694976779578, 1969–72, original 1968–72 G/IG anchors unchanged. Conditional residual .751467089849256 mixes windows, explicit common 1969–72 diagnostic. Non-government/non-SOE fixed capital formation subtraction conditional on consistent institutional perimeter; no assignment of all capital imports to SOEs. Total GFCF includes public/private investment; inventories separate. SOE gross investment does not automatically equal deficit or government transfers; distinguish own funds, domestic/external borrowing, consolidated government support. Do not count same investment or imported goods twice.

Nominal GDP=final expenditures+exports-imports at consistent national-account valuation. In simplified model with imported intermediates as the only intermediate input deducted and all other conditions aligned, nominal gross output/GDP=1+z_y; illustrate share rescaling by 1.035853562993291, not new baseline. Actual gross output includes domestic intermediate transactions and valuation adjustments, so not inferred exactly from this bridge. Structural review should derive production/value-added observation equations, use consistent relative prices, denominator and expenditure weights, separately represent imported investment demand if needed, reconcile external balance and debt dynamics. Current model uses GDP-share inputs in gross-output resource constraint; no automatic change. The no-capital baseline can explore short-run expenditure/financing, not future capacity gains. Preserve orthodox, structuralist and developmentalist mechanisms and multi-observable fit, separate price innovation identification from expenditure exposure. No new AR estimation. 

## Completion gate
Core validations and output read-back must pass locally. If total investment label unresolved or expenditure gap substantial, inspect the printed source inventory before declaring full observed expenditure accounting verified. No source or live model promotion solely based on inflation fit. 

## Final local validation - 2026-12-12

Status: CORE VALIDATION PASSED.

All 18 expected audit outputs were generated.
All upstream database, calibration, registry and model hashes remained unchanged.

### GDP and source reconciliation

- Fiscal GDP conversion factor: 1000.
- All 17 Paper I observations agree numerically.
- All five steady-state observations agree numerically.
- Eleven pre-1964 discrepancies preserved.
- Maximum historical relative discrepancy: 0.05599104 percent.
- Cause of historical discrepancies remains unverified.

### Direct IBGE expenditure observations

- Sheet I.2.1 year axis verified, including original year footnotes.
- GDP row 11; household consumption row 14.
- Government consumption row 15; fixed investment row 16.
- Inventory changes row 17; exports row 18; imports row 19.
- Published expenditure GDP row 21.
- Total investment reconstructed from fixed formation and inventories.
- Negative inventory change in 1979 preserved.
- Maximum original component discrepancy: 0.001640804 percent of GDP.
- No artificial adjustment to historical expenditure observations.

### Structural accounting results

- Original residual consumption share: 0.7781620666.
- Observed household consumption share: 0.6907413764.
- Conditional domestic household consumption bridge: 0.6802831024.
- Residual minus domestic household bridge: 0.097878964.
- Conditional SOE residual: 0.751467090.
- Represented net exports: 0.020543809.
- Observed national-account net exports: -0.009025001.
- Omitted import bridge: 0.029568810.
- These are level-accounting diagnostics, not model predictions.

### Decisions

- Original calibration retained.
- Preferred fuel-weight candidate: 0.2143210192.
- SOE investment candidate: 0.0266949768.
- Fuel and SOE candidates not promoted to the canonical model.
- Resource accounting and price mapping deferred to structural review.
- No structural hypotheses accepted or rejected solely from this audit.
- Script 06 core data audit closed.
