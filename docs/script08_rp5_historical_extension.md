# Script 08.3 | External financing and RP5

## Structural decision

Keep D2-A as the benchmark with a fixed calibrated public share of external debt. The 1970–72 share near 59.89% remains provisional within its source perimeter. Reconcile the perimeter before applying it to any broader stock. A stock share does not identify the allocation of new borrowing. D2-B uses observed or regime shares for conditional exercises. Reserve D2-C for compelling evidence of endogenous composition.

Firms retain their existing production and pricing decisions. Record nonpublic external borrowing, repayments and interest passively, with a matching cash-flow counterpart in the relevant sector. Consolidate each liability once. Principal refinancing belongs in financial flows, interest in primary income. Only public obligations enter the fiscal budget directly. No new household foreign instrument, bank optimization or firm debt Euler equation. Reopen firm optimization only if institutional evidence and robust multi-observable tests show material deterioration when omitted.

## Reproduction and status

Run `Rscript R/08c_rp5_historical_extension.R` from the root after 008 and 08b. Standalone audit only. Live calibration and registry remain frozen. The two CSV outputs in output/estimates/script08 were computed independently and cross-checked in Python field by field. Native R replication remains pending. Compare numerically within 1e-7. No new parameter estimates.

The rp5_annual_inputs.csv and rp5_quarterly_inputs.csv files under data/raw/historical_external_debt preserve the earlier research transcriptions. These are snapshots with derived columns. Original scans and rate conventions still require verification. Amounts in USD millions, spreads in quoted annual percentage points. Missing entries stay blank.

## Annual panel

Use 1967 solely to initialize changes and lags. Use Serra stocks, service and deficit from the external debt master, Bresser exports and the WDI current USD GDP denominator checked against 08b. Reverse both annual deficit signs for surplus-positive CA. The legacy gross_bresser label is disputed and excluded. Preserve the reported 1967 trade balance discrepancy. Stock ratios use year-end stocks over annual GDP. Reserve coverage divides year-end reserves by that year's service, a retrospective measure.

All five candidates have 13 annual predictor rows, including one-year lags. A uses net debt/GDP, B adds CA/GDP, C separates gross debt/GDP and reserves/GDP with CA/GDP, D uses log gross debt over reserves and E adds CA/GDP to D. Never include net and both components simultaneously. Prefer lagged information for pricing tests. Contemporaneous year-end values can leak future information.

- Bacha–Díaz-Alejandro has seven annual observations over 1974–80 including partial 1974. Compare Sachs/Fishlow separately.
- [Abreu–Fritsch Table 3.2](https://www.econ.puc-rio.br/uploads/adm/trabalhos/files/td105.pdf#page=15) supplies six identical 1.0 readings through 1973. Treat both splices as sensitivities. Check the independent circa-1972 anchor. Keep FGV Table 6 nonfinancial borrowers and effective costs separate.
- [FGV Table 2](https://periodicos.fgv.br/rce/article/download/72619/69867/150521#page=2) supplies 21 quarterly aggregate spreads from 1974Q2 through 1979Q2. Keep Resolution 63 and Law 4131 separate. Test both 1.44 and 1.48 for 1978Q3.
- [OECD CA](https://fred.stlouisfed.org/series/BPBLTT01BRQ637N) is NSA from 1969Q1. Sum four trailing quarters. BCB SGS 3563 registered gross debt starts in 1970Q4. All 11 Q4 stocks agree with the master registered series. Divide both by prior calendar year GDP for scale only. No real-time vintage guarantee. No quarterly reserve series here, so only gross debt and CA diagnostics are feasible quarterly.

## Evidence and next checks

CA was negative in all 13 years while reserves rose in nine. In 1978 Serra records a deficit of 6,990 and reserve accumulation of 4,639. In 1979 the deficit was 10,742 and reserves fell 2,206. Allow financing and valuation effects. Test CA as a separate predictor. Stock changes alone cannot identify petrodollar inflows. OECD minus Serra CA reaches −1,012 in 1977. In 1978 Bresser reports −5,927 against Serra −6,990 and OECD −6,996. Preserve source sensitivities.

post79 equals one from 1979 inclusive. Only two annual baseline observations and two quarterly FGV observations fall on this side. Treat the transition descriptively and distinguish 1982 rationing. For 08.4 reconcile the funding benchmark and quotation basis with Script 01 before adding any spread. Avoid counting the Eurodollar–Treasury wedge twice. For 08.5 compare common samples, influential observations, sign restrictions and holdouts where feasible. Keep the simplest defensible specification.
