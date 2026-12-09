# Script 01 alternative specification audit

User decision (2026-12-08): historical USD LIBOR baseline, legacy effective-annual conversion, AR(2), 1968–1972 historical mean, narrative US monetary shocks, immediate replacement of affected live parameters on experimental branch. Original checkpoint: fd58538bcc59d2bcfec701a049f9db231b9bbc05.

## Sources and limitations

- Bank of England IUMAED3O: monthly average 3-month USD Eurocurrency offered rate (historical LIBOR-family benchmark). IUMAED3A: monthly average Eurodollar deposit mid-rate. Official catalog: https://www.bankofengland.co.uk/boeapps/database/FromShowColumns.asp?searchText=usd ; methodology: https://www.bankofengland.co.uk/statistics/details/further-details-about-wholesale-discount-data . Exact 1964–1980 downloads could not be verified in the preparation environment. Do not use sterling LIBOR or backfill absent months.
- OECD/FRED IR3TED01USM156N: 3-month/90-day Eurodollar deposits for United States, monthly from 1960; https://fred.stlouisfed.org/series/IR3TED01USM156N . This is a diagnostic proxy, not contractual LIBOR. Independent calculation from published 1968–72 observations, using legacy conversion: historical mean 0.01787407490851, centered AR(2) coefficients 1.19559166039313 and -0.441941549625576, residual SD 0.002272873216288, maximum companion eigenvalue modulus 0.664786845256113, 18 transitions. No promotion on proxy evidence.
- Romer and Romer (2004), https://doi.org/10.1257/0002828042002651 ; original shock column in Miguel Acosta's replication at https://github.com/miguel-acosta/RomerRomer2004/tree/05a6c7a0b976deaffe89d3542150bed2ba1e185f . Pinned output/rrshocks.csv inspected: 143 meeting records in 1969–1980, 48 quarters represented; 1969Q1, 1971Q3, 1972Q3, 1972Q4 contain missing original meeting shocks. Strict complete-quarter aggregation yields 44 quarters. 1964–68 unavailable. The updated column is separate, not silently substituted.
- No newly retrieved third-party raw data are committed to the public repo. Local audit data and outputs are ignored pending rights review; maintain local backup and share only approved diagnostics.

## Implementation and econometrics

Run R/01_world_interest_rate_audit.R from root, with sandwich and tseries installed. It tries official data downloads and accepts a manually saved CSV at data/raw/script01_audit/IUMAED3O.csv (DATE plus IUMAED3O), IUMAED3A.csv (DATE plus IUMAED3A), IR3TED01USM156N.csv (observation_date plus series code), rrshocks.csv (pinned original meeting file). No existing input is overwritten. On a failed download, use the official source or pinned file manually. Exact offered-rate data take precedence only if all 20 baseline quarters exist; otherwise the proxy is clearly marked diagnostic. Quarterly rates are (1+mean annual quote/100)^(1/4)-1 by user selection; quote-consistent sensitivity uses simple ACT/360 91-day return for deposits and bank-discount 91-day return for bills, subject to contractual convention verification.

Center on arithmetic mean of 20 quarterly observations; regress centered level on two lags without intercept; 18 transitions. Compare centered and unrestricted AR(1)/AR(2) on identical samples; robust SE conditional on estimated centering; stationarity via companion roots; ADF/KPSS low-power and bounded p-values; Ljung–Box; leave-quarter-out removes all affected regression rows; deterministic residual bootstrap conditional on initial values and maintained stationary AR(2), re-estimates mean. Bootstrap is a diagnostic, not valid uniform near-unit-root inference. Unrestricted fits and historical means recorded. Historical innovations use consecutive calendar lags. Narrative shock is summed meeting shocks in annual target-rate percentage points, divided by 100; missing quarter never becomes zero. Conditional projection of rate residual on narrative shock includes intercept; policy contribution = loading times observed narrative shock, residual remainder includes intercept. Full-window projection and pre-shock comparisons; not proof of causal transmission or orthogonal structural DSGE disturbances. No causal claim for pre-1969; no implicit zero filling.

## Integration gate

The requested immediate live replacement is blocked by unverified historical offered-rate coverage, benchmark/maturity mismatch with contractual loan rate, and unresolved nominal versus real debt accounting. Do not overwrite Script 01 or change Script 99's sole-writer rule. Once verified, model AR(2): istar = rhoiw*istar(-1) + rhoiw2*istar(-2) + eps_iw (or explicit narrative loading and a remaining shock in a separately tested policy specification). Add rhoiw2 to parameter declarations and registry via Script 99, use nominal mean under a distinct symbol i_star_nominal_ss, and distinguish the debt-servicing rate rstar_ss. Script 08 must rebase its annual financing wedge to the chosen dollar benchmark: contractual LIBOR plus Brazil spread minus selected benchmark, not automatically the Brazil spread alone if maturities/quotes differ. Recompute 08 outputs, 14 inventory, 14a and 99 crosswalk; update model units and test steady state and BK before promoting. Existing parameter and model outputs intentionally frozen. Historical shocks can be projected without changing live model, but causal DSGE simulations are not yet identified.

Local validation: confirm main untouched; run standalone in branch, inspect source_coverage.csv, ar_model_comparison.csv, ar_coefficients_uncertainty.csv, stationarity_tests.csv, leave_one_quarter_out.csv, bootstrap_intervals.csv, narrative_shock_quarterly.csv, narrative_transmission_mapping.csv, experimental_parameter_candidates.csv, integration_gate.csv and input_manifest.csv in output/estimates/script01. Independently compare proxy anchors above if original vintage unchanged. This code has not been executed in R in the preparation environment.


## Local execution and statistical assessment — 2026-12-09

User-provided R console output from f38a936 confirms the standalone experimental audit and independent validation passed after correcting the source-specific date parser. All 204 TB3MS months and 68 original quarterly quotes reproduced; OECD proxy has 204 months and 20 baseline quarters; both BoE requests returned HTTP 500, so no actual offered-rate observations were retrieved. Original registry, rate calibration and Dynare model remained unchanged. This is local execution of the proxy specification, not verification of contractual LIBOR.

### Matched 1968–1972 model comparison (18 transitions)

| Model | AIC | BIC | Innovation SD | Max companion modulus | Residual ACF1 | Ljung-Box p |
|---|---:|---:|---:|---:|---:|---:|
| Centered AR(1) | -162.122668 | -160.341925 | .002466690556 | .837823991 | .414793403 | .174950037 |
| Centered AR(2) | -164.159886 | -161.488771 | .002272873216 | .664786845 | .157667863 | .159984203 |
| Unrestricted AR(1) | -160.134079 | -157.462964 | .002541800597 | .839142826 | .414152385 | .174745393 |
| Unrestricted AR(2) | -162.161557 | -158.600070 | .002347304399 | .664550568 | .157499319 | .159452197 |

AIC difference 2.0372 and BIC difference 1.1468 favor centered AR(2) over centered AR(1), modest evidence, not decisive. ACF1 falls ~62%; Ljung-Box fails to reject residual autocorrelation null for both models with low power. Report information criteria as conditional on sample centering (the historical mean is estimated from the same sample, not an independently known fixed constant).

### Selected proxy AR(2) estimates and uncertainty

| Parameter | Estimate | OLS SE | HC1 SE | NW2 SE | Conditional bootstrap 95% percentile interval |
|---|---:|---:|---:|---:|---|
| First lag | 1.19559166039313 | .219539253 | .235389506 | .230951925 | [.540303354, 1.503588068] |
| Second lag | -.441941549625576 | .220339859 | .231593095 | .225556773 | [-.798766764, -.054716805] |
| Historical mean | .0178740749085099 | NA | NA | NA | [.014142712, .021110011] |
| Innovation SD | .00227287321628801 | NA | NA | NA | [.001389749, .002703158] |
| Maximum companion modulus | .664786845256114 | NA | NA | NA | [.441070073, .901625006] |

The second-lag HC1 and approximate normal NW2 intervals include zero; conditional bootstrap excludes zero, but is conditional on a maintained fitted stationary AR(2) and resampled residuals, not a uniformly valid near-unit-root test. 1999/2000 bootstrap draws stationary, not a posterior probability of stationarity. Leave-one-quarter-out deletion removes all regression rows using each omitted quarter; it holds the original historical center fixed, so not a full leave-one-out recalibration of the mean. All 20 fits stationary; ranges rho1 [.90680785,1.44651139], rho2 [-.65759688,-.19568313], max modulus [.46982413,.81092347]. 1971Q2 influential but not decisive. Unrestricted centered-level AR(2) intercept -.0000207474 with OLS SE .000555955; implied mean .01778968044, only .844 bp below historical .01787407491. Historical mean is a defensible centering choice.

### Stationarity evidence

ADF(k=1, tseries default trend specification) p-values: .499524 (1968–72), .526797 (1964–72), .168410 (through 1978), .399212 (full). KPSS level p-values: >=.10 (tabulated bound), .078758, .084292, .010773, respectively. Neither test rejects its null in baseline; inconclusive about population stationarity. Full-sample KPSS rejects level stationarity at 5%, consistent with potential regime changes or other nonstationarity, not proof of a particular break. Estimated companion roots, bootstrap and deletion diagnostics support stationary pre-shock calibration conditional on chosen model.

### Benchmark and quote convention

Same 1968–72 historical quarterly mean: TB3MS legacy .0131280483872365; Eurodollar legacy .0178740749085099; difference 47.4603 quarterly bp. Eurodollar quote sensitivity .0185896990740741 (7.1562 bp above legacy); retain legacy only as user-selected convention, not correct contractual holding-period return. Full-window historical mean .01882311058 and unrestricted AR(2) implied mean .02246208578 show sensitivity to sample/centering. The proxy is not contractual LIBOR. User acceptance of proxy as preferred empirical benchmark is pending.

### Narrative transmission (original RR)

Pre-1973: n=12, loading .2908453, HC1 SE .04330632, R2 .7758258, narrative SD .007096191 annual decimal, conditional residual SD .001163575 quarterly decimal. Through 1978: n=36, loading .3409156, HC1 SE .06779200, R2 .4434581. Full: n=44, loading .296790590176, HC1 SE .09038102, R2 .4945338, narrative SD .009384391096 annual decimal, conditional residual SD .002849140314 quarterly decimal. Updated narrative series sensitivity full n=45, loading .2892685, HC1 SE .08612850, R2 .5228782. The pre1964_72 and pre1968_72 narrative regressions use identical observed quarters and are not independent robustness evidence. Full-period projected component SD = loading * narrative SD ~ .0027852 quarterly decimal. Do not combine full-period projected and remaining innovation SDs with pre-1973 total innovation SD .002272873216; different samples and degrees-of-freedom corrections. Historical decomposition is a conditional contemporaneous projection, not established causal structural transmission. Retain narrative historical experiment separately from total innovation stochastic process; lag/timing, omitted controls and identification require model review. No missing shock dates filled with zeros.

### Disposition

Statistical audit complete on Eurodollar proxy. Recommend centered AR(2) in 1968–72 with historical nominal mean as preferred experimental candidate, centered AR(1) and original TB3MS as robustness. This recommendation does not promote proxy to contractual LIBOR, alter live registry, modify Dynare, or merge PR #2. Source choice requires user acceptance of explicitly named Eurodollar proxy or verified offered-rate evidence; cross-script benchmark conversion, risk wedge, nominal/real accounting, lag-order change, and coherent shock mapping remain gates for structural promotion. Local diagnostic CSVs remain ignored pending source rights review. No further local estimation required merely to close the statistical audit.

## Final user decision — 2026-12-09

Accepted: OECD/FRED IR3TED01USM156N historical Eurodollar deposit rate as preferred experimental bank-funding benchmark (not contractual LIBOR); retain TB3MS as robustness. Retain centered AR(2), 1968–1972 arithmetic nominal mean, and legacy conversion as a user-selected convention, with quotation-consistent sensitivity. Narrative shocks remain a separate historical experiment. Script 01 empirical audit closed; promote only after coordinated Script 08 benchmark/wedge and quotation-basis reconciliation and structural nominal/real, shock-unit and determinacy checks. Preserve original registry and model. Proceed to Script 02. Earlier integration gate requiring verified offered-rate coverage is superseded by explicit acceptance of the named Eurodollar proxy; contractual loan mapping remains pending. PR #2 retains validated audit evidence, not a live recalibration.
