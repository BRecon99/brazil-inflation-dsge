# Script 08.4 | Funding benchmark and Brazilian loan spreads

## Recommendation for 08.5

Fit A–E to br_pp, the contractual Brazilian spread over LIBOR on new borrowing. Keep gross-only and reserves-only comparators. This is a marginal lending spread with common market effects, borrower composition and contract terms. It cannot identify sovereign default risk, total fees, the return on outstanding debt or the UIP residual by itself. Test br_minus_ldc_pp separately to screen for common repricing. The pooled developing-country average may include Brazil and has different weights. This comparison adds no structural parameter and does not introduce relative debt.

## Quote accounting

Let L be Table 4 LIBOR, E the three-month Eurodollar deposit proxy, T the Treasury bill discount quote and s Brazil's loan margin. Annual quoted rates are in percent, differences in percentage points. The indicative rate P = L + s excludes fees.

| Foreign benchmark | Addition needed to reproduce P |
|---|---|
| L | s |
| E | (L − E) + s |
| T | (L − T) + s |

Reserve vartheta* for L − T. With E, keep L − E in the measurement bridge. Adding the full Treasury-based wedge to E counts part of the funding cost twice. Do not fit an independent stochastic basis process from seven annual readings. If only E is available at quarterly frequency, use E plus the modeled margin as a proxy scenario and report its missing basis. Do not carry a 1974–80 mean back to 1968–72. Center the margin around its own chosen steady state when mapping into deviations. Do not reuse the Treasury-based 1972 anchor or residuals unchanged. Leave the stationarity coefficient separate from evidence on loan pricing.

## Findings

- In 1974–80 the unweighted means of s, L − T and L − E were 1.5214, 2.1714 and 0.4132 pp. Excluding partial 1974 gives 0.4714 pp for L − E. Differences can reflect tenor, timing and quotation. They are not identified liquidity shocks.
- From 1978 to 1980 P rose 4.39 pp, comprising +4.80 pp in L and −0.41 pp in s. The developing-country average fell 0.40 pp. Brazil's relative spread went from 0.39 to 0.38 pp via 0.21 in 1979. The 1979 transition warrants separate price and credit availability tests. These data cannot establish rationing or causality.
- The 1968–72 mean quarterly proxy rate is 0.01787407490851 under Script 01's legacy transform. No direct Brazilian Table 4 margin before 1974. Keep preliminary extensions separate. 1974 uses a Q2–Q4 Brazilian margin against annual benchmarks. Omit 1974 in a matched full-year sensitivity.

## Inputs, units and validation

Run `Rscript R/08d_rp5_benchmark_bridge.R` from the repository root after 08c with frozen Script 01 and 08 outputs. Standalone only. The audit branch's live Script 01 output uses TB3MS. Its alternative Eurodollar specification is evaluated separately. No live parameters changed.

- [Bacha and Díaz-Alejandro (1982), Table 4](https://ies.princeton.edu/pdf/E147.pdf#page=25). Checked all seven LIBOR and Brazil entries against the Script 008 transcription. Transcribed All LDCs for the comparator. The table does not establish exact loan reset tenor for this bridge.
- [OECD via FRED](https://fred.stlouisfed.org/data/IR3TED01USM156N). Frozen 156 monthly observations, Jan 1968 through Dec 1980, under data/raw/historical_external_debt. Use arithmetic annual means. [TB3MS](https://fred.stlouisfed.org/series/TB3MS) uses a discount basis. Checked annual means against the repository monthly file.
- In output/estimates/script08/rp5_benchmark_bridge.csv, q_bp fields apply 10000 times the difference of (1 + r/100)^(1/4) for the two annual quotes. These are quarterly equivalents of annual observations. The 91d_bp sensitivity uses simple 91/360 for loans and deposits and a bill gross return of 1/(1 − T × 91/36000). Neither convention reconstructs exact cash flows.
- Python calculation and independent comparisons against the frozen Script 08 annual and quarterly Treasury wedges agree within 1e-7 in their respective units. Native R execution pending. No annual spread was repeated across quarters.
