# Script 09.5 and 09.6 | One domestic bond and the return checks

The approved design compares B0 nominal, B1 full contemporaneous correction of the indexed share and B2 lagged imperfect correction. Preserve a single representative security. The timing of correction at issue and the definition of the quoted yield determine whether the bond can implement a short nominal rate.

## Pricing and timing

Let B_t denote base units issued at t, each costing Q_t and paying Gamma^B_(t+1) at t+1. The household spends Q_t B_t^H and receives Gamma^B_t B_(t−1)^H. The Treasury has the opposite cash flows on gross issuance and the BCB books its own share. Eliminate intra-public payments on consolidation. The payoff factor is 1 + omega_t (J_(t+1) − 1), with the share set at issue.

With marginal utility U_C, define the nominal discount factor m_(t+1) = beta times (U_C,t+1 / U_C,t) divided by gross inflation. Then Q_t = E_t[m_(t+1) Gamma^B_(t+1)]. The shadow gross nominal risk-free return is I_t = 1/E_t[m_(t+1)]. For end-period MIU with noninterest money the opportunity cost is 1 − 1/I_t. A separable CRRA utility and constant consumption growth g imply I = Pi g^sigma/beta in deterministic steady state.

If redemption is already known at issue, Q_t = Gamma^B_(t+1)/I_t. A predictable uplift cancels from the total return and from cash service at fixed proceeds. The one-period claim then cannot generate differential inflation-surprise protection merely by changing its face label. Test this neutrality first. If correction depends on news after issue, Q_t = E_t[Gamma^B_(t+1)]/I_t + Cov_t(m_(t+1),Gamma^B_(t+1)). One risky indexed claim can coexist with a shadow nominal rate but equating its realized return with the policy target requires justification. Do not impose an independent risk-free Euler condition without an instrument or implementation mechanism. If correction is fully predetermined, consider staggered redemption only if D04 needs it. Keep the possibility of a partially updated payoff in B2 before introducing duration.

## Reproduction and findings

From root run python3 R/09d_bond_euler.py with pandas, numpy and openpyxl. Uses the existing registry as a read-only input, Scripts 09 and 013 and the workbook. [Outputs](../output/estimates/script09) are euler_check.csv, matched_returns.csv and bond_price_check.csv. No registry change. The 1960–72 per-capita GDP trend is an illustrative proxy. Neither GDP series measures household consumption growth directly.

* For 1968–72 the historical ex-post real portfolio return is 1.0191% quarterly. With gross CPI inflation 1.04899525 its deterministic nominal equivalent is 5.9686%. CPI-deflated quarterly proxies are 0.8703% for ORTN, 1.3805% for savings and 1.9073% for LC. Provisional LTN covers only 1971–72. No overnight observations in the calibration window. These instruments differ in risk, liquidity and term.
* Stationary consumption with the older beta 0.99 yields 1.0101% real. The research pair beta 0.98 and sigma 1.3 yields 2.0408% with stationary consumption, 3.1992% with per-capita GDP growth and 4.1449% with aggregate GDP growth. The latter two require beta above one to match the historical proxy holding sigma fixed. Neither calibrate beta mechanically nor silently remove trend growth. Detrending requires preserving the growth adjustment to marginal utility.
* Accounting check using the historical return and an illustrative mean indexed share of 88.96% over 1968–72. B0 price 0.94368 and B1 price 0.98481 yield the same deterministic nominal return. Treating the full nominal yield as a discount rate on uncorrected face and adding correction again would imply 10.59%. B2 shares B1's steady state only when correction catches up to constant trend inflation. This illustration does not estimate a policy rate.

## Candidate handoff

Carry the 4.5337% annual output federal outside-debt ratio into the model review. Preserve 4.5644% broad sensitivity. Validate market versus face value, annual versus quarterly GDP and institutional scope. Do not use the conditional gross sum as verified issuance. Keep 1.0191% for the historical return check. Defer i_ss, household growth, beta reconciliation and rate transmission to 11/13 and joint review. Retain separate BCB credit, Treasury security operations and international reserve flows. Keep the [Paper II tests](paper1_monetary_external_review_register.md) open. No structural fit, equilibrium solution or inference about the late 1980s has been performed.
