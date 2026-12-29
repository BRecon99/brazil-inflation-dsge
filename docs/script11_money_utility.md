# 11.4 | Household liquidity and central bank liabilities

Run `python R/11d_money_utility.py` from the repository root after 11c with pandas, numpy and xlrd. Audit candidates only. [Annual inputs](../output/estimates/script11/miu_annual.csv), [grid](../output/estimates/script11/miu_grid.csv), [held-out years](../output/estimates/script11/miu_holdout.csv), [controls](../output/estimates/script11/miu_controls.csv).

## Household restriction

Under [11.3](script11_household_labor.md), consumption curvature sigma determines direct intertemporal substitution, labor curvature phi determines Frisch elasticity, and money curvature nu governs the response to opportunity cost. The log limit for consumption removes the need to scale labor disutility along a common trend. For unequal money curvature retain the deterministic X^(nu-sigma) scaling on money utility.

Given current liquidity services, zero nominal money return and an accessible one-period nominal riskless bond priced at Q, the money FOC implies

    log(m/C) = log(chi_m)/nu + (sigma/nu - 1) log(C/X) - log(1-Q)/nu.

Here m is real liquidity per person. Growth scaling preserves unit long-run elasticity along the common trend. The elasticity with respect to detrended consumption holding X fixed differs. Cardoso (1983) reports roughly unit long-run income elasticity for 1966Q1–1979Q4 and a role for interest rates [abstract](https://www.sciencedirect.com/science/article/pii/030438788390038X). This does not pin down nu.

## Measurement and tests

Use IBGE I.2.1 row 14, annual nominal household spending in reais, verified against all six Script 06 bridge years. Multiply balances in millions by one million and divide by one quarter of annual spending. Compare annual averages of monthly stocks with December endpoints. Both approximate a quarterly ratio. Relative real consumption comes from the separate 11b per capita series, detrended at 11c growth and normalized to geometric mean one over 1968–72. This combines vintages and assumes comparable scope and a common deflator for the stock and expenditure. Do not import chi into a differently normalized model.

Map the mean quarterly log nominal return or Q4 value i to 1-exp(-i). Historical savings, ORTN and letras de cambio proxies differ in maturity, risk, access and indexation. Ex post rates proxy opportunity costs. Overnight is a separate market diagnostic. No rate splice. Blank cells mean unavailable data.

Fit one log intercept per case on 1968–72, assess 1973–76. Separately fit overnight on 1974–78, assess 1979–80. Scores are root mean squared log deviations times 100. Code zero denotes constant M/C with no chi. The descriptive slope uses all years and omits scale. Controls remove the cost or consumption term and refit the intercept. This is a conditional historical exercise using realized inputs. Model selection has now seen the holdout. These are neither real-time forecasts nor independent confirmation.

With average M1 and savings, sigma 1, nu 4 gives 2.75 against 7.06 for scale alone, 13.44 for cost alone and 15.34 for constant M/C. Nu 2 fits training better than 4. The later overnight comparison favors nu 1 with averages and 4 with endpoints among sigma 1 candidates. Timing, proxy and period are confounded. Retain 1, 2 and 4 for simulations, alongside 1.3 comparisons. Normalized chi at 1, 2 and 4 is 0.05353, 0.04805 and 0.03873 respectively with savings and average M1. Recompute from the model steady state once the opportunity cost and normalization are closed.

## Accounting and open hypothesis

[BCB glossary](https://www.bcb.gov.br/acessoinformacao/glossario) distinguishes M1 (public currency plus sight deposits) from base money (currency issued plus bank reserves). M1 includes businesses. Neither series isolates households. M1 minus base cannot be interpreted as gross deposits. Revisit the legacy deposit component label upstream before structural use.

Preserve the base for central bank accounting and seigniorage under B and C. Test M1 as a liquidity observable. If there is only one monetary asset, first test a fixed conversion from base to measured M1, then investigate time variation in M1/base as measurement error or an intermediation mechanism. Avoid crediting measured M1 to the household budget in addition to base. A time-varying service conversion in log utility adds an exogenous utility term and cannot by itself shift marginal base demand.

How much monetary expansion accommodated real liquidity demand? In the model compare simulated base growth, transaction balances, consumption, prices, rates, exchange rates and the measurement ratio under common shocks with alternative sterilization rules. Separate inflation erosion from real balances and fiscal financing. A fitted residual cannot identify excess supply, fiscal causation or inflation effects. Preserve the hypothesis for Script 13 and structural review before choosing a new state or bank agent.
