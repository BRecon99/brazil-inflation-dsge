# 11.3 | Household preferences, growth and labor supply

Run `python R/11c_household_labor.py` from the repository root after 09d and 11b. Uses pandas, numpy and openpyxl. Research candidates only. Preserve the registry and Dynare equations.

## Joint Euler check

[Grid](../output/estimates/script11/joint_euler.csv) compares two quarterly discount factors and five curvatures under four growth conventions and two deflators. Each return gap equals 10,000 times the difference between the deterministic required quarterly real return G^sigma/beta − 1 and a realized proxy. The final two columns use the median absolute gap across the three FGV savings products and the beta matching their median return. [11.2](script11_consumption_returns.md) documents annual payoff timing, risks and consumption limitations. Eight proxies share data. They cannot be treated as independent observations.

Use a common growth trend to hold consumption/output stationary. Script 09's 1960–72 log-linear per capita GDP trend implies quarterly G = 1.008721. With beta 0.99, median absolute savings gaps in bp (CPI, IGP-DI) are (11.4, 20.7) at sigma 0.899, (20.3, 11.8) at 1 and (46.9, 19.9) at 1.3. The maximum across the two deflators is almost tied for the first two. Prefer log utility for simplicity in initial simulations. Keep 1.3 and 0.899 as comparisons. With the consumption-only 1960–72 trend, IGP-DI favors 1.3 over 1. With matched 1968–72 growth, even log utility requires beta above one to match median CPI savings. Under stationarity sigma drops out. One steady return identifies only G^sigma/beta. Do not apply growth twice if using an effective discount factor.

## Labor and money

Let X be a deterministic per capita productivity trend, C per capita real consumption, m real per capita balances and N hours per person. With u_a(x) = (x^(1-a) − 1)/(1-a) and the log limit at one, test

    u_sigma(C) + chi_M X^(nu-sigma) u_nu(m) − chi_N X^(1-sigma) N^(1+phi)/(1+phi).

The labor MRS divided by X is chi_N (C/X)^sigma N^phi. Equating the MRS to the real wage requires flexible competitive labor supply. Keep the wage-setting wedge explicit under wage rigidity. Frisch elasticity is 1/phi. Conditional on constant C/X and real wage/X, omitting the labor scaling makes hours move by X^((1-sigma)/phi) relative to initial hours. [Twenty cases](../output/estimates/script11/labor_trend.csv) use twelve years of trend growth. The 11.75% decline at sigma 1.3 and phi 1 is mechanical, with no historical hours inference. Recalibrate chi_N to common steady hours in each simulation. Test phi 1 first, then 0.77, 0.639 and 3.

Money's marginal utility relative to consumption is chi_M (C/X)^sigma (m/X)^(-nu). Equal curvature eliminates explicit money scaling. For 11.4 check the opportunity cost, asset timing and which balances provide services before choosing nu. Reconcile household demand with the central bank liability perimeter in B and C.

## Participation

[Annual log changes](../output/estimates/script11/consumption_output.csv) regress consumption growth on contemporaneous GDP growth per person with an intercept. The GDP series comes from BrazilBudgetAccouting.xlsx, Data sheet. Consumption uses 11b levels. Leave-one-year-out bounds diagnose influence. GDP contains consumption, differs from disposable income and responds to common shocks. A slope of 1.03 over 1964–80 cannot measure the share of constrained households.

Keep one household initially. Test a constrained group if independent disposable income or participation evidence becomes available. Require improved joint validation of consumption, hours or wages, output and inflation. At fixed next-period consumption and fixed constrained income, a constrained consumption weight h attenuates the direct response to a temporary log real rate change to −(1−h)/sigma. With sigma 1 and h about 0.23 this matches the direct sensitivity of a representative household at sigma 1.3. This illustrative equivalence need not survive fiscal transfers or equilibrium wage responses.

## Evidence

See [evidence rows](../data/processed/household_literature_evidence.csv) H16–H32 and H51 and [source register](../data/raw/household_price_literature/source_registry.csv). SAMBA Table 3 reports prior mean 1.30 and SD 0.05 for sigma with posterior mean 1.30. Its labor curvature is calibrated. Costa and Carrasco-Gutierrez report substantial income sensitivity under multiple preferences in 1995–2011. Neither study identifies 1960s household participation. [Mercosur pseudo-panel](https://www.iza.org/publications/dp/5993/the-frisch-elasticity-in-the-mercosur-countries-a-pseudo-panel-approach) reports a negative Brazilian Frisch estimate, outside the convex disutility specification. Preserve the disagreement and avoid mechanically inverting it.
