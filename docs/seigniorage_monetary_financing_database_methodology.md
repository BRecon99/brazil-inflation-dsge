# Seigniorage and monetary-financing database methodology

## Script role

Script 010 is a source/database builder. It does not choose a final DSGE seigniorage parameter and does not modify the registry or Dynare model.

## Monetary-base source and currency normalization

BCB SGS 1788 and historical M1 SGS 1827 are monthly series reported in thousands of the contemporaneous local currency.

The February 1967 monthly observations are already expressed in Cruzeiro Novo. The script therefore converts observations through January 1967 using the old-Cruzeiro scale and observations from February 1967 onward using the post-redenomination scale.

The May 1970 change from Cruzeiro Novo to Cruzeiro is a name change at one-for-one parity and therefore introduces no additional scaling.

The normalized December monetary-base observations are required to reproduce the annual monetary-base series in the MAFHOLA workbook.

## MAFHOLA annual accounting

Script 010 reproduces the workbook's annual accounting formulas exactly:

m_t = M_t / (P_eop_t * Y_t)

Delta m_t = m_t - m_{t-1}

MF_t = (M_t - M_{t-1}) / (P_avg_t * Y_t)

SEIG_t = MF_t - Delta m_t.

For 1968-1972 the descriptive mean MAFHOLA seigniorage component is 0.017007056172 of GDP.

The descriptive mean change in the real monetary-base/output ratio is -0.002579462021.

Therefore descriptive total monetary financing is 0.014427594151 of GDP.

These are database diagnostics only. Script 10 must decide which structural object is appropriate for the DSGE.

## Model-consistent decomposition

A separate end-of-period identity decomposes monetary financing into change in real balances, real-growth dilution and pure inflation taxation.

The 1968-1972 descriptive mean pure-inflation-tax component from this model identity is 0.009673134918 of GDP.

This object is not identical to the MAFHOLA seigniorage measure because MAFHOLA values nominal issuance using the average annual price while the model identity uses end-of-period stock accounting.

## Cysne-Coimbra-Lisboa monthly reconstruction

For monetary aggregate A_t, the monthly inflationary transfer is:

transfer_t = A_t * (1 - P_t/P_{t+1}).

A=M0 gives the inflation tax; A=M1-M0 gives the commercial-bank transfer; A=M1 gives total inflationary transfers.

Monthly values are summed within each year and divided by annual nominal GDP.

The published 1960-1980 Cysne-Coimbra-Lisboa Table 1 is stored as an independent reference series. Differences are diagnostics rather than forced equalities because historical definitions and monthly timing are not identical in every year.

## IPEADATA IGP-DI

The official IPEADATA series IGP12_IGPDI12 is retrieved online when no validated local cache exists. 

The script retains December 1959 through January 1981 so that all monthly 1960-1980 inflation-tax observations have the necessary next-month price level.

## Banco do Brasil

MAFHOLA Figure 13dtsh is retained as a diagnostic for changes in Bank of Brazil accounts and monetary-base variation. These quasi-fiscal/accounting flows are not converted into a structural parameter in Script 010.

## Deferred Script-10 decision

Before calibrating Script 10, the project must explicitly compare possible government/household budget constraints.

At minimum Script 10 must decide between:

1. Explicit money in the budget constraint, where money issuance is endogenous and a steady-state money/output ratio may be the primitive calibration;
2. A reduced-form monetary-financing/seigniorage flow in the government budget constraint;
3. Whether pure inflation tax is a decomposition/diagnostic or a separately modelled object.

The full DSGE specification must be reviewed again after all parameter-estimation stages are complete.

