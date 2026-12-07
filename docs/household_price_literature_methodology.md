# Script 011: household and price-setting literature evidence

## Scope
Curated evidence for Papers I-III. No live calibration, registry update or Dynare edit.
Primary text, abstract, inspected page, secondary numerical transcription and bibliography are distinguished. No unverified frequency conversions. Reported intervals are not pooled.

## Household preferences
IES is 1/sigma only for compatible CRRA preferences. Near-zero or negative estimates are recorded without inversion. Beta frequency and primitive/effective discounting must be confirmed; annual data frequency does not itself prove the frequency of the published beta.
Inverse Frisch maps to 1/varphi for the compatible separable labor specification. Habit and constrained-household evidence are extensions, not selected baseline parameters.

## Money demand
Galí-style separable CRRA MIU: chi_m*(L^(1-nu)-1)/(1-nu), L=M/P; with nominal gross return R, chi_m*C^sigma*L^(-nu)=1-1/R. Consumption elasticity sigma/nu. Cardoso reports approximately unit income elasticity, a conditional argument for nu=sigma, not direct identification. M0 and household liquidity mapping remains open. With common growth and constant opportunity cost, nu=sigma supports common growth of C and L; otherwise preference scaling or trends need review.

## Pricing
Calvo nonreset probability and indexation are distinct. Monthly Costa hazards are converted as theta_q=theta_m^3 only under independent constant hazards. Equivalent quarterly expected spell 1/(1-theta_q) differs from native monthly expected spell divided by three. Dimensionless curvature and indexation parameters are not frequency-transformed. The illustrative micro transformation (1-f_month)^3 is NOT theta: observed changes include indexation, heterogeneity and potentially state-dependent behavior. Historical wage contract intervals are not price hazards. Freeze episodes require separate institutional modeling.
No direct 1960-1980 Calvo estimate is established in this ledger. Positive trend inflation and growth require deriving the appropriate NKPC and kappa; zero-inflation formula is not a final calibration.

## Decisions for Script 11
Select beta, sigma, varphi and nu with source-specific comparability and sensitivity. Derive chi_m only after the steady-state interest rate, consumption, real liquidity normalization and preference specification are fixed. Select theta as a transparent literature prior if no direct historical estimate; preserve no-indexation isolation experiment and historically disciplined indexation extension. No automatic theta switches across plans.

## Primary-source revision
SAMBA: quarterly 1999Q3-2010Q2, Table 2 and Table 3. Beta tilde is beta*Gamma^(1-sigma), not primitive beta. Sigma posterior remains close to a tight prior. Costa: monthly 1999M07-2015M03, Table 2. Issler-Piqueira: Table 4 discounts are annual-equivalent even for quarterly observations. The author recommendation of annual beta about 0.90 implies quarterly 0.90^(1/4); no preference is selected here. H10 and H14 are retained as superseded secondary summaries. Alencar-Nakane: quarterly post-Real M1 MIU estimates using nonseparable preferences; not directly Galí curvature or money weight. Darrat and Arrau et al. challenge stable money-demand interpretation.

## Structural checks before Script 11
Under unscaled separable labor disutility and productivity-driven per-capita growth with constant hours, sigma=1 is the special balanced-growth case. Other sigma choices require a compatible preference specification or explicit trend scaling. Do not treat aggregate GammaY_ss as per-capita consumption growth without a population/household aggregation assumption. Euler gross real return is GammaC^sigma/beta under the stated CRRA assumptions. Reconcile domestic Euler asset, government carrying return, external rate and UIP rather than forcing a discount factor from an incompatible return.
The no-indexation Calvo diagnostic checks theta*PiH^epsilon<1 using PiH=Pi_ss as an explicit assumption. It assumes standard CES dispersion with linear production. With a steady gross indexation factor J, the analogous condition is theta*(PiH/J)^epsilon<1. This is not a complete equilibrium check, does not derive kappa, and does not make a historical theta estimate. Trend inflation compensation and lagged inflation indexation are separate mechanisms. Never choose theta solely to match a feasibility bound.

## Open verification
See household_price_literature_verification_queue.csv. The queue is not a claim that listed sources have been fully audited. Some primary papers could only be checked through abstracts or extracted text. No raw microdata access is claimed.

## Sources
- Gali and Monacelli (2005): Monetary Policy and Exchange Rate Volatility in a Small Open Economy — https://users.ssc.wisc.edu/~cengel/Econ872_2008/GaliMonacelli.pdf — primary_text
- Jordi Gali (2008): Monetary Policy, Inflation, and the Business Cycle, first edition — https://perhuaman.wordpress.com/wp-content/uploads/2014/06/gali_polc3adtica_monetaria.pdf — primary_excerpt
- Eliana Cardoso (1983): A money demand equation for Brazil — https://www.sciencedirect.com/science/article/pii/030438788390038X — primary_abstract
- Ali F. Darrat (1985): The demand for money in Brazil: Some further results — https://www.sciencedirect.com/science/article/pii/0304387885900690 — primary_abstract
- Carmen Reinhart and Carlos Vegh (1995): Nominal interest rates, consumption booms, and lack of credibility: a quantitative examination — https://carmenreinhart.com/wp-content/uploads/2020/02/Nominal-Interest-Rates_JDE_1995.pdf — primary_text
- Joao Victor Issler and Natalia Scotto Piqueira (2000): Estimating Relative Risk Aversion, the Discount Rate, and the Intertemporal Elasticity of Substitution in Consumption for Brazil Using Three Types of Utility Function — https://www.academia.edu/77986381/Estimating_Relative_Risk_Aversion_the_Discount_Rate_and_the_Intertemporal_Elasticity_of_Substitution_in_Consumption_for_Brazil_Using_Three_Types_of_Utility_Function — primary_text_transcription
- Andre Borges Catalao and Joe Akira Yoshino (2006): Fator de desconto estocastico no mercado acionario brasileiro — https://www.scielo.br/j/ee/a/MMbc4GpwnZFVmnRppGHY3Pb/?lang=pt — primary_text_partial
- Marcos Gesteira Costa and Carlos Enrique Carrasco-Gutierrez (2015): Testing the Optimality of Consumption Decisions of the Representative Household: Evidence from Brazil — https://periodicos.fgv.br/rbe/article/download/30037/55153/118489 — primary_text
- Marcos Antonio C. da Silveira (2008): Using a Bayesian Approach to Estimate and Compare New Keynesian DSGE Models for the Brazilian Economy: the Role for Endogenous Persistence — https://www.scielo.br/j/rbe/a/9CDsG3F4rjzyVrgB3XrYY8M/?lang=en — primary_text
- Castro, Gouvea, Minella, Santos and Souza-Sobrinho (2015): SAMBA: Stochastic Analytical Model with a Bayesian Approach — https://periodicos.fgv.br/bre/article/download/57573/56084/122031 — primary_text_and_table_image
- Silvio Michael de Azevedo Costa (2016): Structural Trends and Cycles in a DSGE Model for Brazil — https://www.bcb.gov.br/content/publicacoes/WorkingPaperSeries/wps434.pdf — primary_text
- Fernando de Holanda Barbosa and Paul D. McNelis (1989): Indexation and Inflationary Inertia: Brazil 1964-1985 — https://doi.org/10.1093/wber/3.3.339 — primary_text
- Dick Durevall (1999): Inertial inflation, indexation and price stickiness: evidence from Brazil — https://www.sciencedirect.com/science/article/abs/pii/S0304387899000462 — primary_abstract
- Solange Gouvea (2007): Price Rigidity in Brazil: Evidence from CPI Micro Data — https://ideas.repec.org/p/bcb/wpaper/143.html — secondary_numeric
- Julia Passabom Araujo and Mauro Rodrigues Junior (2018): Price setting in Brazil from 1989 to 2007: Evidence on hyperinflation and stable prices — https://www.bcb.gov.br/pre/sobre/PremioBCB/1_PriceSetting_JuliaAraujoMauroRodrigues.pdf — primary_page
- Ayres, Garcia, Guillen and Kehoe (2019): The Monetary and Fiscal History of Brazil, 1960-2016 — https://publications.iadb.org/en/monetary-and-fiscal-history-brazil-1960-2016 — bibliographic
- Authors to confirm (2016): Assessing the Fit of a Small Open-Economy DSGE Model for the Brazilian Economy — https://ideas.repec.org/p/bcb/wpaper/424.html — primary_abstract
- Issler and Piqueira (2001): Estimando a aversao ao risco, a taxa de desconto intertemporal, e a substutibilidade intertemporal do consumo no Brasil usando tres tipos de funcao utilidade — https://repositorio.fgv.br/bitstreams/f7bd4bd7-1142-484c-bd6d-265bb46e28ac/download — primary_text
- Leonardo Soriano de Alencar and Marcio I. Nakane (2003): Real Balances in the Utility Function: Evidence for Brazil — https://www.bcb.gov.br/content/publicacoes/WorkingPaperSeries/wps68.pdf — primary_text
- Guido Ascari and Argia M. Sbordone (2014): The Macroeconomics of Trend Inflation — https://www.newyorkfed.org/research/staff_reports/sr628.html — primary_abstract
- Guido Ascari (2004): Staggered Prices and Trend Inflation: Some Nuisances — https://ideas.repec.org/p/wpa/wuwpma/0404029.html — primary_abstract
- Timothy Cogley and Argia M. Sbordone (2008): Trend Inflation, Indexation, and Inflation Persistence in the New Keynesian Phillips Curve — https://www.newyorkfed.org/research/staff_reports/sr270.html — primary_abstract
- Guido Ascari and Lorenza Rossi (2012): Trend Inflation and Firms Price-Setting: Rotemberg Versus Calvo — https://doi.org/10.1111/j.1468-0297.2012.02517.x — primary_abstract
- Robert King, Charles Plosser and Sergio Rebelo (1988): Production, Growth and Business Cycles I: The Basic Neoclassical Model — https://www.sciencedirect.com/science/article/pii/030439328890030X — primary_abstract
- Patricio Arrau, Jose De Gregorio, Carmen Reinhart and Peter Wickham (1991): The Demand for Money in Developing Countries: Assessing the Role of Financial Innovation — https://www.elibrary.imf.org/view/journals/001/1991/045/article-A001-en.xml — primary_excerpt
- Stefan Gerlach and Francisco Nadal de Simone (1985): A Money Demand Equation for Brazil: Comments and Additional Evidence — https://ideas.repec.org/a/eee/deveco/v18y1985i2-3p493-501.html — bibliographic
- Octavio A. F. Tourinho (1997): The Demand and Supply of Money Under High Inflation: Brazil 1974-1994 — https://ideas.repec.org/p/ipe/ipetds/0068.html — primary_abstract
