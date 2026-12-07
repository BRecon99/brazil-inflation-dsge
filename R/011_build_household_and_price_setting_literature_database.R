# =============================================================================
# 011_build_household_and_price_setting_literature_database.R
# Paper I-III | Literature evidence builder | 2026-12-02
# Run from repository root. Base R only; no downloads or packages required.
# Revised primary-source audit; uses existing Script 03 Pi_ss output.
# =============================================================================
# 011 is NOT a parameter selector. It preserves evidence in source-native units,
# distinguishes primary evidence from surveys, and computes only transparent
# diagnostic transformations. Script 11 will select the calibration.
# No registry, Dynare, 010, 10 or run_all.R modifications.
# =============================================================================
local({
  options(stringsAsFactors = FALSE)
  raw_dir <- file.path('data','raw','household_price_literature')
  out_dir <- file.path('data','processed')
  docs_dir <- 'docs'
  for (d in c(raw_dir, out_dir, docs_dir)) dir.create(d, recursive=TRUE, showWarnings=FALSE)
  write_csv <- function(x, path) write.csv(x, path, row.names=FALSE, na='', fileEncoding='UTF-8')
  check <- function(ok, msg) if (!isTRUE(ok)) stop(msg, call.=FALSE)
  # Explicit transcriptions, not live scraped data. Source URLs are references.
  # Exact sample/periodicity is left unspecified where not confirmed.
  read_rows <- function(x) read.delim(text=x, sep='|', header=TRUE, quote='',
                                      comment.char='', na.strings=c('NA',''), check.names=FALSE,
                                      stringsAsFactors=FALSE, strip.white=TRUE)
  
  # 1. Bibliography and verification ledger -----------------------------------
  sources <- read_rows('source_id|authors|year|title|url|locator|verification|role
GM2005|Gali and Monacelli|2005|Monetary Policy and Exchange Rate Volatility in a Small Open Economy|https://users.ssc.wisc.edu/~cengel/Econ872_2008/GaliMonacelli.pdf|Section 5.1.1 p. 723; calibration text|primary_text|theoretical benchmark
GALI|Jordi Gali|2008|Monetary Policy, Inflation, and the Business Cycle, first edition|https://perhuaman.wordpress.com/wp-content/uploads/2014/06/gali_polc3adtica_monetaria.pdf|Chapter 2 separable MIU; first edition public text; second edition exact pages not verified|primary_excerpt|theoretical benchmark
CARD1983|Eliana Cardoso|1983|A money demand equation for Brazil|https://www.sciencedirect.com/science/article/pii/030438788390038X|Abstract; sample and approximate income elasticity|primary_abstract|closest historical money demand evidence
CARD_FOLLOWUP|Ali F. Darrat|1985|The demand for money in Brazil: Some further results|https://www.sciencedirect.com/science/article/pii/0304387885900690|Abstract; original regression tables inaccessible|primary_abstract|Competing money demand stability and inflation findings
RV1995|Carmen Reinhart and Carlos Vegh|1995|Nominal interest rates, consumption booms, and lack of credibility: a quantitative examination|https://carmenreinhart.com/wp-content/uploads/2020/02/Nominal-Interest-Rates_JDE_1995.pdf|Tables 1 and 2; pp. 366-368|primary_text|historical comparative survey and original transactions-cost estimates
IP2000|Joao Victor Issler and Natalia Scotto Piqueira|2000|Estimating Relative Risk Aversion, the Discount Rate, and the Intertemporal Elasticity of Substitution in Consumption for Brazil Using Three Types of Utility Function|https://www.academia.edu/77986381/Estimating_Relative_Risk_Aversion_the_Discount_Rate_and_the_Intertemporal_Elasticity_of_Substitution_in_Consumption_for_Brazil_Using_Three_Types_of_Utility_Function|Published 2000 paper Table 4 pp. 230-231 and section 4.4; full-text transcription; revised FGV WP 424 separately listed|primary_text_transcription|historical Brazilian consumption evidence
CY2006|Andre Borges Catalao and Joe Akira Yoshino|2006|Fator de desconto estocastico no mercado acionario brasileiro|https://www.scielo.br/j/ee/a/MMbc4GpwnZFVmnRppGHY3Pb/?lang=pt|Appendices I and II; note 40; exact beta in Table A2 not extracted|primary_text_partial|alternative CRRA evidence
CCG2015|Marcos Gesteira Costa and Carlos Enrique Carrasco-Gutierrez|2015|Testing the Optimality of Consumption Decisions of the Representative Household: Evidence from Brazil|https://periodicos.fgv.br/rbe/article/download/30037/55153/118489|Tables 4 and 5; pp. 384-385|primary_text|comparative evidence and credit constraints
SIL2008|Marcos Antonio C. da Silveira|2008|Using a Bayesian Approach to Estimate and Compare New Keynesian DSGE Models for the Brazilian Economy: the Role for Endogenous Persistence|https://www.scielo.br/j/rbe/a/9CDsG3F4rjzyVrgB3XrYY8M/?lang=en|Quarterly Brazil and US 1999Q3-2005Q3; posterior discussion and footnote 18|primary_text|Brazil SOE DSGE analog
SAMBA2015|Castro, Gouvea, Minella, Santos and Souza-Sobrinho|2015|SAMBA: Stochastic Analytical Model with a Bayesian Approach|https://periodicos.fgv.br/bre/article/download/57573/56084/122031|Sections 3.1 and 3.2; Tables 2 and 3 pp. 137 and 141; Table 3 image inspected|primary_text_and_table_image|Quarterly post-1999 Brazil DSGE comparator
COSTA2016|Silvio Michael de Azevedo Costa|2016|Structural Trends and Cycles in a DSGE Model for Brazil|https://www.bcb.gov.br/content/publicacoes/WorkingPaperSeries/wps434.pdf|Section 3.1 p.17 and Table 2 p.35; monthly model; text extraction verified, page image unavailable|primary_text|modern Brazil trend DSGE comparison
BM1989|Fernando de Holanda Barbosa and Paul D. McNelis|1989|Indexation and Inflationary Inertia: Brazil 1964-1985|https://doi.org/10.1093/wber/3.3.339|pp. 339-357; historical indexation discussion|primary_text|historical institutional and time-varying evidence
DUR1999|Dick Durevall|1999|Inertial inflation, indexation and price stickiness: evidence from Brazil|https://www.sciencedirect.com/science/article/abs/pii/S0304387899000462|Abstract and working paper|primary_abstract|competing interpretation of inflation inertia
GOU2007|Solange Gouvea|2007|Price Rigidity in Brazil: Evidence from CPI Micro Data|https://ideas.repec.org/p/bcb/wpaper/143.html|BCB WP143; BCB inflation report corroborates monthly frequency|secondary_numeric|modern micro-price evidence
AR2018|Julia Passabom Araujo and Mauro Rodrigues Junior|2018|Price setting in Brazil from 1989 to 2007: Evidence on hyperinflation and stable prices|https://www.bcb.gov.br/pre/sobre/PremioBCB/1_PriceSetting_JuliaAraujoMauroRodrigues.pdf|Introduction p. 1; inspected page image|primary_page|historical micro-price evidence across Plano Real
MAFHOLA|Ayres, Garcia, Guillen and Kehoe|2019|The Monetary and Fiscal History of Brazil, 1960-2016|https://publications.iadb.org/en/monetary-and-fiscal-history-brazil-1960-2016|Stabilization history; episode-specific clauses to verify|bibliographic|institutional context
BCB424|Authors to confirm|2016|Assessing the Fit of a Small Open-Economy DSGE Model for the Brazilian Economy|https://ideas.repec.org/p/bcb/wpaper/424.html|Abstract; model comparison|primary_abstract|alternative evidence on price indexation
IP2001|Issler and Piqueira|2001|Estimando a aversao ao risco, a taxa de desconto intertemporal, e a substutibilidade intertemporal do consumo no Brasil usando tres tipos de funcao utilidade|https://repositorio.fgv.br/bitstreams/f7bd4bd7-1142-484c-bd6d-265bb46e28ac/download|FGV WP424 revised May 2001; data section|primary_text|Companion version; do not count as independent evidence
AN2003|Leonardo Soriano de Alencar and Marcio I. Nakane|2003|Real Balances in the Utility Function: Evidence for Brazil|https://www.bcb.gov.br/content/publicacoes/WorkingPaperSeries/wps68.pdf|Sections 3, 5, 6; Table 1 p.15 and Table 3 p.17; text extraction|primary_text|Direct Brazilian MIU GMM evidence; different utility and M1
AS2014|Guido Ascari and Argia M. Sbordone|2014|The Macroeconomics of Trend Inflation|https://www.newyorkfed.org/research/staff_reports/sr628.html|Staff Report 628 revised May 2014; published JEL 52(3) 679-739|primary_abstract|Positive trend inflation and generalized NK framework
ASC2004|Guido Ascari|2004|Staggered Prices and Trend Inflation: Some Nuisances|https://ideas.repec.org/p/wpa/wuwpma/0404029.html|Working paper abstract|primary_abstract|Calvo versus Taylor under trend inflation
CS2008|Timothy Cogley and Argia M. Sbordone|2008|Trend Inflation, Indexation, and Inflation Persistence in the New Keynesian Phillips Curve|https://www.newyorkfed.org/research/staff_reports/sr270.html|Staff report and published AER 98(5) 2101-2126|primary_abstract|Trend inflation versus intrinsic persistence
AR2012|Guido Ascari and Lorenza Rossi|2012|Trend Inflation and Firms Price-Setting: Rotemberg Versus Calvo|https://doi.org/10.1111/j.1468-0297.2012.02517.x|Published abstract|primary_abstract|Alternative pricing mechanism sensitivity
KPR1988|Robert King, Charles Plosser and Sergio Rebelo|1988|Production, Growth and Business Cycles I: The Basic Neoclassical Model|https://www.sciencedirect.com/science/article/pii/030439328890030X|Published abstract and balanced-growth preference restriction|primary_abstract|Balanced-growth structural conditions
ARR1991|Patricio Arrau, Jose De Gregorio, Carmen Reinhart and Peter Wickham|1991|The Demand for Money in Developing Countries: Assessing the Role of Financial Innovation|https://www.elibrary.imf.org/view/journals/001/1991/045/article-A001-en.xml|IMF WP91/45; published 1995 JDE; numerical rows still from RV1995 survey|primary_excerpt|Money demand instability and financial innovation
GNS1985|Stefan Gerlach and Francisco Nadal de Simone|1985|A Money Demand Equation for Brazil: Comments and Additional Evidence|https://ideas.repec.org/a/eee/deveco/v18y1985i2-3p493-501.html|Bibliographic record; full text not checked|bibliographic|Historical counterpoint to Cardoso
TOUR1997|Octavio A. F. Tourinho|1997|The Demand and Supply of Money Under High Inflation: Brazil 1974-1994|https://ideas.repec.org/p/ipe/ipetds/0068.html|Original 1997 study; abstract of IPEA reissue|primary_abstract|Box-Cox demand, inflation uncertainty, passive policy')
  
  # 2. Household evidence: original objects, not pooled estimates --------------
  # lower/upper can be a reported range or credible interval, as interval_type states.
  # source_frequency is the data/model period as known, not the frequency of a
  # converted parameter. Never convert a curvature just because data are annual.
  household <- read_rows('evidence_id|source_id|original_study|country|sample|source_frequency|model|object|value|lower|upper|interval_type|statistic|verification|mapping_note
H01|RV1995|Giovannini 1985|Brazil|1967-1979|annual|Hall one-good nonmonetary|IES|NA|-0.017|0.01|range_of_point_estimates|surveyed_estimates|secondary_numeric|Near zero or negative; do not invert to a structural sigma
H02|RV1995|Ostry and Reinhart 1992|Brazil Colombia Costa Rica Mexico|1968-1987|annual|two-good consumption model|IES|NA|0.37|0.43|range_of_point_estimates|surveyed_estimates|secondary_numeric|Inverse bounds only a conditional CRRA comparison
H03|RV1995|Arrau 1990|Chile|1971Q3-1981Q4|quarterly|Sidrauski MIU|IES|1.59|NA|NA|none|surveyed_estimate|secondary_numeric|Historical monetary-model comparator
H04|RV1995|Arrau 1990|Mexico|1980Q1-1987Q4|quarterly|Sidrauski MIU|IES|2.87|NA|NA|none|surveyed_estimate|secondary_numeric|Different country and inflation regime
H05|RV1995|Reinhart and Vegh 1995|Argentina|1978Q1-1989Q2|quarterly|transactions costs|IES|0.21|NA|NA|none|estimate|primary_text|Monetary comparator, not identical to separable MIU
H06|RV1995|Reinhart and Vegh 1995|Chile|1976Q2-1989Q2|quarterly|transactions costs|IES|0.19|NA|NA|none|estimate|primary_text|Monetary comparator
H07|RV1995|Reinhart and Vegh 1995|Uruguay|1977Q2-1989Q3|quarterly|transactions costs|IES|0.53|NA|NA|none|estimate|primary_text|Monetary comparator
H08|RV1995|Rossi 1988|South America nine countries|1973-1983|annual|Hall one-good|IES|0.09|NA|NA|none|surveyed_estimate|secondary_numeric|Weak identification warning
H09|RV1995|Rossi 1988|South America nine countries|1973-1981|annual|liquidity constraints|IES|0.09|NA|NA|none|surveyed_estimate|secondary_numeric|Different household specification
H10|IP2000|Issler and Piqueira 2000|Brazil|Original parameter-specific sample to confirm|unconfirmed|CCAPM CRRA|beta|0.99|NA|NA|none|secondary_rounded_summary_superseded|secondary_numeric|Retained for audit; 0.99 is consistent with rounding 0.96^(1/4). Use original Table 4 annual-equivalent median records instead. Not independently weighted.
H11|IP2000|Issler and Piqueira 2000|Brazil|1975Q1-1994Q4|quarterly|CCAPM CRRA|inverse_IES|0.62|NA|NA|none|median_estimate|primary_text_transcription|Published Table 4; seasonally adjusted quarterly data; weak and specification-dependent identification
H12|CY2006|Catalao and Yoshino 2006|Brazil|Original parameter-specific sample to confirm|unconfirmed|CCAPM CRRA|beta|0.9711|NA|NA|none|reported_summary|secondary_numeric|Exact 0.9711 not verified in original table; exclude as primary calibration evidence
H13|CY2006|Catalao and Yoshino 2006|Brazil|1994Q3-2003Q3|quarterly|CCAPM CRRA|inverse_IES|2.1192|NA|NA|none|reported_summary|secondary_numeric|Primary note 40 confirms rounded 2.119 for post-Real; original exact fourth decimal not checked
H14|IP2000|Issler and Piqueira 2000|Brazil|Original parameter-specific sample to confirm|unconfirmed|external habit|beta|0.99|NA|NA|none|secondary_rounded_summary_superseded|secondary_numeric|Retained for audit; 0.99 is consistent with rounding 0.96^(1/4). Use original Table 4 annual-equivalent median records instead. Not independently weighted.
H15|IP2000|Issler and Piqueira 2000|Brazil|1975Q1-1994Q4|quarterly|external habit|inverse_IES|0.46|NA|NA|none|median_estimate|primary_text_transcription|Published Table 4; seasonally adjusted quarterly data; weak and specification-dependent identification
H16|SIL2008|Silveira 2008|Brazil|1999Q3-2005Q3|quarterly|Bayesian SOE NK with persistence|inverse_IES|2.09|NA|NA|none|posterior_mean|primary_text|Relevant model family; modern regime and habit caveats Joint Brazil-US model; shared preferences are not Brazil-only identification.
H17|SIL2008|Silveira 2008|Brazil|1999Q3-2005Q3|quarterly|Bayesian SOE NK with persistence|inverse_Frisch|0.77|NA|NA|none|posterior_mean|primary_text|Representative-household labor curvature comparator Joint Brazil-US model; shared preferences are not Brazil-only identification.
H18|COSTA2016|Costa 2016|Brazil|1999M07-2015M03|monthly|Structural trends DSGE|inverse_IES|0.899|NA|NA|none|posterior_mode|primary_text|Source symbol phi; do not confuse with technical substitution sigma
H19|COSTA2016|Costa 2016|Brazil|1999M07-2015M03|monthly|Structural trends DSGE|inverse_Frisch|0.639|NA|NA|none|posterior_mode|primary_text|Source phiL; modern model comparator
H20|COSTA2016|Costa 2016|Brazil|1999M07-2015M03|monthly|Structural trends DSGE|habit|0.691|NA|NA|none|posterior_mode|primary_text|Possible model extension, not a baseline choice
H21|CCG2015|Reis et al. 1998|Brazil|1947-1994|unconfirmed|rule-of-thumb consumption|rule_of_thumb|0.80|NA|NA|none|surveyed_estimate|secondary_numeric|Consumption-income coefficient; not necessarily population share
H22|CCG2015|Issler and Piqueira 2000|Brazil|1947-1994|unconfirmed|rule-of-thumb consumption|rule_of_thumb|0.74|NA|NA|none|surveyed_estimate|secondary_numeric|Alternative household architecture
H23|CCG2015|Gomes 2004|Brazil|1947-1999|unconfirmed|rule-of-thumb consumption|rule_of_thumb|0.85|NA|NA|none|surveyed_estimate|secondary_numeric|Alternative household architecture
H24|CCG2015|Gomes and Paz 2004|Brazil|1951-2000|unconfirmed|rule-of-thumb consumption|rule_of_thumb|0.61|NA|NA|none|surveyed_estimate|secondary_numeric|Alternative household architecture
H25|CCG2015|Costa and Carrasco-Gutierrez 2015|Brazil|1995Q1-2011Q2|quarterly|CRRA with rule-of-thumb|rule_of_thumb|NA|0.87|0.91|reported_confidence_interval|interval|primary_text|Not a literal headcount share without assumptions
H26|CCG2015|Costa and Carrasco-Gutierrez 2015|Brazil|1995Q1-2011Q2|quarterly|external habit with rule-of-thumb|rule_of_thumb|NA|0.72|0.85|reported_confidence_interval|interval|primary_text|Alternative consumption model
H27|SAMBA2015|Castro et al. 2015|Brazil|1999Q3-2010Q2|quarterly|Growing DSGE with habit and constrained households|beta_effective|0.989|NA|NA|none|calibrated|primary_text|Table 2; beta_tilde=beta*Gamma^(1-sigma); not primitive beta; 2005Q1-2010Q2 Selic anchor
H28|SAMBA2015|Castro et al. 2015|Brazil|1999Q3-2010Q2|quarterly|Growing DSGE with habit and constrained households|inverse_IES|1.30|1.22|1.38|90_percent_credible_interval|posterior_mean|primary_table_image|Table 3; prior mean 1.30 and SD 0.05; posterior prior-sensitive
H29|SAMBA2015|Castro et al. 2015|Brazil|1999Q3-2010Q2|quarterly|Growing DSGE|inverse_Frisch|1|NA|NA|none|calibrated|primary_text|Table 2; not identified by estimation
H30|SAMBA2015|Castro et al. 2015|Brazil|1999Q3-2010Q2|quarterly|Growing DSGE|habit|0.74|0.65|0.84|90_percent_credible_interval|posterior_mean|primary_table_image|Table 3; effective habit persistence
H31|SAMBA2015|Castro et al. 2015|Brazil|1999Q3-2010Q2|quarterly|Growing DSGE|rule_of_thumb|0.40|NA|NA|none|calibrated|primary_text|Table 2; consumption share, not headcount
H32|SAMBA2015|Castro et al. 2015|Brazil|1999Q3-2010Q2|quarterly|Growing DSGE|gross_growth_BGP|1.009|NA|NA|none|calibrated|primary_text|Table 2; modern Brazil; not substitute for Script 10
H33|IP2000|Issler and Piqueira 2000|Brazil|1975-1994 annual data|annual|CCAPM CRRA|beta_annual_equivalent|0.890|NA|NA|none|median_estimate|primary_text_transcription|Table 4; annual-equivalent discount factor
H34|IP2000|Issler and Piqueira 2000|Brazil|1975Q1-1994Q4|quarterly|CCAPM CRRA seasonally adjusted|beta_annual_equivalent|0.960|NA|NA|none|median_estimate|primary_text_transcription|Table 4 annual-equivalent beta even though observations quarterly
H35|IP2000|Issler and Piqueira 2000|Brazil|1975-1994 annual data|annual|CCAPM external habit|beta_annual_equivalent|0.880|NA|NA|none|median_estimate|primary_text_transcription|Table 4
H36|IP2000|Issler and Piqueira 2000|Brazil|1975Q1-1994Q4|quarterly|CCAPM external habit seasonally adjusted|beta_annual_equivalent|0.960|NA|NA|none|median_estimate|primary_text_transcription|Table 4 annual-equivalent beta
H37|IP2000|Issler and Piqueira 2000|Brazil|1975-1994 annual data|annual|CCAPM Kreps-Porteus|beta_annual_equivalent|0.930|NA|NA|none|median_estimate|primary_text_transcription|Table 4; different utility
H38|IP2000|Issler and Piqueira 2000|Brazil|1975Q1-1994Q4|quarterly|CCAPM Kreps-Porteus seasonally adjusted|beta_annual_equivalent|0.850|NA|NA|none|median_estimate|primary_text_transcription|Table 4; different utility
H39|IP2000|Issler and Piqueira 2000|Brazil|1975-1994 annual data|annual|CCAPM CRRA|inverse_IES|4.89|NA|NA|none|median_estimate|primary_text_transcription|Table 4 annual estimate; authors favor annual data results; not pooled with H11
H40|IP2000|Issler and Piqueira 2000|Brazil|1975-1994 annual data|annual|CCAPM external habit|inverse_IES|1.10|NA|NA|none|median_estimate|primary_text_transcription|Table 4; external habit comparator
H41|IP2000|Issler and Piqueira 2000|Brazil|1975-1994|annual|CCAPM across specifications|beta_annual_equivalent|0.90|0.85|0.96|range_of_reported_medians|author_recommendation_approximate|primary_text_transcription|Section 4.4; authors favor approximate annual 0.90; not an additional independent estimate
H42|CY2006|Catalao and Yoshino 2006|Brazil|1991Q1-1994Q2|quarterly|CCAPM pre-Real|inverse_IES|0.8845|NA|NA|none|estimate|primary_text|Note 40; CRRA mapping; asset pricing model not MIU
H43|CY2006|Catalao and Yoshino 2006|Brazil|1994Q3-2003Q3|quarterly|CCAPM post-Real|inverse_IES|2.119|NA|NA|none|estimate_rounded|primary_text|Note 40; rounded; alternative to H13 not independent
H44|CY2006|Catalao and Yoshino 2006|Brazil|1991Q1-2003Q3 and 1996Q2-2003Q3|quarterly|CCAPM equity returns GMM|beta|0.96|NA|NA|none|median_estimate|primary_text|Appendix II; across two data periods; equity-return SDF validity problem
H45|AN2003|Alencar and Nakane 2003|Brazil|1994Q3-2002Q1|quarterly|Nonseparable MIU CRRA CD return|beta|0.9772|NA|NA|none|estimate|primary_text|Table 1; SE 0.0032; quarterly primitive in their utility, not our direct estimate
H46|AN2003|Alencar and Nakane 2003|Brazil|1994Q3-2002Q1|quarterly|Nonseparable MIU CRRA overnight Selic|beta|0.9695|NA|NA|none|estimate|primary_text|Table 1; SE 0.0033
H47|AN2003|Alencar and Nakane 2003|Brazil|1994Q3-2002Q1|quarterly|Nonseparable MIU CRRA CD return|MIU_source_phi|-0.0973|NA|NA|none|estimate|primary_text|Table 1; SE 0.1130; source curvature not our sigma or nu
H48|AN2003|Alencar and Nakane 2003|Brazil|1994Q3-2002Q1|quarterly|Nonseparable MIU CRRA overnight Selic|MIU_source_phi|-0.1064|NA|NA|none|estimate|primary_text|Table 1; SE 0.1263; not our sigma or nu
H49|GM2005|Gali and Monacelli 2005|Canada prototype SOE|Theoretical benchmark|quarterly|SOE NK zero inflation|beta|0.99|NA|NA|none|calibrated|primary_text|Section 5.1.1; not Brazil estimate
H50|GM2005|Gali and Monacelli 2005|Canada prototype SOE|Theoretical benchmark|quarterly|SOE NK zero inflation|inverse_IES|1|NA|NA|none|calibrated|primary_text|Section 5.1.1
H51|GM2005|Gali and Monacelli 2005|Canada prototype SOE|Theoretical benchmark|quarterly|SOE NK zero inflation|inverse_Frisch|3|NA|NA|none|calibrated|primary_text|Section 5.1.1; implied Frisch 1/3
H52|CCG2015|Costa and Carrasco-Gutierrez 2015|Brazil|1995Q1-2011Q2|quarterly|CRRA with rule-of-thumb|beta|0.9783|NA|NA|none|median_estimate|primary_text|Table 4; not independent of rule-of-thumb specification
H53|CCG2015|Costa and Carrasco-Gutierrez 2015|Brazil|1995Q1-2011Q2|quarterly|External habit with rule-of-thumb|beta|0.9793|NA|NA|none|median_estimate|primary_text|Table 4; habit and constrained households
H54|CCG2015|Costa and Carrasco-Gutierrez 2015|Brazil|1995Q1-2011Q2|quarterly|CRRA with rule-of-thumb|inverse_IES|-0.0974|NA|NA|none|median_estimate|primary_text|Table 4; inadmissible as structural CRRA curvature; no reciprocal conversion')
  
  # 3. Money demand evidence --------------------------------------------------
  money <- read_rows('evidence_id|source_id|original_study|country|sample|frequency|object|value|standard_error|statistic|verification|mapping_note
M01|CARD1983|Cardoso 1983|Brazil|1966Q1-1979Q4|quarterly|income_elasticity|1|NA|approximate_long_run_description|primary_abstract|Roughly unity, not an exact coefficient; mapping to sigma/nu requires C/Y stability and compatible money aggregate
M02|RV1995|Arrau et al. 1991|Brazil|1975Q1-1985Q4|quarterly|scale_elasticity|0.60|0.23|surveyed_estimate|secondary_numeric|Scale variable and monetary aggregate require original verification
M03|RV1995|Arrau et al. 1991|Brazil|1980Q1-1985Q4|quarterly|scale_elasticity|0.57|0.24|surveyed_estimate|secondary_numeric|Different inflation and financial innovation regime
M04|RV1995|Arrau et al. 1991|Brazil|1975Q1-1985Q4|quarterly|opportunity_cost_elasticity|-3.26|0.80|surveyed_estimate|secondary_numeric|Do not map to -1/nu without verifying opportunity cost and aggregate
M05|RV1995|Arrau et al. 1991|Brazil|1980Q1-1985Q4|quarterly|opportunity_cost_elasticity|-0.92|0.38|surveyed_estimate|secondary_numeric|Do not map to -1/nu without verifying opportunity cost and aggregate
M06|AN2003|Alencar and Nakane 2003|Brazil|1994Q3-2002Q1|quarterly|MIU_source_money_weight_alpha|0.0143|0.0010|estimate|primary_text|Table 1 CD; M1 per capita; nonseparable preference weight not our chi_m
M07|AN2003|Alencar and Nakane 2003|Brazil|1994Q3-2002Q1|quarterly|MIU_source_money_weight_alpha|0.0165|0.0014|estimate|primary_text|Table 1 Selic; M1 per capita; not our chi_m
M08|AN2003|Alencar and Nakane 2003|Brazil|1994Q3-2002Q1|quarterly|MIU_source_leisure_weight_gamma|1.3640|0.0272|estimate|primary_text|Table 1 CD; source leisure coefficient not inverse Frisch
M09|AN2003|Alencar and Nakane 2003|Brazil|1994Q3-2002Q1|quarterly|MIU_source_leisure_weight_gamma|1.3585|0.0276|estimate|primary_text|Table 1 Selic; not inverse Frisch')
  
  # 4. Price-setting evidence: structural vs observed vs institutional --------
  prices <- read_rows('evidence_id|source_id|country|sample|object|value|lower|upper|interval_type|frequency|statistic|verification|mapping_note
P01|SIL2008|Brazil|1999Q3-2005Q3|Calvo_price_nonreset|0.89|0.83|0.97|90_percent_reported_interval|quarterly|posterior_mean|primary_text|Modern macro estimate; not direct 1970s evidence
P02|SIL2008|Brazil|1999Q3-2005Q3|price_indexation|0.44|0.13|0.71|90_percent_reported_interval|quarterly|posterior_mean|primary_text|Specific indexation rule; not wage adjustment frequency
P03|COSTA2016|Brazil|1999M07-2015M03|Calvo_price_nonreset|0.815|NA|NA|none|monthly|posterior_mode|primary_text|Monthly hazard verified; quarterly equivalent conditional on independent monthly resets
P04|COSTA2016|Brazil|1999M07-2015M03|price_indexation|0.034|NA|NA|none|monthly|posterior_mode|primary_text|Source-native indexation coefficient
P05|COSTA2016|Brazil|1999M07-2015M03|Calvo_wage_nonreset|0.707|NA|NA|none|monthly|posterior_mode|primary_text|Not a price Calvo parameter
P06|COSTA2016|Brazil|1999M07-2015M03|wage_indexation|0.514|NA|NA|none|monthly|posterior_mode|primary_text|Not directly a price indexation coefficient
P07|GOU2007|Brazil|Modern FGV CPI sample; exact dates to verify|observed_price_change_frequency|0.37|NA|NA|none|monthly|approximate_sample_mean|secondary_numeric|Observed repricing, not latent optimal reset hazard
P08|AR2018|Brazil Sao Paulo|1989-1993|observed_price_change_frequency|0.787|NA|NA|none|monthly|sample_mean|primary_page|Hyperinflation; micro validation moment
P09|AR2018|Brazil Sao Paulo|1995-2007|observed_price_change_frequency|0.368|NA|NA|none|monthly|sample_mean|primary_page|Post-Real; micro validation moment
P10|AR2018|Brazil Sao Paulo|1989-1993|share_price_changes_decreases|0.075|NA|NA|none|monthly|sample_mean|primary_page|Composition of price changes, not hazard
P11|AR2018|Brazil Sao Paulo|1995-2007|share_price_changes_decreases|0.423|NA|NA|none|monthly|sample_mean|primary_page|Composition of price changes, not hazard
P12|AR2018|Brazil Sao Paulo|1989-1993|mean_size_price_change|0.341|NA|NA|none|monthly|sample_mean|primary_page|Magnitude moment; not Calvo probability
P13|AR2018|Brazil Sao Paulo|1995-2007|mean_size_price_change|0.114|NA|NA|none|monthly|sample_mean|primary_page|Magnitude moment; not Calvo probability
P14|SAMBA2015|Brazil|1999Q3-2010Q2|Calvo_price_nonreset|0.74|0.68|0.81|90_percent_credible_interval|quarterly|posterior_mean|primary_table_image|Table 3 freely-set consumer prices
P15|SAMBA2015|Brazil|1999Q3-2010Q2|price_indexation|0.33|0.08|0.57|90_percent_credible_interval|quarterly|posterior_mean|primary_table_image|Table 3 freely-set prices; complement refers to trend indexation, not zero indexation
P16|SAMBA2015|Brazil|1999Q3-2010Q2|Calvo_wage_nonreset|0.75|0.66|0.84|90_percent_credible_interval|quarterly|posterior_mean|primary_table_image|Table 3 wages
P17|SAMBA2015|Brazil|1999Q3-2010Q2|wage_indexation|0.49|0.31|0.69|90_percent_credible_interval|quarterly|posterior_mean|primary_table_image|Table 3 wages
P18|SAMBA2015|Brazil|1999Q3-2010Q2|goods_substitution_elasticity|11|NA|NA|none|quarterly|calibrated|primary_text|Table 2 intermediate goods; not Armington elasticity
P19|COSTA2016|Brazil|1999M07-2015M03|goods_substitution_elasticity|8.813|NA|NA|none|monthly|posterior_mode|primary_text|Table 2 etaY; dimensionless; no time conversion
P20|GM2005|Canada prototype SOE|Theoretical benchmark|Calvo_price_nonreset|0.75|NA|NA|none|quarterly|calibrated|primary_text|Section 5.1.1; zero-inflation benchmark
P21|GM2005|Canada prototype SOE|Theoretical benchmark|goods_substitution_elasticity|6|NA|NA|none|quarterly|calibrated|primary_text|Section 5.1.1; gross markup 1.2
P22|SAMBA2015|Brazil|1999Q3-2010Q2|Calvo_government_price_nonreset|0.47|0.32|0.62|90_percent_credible_interval|quarterly|posterior_mean|primary_table_image|Table 3 sector-specific; not pooled with freely-set prices
P23|SAMBA2015|Brazil|1999Q3-2010Q2|Calvo_investment_price_nonreset|0.65|0.48|0.83|90_percent_credible_interval|quarterly|posterior_mean|primary_table_image|Table 3 sector-specific
P24|SAMBA2015|Brazil|1999Q3-2010Q2|Calvo_export_price_nonreset|0.77|0.68|0.86|90_percent_credible_interval|quarterly|posterior_mean|primary_table_image|Table 3 sector-specific
P25|SAMBA2015|Brazil|1999Q3-2010Q2|Calvo_import_price_nonreset|0.64|0.52|0.75|90_percent_credible_interval|quarterly|posterior_mean|primary_table_image|Table 3 sector-specific
P26|SAMBA2015|Brazil|1999Q3-2010Q2|government_price_indexation|0.49|0.14|0.82|90_percent_credible_interval|quarterly|posterior_mean|primary_table_image|Table 3 sector-specific
P27|SAMBA2015|Brazil|1999Q3-2010Q2|import_price_indexation|0.65|0.35|0.97|90_percent_credible_interval|quarterly|posterior_mean|primary_table_image|Table 3 sector-specific
P28|SAMBA2015|Brazil|1999Q3-2010Q2|investment_price_indexation|0.55|0.22|0.90|90_percent_credible_interval|quarterly|posterior_mean|primary_table_image|Table 3 sector-specific
P29|SAMBA2015|Brazil|1999Q3-2010Q2|export_price_indexation|0.35|0.08|0.60|90_percent_credible_interval|quarterly|posterior_mean|primary_table_image|Table 3 sector-specific')
  
  institutions <- read_rows('event_id|source_id|period|paper|institution|observed_interval_months|evidence_status|model_mapping|caution
I01|BM1989|1965-1979|I|Official annual wage indexation|12|documented|Wage-contract rule; compare against no-indexation benchmark|Not a Calvo price probability or price-indexation coefficient
I02|BM1989|1979 onward|I-II|Official wage indexation changes to semiannual|6|documented|Change wage adjustment interval in extension|Verify exact legal effective date and coverage before quarterly shock coding
I03|BM1989|December 1979 to second semester 1980|I|Temporary suspension of exchange-rate indexation|NA|documented|Separate exchange-rate-policy regime|Do not treat as wage or price rigidity
I04|MAFHOLA|1986 Cruzado|II|Price controls and deindexation|NA|research_queue|Temporary legal freeze and contract conversion|Exact provisions and dates to verify in Paper II
I05|MAFHOLA|1987 Bresser|II|Temporary price freeze and wage-rule reform|NA|research_queue|Separate temporary freeze and wage indexation|Exact provisions and dates to verify in Paper II
I06|MAFHOLA|1989 Verao|II|Price freeze and deindexation|NA|research_queue|Separate legal constraints|Exact provisions and dates to verify in Paper II
I07|MAFHOLA|1990-1991 Collor plans|II|Stabilization interventions|NA|research_queue|Separate liquidity and price-policy mechanisms|Exact provisions and dates to verify in Paper II
I08|AR2018|July 1994 Plano Real|III|Sharp reduction in observed price adjustment frequency|NA|documented|Test change in pricing mechanism and indexation|Micro frequency alone does not identify a structural theta')
  
  # 5. Keep disagreements, missing evidence and proposed modeling decisions ----
  mechanisms <- read_rows('mechanism_id|source_id|mechanism|prediction_or_interpretation|test_for_project|limitation
K01|BM1989|Indexation feedback|Shorter wage-adjustment intervals can strengthen inflation feedback|Compare 1979 external shock with and without wage-rule change|No direct estimate of Calvo theta
K02|DUR1999|Price stickiness and inertia|Indexation need not imply permanent inflation after one-off shocks when prices are sticky|Compare shock persistence under alternative price and fiscal regimes|Do not impose a unit root as the definition of indexation
K03|BCB424|Price indexation in modern Brazil|A specification without price indexation fits better in this study|Compare no-indexation and indexed models|Modern regime evidence cannot settle 1970s indexation
K04|CCG2015|Credit-constrained consumption|Aggregate Euler estimates can reflect liquidity constraints|Compare representative household with rule-of-thumb extension|Reported coefficients are not automatically population shares
K05|CARD1983|Money demand|Approximately unit income elasticity in Paper-I era|Test sigma/nu=1 restriction under compatible scale mapping|Income is not consumption; historical money aggregate must be checked
K06|AR2018|Inflation-dependent price behavior|Price changes become much less frequent after Plano Real|Compare observed simulated repricing moments across regimes|Indexation and optimal resets are observationally distinct
K07|CARD_FOLLOWUP|Money demand instability|Darrat questions stability and finds inflation relevant|Compare stable MIU against monetary-regime shifts|Abstract only; no structural nu estimate
K08|AN2003|Liquidity in utility|GMM evidence supports money entering utility|Compare separable MIU against nonseparable alternative|M1 and post-Real sample; coefficients not portable
K09|AS2014|Positive trend inflation|Price dispersion and dynamics differ from zero-inflation model|Joint feasibility tests theta and epsilon; rederive NKPC|Domestic inflation and reset rule must be defined
K10|CS2008|Trend versus intrinsic inflation persistence|Changing trend can alter apparent intrinsic persistence|Compare constant trend indexation against lagged inflation feedback|Not historical Brazil evidence
K11|KPR1988|Balanced growth preferences|Preferences must support balanced-growth labor allocation|Compare log consumption and trend-scaled disutility|Aggregate growth is not automatically per-capita consumption growth
K12|ARR1991|Financial innovation|Money demand may shift as financial instruments change|Test stability of liquidity mapping across Papers I-III|Exact historical survey coefficients not independently verified here
K13|AR2012|Alternative pricing|Calvo and Rotemberg diverge under positive inflation|Keep Rotemberg as structural sensitivity if needed|Not interchangeable kappa formulas
K14|TOUR1997|Inflation uncertainty and money demand|High inflation and its variance enter money demand|Compare alternative demand under high-inflation regimes|Different functional form, no direct nu mapping')
  queue <- read_rows('item|source_id|required_check|priority|status
SAMBA parameter table|SAMBA2015|Tables 2 and 3; beta effective; model period; prior and posterior|high|verified
Brazil CCAPM discount factors|IP2000|Published Table 4 annual-equivalent medians; annual vs quarterly data|high|verified_transcription
Alternative CCAPM study|CY2006|Original quarterly sample and rounded post-Real curvature verified; exact 0.9711 not verified|medium|partial
Historical opportunity cost|CARD1983|Abstract confirms approximate income elasticity and rate relevance; exact aggregate and regressor unavailable|high|open_primary_tables
Historical money demand alternatives|CARD_FOLLOWUP|Darrat author and abstract verified; regression tables unavailable|medium|partial
Historical IES original papers|RV1995|Historical survey preserved; check originals if selected as main anchor|medium|open_if_used
Historical price rigidity|GM2005|Section 5.1.1 verified; no direct Paper I Calvo estimate established|high|historical_evidence_gap
Growing steady state and MIU|KPR1988|Check per-capita growth, scaling of labor disutility and common money trend|high|structural_decision
Modern trend model frequency|COSTA2016|Monthly model and Table 2 posterior modes verified|high|verified
Plan-specific institutions|MAFHOLA|Verify primary laws and exact coverage before Papers II and III|deferred|deferred
Brazil MIU original|AN2003|Table 1 and M1/interest proxies verified; nonseparable coefficients not portable|high|verified_text
Trend inflation pricing|AS2014|Positive trend literature located; derive full nonlinear price system before kappa|high|structural_decision
Inflation persistence|CS2008|Distinguish steady trend indexation from backward indexation|high|structural_decision
Money demand alternatives|ARR1991|Original study located; confirm definitions of RV survey coefficients if used|medium|partial
Historical money demand response|GNS1985|Original comments identified; coefficients not verified|medium|open_primary_tables
MIU aggregate mapping|AN2003|M0 consolidated issuance vs household M1/currency; choose explicit modeling assumption|high|structural_decision
Gali MIU|GALI|Separable first-edition derivation confirmed by excerpt; verify second edition locator before final paper|medium|partial
Domestic return and Euler wedge|IP2000|Do not equate government debt carrying return with frictionless household return; reconcile UIP and growth|high|structural_decision')
  datasets <- read_rows('dataset|url|coverage|role|availability
IBGE PNAD|https://www.ibge.gov.br/en/statistics/social/income-expenditure-and-consumption/18079-brazil-volume-pnad1.html|Historical surveys from 1967; breaks and gaps|Labor market and income robustness; not direct Frisch identification|optional
IPEADATA|https://www.ipeadata.gov.br/|Historical annual national accounts and monetary series; series-specific|Consumption and GDP/money demand robustness|optional
FIPE CPI price quotes|https://teses.usp.br/teses/disponiveis/12/12138/tde-12042019-155451/|1989-2007 in Araujo study|Micro-price validation for Papers II and III|Raw access not established; published moments available
Penn World Table|https://www.rug.nl/ggdc/productivity/pwt/|Historical country annual series; edition-specific|Hours and productivity diagnostics; not direct Frisch identification|optional
Existing Script 010 output|data/processed/monetary_aggregates_monthly_1960_1980.csv|1960-1980 monthly|M0 and M1; potential historical money-demand reconstruction|local upstream; no new download')
  
  # 6. Mechanical diagnostics; no parameter choice ----------------------------
  # IES reciprocal only where positive; no inversion of near-zero crossing range.
  household$conditional_inverse_IES <- NA_real_
  ok <- household$object=='IES' & is.finite(household$value) & household$value>0
  household$conditional_inverse_IES[ok] <- 1/household$value[ok]
  household$conditional_IES <- NA_real_
  ok <- household$object=='inverse_IES' & is.finite(household$value) & household$value>0
  household$conditional_IES[ok] <- 1/household$value[ok]
  household$conditional_Frisch <- NA_real_
  ok <- household$object=='inverse_Frisch' & is.finite(household$value) & household$value>0
  household$conditional_Frisch[ok] <- 1/household$value[ok]
  household$conditional_inverse_IES_lower <- NA_real_
  household$conditional_inverse_IES_upper <- NA_real_
  ok <- household$object=='IES' & is.finite(household$lower) & is.finite(household$upper) & household$lower>0 & household$upper>0
  household$conditional_inverse_IES_lower[ok] <- 1/household$upper[ok]
  household$conditional_inverse_IES_upper[ok] <- 1/household$lower[ok]
  money$conditional_nu_over_sigma <- NA_real_
  ok <- money$object %in% c('income_elasticity','scale_elasticity') & is.finite(money$value) & money$value>0
  money$conditional_nu_over_sigma[ok] <- 1/money$value[ok]
  # Annual-equivalent beta is distinct from frequency of underlying data.
  household$conditional_quarterly_beta <- NA_real_
  ok <- household$object=='beta_annual_equivalent' & is.finite(household$value) & household$value>0 & household$value<=1
  household$conditional_quarterly_beta[ok] <- household$value[ok]^(1/4)
  ok <- household$object=='beta' & household$source_frequency=='quarterly' & household$verification!='secondary_numeric' & is.finite(household$value)
  household$conditional_quarterly_beta[ok] <- household$value[ok]
  # SAMBA effective beta not converted to primitive beta in this ledger.
  # Do NOT convert negative opportunity-cost coefficients into structural nu.
  prices$expected_optimal_reset_duration_quarters <- NA_real_
  prices$conditional_quarterly_calvo_price_nonreset <- NA_real_
  ok <- prices$object=='Calvo_price_nonreset' & prices$frequency=='quarterly'
  prices$conditional_quarterly_calvo_price_nonreset[ok] <- prices$value[ok]
  ok <- prices$object=='Calvo_price_nonreset' & prices$frequency=='monthly'
  prices$conditional_quarterly_calvo_price_nonreset[ok] <- prices$value[ok]^3
  ok <- is.finite(prices$conditional_quarterly_calvo_price_nonreset)
  prices$expected_optimal_reset_duration_quarters[ok] <- 1/(1-prices$conditional_quarterly_calvo_price_nonreset[ok])
  # This is the duration of the equivalent discrete quarterly hazard, not
  # the monthly expected duration divided by three. Store the latter separately.
  prices$native_expected_duration_months <- NA_real_
  ok <- prices$object=='Calvo_price_nonreset' & prices$frequency=='monthly'
  prices$native_expected_duration_months[ok] <- 1/(1-prices$value[ok])
  prices$conditional_gross_markup <- NA_real_
  ok <- prices$object=='goods_substitution_elasticity'
  prices$conditional_gross_markup[ok] <- prices$value[ok]/(prices$value[ok]-1)
  # Illustrative mapping only: independent monthly observed-change hazards and
  # every observed price change an optimal reset. Neither assumption is assured.
  prices$illustrative_quarterly_no_observed_change <- NA_real_
  ok <- prices$object=='observed_price_change_frequency' & prices$frequency=='monthly'
  prices$illustrative_quarterly_no_observed_change[ok] <- (1-prices$value[ok])^3
  # This column is deliberately NOT named theta.
  
  # 7. Validation -------------------------------------------------------------
  all_evidence <- c(household$evidence_id,money$evidence_id,prices$evidence_id)
  check(!anyDuplicated(all_evidence),'Duplicate evidence IDs')
  check(!anyDuplicated(sources$source_id),'Duplicate source IDs')
  check(all(c(household$source_id,money$source_id,prices$source_id,
              institutions$source_id,mechanisms$source_id,queue$source_id) %in% sources$source_id), 'Missing source references')
  check(all(grepl('^https://',sources$url)), 'Invalid source URL')
  prob <- prices$object!='goods_substitution_elasticity'
  check(all(is.finite(prices$value[prob]) & prices$value[prob]>=0 & prices$value[prob]<1), 'Price probability/indexation evidence outside [0,1)')
  check(all(is.finite(prices$value[!prob]) & prices$value[!prob]>1), 'Goods substitution elasticity must exceed one')
  check(abs(prices$conditional_quarterly_calvo_price_nonreset[prices$evidence_id=='P03']-0.815^3)<1e-12,'Costa monthly hazard conversion failed')
  check(abs(household$conditional_quarterly_beta[household$evidence_id=='H34']-0.96^(1/4))<1e-12,'Annual-equivalent beta conversion failed')
  check(is.na(household$conditional_quarterly_beta[household$evidence_id=='H27']),'Effective beta incorrectly treated as primitive')
  for (tbl in list(household,prices)) {
    b <- is.finite(tbl$lower) & is.finite(tbl$upper)
    check(all(tbl$lower[b]<=tbl$upper[b]),'Reversed reported interval')
    p <- b & is.finite(tbl$value)
    check(all(tbl$value[p]>=tbl$lower[p] & tbl$value[p]<=tbl$upper[p]),'Point outside reported interval')
  }
  check(is.na(household$conditional_inverse_IES_lower[household$evidence_id=='H01']), 'Near-zero IES must not be inverted')
  check(abs(money$conditional_nu_over_sigma[money$evidence_id=='M02']-1/0.6)<1e-12,'Money diagnostic error')
  check(all(is.na(prices$expected_optimal_reset_duration_quarters[prices$object!='Calvo_price_nonreset'])), 'Micro evidence incorrectly treated as Calvo')
  check(all(is.na(prices$expected_optimal_reset_duration_quarters[prices$frequency=='source_native'])), 'Unverified time unit converted')
  check(all(is.na(money$conditional_nu_over_sigma[money$object=='opportunity_cost_elasticity'])), 'Unverified opportunity cost transformed')
  
  # 7b. Positive trend inflation diagnostics, not parameter selection.
  pi_path <- file.path('output','estimates','Pi_ss_calibration.csv')
  check(file.exists(pi_path),'Missing Script 03 inflation output; run Script 03 first')
  pi_data <- read.csv(pi_path,stringsAsFactors=FALSE,check.names=FALSE)
  if ('recommended_baseline' %in% names(pi_data)) {
    pi_row <- pi_data[toupper(trimws(as.character(pi_data$recommended_baseline)))=='YES',,drop=FALSE]
  } else {
    pi_row <- pi_data[pi_data$sample=='1968Q1-1972Q4',,drop=FALSE]
  }
  check(nrow(pi_row)==1,'Expected unique Script 03 baseline inflation')
  Pi_ss <- as.numeric(pi_row$Pi_ss)
  check(length(Pi_ss)==1 && is.finite(Pi_ss) && Pi_ss>0,'Invalid Pi_ss')
  eps_grid <- c(4,6,8,8.813,11)
  theta_rows <- prices[is.finite(prices$conditional_quarterly_calvo_price_nonreset),,drop=FALSE]
  pricing_grid <- expand.grid(theta_evidence_id=theta_rows$evidence_id,epsilon=eps_grid,stringsAsFactors=FALSE)
  pricing_grid$theta_q <- theta_rows$conditional_quarterly_calvo_price_nonreset[match(pricing_grid$theta_evidence_id,theta_rows$evidence_id)]
  pricing_grid$PiH_assumed <- Pi_ss
  pricing_grid$gross_markup <- pricing_grid$epsilon/(pricing_grid$epsilon-1)
  pricing_grid$theta_upper_bound <- Pi_ss^(-pricing_grid$epsilon)
  pricing_grid$dispersion_factor <- pricing_grid$theta_q*Pi_ss^pricing_grid$epsilon
  pricing_grid$finite_dispersion_condition <- pricing_grid$dispersion_factor<1
  pricing_grid$role <- 'Conditional diagnostic: no indexation, CES, linear production, common domestic and CPI trend; not full equilibrium existence or determinacy'
  check(all(is.finite(pricing_grid$dispersion_factor)),'Invalid pricing feasibility diagnostic')
  
  # 8. Save auditable outputs --------------------------------------------------
  # Source evidence is manually curated; no parameters are written to estimates.
  # Keep source-native evidence tables separate from computed mappings.
  write_csv(sources,file.path(raw_dir,'source_registry.csv'))
  write_csv(household[,!grepl('^conditional_',names(household)),drop=FALSE],file.path(raw_dir,'household_source_evidence.csv'))
  write_csv(money[,!grepl('^conditional_',names(money)),drop=FALSE],file.path(raw_dir,'money_demand_source_evidence.csv'))
  write_csv(prices[,!names(prices) %in% c('expected_optimal_reset_duration_quarters','illustrative_quarterly_no_observed_change','conditional_quarterly_calvo_price_nonreset','native_expected_duration_months','conditional_gross_markup'),drop=FALSE],file.path(raw_dir,'price_setting_source_evidence.csv'))
  outputs <- list(household_literature_evidence=household,
                  money_demand_literature_evidence=money, price_setting_literature_evidence=prices,
                  historical_pricing_regimes=institutions, household_price_mechanisms_matrix=mechanisms,
                  household_price_literature_verification_queue=queue, household_price_optional_datasets=datasets, positive_trend_calvo_feasibility=pricing_grid)
  for (nm in names(outputs)) write_csv(outputs[[nm]],file.path(out_dir,paste0(nm,'.csv')))
  docs <- c('# Script 011: household and price-setting literature evidence', '',
            '## Scope', 'Curated evidence for Papers I-III. No live calibration, registry update or Dynare edit.',
            'Primary text, abstract, inspected page, secondary numerical transcription and bibliography are distinguished. No unverified frequency conversions. Reported intervals are not pooled.', '',
            '## Household preferences',
            'IES is 1/sigma only for compatible CRRA preferences. Near-zero or negative estimates are recorded without inversion. Beta frequency and primitive/effective discounting must be confirmed; annual data frequency does not itself prove the frequency of the published beta.',
            'Inverse Frisch maps to 1/varphi for the compatible separable labor specification. Habit and constrained-household evidence are extensions, not selected baseline parameters.', '',
            '## Money demand',
            'Galí-style separable CRRA MIU: chi_m*(L^(1-nu)-1)/(1-nu), L=M/P; with nominal gross return R, chi_m*C^sigma*L^(-nu)=1-1/R. Consumption elasticity sigma/nu. Cardoso reports approximately unit income elasticity, a conditional argument for nu=sigma, not direct identification. M0 and household liquidity mapping remains open. With common growth and constant opportunity cost, nu=sigma supports common growth of C and L; otherwise preference scaling or trends need review.', '',
            '## Pricing',
            'Calvo nonreset probability and indexation are distinct. Monthly Costa hazards are converted as theta_q=theta_m^3 only under independent constant hazards. Equivalent quarterly expected spell 1/(1-theta_q) differs from native monthly expected spell divided by three. Dimensionless curvature and indexation parameters are not frequency-transformed. The illustrative micro transformation (1-f_month)^3 is NOT theta: observed changes include indexation, heterogeneity and potentially state-dependent behavior. Historical wage contract intervals are not price hazards. Freeze episodes require separate institutional modeling.',
            'No direct 1960-1980 Calvo estimate is established in this ledger. Positive trend inflation and growth require deriving the appropriate NKPC and kappa; zero-inflation formula is not a final calibration.', '',
            '## Decisions for Script 11',
            'Select beta, sigma, varphi and nu with source-specific comparability and sensitivity. Derive chi_m only after the steady-state interest rate, consumption, real liquidity normalization and preference specification are fixed. Select theta as a transparent literature prior if no direct historical estimate; preserve no-indexation isolation experiment and historically disciplined indexation extension. No automatic theta switches across plans.', '',
            '## Primary-source revision',
            'SAMBA: quarterly 1999Q3-2010Q2, Table 2 and Table 3. Beta tilde is beta*Gamma^(1-sigma), not primitive beta. Sigma posterior remains close to a tight prior. Costa: monthly 1999M07-2015M03, Table 2. Issler-Piqueira: Table 4 discounts are annual-equivalent even for quarterly observations. The author recommendation of annual beta about 0.90 implies quarterly 0.90^(1/4); no preference is selected here. H10 and H14 are retained as superseded secondary summaries. Alencar-Nakane: quarterly post-Real M1 MIU estimates using nonseparable preferences; not directly Galí curvature or money weight. Darrat and Arrau et al. challenge stable money-demand interpretation.', '',
            '## Structural checks before Script 11',
            'Under unscaled separable labor disutility and productivity-driven per-capita growth with constant hours, sigma=1 is the special balanced-growth case. Other sigma choices require a compatible preference specification or explicit trend scaling. Do not treat aggregate GammaY_ss as per-capita consumption growth without a population/household aggregation assumption. Euler gross real return is GammaC^sigma/beta under the stated CRRA assumptions. Reconcile domestic Euler asset, government carrying return, external rate and UIP rather than forcing a discount factor from an incompatible return.',
            'The no-indexation Calvo diagnostic checks theta*PiH^epsilon<1 using PiH=Pi_ss as an explicit assumption. It assumes standard CES dispersion with linear production. With a steady gross indexation factor J, the analogous condition is theta*(PiH/J)^epsilon<1. This is not a complete equilibrium check, does not derive kappa, and does not make a historical theta estimate. Trend inflation compensation and lagged inflation indexation are separate mechanisms. Never choose theta solely to match a feasibility bound.', '',
            '## Open verification',
            'See household_price_literature_verification_queue.csv. The queue is not a claim that listed sources have been fully audited. Some primary papers could only be checked through abstracts or extracted text. No raw microdata access is claimed.', '',
            '## Sources', paste0('- ',sources$authors,' (',sources$year,'): ',sources$title,' — ',sources$url,' — ',sources$verification))
  writeLines(enc2utf8(docs),file.path(docs_dir,'household_price_literature_methodology.md'),useBytes=TRUE)
  
  # 9. Console report ---------------------------------------------------------
  cat('\n============================================================\n')
  cat('SCRIPT 011: HOUSEHOLD / PRICE-SETTING LITERATURE DATABASE COMPLETE\n')
  cat('============================================================\n')
  cat('Sources:',nrow(sources),'\nHousehold records:',nrow(household),
      '\nMoney demand records:',nrow(money),'\nPrice records:',nrow(prices),
      '\nHistorical regime records:',nrow(institutions),'\n')
  cat('\nHousehold evidence (source-native):\n')
  print(household[,c('evidence_id','object','value','lower','upper','statistic','source_frequency')],row.names=FALSE)
  cat('\nMoney-demand conditional mapping (NOT selected nu):\n')
  print(money[,c('evidence_id','object','value','conditional_nu_over_sigma','statistic')],row.names=FALSE)
  cat('\nPrice moments and distinct Calvo diagnostics:\n')
  print(prices[,c('evidence_id','object','value','frequency','expected_optimal_reset_duration_quarters','illustrative_quarterly_no_observed_change')],row.names=FALSE)
  cat('\nHistorical institutional intervals:\n')
  print(institutions[,c('event_id','period','institution','observed_interval_months','evidence_status')],row.names=FALSE)
  cat('\nVerification ledger (verified / partial / open / structural / deferred):\n')
  print(queue[,c('item','priority','status')],row.names=FALSE)
  cat('\nConditional quarterly beta and Calvo conversions (no selection):\n')
  print(household[is.finite(household$conditional_quarterly_beta),c('evidence_id','object','value','conditional_quarterly_beta')],row.names=FALSE)
  print(prices[is.finite(prices$conditional_quarterly_calvo_price_nonreset),c('evidence_id','frequency','value','conditional_quarterly_calvo_price_nonreset')],row.names=FALSE)
  cat('\nPositive trend Calvo feasibility diagnostic at PiH =',Pi_ss,'\n')
  print(pricing_grid[,c('theta_evidence_id','epsilon','theta_q','theta_upper_bound','finite_dispersion_condition')],row.names=FALSE)
  cat('\nValidation checks passed. No parameter choices were made.\n')
  cat('Registry NOT modified. Dynare NOT modified. 010 and 10 NOT modified.\n')
  cat('Next: select literature calibrations with explicit structural decisions; do not claim open primary-table evidence is verified.\n')
  cat('============================================================\n')
})
