# =============================================================================
# 012_build_trade_elasticity_literature_database.R
# Paper I-III | historical evidence and relative-price diagnostics
# Run from repository root. Base R only. No external downloads.
# Evidence builder, not parameter selection. User-approved architecture: CES
# production and separate input-price wedge in full candidate model; nested
# Cobb-Douglas and common-price counterfactuals retained. Script 12 selects values.
# =============================================================================
local({
  options(stringsAsFactors=FALSE)
  raw_dir <- file.path("data","raw","trade_elasticity_literature")
  out_dir <- file.path("data","processed")
  docs_dir <- "docs"
  check <- function(ok,msg) if (!isTRUE(ok)) stop(msg,call.=FALSE)
  read_rows <- function(x) read.delim(text=x,sep="|",header=TRUE,quote="",comment.char="",na.strings=c("NA",""),stringsAsFactors=FALSE,check.names=FALSE,strip.white=TRUE)
  write_csv <- function(x,path) write.csv(x,path,row.names=FALSE,na="",fileEncoding="UTF-8")
  sources <- read_rows('source_id|authors|year|title|url|locator|verification|role
GM2005|Gali and Monacelli|2005|Monetary Policy and Exchange Rate Volatility in a Small Open Economy|https://doi.org/10.1111/j.1467-937X.2005.00349.x|Section 2.1.1 and 5.1.1 p.723|primary_text|theoretical benchmark
W1977|Richard Weisskoff|1977|Trade Protection and Import Elasticities for Brazil|https://dr.lib.iastate.edu/server/api/core/bitstreams/41fe4d1c-7bd0-4bde-8faa-e804682688d5/content|Table 3 working paper; text extraction|primary_text_table_image_unavailable|historical import demand
W1979|Richard Weisskoff|1979|Trade Protection and Import Elasticities for Brazil|https://ideas.repec.org/a/tpr/restat/v61y1979i1p58-66.html|Journal article pp.58-66; see Dib Table 4 for comparison|bibliographic|published companion; not independent of W1977
DIB|Maria de Fatima Serro Pombal Dib|1981|Equations for Import Demand in Brazil 1960/80|https://repositorio.ipea.gov.br/server/api/core/bitstreams/1eebdfc6-155b-4c73-bc66-d8f11152477f/content|English reprint Tables 3-4 pp.88-89; original RBE 35(4) 1981|primary_text_table_image_unavailable|aggregate import adjustment
DIB1985|Maria de Fatima Serro Pombal Dib|1985|Importacoes brasileiras: politicas de controle e determinantes da demanda|https://web.bndes.gov.br/bib/jspui/handle/1408/8029?locale=pt_BR|book record|bibliographic|related dissertation/book; not independent
TKP2007|Tourinho Kume and Pedroso|2007|Elasticidades de Armington para o Brasil 1986-2002|https://doi.org/10.1590/S0034-71402007000200006|Sections 2-4; conclusions; Table 4 discussion|primary_text|direct sectoral Armington estimates and trade opening
R1995|Carmen Reinhart|1995|Devaluation Relative Prices and International Trade Evidence from Developing Countries|https://www.elibrary.imf.org/view/journals/024/1995/002/article-A003-en.xml|Stock-Watson import and export demand tables 1970-91|primary_table_excerpt|historical aggregate trade estimates
SURVEY|Comparative export elasticity survey|NA|Prebisch-Singer Debates Growth Model and Estimates|https://citeseerx.ist.psu.edu/document?doi=5e3215a8f5d3316d9cea701d400819fff22ba1bd&repid=rep1&type=pdf|Table 2 p.19 of PDF; original studies to verify|secondary_numeric|comparative export-demand evidence
CD1980|Cardoso and Dornbusch|1980|Three Papers on Brazilian Trade and Payments|https://www.nber.org/papers/w0541|Abstract and WP 541|primary_abstract|export supply and competitiveness measures
CF1989|Cardoso and Fishlow|1989|The Macroeconomics of the Brazilian External Debt|https://www.nber.org/system/files/chapters/c7521/c7521.pdf|Table 4.7 p.98 columns 1 2 5|primary_text_table_image_unavailable|historical relative-price series
SERRA1983|Jose Serra|1983|Auge e declinio nos anos setenta|https://www.scielo.br/j/rep/a/MPG8W88yGWnbpTrhtvhtGHb/?lang=pt|Table 5; 1970=100; online publication 1983|primary_text|structural interpretation and relative-price series
G1984|Guimaraes Brandt Cipriano Barcelos Teixeira|1984|Um modelo translog de procura derivada de energia no Brasil|https://www.resr.periodikos.com.br/article/5d8a534a0e8825fe0dc51225|Abstract; 1970 and 1975 censuses|primary_abstract|historical factor substitution evidence
SANTOS1985|Jose Carlos de Souza Santos|1985|Demanda de fatores energia e substituicao na industria brasileira 1970/79|https://teses.usp.br/teses/disponiveis/12/12138/tde-10032023-111625/pt-br.html|Thesis record; numerical tables pending|bibliographic|historical factor substitution
BEG2010|Bodenstein Erceg and Guerrieri|2010|Oil Shocks and External Adjustment|https://www.federalreserve.gov/econres/ifdp/oil-shocks-and-external-adjustment.htm|Revised IFDP 897R Table 2; numerical values from accessible transcription|primary_abstract_secondary_table|external adjustment and oil substitution
BEG2011|Bodenstein Erceg and Guerrieri|2011|Oil Shocks and External Adjustment|https://lguerrieri.com/oilandtrade.pdf|Published article Table 2 p.174; primary text; page image unavailable|primary_text|published companion; not independent
BG2007|Blanchard and Gali|2007|The Macroeconomic Effects of Oil Price Shocks|https://www.nber.org/papers/w13368|Working paper; production and consumption oil channels|bibliographic|oil shock NK precedent
BC2000|Backus and Crucini|2000|Oil Prices and the Terms of Trade|https://www.nber.org/papers/w6697|Working paper and published article|bibliographic|separate oil and nonoil trade prices
AH1982|Abreu and Horta|1982|Demanda de importacoes no Brasil 1960-80|https://www.academia.edu/59938806/Disponibilidade_cambial_e_especifica%C3%A7%C3%A3o_da_fun%C3%A7%C3%A3o_da_demanda_de_importa%C3%A7%C3%B5es_para_o_Brasil|Bibliography in later review; original tables pending|secondary_bibliographic|import demand by use
ZINI1988|Alvaro A. Zini Jr.|1988|Funcoes de exportacao e de importacao para o Brasil|https://www.scielo.br/scielo.php?pid=S1413-80502011000200007&script=sci_arttext|PPE 18(3) 615-662; original tables pending|secondary_bibliographic|simultaneous trade supply and demand
WTO1996|World Trade Organization|1996|Trade policy review Brazil|https://www.wto.org/english/tratoP_e/tpr_e/tp045_e.htm|1990-1993 liberalization discussion|primary_text|trade policy and later papers
EPE|Empresa de Pesquisa Energetica|NA|Balanco Energetico Nacional series historicas|https://www.epe.gov.br/pt/publicacoes-dados-abertos/publicacoes/BEN-Series-Historicas-Completas|Historical data portal|dataset_candidate|energy quantity and sector validation
CASTRO1985|Antonio Barros de Castro and Francisco Eduardo Pires de Souza|1985|A economia brasileira em marcha forcada|NA|Book; exact empirical tables not transcribed|bibliographic|II PND capacity and structural interpretation
TAVARES|Maria da Conceicao Tavares|NA|Da substituicao de importacoes ao capitalismo financeiro|NA|Book/essay; edition to confirm|bibliographic|structural import dependence')
  evidence <- read_rows('evidence_id|source_id|original_study|sample|frequency|object|sector|horizon|value|lower|upper|statistic|verification|mapping_note
T01|GM2005|Gali Monacelli|theoretical|quarterly|Armington|household|structural|1|NA|NA|calibrated|primary_text|Direct theoretical comparator for eta; not a Brazil estimate
T02|W1977|Weisskoff working paper|1953-1970|annual|import_price|aggregate GNP specification|static|-0.374|NA|NA|OLS coefficient|primary_text|Table 3; not household CES
T03|W1977|Weisskoff working paper|1953-1970|annual|import_price|aggregate GCF specification|static|-0.262|NA|NA|OLS coefficient|primary_text|Table 3; alternative activity variable; same study
T04|W1977|Weisskoff working paper|1953-1970|annual|import_price|metallic intermediates|static|-0.415|NA|NA|OLS coefficient|primary_text|Table 3; not factor substitution elasticity
T05|W1977|Weisskoff working paper|1953-1970|annual|import_price|nonmetallic intermediates|static|-0.407|NA|NA|OLS coefficient|primary_text|Table 3; not factor substitution elasticity
T06|DIB|Dib case I|1960-1980|annual|import_price|aggregate|short_run|-0.9939|NA|NA|estimate|primary_text|Table 3; annual partial adjustment
T07|DIB|Dib case II|1960-1980|annual|import_price|aggregate|short_run|-1.0536|NA|NA|estimate|primary_text|Table 3; alternative specification
T08|DIB|Dib case I|1960-1980|annual|import_price|aggregate|long_run|-1.7121|NA|NA|estimate|primary_text|Table 3; derived long-run response
T09|DIB|Dib case II|1960-1980|annual|import_price|aggregate|long_run|-1.7578|NA|NA|estimate|primary_text|Table 3; derived long-run response
T10|DIB|Lemgruber 1976|1965-1974|annual|import_price|aggregate|static|-0.4949|NA|NA|surveyed_estimate|secondary_numeric|Dib Table 4; original not verified
T11|TKP2007|Tourinho Kume Pedroso|1986-2002|monthly|Armington|28 industrial sectors|long_run|0.93|NA|NA|import_weighted_mean|primary_text|Positive significant estimates; industrial not household only
T12|TKP2007|Tourinho Kume Pedroso|1986-2002|monthly|Armington|28 industrial sectors|long_run|1.24|NA|NA|arithmetic_mean|primary_text|Not independent of T11
T13|TKP2007|Tourinho Kume Pedroso|1986-2002|monthly|Armington|positive significant sectors|long_run|NA|0.16|3.6|range|primary_text|Range of sector estimates, not confidence interval
T14|R1995|Reinhart|1970-1991|annual|export_price|aggregate|long_run|-0.148|NA|NA|estimate|primary_table_excerpt|Export own relative price; sign reversal only conditional on comparable price index
T15|R1995|Reinhart|1970-1991|annual|export_income|aggregate|long_run|2.447|NA|NA|estimate|primary_table_excerpt|Foreign income index differs from US GDP proxy
T16|R1995|Reinhart|1970-1991|annual|import_price|aggregate|long_run|-0.553|NA|NA|estimate|primary_table_excerpt|Not household Armington
T17|SURVEY|Houthakker Magee 1969|1951-1966|annual|export_price|aggregate|unspecified|-0.39|NA|NA|surveyed_estimate|secondary_numeric|Verify original if selected
T18|SURVEY|Lemgruber 1976|1965-1974|annual|export_price|aggregate|unspecified|-0.41|NA|NA|surveyed_estimate|secondary_numeric|Verify original if selected
T19|SURVEY|Aggarwal 1984|1969-1978|unconfirmed|export_price|aggregate|unspecified|-1.23|NA|NA|surveyed_estimate|secondary_numeric|Verify original if selected
T20|SURVEY|Bahmani-Oskooee 1986|1974Q1-1980Q4|quarterly|export_price|aggregate|unspecified|-0.151|NA|NA|surveyed_estimate|secondary_numeric|Verify original if selected
T21|SURVEY|Faini Pritchett Clavijo 1992|1967-1983|unconfirmed|export_price|aggregate|unspecified|-1.51|NA|NA|surveyed_estimate|secondary_numeric|Verify original if selected
T22|SURVEY|Zini 1988|1970Q1-1986Q3|quarterly|export_income|aggregate|unspecified|0.690|NA|NA|surveyed_estimate|secondary_numeric|Original specification pending; separate price coefficients not combined
T23|SURVEY|Lemgruber 1976|1965-1974|annual|export_income|aggregate|unspecified|1.97|NA|NA|surveyed_estimate|secondary_numeric|Original income definition pending
T24|SURVEY|Faini Pritchett Clavijo 1992|1967-1983|unconfirmed|export_income|aggregate|unspecified|0.60|NA|NA|surveyed_estimate|secondary_numeric|Original income definition pending
T25|G1984|Guimaraes et al|1970 and 1975|census|translog_substitution|capital-energy|structural|-0.33|NA|NA|estimate|primary_abstract|Multi-factor translog; not two-factor CES eta_z
T26|G1984|Guimaraes et al|1970 and 1975|census|translog_substitution|capital-labor|structural|1.03|NA|NA|estimate|primary_abstract|Multi-factor translog
T27|G1984|Guimaraes et al|1970 and 1975|census|translog_substitution|labor-energy|structural|1.09|NA|NA|estimate|primary_abstract|Multi-factor translog; energy not total imported intermediates
T28|BEG2010|Bodenstein Erceg Guerrieri|US/international moment matching|quarterly|oil_substitution|oil|structural|0.38|NA|NA|moment_matching|secondary_numeric|2010 revised working paper Table 2 transcription; not Brazil or all Z
T29|BEG2010|Bodenstein Erceg Guerrieri|US/international moment matching|quarterly|nonoil_substitution|non-oil goods|structural|1.1|NA|NA|moment_matching|secondary_numeric|Same model and version as T28
T32|BEG2011|Bodenstein Erceg Guerrieri|1974-2008 US/international moment matching|quarterly|oil_substitution|oil|structural|0.40|NA|NA|moment_matching|primary_text|Final published Table 2; supersedes working-paper value for primary citation
T33|BEG2011|Bodenstein Erceg Guerrieri|1974-2008 US/international moment matching|quarterly|nonoil_substitution|non-oil goods|structural|1.1|NA|NA|moment_matching|primary_text|Final published Table 2; not independent of 2010 version
T30|WTO1996|WTO Brazil trade review|1990|annual|average_import_duty_percent|aggregate|institutional|32.2|NA|NA|reported_statistic|primary_text|Tariff level; not an elasticity
T31|WTO1996|WTO Brazil trade review|1993|annual|average_import_duty_percent|aggregate|institutional|14.2|NA|NA|reported_statistic|primary_text|Tariff level; not an elasticity')
  cf <- read_rows('year|wholesale_valuation|manufactured_export_valuation|conventional_tot
1970|1.059|1.218|0.89
1971|1.059|1.168|0.82
1972|1.027|1.126|0.87
1973|0.952|1.092|0.95
1974|0.929|1.067|0.78
1975|0.925|1.034|0.76
1976|0.969|1.025|0.85
1977|1|1|1
1978|0.896|0.916|0.86
1979|0.819|0.815|0.79
1980|0.766|0.714|0.65
1981|0.929|0.866|0.55
1982|0.981|0.941|0.54
1983|0.812|0.723|0.53
1984|0.849|0.723|0.58')
  serra <- read_rows('year|conventional_tot|exchange_valuation
1970|100|100
1971|92.8|94.0
1972|98.2|92.4
1973|107.9|91.0
1974|88.3|87.0
1975|85.5|85.2
1976|96.0|85.5
1977|112.7|81.7
1978|94.5|75.6
1979|89.1|65.2
1980|70.2|56.8
1981|65.1|68.9')
  mechanisms <- read_rows('mechanism_id|mechanism|conventional_view|structuralist_view|model_mapping|test|sources
M01|Consumer substitution|Relative prices switch expenditure|Protection and unavailable domestic substitutes limit observed adjustment|eta in CES consumption|Vary eta and compare consumer imports|GM2005;TKP2007;W1977;DIB
M02|Production substitution|Cost minimization reallocates factors|Essential imported inputs constrain industrial adjustment|Normalized CES with eta_z; eta_z=1 nests Cobb-Douglas|Hold steady cost shares and vary eta_z|G1984;SANTOS1985;BEG2010;BEG2011
M03|Import price versus competitiveness|Depreciation affects trade incentives|Oil price and industrial dependency can worsen purchasing power without export advantage|st retained; sZ=st+omegaZ; export uses st under common broad-price assumption|Compare common prices versus observed input wedge|GM2005;CF1989;SERRA1983;CD1980;BC2000
M04|Trade restrictions|Tariffs and quantity controls alter effective price and volumes|Import dependence reflects structural development|Optional tariff and availability wedges kept distinct from technology|Historical policy counterfactual; not new baseline parameter|W1977;DIB;TKP2007;WTO1996;TAVARES
M05|Export capacity|Relative price and foreign demand matter|Domestic capacity and product mix constrain export response|eta_x and xi_x; capacity channel deferred|Compare export demand with capacity robustness|CD1980;R1995;SURVEY;ZINI1988
M06|II PND|Debt and demand expansion can amplify shock|Investment may reduce future import dependence and raise capacity|Potential capacity or productivity mechanism; no automatic capital block|Oil x II PND experiment; evaluate trade and debt|CF1989;SERRA1983;CASTRO1985
M07|Collor and Real|Lower trade barriers can discipline domestic prices|Opening alters industrial composition and dependence|Effective import price wedges; openness shares and pass-through possibly regime dependent|Separate tariff changes from exchange rate and stabilization|TKP2007;WTO1996
M08|Oil and external wealth|Cost and wealth effects alter relative prices|External scarcity and debt finance propagate shocks|CES plus wedge; incomplete markets|2x2 experiment on technology and wedge|BEG2011;CF1989;SERRA1983')
  queue <- read_rows('item|priority|status|action
Zini original tables|high|open_primary_tables|Retrieve original PPE tables before using a Zini number as calibration
Abreu Horta original tables|medium|open_primary_tables|Retain as historical source; do not claim exact numerical coefficients
Weisskoff 1979 published version|medium|partial|Do not conflate with 1977 working paper or other specifications; earlier sector values not carried forward as verified
Dib table image|medium|primary_text_only|Table values extracted; verify page image if available
Cardoso Fishlow table image|medium|primary_text_only|Column definitions verified in extracted text; do not map indices directly into st or omegaZ
Santos thesis numerical tables|high|open_primary_tables|Locate factor substitution estimates if using as direct support
Bodenstein final published calibration|medium|verified_primary_text|2011 Table 2 reports 0.40 and 1.1; 0.38 retained as 2010 version only
Foreign price series|high|model_data_mapping|Choose broad foreign price and input price with comparable currency coverage frequency and units; reconstruct wedge and shocks before simulation
Export competitor price assumption|high|model_review|st is only an export competitiveness proxy if foreign competitor price equals broad imported bundle price and exports priced at PH
Trade balance and production accounting|high|model_review|Use distinct price for Z expenditure; reconcile gross output versus GDP and debt units
Tariffs and controls|deferred|later_papers|Separate border price from landed cost and tariff revenue; quantities may be constrained
Wedge trend and shock identification|high|model_review|Common log price trend or stationarize relative wedge; do not double-count Script 05 shock; annual validation is not quarterly innovations')
  datasets <- read_rows('dataset_id|source_id|description|status|use
D01|CF1989|Table 4.7 real exchange rates and terms of trade|transcribed_in_012|annual sign-aligned comparison
D02|SERRA1983|Table 5 external rates|transcribed_in_012|annual robustness comparison
D03|EPE|National Energy Balance historical series|candidate_not_downloaded|oil imports and industrial energy use
D04|TKP2007|Sectoral Armington study and IBGE input-output data|candidate_not_downloaded|trade liberalization and heterogeneity
D05|NA|Existing Script 05 BEA B639 and Serra intermediate import prices|existing_project_not_read_here|candidate input-price proxy; broad BEA index not pure Z
D06|NA|Broad foreign producer or wholesale price indices and export competitor prices|candidate_not_downloaded|construct comparable quarterly foreign-price wedge
D07|NA|Existing Script 06 IBGE trade shares and Doellinger end-use composition|existing_project_not_read_here|preserve benchmark cost and trade weights')
  
  # Audit the data before writing anything.
  check(!anyDuplicated(sources$source_id),"Duplicate source ID")
  check(!anyDuplicated(evidence$evidence_id),"Duplicate evidence ID")
  check(all(evidence$source_id %in% sources$source_id),"Missing literature source")
  check(all(unlist(strsplit(mechanisms$sources,";",fixed=TRUE)) %in% sources$source_id),"Missing mechanism source")
  check(all(na.omit(datasets$source_id) %in% sources$source_id),"Missing dataset source")
  check(all(is.finite(evidence$value[!is.na(evidence$value)])),"Nonfinite estimate")
  check(all(evidence$lower[!is.na(evidence$lower)] <= evidence$upper[!is.na(evidence$upper)]),"Invalid range")
  check(identical(as.integer(cf$year),1970:1984),"Cardoso-Fishlow year coverage")
  check(identical(as.integer(serra$year),1970:1981),"Serra year coverage")
  check(all(cf[, -1] > 0) && all(serra[, -1] > 0),"Nonpositive price index")
  check(all(cf[cf$year==1977,-1]==1),"CF base year must equal one")
  check(all(serra[serra$year==1970,-1]==100),"Serra base year must equal 100")
  # Keep raw signs; only a conditional mapping to model export elasticity.
  processed <- evidence
  processed$conditional_export_eta_x <- ifelse(processed$object=="export_price" & processed$value<0,-processed$value,NA_real_)
  processed$direct_household_eta_estimate <- FALSE
  processed$direct_Brazil_eta_z_estimate <- FALSE
  processed$source_role <- sources$role[match(processed$source_id,sources$source_id)]
  # Dimensionless curvature does not get annual/quarterly conversion.
  # No automatic pooling, averaging, or substitution of trade volume elasticity for CES.
  # Sign align to higher = dearer imports / greater competitiveness. CF columns 1,2
  # and Serra exchange valuation are inverted; conventional ToT inverted separately.
  # These are descriptive proxies, not the model's st or omegaZ observations.
  mk <- function(year,source_id,series,v,base_year) {
    idx <- 100*v/v[year==base_year]
    data.frame(year=year,source_id=source_id,series=series,index=idx,base_year=base_year,
               log_change=c(NA_real_,diff(log(idx))),stringsAsFactors=FALSE)
  }
  # use common 1977 base only for plotting; does not affect log changes
  relative <- rbind(mk(cf$year,"CF1989","inverse_conventional_tot",1/cf$conventional_tot,1977),
                    mk(cf$year,"CF1989","inverse_wholesale_valuation",1/cf$wholesale_valuation,1977),
                    mk(cf$year,"CF1989","inverse_manufactured_export_valuation",1/cf$manufactured_export_valuation,1977),
                    mk(serra$year,"SERRA1983","inverse_conventional_tot",1/serra$conventional_tot,1977),
                    mk(serra$year,"SERRA1983","inverse_exchange_valuation",1/serra$exchange_valuation,1977))
  # Episodes: source-native changes are included, as well as sign-aligned log changes.
  periods <- data.frame(episode=c("first_oil_shock","second_oil_shock","coffee_rebound"),start=c(1973,1978,1976),end=c(1975,1980,1977))
  ep <- list(); co <- list(); k <- 0; j <- 0
  for (sid in unique(relative$source_id)) {
    dat <- relative[relative$source_id==sid,]
    for (s in unique(dat$series)) {
      d <- dat[dat$series==s,]
      for (i in seq_len(nrow(periods))) {
        a <- d$index[d$year==periods$start[i]]; b <- d$index[d$year==periods$end[i]]
        check(length(a)==1 && length(b)==1,"Episode endpoint missing")
        k <- k+1L
        ep[[k]] <- data.frame(source_id=sid,series=s,episode=periods$episode[i],start_year=periods$start[i],end_year=periods$end[i],aligned_percent_change=100*(b/a-1),aligned_log_change=log(b/a),source_native_percent_change=100*(a/b-1))
      }
      if (s != "inverse_conventional_tot") {
        t <- dat[dat$series=="inverse_conventional_tot",c("year","log_change")]
        o <- d[,c("year","log_change")]
        z <- merge(t,o,by="year",suffixes=c("_tot","_proxy"))
        for (w in list(c(1971,1980),c(1971,1972),c(1973,1980))) {
          zz <- z[z$year>=w[1] & z$year<=w[2] & complete.cases(z),]
          j <- j+1L
          r <- if(nrow(zz)>=3 && sd(zz$log_change_tot)>0 && sd(zz$log_change_proxy)>0) cor(zz$log_change_tot,zz$log_change_proxy) else NA_real_
          co[[j]] <- data.frame(source_id=sid,competitiveness_proxy=s,start_change_year=w[1],end_change_year=w[2],n=nrow(zz),correlation=r,role="descriptive annual changes only; no structural identification")
        }
      }
    }
  }
  episodes <- do.call(rbind,ep); correlations <- do.call(rbind,co)
  # User-approved architectures, not chosen numerical calibrations.
  design <- data.frame(experiment=c("A","B","C","D"),production=c("Cobb-Douglas","Cobb-Douglas","CES","CES"),eta_z_restriction=c("1","1","Script 12 low-substitution candidate","Script 12 low-substitution candidate"),input_price=c("common st","st + omegaZ","common st","st + omegaZ"),role=c("simple benchmark","price wedge only","CES only","full candidate model"))
  # Decision queue: only the architecture is locked, not numerical eta_z/eta/eta_x.
  decisions <- data.frame(object=c("eta","eta_x","xi_x","eta_z","st","omegaZ"),working_candidate=c("1","0.7","1","0.3 vs 1","retain GM convention","separate foreign input price minus broad foreign price"),status=c(rep("SCRIPT 12 SELECTION REQUIRED",3),"CES ARCHITECTURE ACCEPTED; NUMERIC SELECTION IN 12","RETAINED","ARCHITECTURE ACCEPTED; DATA AND MODEL MAPPING REQUIRED"))
  for(d in c(raw_dir,out_dir,docs_dir)) dir.create(d,recursive=TRUE,showWarnings=FALSE)
  for(n in c("sources","evidence","cf","serra")) write_csv(get(n),file.path(raw_dir,paste0(n,".csv")))
  outputs <- list(trade_elasticity_literature_evidence=processed,trade_relative_price_history=relative,trade_relative_price_episode_diagnostics=episodes,trade_relative_price_correlations=correlations,trade_mechanisms_matrix=mechanisms,trade_literature_verification_queue=queue,trade_optional_datasets=datasets,trade_model_experiment_design=design,trade_calibration_decision_queue=decisions)
  for(n in names(outputs)) write_csv(outputs[[n]],file.path(out_dir,paste0(n,".csv")))
  methodology <- c("# Script 012: trade elasticities and relative-price evidence","","## Scope","Historical evidence database for Paper I-III. The seven previously calibrated household/pricing parameters are unchanged. No live parameter selection or registry/Dynare edits.","","## Evidence conventions","Source-native elasticities and horizons are preserved. Aggregate import-demand, Armington, export supply, export demand and production substitution are not interchangeable. Do not pool companion versions. Conditional export sign reversal assumes a comparable price denominator. No annual-to-quarterly exponentiation for elasticities.","","## Relative-price mechanism","Maintain st = e + pFstar - pH for broad foreign consumption goods; sZ = st + omegaZ, where omegaZ = pZstar - pFstar. Same currency and comparable price definitions are essential. Export demand uses st only under a common foreign competitor price and domestic export-price assumption. If needed later, introduce distinct export competitiveness measurement rather than assume it equals conventional ToT. Conventional historical ToT is export/import; the GM convention is inverse only under matched baskets. Cardoso-Fishlow Table 4.7 and Serra Table 5 are annual diagnostics, not direct quarterly st or omegaZ series. Source-native percentage changes and inverse sign-aligned log changes are both retained. Correlations use annual changes, no significance claims; two-observation windows intentionally return NA.","","## CES architecture","Normalized CES production is accepted for full candidate model; eta_z=1 nests Cobb-Douglas. eta_z=0.3 remains a proposed literature-informed scenario, not a Brazilian estimate. Preserve steady cost shares and derive factor demands, price dispersion and accounting consistently. At fixed wages/output, first-order marginal-cost sensitivity to input prices equals the input cost share; substitution changes quantity and external-bill response. Distinguish gross output from GDP value added.","","## Four experiments","A common price + Cobb-Douglas; B input wedge + Cobb-Douglas; C common price + CES; D input wedge + CES. Interaction D-C-B+A. Compare identical historical inputs and consistent steady states. No double counting foreign-price innovations. Report inflation, GDP, imports, exports, trade balance and debt; retain null findings.","","## Cross-paper application","Collor trade opening and Plano Real can change tariffs, import availability, exposure and effective landed prices. Do not represent liberalization mechanically as eta_z changes. Tariff-inclusive prices affect private choices; tariff revenue is domestic fiscal income, not external import payment. Separate these wedges before simulating later plans.","","## Limitations","Primary table screenshots unavailable for several PDFs; final Bodenstein et al. Table 2 verified in extracted text (0.40 oil and 1.1 nonoil); transcriptions labeled. Historical direct estimates of household Armington and imported-intermediate CES elasticity not established. Zini and Abreu-Horta original tables pending. 012 does not construct a quarterly wedge; this needs a broad foreign price comparator and a suitable input series. Do not reinterpret B639 as pure oil or pure intermediates; Script 05 may need revised measurement and innovations before historical simulations.","","## Outputs",paste0("- data/processed/",names(outputs),".csv"),"- data/raw/trade_elasticity_literature/{sources,evidence,cf,serra}.csv")
  writeLines(methodology,file.path(docs_dir,"trade_elasticity_literature_methodology.md"),useBytes=TRUE)
  cat("\n============================================================\nSCRIPT 012: TRADE ELASTICITY / RELATIVE-PRICE DATABASE COMPLETE\n============================================================\n")
  cat("Sources:",nrow(sources),"\nEvidence records:",nrow(evidence),"\nHistorical source-year observations:",nrow(cf)+nrow(serra),"\nMechanism comparisons:",nrow(mechanisms),"\n")
  cat("\nSOURCE-NATIVE ELASTICITIES (NOT SELECTED PARAMETERS)\n")
  print(processed[,c("evidence_id","object","sector","horizon","value","conditional_export_eta_x","verification")],row.names=FALSE)
  cat("\nRELATIVE PRICE EPISODES (source-native percent change and sign-aligned log change)\n")
  print(episodes[,c("source_id","series","episode","source_native_percent_change","aligned_log_change")],row.names=FALSE)
  cat("\nDESCRIPTIVE CORRELATIONS: ANNUAL LOG CHANGES\n"); print(correlations,row.names=FALSE)
  cat("\nMODEL ARCHITECTURE AND CALIBRATION QUEUE\n"); print(decisions,row.names=FALSE); print(design,row.names=FALSE)
  cat("\nVERIFICATION QUEUE\n"); print(queue[,c("item","status")],row.names=FALSE)
  cat("\nValidation checks passed. No live parameters selected. No registry, Dynare or upstream modifications.\nNext: Script 12 calibration and future relative-price measurement/model review.\n============================================================\n")
})
