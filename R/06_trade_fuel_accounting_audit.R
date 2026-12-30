# =============================================================================
# 06_trade_fuel_accounting_audit.R
# Paper I: Brazil 1964-1980
# Full replacement: GDP reconciliation and source-verified IBGE I.2.1 parser.
# Run from repository root. Audit outputs only; no canonical calibration writes.
# =============================================================================
local({
  out <- "output/estimates/script06"
  dir.create(out, recursive=TRUE, showWarnings=FALSE)
  check <- function(ok,msg) {
    if(!isTRUE(ok)) stop("FAIL: ",msg,call.=FALSE)
    cat("PASS: ",msg,"\n",sep="")
  }
  near <- function(x,y,tol=1e-10) length(x)==length(y)&&length(x)>0&&all(is.finite(x)&is.finite(y))&&max(abs(x-y))<tol
  relnear <- function(x,y,tol=1e-10) length(x)==length(y)&&length(x)>0&&all(is.finite(x)&is.finite(y))&&max(abs(x-y)/pmax(abs(y),1e-20))<tol
  rd <- function(p) read.csv(p,stringsAsFactors=FALSE,check.names=FALSE,na.strings=c("","NA"))
  wr <- function(x,n) write.csv(x,file.path(out,n),row.names=FALSE,na="")

  # 01. Original repository inputs and upstream protection
  nafile <- "data/raw/1_2_scn_consolidado.xls"
  naf <- "data/processed/brazil_national_accounts_trade_shares.csv"
  nas <- "data/processed/brazil_national_accounts_trade_shares_1967_1972.csv"
  cf <- "data/processed/brazil_private_consumption_share_1967_1972.csv"
  dof <- "data/raw/historical_sources/doellinger_1974_table_VI2_imports_by_use.csv"
  dop <- "data/processed/brazil_import_composition_doellinger_1967_1972.csv"
  ipf <- "data/raw/historical_sources/ipea_1978_dossie_import_structure_1960_1977.csv"
  ipp <- "data/processed/brazil_import_structure_ipea_dossie_1960_1977.csv"
  af <- "data/processed/trade_steady_state_annual_1967_1972.csv"
  pf <- "output/estimates/trade_steady_state_share_parameters.csv"
  df <- "output/estimates/trade_steady_state_share_diagnostics.csv"
  rf <- "output/estimates/trade_steady_state_share_robustness.csv"
  ff <- "data/raw/fiscal_raw_1947_1980.csv"
  fp <- "output/estimates/steady_state_fiscal_share_parameters.csv"
  ieaf <- "data/raw/historical_sources/iea_1983_table1_petroleum_imports_1972_1981.csv"
  oilf <- "data/raw/conjuntura_1977_04/Imports_oil.csv"
  totalf <- "data/raw/conjuntura_1977_04/Imports_total.csv"
  soef <- "output/estimates/script04i/annual_fiscal_soe_panel.csv"
  soec <- "output/estimates/script04i/fiscal_share_candidates.csv"
  soem <- "output/estimates/script04i/input_manifest.csv"
  pricef <- "output/estimates/script05/annual_foreign_price_oil_serra_panel.csv"
  pricestatus <- "output/estimates/script05/source_status.csv"
  protected <- c(nafile,naf,nas,cf,dof,dop,ipf,ipp,af,pf,df,rf,ff,fp,ieaf,oilf,totalf,soef,soec,soem,pricef,pricestatus,
    "data/raw/4_setor_publico.xls","R/06_trade_steady_state_shares.R","R/07_alpha_mu_lambda_s.R","docs/parameter_registry.csv",
    "dynare/baseline/brazil_1964_1980_final_v1.mod")
  check(all(file.exists(protected)),"All canonical and validated upstream files available")
  hashes <- tools::md5sum(protected)
  check(requireNamespace("readxl",quietly=TRUE),"readxl available")
  n <- rd(naf); n6 <- rd(nas); c6 <- rd(cf); f <- rd(ff)
  check(identical(as.integer(n$year),1947:1989)&&identical(as.integer(n6$year),1967:1972)&&
    identical(as.integer(c6$year),1967:1972)&&identical(as.integer(f$year),1947:1980),"Original national accounts and fiscal calendars")
  check(all(n$gdp_current>0&n$exports_current>0&n$imports_current>0)&&
    near(n$x_y,n$exports_current/n$gdp_current)&&near(n$m_y,abs(n$imports_current_raw)/n$gdp_current),"National-account ratios reproduced")
  for(k in c("gdp_current","exports_current","imports_current_raw","imports_current","x_y","m_y")) {
    check(relnear(n[[k]][match(n6$year,n$year)],n6[[k]]),paste("Six-year and long national-account files agree:",k))
  }

  # 02. GDP reconciliation (previously validated on the local machine)
  gdp_audit <- data.frame(year=as.integer(f$year),gdp_trade=n$gdp_current[match(f$year,n$year)],
    gdp_fiscal_original=f$nominal_gdp_reconstructed_r_thousand,
    gdp_fiscal_converted=1000*f$nominal_gdp_reconstructed_r_thousand)
  check(identical(gdp_audit$year,1947:1980),"GDP reconciliation covers original 1947-1980 calendar")
  check(all(is.finite(gdp_audit$gdp_trade)&is.finite(gdp_audit$gdp_fiscal_converted)&
    gdp_audit$gdp_trade>0&gdp_audit$gdp_fiscal_converted>0),"Both historical GDP denominators finite and positive")
  gdp_audit$absolute_gap <- gdp_audit$gdp_trade-gdp_audit$gdp_fiscal_converted
  gdp_audit$relative_gap <- gdp_audit$absolute_gap/gdp_audit$gdp_fiscal_converted
  gdp_audit$relative_gap_pct <- 100*gdp_audit$relative_gap
  gdp_audit$conversion_factor <- 1000
  gdp_audit$paper1_sample <- gdp_audit$year%in%1964:1980
  gdp_audit$steady_state_sample <- gdp_audit$year%in%1968:1972
  gdp_audit$status <- ifelse(abs(gdp_audit$relative_gap)<1e-10,"EXACT_NUMERICAL_MATCH","HISTORICAL_SOURCE_DISCREPANCY")
  gdp_audit$interpretation <- ifelse(gdp_audit$status=="EXACT_NUMERICAL_MATCH",
    "Numerical agreement after reporting-unit conversion","Original source difference preserved; cause not established")
  wr(gdp_audit,"gdp_denominator_reconciliation.csv")
  paper1 <- gdp_audit$paper1_sample; steady <- gdp_audit$steady_state_sample; historical <- gdp_audit$year<1964
  check(identical(gdp_audit$year[paper1],1964:1980),"GDP reconciliation covers entire Paper I sample")
  check(identical(gdp_audit$year[steady],1968:1972),"GDP reconciliation covers entire steady-state sample")
  check(relnear(gdp_audit$gdp_trade[paper1],gdp_audit$gdp_fiscal_converted[paper1]),"GDP denominators agree throughout Paper I 1964-1980")
  check(relnear(gdp_audit$gdp_trade[steady],gdp_audit$gdp_fiscal_converted[steady]),"GDP denominators agree throughout steady-state window")
  expected_gap_years <- c(1947L,1948L,1949L,1950L,1951L,1952L,1954L,1956L,1957L,1960L,1961L)
  actual_gap_years <- gdp_audit$year[abs(gdp_audit$relative_gap)>=1e-10]
  check(identical(actual_gap_years,expected_gap_years),"Known historical GDP discrepancy years preserved")
  check(all(actual_gap_years<1964),"All historical GDP discrepancies precede Paper I")
  max_historical_gap_pct <- max(abs(gdp_audit$relative_gap_pct[historical]))
  max_paper1_relative_gap <- max(abs(gdp_audit$relative_gap[paper1]))
  max_steady_relative_gap <- max(abs(gdp_audit$relative_gap[steady]))
  check(near(max_historical_gap_pct,.0559910414334801,tol=1e-8),"Independent maximum historical GDP discrepancy reproduced")
  gdp_summary <- data.frame(sample=c("1947-1980","1947-1963","1964-1980","1968-1972"),
    observations=c(nrow(gdp_audit),sum(historical),sum(paper1),sum(steady)),
    numerical_matches=c(sum(abs(gdp_audit$relative_gap)<1e-10),sum(abs(gdp_audit$relative_gap[historical])<1e-10),
      sum(abs(gdp_audit$relative_gap[paper1])<1e-10),sum(abs(gdp_audit$relative_gap[steady])<1e-10)),
    max_absolute_relative_gap_pct=c(max(abs(gdp_audit$relative_gap_pct)),max_historical_gap_pct,100*max_paper1_relative_gap,100*max_steady_relative_gap),
    status=c("HISTORICAL_DIFFERENCES_DOCUMENTED","ORIGINAL_SOURCE_DIFFERENCES_PRESERVED","STRICT_AGREEMENT_PASS","STRICT_AGREEMENT_PASS"))
  wr(gdp_summary,"gdp_denominator_reconciliation_summary.csv")
  cat("\n--- GDP DENOMINATOR RECONCILIATION ---\n"); print(gdp_summary,row.names=FALSE)
  cat("\n--- HISTORICAL GDP SOURCE DIFFERENCES ---\n")
  print(gdp_audit[gdp_audit$status=="HISTORICAL_SOURCE_DISCREPANCY",c("year","gdp_trade","gdp_fiscal_converted","relative_gap_pct")],row.names=FALSE)
  cat("Maximum historical GDP discrepancy (%): ",max_historical_gap_pct,"\n",sep="")
  cat("Maximum Paper I GDP relative error: ",max_paper1_relative_gap,"\n",sep="")

  # 03. Direct IBGE I.2.1 extraction from verified source coordinates.
  # GitHub workbook blob 39c53a0a9471efba87c57b1ceda3131bdea972a5.
  # Header: row 3, columns B:AR, 1947-1989. Some years have footnote suffixes.
  # Read A1 origin explicitly; do not infer rows from an automatically trimmed range.
  check("I.2.1"%in%readxl::excel_sheets(nafile),"Original I.2.1 worksheet available")
  a <- as.matrix(readxl::read_excel(nafile,sheet="I.2.1",col_names=FALSE,col_types="text",
    range=readxl::cell_limits(c(1,1),c(NA,NA)),.name_repair="minimal"))
  check(nrow(a)>=24L&&ncol(a)>=44L,"I.2.1 source dimensions cover verified worksheet coordinates")
  norm <- function(x) {
    x <- as.character(x); x[is.na(x)] <- ""
    x <- tolower(enc2utf8(x))
    x <- chartr("\u00e1\u00e0\u00e2\u00e3\u00e4\u00e9\u00e8\u00ea\u00eb\u00ed\u00ec\u00ee\u00ef\u00f3\u00f2\u00f4\u00f5\u00f6\u00fa\u00f9\u00fb\u00fc\u00e7","aaaaaeeeeiiiiooooouuuuc",x)
    trimws(gsub("[^a-z0-9]+"," ",x))
  }
  parse_year <- function(x) {
    x <- trimws(as.character(x))
    valid <- !is.na(x)&grepl("^[0-9]{4}([[:space:]]*\\([0-9]+\\))?$",x)
    ans <- rep(NA_integer_,length(x))
    ans[valid] <- as.integer(substr(x[valid],1,4))
    ans
  }
  check(identical(norm(a[3,1]),"especificacao"),"I.2.1 exact published year-header label")
  raw_year_header <- as.character(a[3,2:44])
  years_all <- parse_year(raw_year_header)
  axis <- data.frame(year=years_all,source_row=3L,source_column=2:44,raw_header=raw_year_header,
    footnote_present=grepl("\\([0-9]+\\)",raw_year_header),stringsAsFactors=FALSE)
  wr(axis,"ibge_I_2_1_year_axis.csv")
  check(identical(years_all,1947:1989),"Exact I.2.1 1947-1989 year axis including footnoted years")
  check(identical(axis$year[axis$footnote_present],c(1970L,1975L,1980L,1985L,1987L,1988L,1989L)),"Original year footnotes preserved")
  yrs <- 1964:1980
  ix <- axis$source_column[match(yrs,axis$year)]
  check(identical(as.integer(ix),19:35),"Exact contiguous Paper I source columns S:AI")
  check(identical(axis$year[match(ix,axis$source_column)],yrs),"All 17 Paper I years mapped without interpolation")
  label <- norm(a[,1])
  nums <- matrix(suppressWarnings(as.numeric(a[,ix,drop=FALSE])),nrow=nrow(a))
  inv <- data.frame(series_index=seq_len(nrow(a)),label=label,complete_years=rowSums(is.finite(nums)),stringsAsFactors=FALSE)
  for(j in seq_along(yrs)) inv[[paste0("y",yrs[j])]] <- nums[,j]
  wr(inv,"ibge_I_2_1_series_inventory.csv")
  n <- n[match(yrs,n$year),,drop=FALSE]
  f <- f[match(yrs,f$year),,drop=FALSE]
  matches <- data.frame(target=character(),series_index=integer(),label=character(),status=character(),stringsAsFactors=FALSE)
  pick_verified <- function(name,row,expected_label,ref=NULL,idx=seq_along(yrs),absval=FALSE) {
    check(identical(label[row],expected_label)&&sum(label==expected_label)==1L,paste("I.2.1 exact unique source label and row:",name,row))
    v <- nums[row,]
    check(all(is.finite(v)),paste("I.2.1 complete 1964-1980 observations:",name))
    status <- "DIRECT_LABEL_MATCH"
    if(!is.null(ref)) {
      test <- v[idx]; if(absval) test <- abs(test)
      check(relnear(test,ref),paste("I.2.1 independent numerical anchor:",name))
      status <- "DIRECT_MATCH"
    }
    matches <<- rbind(matches,data.frame(target=name,series_index=as.integer(row),label=label[row],status=status))
    v
  }
  gdp <- pick_verified("GDP",11L,"produto interno bruto",n$gdp_current)
  ex <- pick_verified("exports",18L,"exportacao de bens e servicos",n$exports_current)
  im_raw <- pick_verified("imports",19L,"menos importacao de bens e servicos",n$imports_current_raw)
  im <- abs(im_raw)
  check(relnear(im,n$imports_current),"Absolute import series reproduced")
  cons <- pick_verified("household_consumption",14L,"consumo final das familias",c6$personal_consumption_current,match(c6$year,yrs))
  totalC <- pick_verified("total_consumption",13L,"consumo final")
  gov <- pick_verified("government_consumption",15L,"consumo final das administracoes publicas")
  fixed <- pick_verified("gross_fixed_capital_formation",16L,"formacao bruta de capital fixo")
  stocks <- pick_verified("inventory_change",17L,"variacao de estoques")
  expenditure <- pick_verified("published_expenditure_gdp",21L,"dispendio correspondente ao produto interno bruto",n$gdp_current)
  check(all(gdp>0&ex>0&im>0&cons>0&cons/gdp<1&gov>0&fixed>0),"Observed expenditure components economically admissible")
  check(near(stocks[yrs==1979],-.004831636363636364),"Signed 1979 inventory decline preserved")
  # The workbook reports both investment components, not a separate total.
  I <- fixed+stocks
  Istatus <- rep("FIXED_PLUS_INVENTORIES",length(yrs))
  matches <- rbind(matches,data.frame(target="gross_capital_formation_including_stocks",series_index=NA_integer_,
    label="formacao bruta de capital fixo + variacao de estoques",status="OBSERVED_COMPONENT_SUM"))
  wr(matches,"ibge_I_2_1_source_matches.csv")
  annual <- data.frame(year=yrs,gdp_current=gdp,exports_current=ex,imports_current=im,
    x_y=ex/gdp,m_y=im/gdp,household_consumption_y=cons/gdp,government_consumption_y=gov/gdp,
    government_consumption_source="DIRECT_I_2_1",government_fiscal_y=f$government_consumption_pct_gdp/100,
    general_government_investment_y=f$government_investment_pct_gdp/100,
    gross_fixed_capital_formation_y=fixed/gdp,inventory_change_y=stocks/gdp,total_investment_y=I/gdp,total_investment_source=Istatus,
    published_total_consumption_y=totalC/gdp,published_expenditure_gdp_y=expenditure/gdp)
  annual$implied_investment_and_discrepancy_y <- 1-annual$household_consumption_y-annual$government_consumption_y-annual$x_y+annual$m_y
  annual$expenditure_identity_gap_y <- annual$implied_investment_and_discrepancy_y-annual$total_investment_y
  annual$government_consumption_source_gap_y <- annual$government_consumption_y-annual$government_fiscal_y
  annual$consumption_component_gap_y <- (totalC-cons-gov)/gdp
  annual$published_expenditure_gdp_gap_y <- (expenditure-gdp)/gdp
  # Independent binary-workbook anchors (relative to GDP, decimal units).
  expected_identity_gap <- c(0,.000016408044629818256,.000004777906958300396,.0000012079774833187312,
    .000004341370657602,.0000013210039628672655,rep(0,11))
  check(near(annual$expenditure_identity_gap_y,expected_identity_gap,tol=1e-10),"All 17 original expenditure identity discrepancies reproduced")
  check(identical(annual$year[abs(annual$expenditure_identity_gap_y)>=1e-8],1965:1969),"Five nonzero published component gaps preserved")
  check(near(annual$published_expenditure_gdp_gap_y,rep(0,17)),"Published expenditure GDP equals published GDP")
  check(near(annual$total_investment_y,(fixed+stocks)/gdp),"Total investment constructed only from observed components")
  identity_audit <- data.frame(year=yrs,gdp_current=gdp,household_consumption=cons,government_consumption=gov,
    total_consumption_published=totalC,fixed_investment=fixed,inventory_change=stocks,exports=ex,imports=im,
    expenditure_gdp_published=expenditure,component_sum=cons+gov+fixed+stocks+ex-im,
    identity_gap_y=annual$expenditure_identity_gap_y,identity_gap_pct_gdp=100*annual$expenditure_identity_gap_y,
    consumption_component_gap_y=annual$consumption_component_gap_y,
    government_consumption_source_gap_y=annual$government_consumption_source_gap_y,
    status=ifelse(abs(annual$expenditure_identity_gap_y)<1e-8,"NUMERICAL_MATCH","ORIGINAL_COMPONENT_GAP_PRESERVED"))
  wr(identity_audit,"ibge_I_2_1_expenditure_identity.csv")
  cat("\n--- I.2.1 SOURCE LABELS ---\n"); print(matches,row.names=FALSE)
  cat("Maximum original component identity gap (% GDP): ",100*max(abs(annual$expenditure_identity_gap_y)),"\n",sep="")

  # 04. Original published Doellinger VI.2 source anchors.
  d <- rd(dof); dp <- rd(dop); old <- rd(af)
  cols <- c("capital_goods_pct","intermediate_goods_pct","consumer_nondurable_pct","consumer_durable_pct","other_pct","published_total_pct")
  anchor <- matrix(c(31.9,52.6,3.8,10.4,1.3,100,33.7,53.1,4,9.2,0,100,
    37,49.5,4.4,8.1,1,100,37.7,47.5,5.3,8.1,1.4,100,
    38.9,45.3,6.3,8.8,.7,100,42.2,42.7,6.6,7.7,.8,100),nrow=6,byrow=TRUE)
  check(identical(as.integer(d$year),1967:1972)&&identical(as.integer(dp$year),1967:1972)&&
    near(as.vector(as.matrix(d[cols])),as.vector(anchor)),"All 36 original Doellinger table cells reproduced")
  for(k in cols) check(near(d[[k]],dp[[k]]),paste("Raw and processed Doellinger agree:",k))
  check(near(rowSums(d[cols[1:5]]),d$published_total_pct),"Doellinger five import categories sum to published total")
  b <- annual[match(d$year,annual$year),,drop=FALSE]
  b$cf_y <- b$m_y*(d$consumer_nondurable_pct+d$consumer_durable_pct)/100
  b$z_y <- b$m_y*d$intermediate_goods_pct/100
  b$capital_import_y_bridge <- b$m_y*d$capital_goods_pct/100
  b$other_import_y_bridge <- b$m_y*d$other_pct/100
  b$bridge_residual_y <- b$m_y-b$cf_y-b$z_y
  b$household_domestic_consumption_y_bridge <- b$household_consumption_y-b$cf_y
  check(near(b$bridge_residual_y,b$capital_import_y_bridge+b$other_import_y_bridge),"Capital and other import bridges exhaust omitted imports")
  for(k in c("x_y","m_y","cf_y","z_y","capital_import_y_bridge","other_import_y_bridge","bridge_residual_y")) {
    check(near(b[[k]],old[[k]]),paste("Original annual share reproduced:",k))
  }
  win <- b$year>=1968
  oldp <- rd(pf); oldd <- rd(df); oldr <- rd(rf); fiscp <- rd(fp)
  x <- mean(b$x_y[win]); cfi <- mean(b$cf_y[win]); z <- mean(b$z_y[win]); m <- mean(b$m_y[win])
  cap <- mean(b$capital_import_y_bridge[win]); other <- mean(b$other_import_y_bridge[win])
  g <- fiscp$estimate[match("g_y",fiscp$dynare_name)]
  ig <- fiscp$estimate[match("ig_y",fiscp$dynare_name)]
  residual <- 1-x-g-ig
  check(near(c(x,cfi,z,residual),oldp$value[match(c("x_y","cf_y","z_y","cH_y"),oldp$parameter)]),"Original four trade benchmarks unchanged")
  check(near(c(m,cap,m-cfi-z),oldd$value[match(c("m_y_diagnostic","capital_import_y_bridge","bridge_residual_y"),oldd$parameter)]),"Original import diagnostic means unchanged")
  for(k in c("x_y","cf_y","z_y")) check(near(c(mean(b[[k]]),median(b[[k]][win])),
    c(oldr$mean_1967_1972[match(k,oldr$parameter)],oldr$median_1968_1972[match(k,oldr$parameter)])),paste("Original robustness:",k))
  wr(b,"doellinger_annual_bridge_reproduction.csv")

  # 05. IPEA fuel/raw-material composition; preserve published gaps and definitions.
  p <- rd(ipf); pp <- rd(ipp)
  check(identical(as.integer(p$year),1960:1977)&&identical(as.integer(pp$year),1960:1977),"IPEA 1960-1977 calendar")
  check(identical(p$fuel_definition,pp$fuel_definition)&&identical(p$comparability_flag,pp$comparability_flag),"IPEA source definitions preserved")
  for(k in c("fuel_pct","capital_goods_pct","raw_materials_pct","consumer_goods_pct","combined_raw_materials_consumer_pct","combined_capital_raw_materials_consumer_pct","published_total_pct")) {
    check(identical(is.na(p[[k]]),is.na(pp[[k]]))&&near(p[[k]][!is.na(p[[k]])],pp[[k]][!is.na(pp[[k]])]),paste("IPEA raw/processed:",k))
  }
  full <- p$comparability_flag=="full_categories"
  p$computed_sum <- NA_real_; p$computed_sum[full] <- rowSums(p[full,c("fuel_pct","capital_goods_pct","raw_materials_pct","consumer_goods_pct")])
  p$gap_pp <- p$computed_sum-p$published_total_pct
  check(near(p$gap_pp[full],pp$sum_gap_pct[full])&&identical(p$year[which(abs(p$gap_pp)>.5)],c(1967L,1972L)),"Historical component inconsistencies preserved, not normalized")
  check(all(p$fuel_definition[!full]=="crude oil only")&&all(is.na(p$raw_materials_pct[!full])),"1976-1977 crude-only classification and aggregated categories preserved")
  p$omega_fuel <- ifelse(full,p$fuel_pct/(p$fuel_pct+p$raw_materials_pct),NA_real_)
  check(all(is.na(p$omega_fuel[!full])),"No invented within-input fuel weights for 1976-1977")
  p$m_y <- annual$m_y[match(p$year,annual$year)]
  p$fuel_y_bridge <- p$m_y*p$fuel_pct/100
  p$raw_y_bridge <- p$m_y*p$raw_materials_pct/100
  p$combined_input_y_bridge <- p$fuel_y_bridge+p$raw_y_bridge
  q <- p[p$year%in%1968:1972,,drop=FALSE]
  omega <- mean(q$omega_fuel)
  alt <- mean(q$fuel_y_bridge)/mean(q$combined_input_y_bridge)
  excl <- mean(q$omega_fuel[q$year!=1972])
  cross <- mean(q$fuel_pct/d$intermediate_goods_pct[match(q$year,d$year)])
  check(near(c(omega,alt,excl,cross),c(.21432101923182997,.21307623575435755,.2201305734028448,.22416561841496793)),"Independent fuel-weight anchors")
  check(near(c(mean(q$fuel_y_bridge),mean(q$raw_y_bridge),mean(q$combined_input_y_bridge)),c(.008028530832080258,.029650616275323394,.037679147107403645)),"Independent IPEA aggregate input bridge anchors")
  check(near(z*omega+z*(1-omega),z),"Conditional fuel/nonfuel decomposition adds to original z_y")
  wr(p,"ipea_fuel_input_history.csv")
  fuel_sensitivity <- data.frame(method=c("same_source_mean_annual_ratio","ratio_of_mean_GDP_bridges","exclude_1972","cross_source_Doellinger_diagnostic"),
    omega_fuel=c(omega,alt,excl,cross),status=c("preferred_candidate","robustness","robustness","classification_mismatch_diagnostic"))
  wr(fuel_sensitivity,"fuel_weight_sensitivity.csv")

  # 06. IEA 1983 Table 1 petroleum import expenditure.
  e <- rd(ieaf)
  check(identical(as.integer(e$year),1972:1981)&&all(e$total_imports_usd_mn>0&e$petroleum_derivatives_usd_mn>0&e$petroleum_derivatives_usd_mn<e$total_imports_usd_mn),"IEA exact 1972-1981 calendar and positive expenditure")
  e$petroleum_pct_recomputed <- 100*e$petroleum_derivatives_usd_mn/e$total_imports_usd_mn
  check(near(e$petroleum_pct_recomputed,e$published_petroleum_pct,.011)&&near(e$exports_usd_mn-e$total_imports_usd_mn,e$trade_balance_usd_mn),"IEA petroleum ratios and published trade balances")
  check(near(e$petroleum_pct_recomputed[e$year==1980],100*9405/22960),"Independent 1980 petroleum expenditure anchor")
  wr(e,"iea_petroleum_1972_1981_validated.csv")

  # 07. FGV historical vintages; preserve published totals and monthly sums.
  o <- rd(oilf); t <- rd(totalf); months <- month.abb
  check(identical(as.integer(o$year),1971:1976)&&identical(as.integer(t$year),1963:1976),"FGV archival calendars")
  o$monthly_sum <- rowSums(o[months]); t$monthly_sum <- rowSums(t[months])
  o$sum_gap <- o$monthly_sum-o$published_total; t$sum_gap <- t$monthly_sum-t$published_total
  check(all(is.finite(o$monthly_sum)&o$monthly_sum>0)&&all(is.finite(t$monthly_sum)&t$monthly_sum>0),"FGV monthly import values finite and positive in annual sums")
  arch <- data.frame(year=o$year,fgv_oil_published=o$published_total,fgv_total_published=t$published_total[match(o$year,t$year)],
    fgv_oil_month_sum=o$monthly_sum,fgv_total_month_sum=t$monthly_sum[match(o$year,t$year)],
    fgv_oil_sum_gap=o$sum_gap,fgv_total_sum_gap=t$sum_gap[match(o$year,t$year)])
  arch$fgv_petroleum_pct <- 100*arch$fgv_oil_published/arch$fgv_total_published
  arch$fgv_petroleum_pct_month_sum <- 100*arch$fgv_oil_month_sum/arch$fgv_total_month_sum
  check(near(arch$fgv_petroleum_pct,c(10.077065351418002,9.645808736717827,11.479328165374676,22.4655908875178,25.256800065740816,31.08495560804757)),"Independent FGV vintage petroleum-share anchors")
  compare <- merge(arch,e[c("year","total_imports_usd_mn","petroleum_derivatives_usd_mn","petroleum_pct_recomputed")],by="year",all=TRUE)
  compare$iea_minus_fgv_petroleum_pct_pp <- compare$petroleum_pct_recomputed-compare$fgv_petroleum_pct
  compare$iea_minus_fgv_oil_usd_mn <- compare$petroleum_derivatives_usd_mn-compare$fgv_oil_published
  compare$iea_minus_fgv_total_usd_mn <- compare$total_imports_usd_mn-compare$fgv_total_published
  compare$ipea_fuel_pct <- p$fuel_pct[match(compare$year,p$year)]
  compare$ipea_fuel_definition <- p$fuel_definition[match(compare$year,p$year)]
  wr(compare,"petroleum_source_comparison.csv")

  # 08. Validated Script 04.1 SOE investment integration.
  soe <- rd(soef); soep <- rd(soec); sm <- rd(soem)
  check(identical(as.integer(soe$year),1947:1980)&&identical(as.integer(soe$year[is.na(soe$soe_pct_gdp)]),1966:1968),"Validated SOE calendar and missing-year policy")
  check(identical(unname(tools::md5sum("data/raw/4_setor_publico.xls")),sm$md5[match("data/raw/4_setor_publico.xls",sm$path)]),"SOE output manifest matches original workbook")
  isoe <- mean(soe$soe_pct_gdp[soe$year%in%1969:1972])/100
  check(near(isoe,.026694976779578)&&near(isoe,soep$estimate[soep$scenario=="preferred_candidate"]),"Validated SOE candidate reused")
  annual$soe_y <- soe$soe_pct_gdp[match(annual$year,soe$year)]/100
  annual$conditional_non_government_non_soe_fixed_investment_y <- annual$gross_fixed_capital_formation_y-annual$general_government_investment_y-annual$soe_y
  annual$original_residual_y <- 1-annual$x_y-annual$government_fiscal_y-annual$general_government_investment_y
  annual$conditional_soe_residual_y <- annual$original_residual_y-annual$soe_y
  for(k in c("cf_y","z_y","capital_import_y_bridge","other_import_y_bridge","household_domestic_consumption_y_bridge")) {
    annual[[k]] <- b[[k]][match(annual$year,b$year)]
  }
  annual$ipea_fuel_pct <- p$fuel_pct[match(annual$year,p$year)]
  annual$ipea_fuel_definition <- p$fuel_definition[match(annual$year,p$year)]
  annual$omega_fuel_observed <- p$omega_fuel[match(annual$year,p$year)]
  annual$iea_petroleum_pct <- e$petroleum_pct_recomputed[match(annual$year,e$year)]
  annual$fgv_petroleum_pct <- arch$fgv_petroleum_pct[match(annual$year,arch$year)]
  annual$iea_petroleum_y_bridge <- annual$m_y*annual$iea_petroleum_pct/100
  price <- rd(pricef); ps <- rd(pricestatus)
  check(identical(as.integer(price$year),1964:1980)&&identical(ps$status[ps$source=="World Bank"],"IMPORTED_SCHEMA_AND_CALENDAR_PASS")&&
    all(is.finite(price$wb_crude_average_annual_log_inflation)),"Validated Script05 annual oil benchmark reused")
  annual <- merge(annual,price,by="year",all.x=TRUE,sort=TRUE)
  check(identical(as.integer(annual$year),1964:1980),"Final Paper I annual panel exact 17-year calendar")
  wr(annual,"paper1_trade_expenditure_oil_panel.csv")

  # 09. Original calibrations and conditional candidates.
  obsC <- mean(b$household_consumption_y[win]); domC <- mean(b$household_domestic_consumption_y_bridge[win]); gross <- 1+z
  candidates <- data.frame(parameter=c("x_y","cf_y","z_y","cH_y","omega_fuel","z_fuel_y","z_nonfuel_y",
    "capital_import_y_bridge","other_import_y_bridge","m_y_diagnostic","isoe_y","observed_household_c_y","domestic_household_c_y_bridge"),
    estimate=c(x,cfi,z,residual,omega,z*omega,z*(1-omega),cap,other,m,isoe,obsC,domC),
    sample=c(rep("1968-1972",10),"1969-1972","1968-1972","1968-1972"),
    status=c(rep("original_retained",4),"pending_fuel_price_mapping",rep("conditional_decomposition",2),rep("accounting_diagnostic",3),
      "validated_SOE_candidate","direct_IBGE_ratio","classification_bridge"))
  wr(candidates,"trade_share_candidates.csv")
  accounting <- data.frame(measure=c("original_residual","conditional_SOE_residual","observed_household_consumption","domestic_household_consumption_bridge",
    "residual_minus_domestic_household_bridge","conditional_SOE_residual_minus_domestic_household_bridge",
    "represented_net_exports","national_accounts_net_exports","omitted_imports","gross_output_over_GDP_simplified"),
    value=c(residual,residual-isoe,obsC,domC,residual-domC,residual-isoe-domC,x-cfi-z,x-m,m-cfi-z,gross),
    note=c("not observed consumption","different SOE sample; nonoverlap conditional","direct national-account household consumption","subtract Doellinger bridge",
      "includes omitted uses and classification differences","not pure private investment","levels diagnostic, not Dynare deviation steady state",
      "goods and services","capital and other bridges","only imported intermediates subtracted; common valuation assumed"))
  wr(accounting,"resource_trade_accounting_diagnostics.csv")
  weights <- data.frame(component=c("exports","imported_consumption","imported_intermediates","government_consumption","government_investment","SOE_investment"),
    GDP_denominator=c(x,cfi,z,g,ig,isoe))
  weights$conditional_gross_output_denominator <- weights$GDP_denominator/gross
  wr(weights,"gross_output_denominator_diagnostic.csv")
  cw <- annual[annual$year%in%1969:1972,,drop=FALSE]
  check(all(is.finite(cw$soe_y)),"Common SOE window complete")
  common_window <- data.frame(sample="1969-1972",n=nrow(cw),x_y=mean(cw$x_y),g_y=mean(cw$government_fiscal_y),
    ig_y=mean(cw$general_government_investment_y),isoe_y=mean(cw$soe_y),residual_y=mean(cw$conditional_soe_residual_y),
    observed_c_y=mean(cw$household_consumption_y),domestic_c_y_bridge=mean(cw$household_domestic_consumption_y_bridge))
  wr(common_window,"common_window_accounting.csv")

  # 10. Source status. Known small component discrepancies are not forced to zero.
  invest_status <- "OBSERVED_OR_COMPONENT_SUM"
  gap_status <- if(max(abs(annual$expenditure_identity_gap_y))<1e-8) "IDENTITY_REPRODUCED" else "PUBLISHED_OR_CLASSIFICATION_GAP_REVIEW"
  source_status <- data.frame(component=c("GDP reporting-unit reconciliation","GDP historical source differences","IBGE trade","IBGE household consumption",
    "IBGE total investment","expenditure identity","Doellinger","IPEA fuel","IEA petroleum","SOE","World Bank oil"),
    status=c("STRICT_PAPER1_AND_STEADY_STATE_MATCH","PRE1964_DISCREPANCIES_PRESERVED","DIRECT_SOURCE_MATCH","DIRECT_SOURCE_MATCH",
      invest_status,gap_status,"VISUALLY_VERIFIED_AND_REPRODUCED","CANDIDATE_FUEL_NOT_PURE_CRUDE","VINTAGES_PRESERVED","VALIDATED_CANDIDATE","VALIDATED_UPSTREAM"))
  wr(source_status,"source_status.csv")
  check(identical(hashes,tools::md5sum(protected)),"All upstream data, canonical calibration, registry and model hashes unchanged")
  wr(data.frame(path=names(hashes),md5=unname(hashes)),"input_manifest.csv")

  # 11. Output read-back and completeness checks.
  back <- rd(file.path(out,"paper1_trade_expenditure_oil_panel.csv"))
  bc <- rd(file.path(out,"trade_share_candidates.csv"))
  check(identical(as.integer(back$year),1964:1980)&&identical(is.na(back$soe_y),is.na(annual$soe_y))&&near(bc$estimate,candidates$estimate),"Output read-back and missingness preserved")
  gdp_back <- rd(file.path(out,"gdp_denominator_reconciliation.csv"))
  check(identical(as.integer(gdp_back$year),1947:1980)&&relnear(gdp_back$gdp_trade,gdp_audit$gdp_trade)&&
    relnear(gdp_back$gdp_fiscal_converted,gdp_audit$gdp_fiscal_converted)&&near(gdp_back$relative_gap,gdp_audit$relative_gap)&&
    identical(gdp_back$status,gdp_audit$status),"GDP reconciliation output read-back verified")
  gdp_summary_back <- rd(file.path(out,"gdp_denominator_reconciliation_summary.csv"))
  check(identical(gdp_summary_back$sample,gdp_summary$sample)&&near(gdp_summary_back$observations,gdp_summary$observations)&&
    near(gdp_summary_back$numerical_matches,gdp_summary$numerical_matches)&&near(gdp_summary_back$max_absolute_relative_gap_pct,gdp_summary$max_absolute_relative_gap_pct),"GDP reconciliation summary read-back verified")
  axis_back <- rd(file.path(out,"ibge_I_2_1_year_axis.csv"))
  check(identical(as.integer(axis_back$year),1947:1989)&&identical(axis_back$raw_header,axis$raw_header)&&
    identical(as.integer(axis_back$source_column),2:44),"Year-axis output read-back preserves original footnotes and positions")
  id_back <- rd(file.path(out,"ibge_I_2_1_expenditure_identity.csv"))
  check(identical(as.integer(id_back$year),1964:1980)&&near(id_back$identity_gap_y,annual$expenditure_identity_gap_y)&&
    near(back$total_investment_y,annual$total_investment_y),"Expenditure identity and investment output read-back verified")
  expected_outputs <- c("gdp_denominator_reconciliation.csv","gdp_denominator_reconciliation_summary.csv","ibge_I_2_1_year_axis.csv",
    "ibge_I_2_1_series_inventory.csv","ibge_I_2_1_source_matches.csv","ibge_I_2_1_expenditure_identity.csv",
    "doellinger_annual_bridge_reproduction.csv","ipea_fuel_input_history.csv","fuel_weight_sensitivity.csv",
    "iea_petroleum_1972_1981_validated.csv","petroleum_source_comparison.csv","paper1_trade_expenditure_oil_panel.csv",
    "trade_share_candidates.csv","resource_trade_accounting_diagnostics.csv","gross_output_denominator_diagnostic.csv",
    "common_window_accounting.csv","source_status.csv","input_manifest.csv")
  check(all(file.exists(file.path(out,expected_outputs))),"All 18 expected Script 06 audit outputs available")

  # 12. Final console report.
  cat("\n--- GDP DENOMINATOR SUMMARY ---\n"); print(gdp_summary,row.names=FALSE)
  cat("\n--- CALIBRATION CANDIDATES ---\n"); print(candidates,row.names=FALSE)
  cat("\n--- SOURCE LABELS ---\n"); print(matches,row.names=FALSE)
  cat("\n--- OBSERVED EXPENDITURE SHARES AND IDENTITY GAP ---\n")
  print(annual[c("year","household_consumption_y","government_consumption_y","gross_fixed_capital_formation_y","inventory_change_y","total_investment_y","implied_investment_and_discrepancy_y","expenditure_identity_gap_y")],row.names=FALSE)
  cat("\n--- PETROLEUM SOURCE OVERLAP ---\n"); print(compare,row.names=FALSE)
  cat("\n--- FUEL-WEIGHT SENSITIVITY ---\n"); print(fuel_sensitivity,row.names=FALSE)
  cat("\n--- ACCOUNTING DIAGNOSTICS ---\n"); print(accounting,row.names=FALSE)
  cat("\n--- COMMON-WINDOW ACCOUNTING ---\n"); print(common_window,row.names=FALSE)
  cat("\n--- SOURCE STATUS ---\n"); print(rd(file.path(out,"source_status.csv")),row.names=FALSE)
  cat("\nSCRIPT 06 CORE VALIDATION PASSED; investment: ",invest_status,"; identity: ",gap_status,"\n",sep="")
  cat("Original calibration, upstream databases, parameter registry and Dynare model preserved.\n")
})
