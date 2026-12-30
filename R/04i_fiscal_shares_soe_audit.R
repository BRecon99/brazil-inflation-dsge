# 04.1 audit: federal enterprise GFCF, IBGE IV.15/IV.16.
# Read-only upstream. Run from repository root; candidate outputs only.
local({
  out <- "output/estimates/script04i"
  dir.create(out,recursive=TRUE,showWarnings=FALSE)
  check <- function(ok,msg) {
    if(!isTRUE(ok))stop("FAIL: ",msg,call.=FALSE)
    cat("PASS: ",msg,"\n",sep="")
  }
  near <- function(x,y,tol=1e-10) length(x)==length(y)&&all(is.finite(x)&is.finite(y))&&max(abs(x-y))<tol
  rd <- function(p)read.csv(p,stringsAsFactors=FALSE,check.names=FALSE)
  wr <- function(x,n)write.csv(x,file.path(out,n),row.names=FALSE,na="")
  book <- "data/raw/4_setor_publico.xls"
  fiscal <- "data/raw/fiscal_raw_1947_1980.csv"
  lit <- "data/raw/script04_soe_investment_evidence.csv"
  orig <- "output/estimates/steady_state_fiscal_share_parameters.csv"
  rob <- "output/estimates/steady_state_fiscal_share_robustness.csv"
  protected <- c(book,"data/raw/1_2_scn_consolidado.xls",fiscal,lit,orig,rob,
    "R/04_fiscal_processes.R","R/04_fiscal_processes_audit.R","R/04i_steady_state_fiscal_shares.R",
    "output/estimates/fiscal_persistence_parameters.csv","output/estimates/script14a/fiscal_shock_frequency_conversion.csv",
    "docs/parameter_registry.csv","dynare/baseline/brazil_1964_1980_final_v1.mod")
  check(all(file.exists(protected)),"All original fiscal inputs and model files exist")
  hashes <- tools::md5sum(protected)
  check(requireNamespace("readxl",quietly=TRUE),"readxl available")
  sectors <- c("agriculture_supply","communications","energy","financial","manufacturing",
    "mining","public_utilities","transport","commerce","other","total")
  norm <- function(x) {
    x <- iconv(x,to="ASCII//TRANSLIT")
    tolower(gsub("[[:space:]]+"," ",trimws(x)))
  }
  get_table <- function(sheet) {
    a <- as.matrix(readxl::read_excel(book,sheet=sheet,
      range=readxl::cell_limits(c(1,1),c(NA,NA)),col_names=FALSE,col_types="text",.name_repair="minimal"))
    check(ncol(a)==12L,paste(sheet,"exact 12-column layout"))
    h <- which(norm(a[,1])=="ano"&norm(a[,12])=="total")
    check(length(h)==1L,paste(sheet,"unique year and total header"))
    header <- norm(a[h,2:12])
    expected <- c("agricultura e abastecimento","comunicacoes","energia","financeiro",
      "industria de tranformacao","mineracao","servicos publicos","transportes","comercio","diversos","total")
    header <- sub("industria de transformacao","industria de tranformacao",header,fixed=TRUE)
    check(identical(unname(header),expected),paste(sheet,"sector labels and ordering"))
    years <- suppressWarnings(as.integer(trimws(a[,1])))
    ix <- which(!is.na(years)&years>=1947&years<=1980)
    check(identical(years[ix],1947:1980),paste(sheet,"exact 1947-1980 calendar"))
    z <- a[ix,2:12,drop=FALSE]
    colnames(z)<-sectors
    list(raw=z,header=a[h,],rows=ix,year=years[ix])
  }
  pp <- get_table("IV.15");nn <- get_table("IV.16")
  check(identical(pp$year,nn$year),"Two original annual calendars match")
  pct <- matrix(suppressWarnings(as.numeric(pp$raw)),nrow=34,dimnames=list(NULL,sectors))
  check(all(is.finite(pct)),"Published percentage values finite")
  tokens <- trimws(nn$raw)
  dash <- !is.na(tokens)&tokens=="-"
  nom <- matrix(suppressWarnings(as.numeric(tokens)),nrow=34,dimnames=list(NULL,sectors))
  check(all(pct[dash]==0),"Every nominal dash has corresponding published zero share")
  nom[dash]<-0
  check(all(is.finite(nom)),"Nominal values finite after paired dash normalization")
  check(near(rowSums(pct[,1:10,drop=FALSE]),pct[,11]),"Published sector percentages sum to total in all 34 years")
  # Check in relative units, even for tiny historical redenominated amounts.
  rel <- abs(rowSums(nom[,1:10,drop=FALSE])-nom[,11])/pmax(abs(nom[,11]),1e-30)
  check(all(rel<1e-10),"Nominal sector amounts sum to total in all 34 years")
  f <- rd(fiscal);f <- f[order(f$year),,drop=FALSE]
  check(identical(as.integer(f$year),1947:1980),"Original fiscal denominator calendar matches")
  gdp <- f$nominal_gdp_reconstructed_r_thousand
  check(all(is.finite(gdp)&gdp>0),"Nominal GDP positive and in same R$ thousand units")
  reconstructed <- 100*nom/gdp
  check(near(as.vector(reconstructed),as.vector(pct)),"All 374 sector and total nominal/GDP ratios reproduce IV.15")
  suspect <- apply(pct==0&nom==0,1,all)
  check(identical(pp$year[suspect],1966:1968),"Exactly 1966-1968 are all-zero rows; suspected missing")
  # Never clip the documented negative 1970 mining entry.
  check(near(pct[pp$year==1970,"mining"],-.00060983359348418969),"Signed published mining observation preserved")
  raw <- data.frame(year=rep(pp$year,each=11),sector=rep(sectors,34),
    iv15_raw=as.vector(t(pp$raw)),iv16_raw=as.vector(t(nn$raw)),
    iv15_source_row=rep(pp$rows,each=11),iv16_source_row=rep(nn$rows,each=11),
    source_column=rep(2:12,34),stringsAsFactors=FALSE)
  wr(raw,"ibge_soe_raw_cells.csv")
  long <- data.frame(year=raw$year,sector=raw$sector,
    published_pct_gdp=as.vector(t(pct)),nominal_r_thousand=as.vector(t(nom)),
    nominal_dash_normalized=as.vector(t(dash)),nominal_gdp_r_thousand=rep(gdp,each=11),
    reconstructed_pct_gdp=as.vector(t(reconstructed)),suspected_missing=rep(suspect,each=11))
  long$analytical_pct_gdp <- ifelse(long$suspected_missing,NA_real_,long$published_pct_gdp)
  long$analytical_nominal_r_thousand <- ifelse(long$suspected_missing,NA_real_,long$nominal_r_thousand)
  wr(long,"ibge_soe_sectoral_1947_1980.csv")
  annual <- data.frame(year=f$year,government_consumption_pct_gdp=f$government_consumption_pct_gdp,
    government_investment_pct_gdp=f$government_investment_pct_gdp,tax_burden_pct_gdp=f$tax_burden_global_pct_gdp,
    soe_published_pct_gdp=pct[,11],soe_published_nominal_r_thousand=nom[,11],suspected_missing=suspect,
    soe_pct_gdp=ifelse(suspect,NA_real_,pct[,11]),soe_nominal_r_thousand=ifelse(suspect,NA_real_,nom[,11]),
    status=ifelse(suspect,"SUSPECTED_MISSING_ALL_ZERO","OBSERVED_IBGE"))
  annual$conditional_combined_pct_gdp <- annual$government_investment_pct_gdp+annual$soe_pct_gdp
  e <- rd(lit)
  check(identical(as.integer(e$year),1970:1980),"Original separate historical literature evidence available")
  annual <- merge(annual,e,by="year",all.x=TRUE,sort=TRUE)
  annual$ibge_minus_werneck_2h_pp <- annual$soe_pct_gdp-annual$werneck_2h_federal_fixed_investment_pct_gdp
  annual$ibge_minus_coes_a15_pp <- annual$soe_pct_gdp-annual$coes_a15_soe_real_investment_pct_real_gdp
  check(sum(!is.na(annual$soe_pct_gdp))==31L&&all(is.na(annual$soe_pct_gdp[annual$year%in%1966:1968])),
    "31 usable observations; three raw-zero years unavailable; no interpolation")
  check(near(annual$soe_pct_gdp[annual$year%in%1969:1980],c(1.9006076618229839,2.8450347920128247,
    2.2577041046780439,3.6746441533173471,2.0804129414072765,3.9390287061914004,
    4.4655238984711847,6.5428975918612506,6.2024010714836102,5.3,4.46,4.254838938179887)),
    "Independent console-derived aggregate anchors 1969-1980")
  wr(annual,"annual_fiscal_soe_panel.csv")
  wr(annual[annual$year>=1964,,drop=FALSE],"paper1_annual_fiscal_soe_panel.csv")
  # Original steady-state shares: unchanged 1968-72; same-sample alternatives
  # are explicit and never used to overwrite the canonical calibration.
  meanwin <- function(col,years) {
    z<-annual[[col]][match(years,annual$year)]
    check(length(z)==length(years)&&all(is.finite(z)),paste(col,min(years),max(years),"complete sample"))
    mean(z)/100
  }
  old <- rd(orig)
  baseg <- meanwin("government_consumption_pct_gdp",1968:1972)
  baseig <- meanwin("government_investment_pct_gdp",1968:1972)
  check(near(c(baseg,baseig),old$estimate[match(c("g_y","ig_y"),old$dynare_name)]),
    "Original 1968-1972 government shares reproduced")
  oldrob <- rd(rob)
  check(near(c(meanwin("government_consumption_pct_gdp",1968:1973),
    meanwin("government_investment_pct_gdp",1968:1973)),
    oldrob$robustness_1968_1973[match(c("g_y","ig_y"),oldrob$dynare_name)]),
    "Original 1968-1973 robustness reproduced")
  windows <- list(candidate_1969_1972=1969:1972,robustness_1970_1972=1970:1972,
    diagnostic_1969_1973=1969:1973)
  shared <- do.call(rbind,lapply(names(windows),function(k){
    yr<-windows[[k]]
    g<-meanwin("government_consumption_pct_gdp",yr)
    ig<-meanwin("government_investment_pct_gdp",yr)
    soe<-meanwin("soe_pct_gdp",yr)
    data.frame(scenario=k,first_year=min(yr),last_year=max(yr),n=length(yr),g_y=g,ig_y=ig,
      isoe_y=soe,conditional_combined_share=ig+soe,stringsAsFactors=FALSE)
  }))
  check(near(shared$isoe_y[1:2],c(.026694976779578,.02925794350002738)),"Independent SOE steady-share anchors")
  candidate <- data.frame(dynare_name=c("g_y","ig_y","isoe_y","isoe_y"),
    scenario=c("original_retained","original_retained","preferred_candidate","robustness_candidate"),
    estimate=c(baseg,baseig,shared$isoe_y[1:2]),sample=c("1968-1972","1968-1972","1969-1972","1970-1972"),
    n=c(5,5,4,3),units="decimal_GDP_share",
    status=c("original_unchanged","original_unchanged","pending_structural_mapping","pending_structural_mapping"))
  wr(candidate,"fiscal_share_candidates.csv")
  wr(shared,"common_window_share_comparison.csv")
  # Quantify effect of treating the suspect 1968 zero as real, not a candidate.
  wr(data.frame(scenario="rejected_literal_zero_diagnostic",sample="1968-1972",
    estimate=mean(annual$soe_published_pct_gdp[annual$year%in%1968:1972])/100,
    reason="all-zero rows suspected missing; not admissible as chosen calibration"),"rejected_zero_sensitivity.csv")
  periods <- list(pre_oil_overlap=1970:1972,first_shock_pnd=1974:1978,
    full_pnd_window=1974:1979,second_shock=1979:1980)
  summary <- do.call(rbind,lapply(names(periods),function(k){
    a<-annual[annual$year%in%periods[[k]],,drop=FALSE]
    data.frame(period=k,n=nrow(a),government_investment_pct=mean(a$government_investment_pct_gdp),
      ibge_soe_pct=mean(a$soe_pct_gdp),conditional_combined_pct=mean(a$conditional_combined_pct_gdp),
      werneck_2c_pct=mean(a$werneck_2c_federal_fixed_investment_pct_gdp),
      werneck_2h_pct=mean(a$werneck_2h_federal_fixed_investment_pct_gdp),
      coes_a15_real_pct_provisional=mean(a$coes_a15_soe_real_investment_pct_real_gdp))
  }))
  check(near(summary$ibge_soe_pct[c(1,3)],c(2.925794350002738,5.151641878001241)),
    "Independent pre-oil and II PND period anchors")
  wr(summary,"historical_period_comparison.csv")
  a<-colMeans(pct[pp$year%in%1970:1972,1:10,drop=FALSE])
  b<-colMeans(pct[pp$year%in%1974:1979,1:10,drop=FALSE])
  sector<-data.frame(sector=sectors[1:10],pre_oil_pct=unname(a),pnd_pct=unname(b),
    change_pp=unname(b-a),contribution_pct=100*unname(b-a)/sum(b-a))
  check(near(sum(sector$change_pp),summary$ibge_soe_pct[3]-summary$ibge_soe_pct[1])&&
    near(sum(sector$contribution_pct),100),"Sector contributions reconcile to aggregate change")
  wr(sector,"sectoral_pnd_contributions.csv")
  # Nominal shares are not automatically domestic-good resource weights.
  # Residual share arithmetic only; no modification of Script06 or model.
  x_y <- .0668556457243049
  residual <- 1-x_y-baseg-baseig
  wr(data.frame(scenario=c("original_residual","illustrative_separate_SOE_residual"),
    x_y=x_y,g_y=baseg,ig_y=baseig,isoe_y=c(0,shared$isoe_y[1]),
    residual=c(residual,residual-shared$isoe_y[1]),
    note="Conditional on domestic demand classification and common price basis; not calibrated consumption"),
    "script06_accounting_diagnostic.csv")
  check(identical(hashes,tools::md5sum(protected)),"All upstream hashes unchanged")
  wr(data.frame(path=names(hashes),md5=unname(hashes)),"input_manifest.csv")
  back <- rd(file.path(out,"annual_fiscal_soe_panel.csv"))
  backp <- rd(file.path(out,"fiscal_share_candidates.csv"))
  check(identical(as.integer(back$year),1947:1980)&&identical(is.na(back$soe_pct_gdp),suspect)&&
    near(backp$estimate,candidate$estimate),"Read-back preserves calendar, NA flags and candidates")
  cat("\n--- FINAL SHARE CANDIDATES ---\n");print(candidate,row.names=FALSE)
  cat("\n--- SAME-WINDOW COMPARISONS ---\n");print(shared,row.names=FALSE)
  cat("\n--- HISTORICAL PERIOD COMPARISON ---\n");print(summary,row.names=FALSE)
  cat("\n--- SECTOR CONTRIBUTIONS ---\n");print(sector,row.names=FALSE)
  cat("\n--- PAPER I SOE DATA AND SOURCE COMPARISON ---\n")
  print(annual[annual$year>=1964,c("year","government_investment_pct_gdp","soe_published_pct_gdp",
    "soe_pct_gdp","status","werneck_2h_federal_fixed_investment_pct_gdp","coes_a15_soe_real_investment_pct_real_gdp")],row.names=FALSE)
  cat("\nMaximum nominal/GDP absolute discrepancy (pp): ",max(abs(reconstructed-pct)),"\n",sep="")
  cat("SCRIPT 04.1 AUDIT VALIDATION PASSED -- candidate only; original calibration and model preserved.\n")
})
