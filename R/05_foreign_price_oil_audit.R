# Script05 targeted audit. Standalone, repository root. No canonical writes.
local({
  out <- "output/estimates/script05"
  dir.create(out,recursive=TRUE,showWarnings=FALSE)
  check <- function(ok,msg) {
    if(!isTRUE(ok))stop("FAIL: ",msg,call.=FALSE)
    cat("PASS: ",msg,"\n",sep="")
  }
  near <- function(a,b,tol=1e-10)length(a)==length(b)&&all(is.finite(a)&is.finite(b))&&max(abs(a-b))<tol
  rd <- function(p)read.csv(p,stringsAsFactors=FALSE,check.names=FALSE,na.strings=c("","NA","."))
  wr <- function(x,n)write.csv(x,file.path(out,n),row.names=FALSE,na="")
  ids <- c(B639="B639RG3Q086SBEA",B686="B686RG3Q086SBEA",B687="B687RG3Q086SBEA",B640="B640RG3Q086SBEA",Broad_exports="B253RG3Q086SBEA")
  paths <- file.path("data/raw",paste0(ids,".csv"));names(paths)<-names(ids)
  paths["Broad_exports"]<-"data/raw/USA_Exports.csv"
  sr <- "data/raw/historical_sources/serra_1982_table13_import_price_index.csv"
  sp <- "data/processed/brazil_import_price_serra_1963_1981.csv"
  em <- "data/raw/script05_eia_imported_crude_monthly_1974_1980.csv"
  ea <- "data/raw/script05_eia_imported_crude_annual_1968_1980.csv"
  wb <- "data/raw/script05_audit/CMO-Historical-Data-Monthly.xlsx"
  orig <- "output/estimates/foreign_price_process_parameters.csv"
  origar <- "output/estimates/rhoF_ar1.csv"
  origboot <- "output/estimates/rhoF_bootstrap.csv"
  origval <- "output/estimates/rhoF_proxy_validation.csv"
  origq <- "data/processed/foreign_price_quarterly.csv"
  protected <- c(paths,sr,sp,em,ea,orig,origar,origboot,origval,origq,
    "R/05_foreign_price_process.R","docs/parameter_rhoF.md","docs/parameter_registry.csv",
    "dynare/baseline/brazil_1964_1980_final_v1.mod")
  if(file.exists(wb))protected<-c(protected,wb)
  check(all(file.exists(protected)),"Frozen inputs and canonical outputs exist")
  hashes<-tools::md5sum(protected)
  check(requireNamespace("sandwich",quietly=TRUE),"sandwich available")
  qkey<-function(d)paste0(format(d,"%Y"),"Q",(as.integer(format(d,"%m"))-1L)%/%3L+1L)
  calendar<-seq(as.Date("1964-01-01"),as.Date("1980-10-01"),by="quarter")
  panel<-data.frame(date=calendar,quarter=qkey(calendar),year=as.integer(format(calendar,"%Y")))
  readprice<-function(k){
    z<-rd(paths[[k]])
    check(identical(names(z),c("observation_date",unname(ids[k]))),paste(k,"exact source identifier"))
    d<-as.Date(z$observation_date);p<-z[[2]]
    check(all(!is.na(d))&&!anyDuplicated(d)&&all(is.finite(p)&p>0)&&
      identical(d,seq(min(d),max(d),by="quarter"))&&
      all(format(d,"%m-%d")%in%c("01-01","04-01","07-01","10-01")),paste(k,"consecutive positive quarterly observations"))
    data.frame(date=d,p=p,pi=c(NA_real_,diff(log(p))))
  }
  prices<-lapply(names(ids),readprice);names(prices)<-names(ids)
  oldq<-rd(origq)
  for(k in names(prices)){
    z<-prices[[k]]
    j<-match(panel$date,z$date)
    panel[[k]]<-z$p[j]
    panel[[paste0(k,"_log_inflation")]]<-z$pi[j]
    ix<-match(as.Date(oldq$date),z$date)
    ok<-!is.na(ix)&!is.na(oldq[[k]])
    check(near(z$p[ix[ok]],oldq[[k]][ok]),paste(k,"canonical levels reproduced"))
    col<-paste0(k,"_log_inflation")
    ok<-!is.na(ix)&!is.na(oldq[[col]])
    check(near(z$pi[ix[ok]],oldq[[col]][ok]),paste(k,"canonical log inflation reproduced"))
  }
  z<-prices$B639
  check(identical(z$date,seq(as.Date("1967-01-01"),as.Date("1980-10-01"),by="quarter")),"Exact 56 B639 levels")
  pairs<-data.frame(date=z$date[-1],x=z$pi[-1],lag=head(z$pi,-1))
  pairs<-pairs[complete.cases(pairs),,drop=FALSE]
  check(nrow(pairs)==54L&&identical(pairs$date,seq(as.Date("1967-07-01"),as.Date("1980-10-01"),by="quarter")),"54 consecutive B639 AR1 pairs")
  fit<-lm(x~lag,data=pairs)
  a<-unname(coef(fit)[1]);rho<-unname(coef(fit)[2]);sd0<-sigma(fit);mu<-a/(1-rho)
  se<-sqrt(vcov(fit)[2,2]);hc<-sqrt(sandwich::vcovHC(fit,type="HC1")[2,2])
  nw<-sqrt(sandwich::NeweyWest(fit,lag=4,prewhite=FALSE,adjust=TRUE)[2,2])
  old<-rd(orig);oa<-rd(origar);ob<-oa[oa$recommended_baseline=="YES",,drop=FALSE]
  check(nrow(old)==1L&&nrow(ob)==1L&&near(c(rho,sd0,se),c(old$estimate,old$shock_sd,old$standard_error))&&
    near(c(a,hc,nw,mu),c(ob$intercept,ob$robust_se_HC1,ob$newey_west_se,ob$implied_unconditional_mean)),
    "Original rhoF, innovation scale, intercept and all standard errors reproduced")
  check(near(c(rho,sd0),c(.723969948147024,.0242921833157169)),"Independent baseline anchors")
  pre<-lm(x~lag,data=pairs[pairs$date<as.Date("1973-01-01"),,drop=FALSE])
  post<-lm(x~lag,data=pairs[pairs$date>=as.Date("1973-01-01"),,drop=FALSE])
  mupre<-unname(coef(pre)[1]/(1-coef(pre)[2]))
  ref<-mean(z$pi[z$date>=as.Date("1968-01-01")&z$date<as.Date("1973-01-01")])
  check(near(c(unname(coef(pre)[2]),sigma(pre),mupre,ref),c(.106900447415937,.0141671898068472,.00461186479670286,.00569574725184237)),"Independent pre-oil process and 1968-72 reference anchors")
  regimes<-data.frame(scenario=c("full_sample","pre_oil_estimated","post_1972_estimated"),
    n=c(nobs(fit),nobs(pre),nobs(post)),rho=c(rho,unname(coef(pre)[2]),unname(coef(post)[2])),
    intercept=c(a,unname(coef(pre)[1]),unname(coef(post)[1])),sd=c(sd0,sigma(pre),sigma(post)))
  regimes$implied_mean<-regimes$intercept/(1-regimes$rho)
  wr(regimes,"ar1_regime_reproduction.csv")
  wr(oa,"original_proxy_and_sample_sensitivities.csv")
  # Correct original bootstrap: condition on actual first lag, generate 54
  # dependent observations and refit 54 pairs. Same iid residual bootstrap
  # assumption; no causal or heteroskedasticity-robust interval claim.
  set.seed(1964)
  pool<-residuals(fit)-mean(residuals(fit))
  B<-5000L;n<-nrow(pairs)
  draws<-replicate(B,{
    v<-numeric(n+1L);v[1]<-pairs$lag[1]
    u<-sample(pool,n,replace=TRUE)
    for(i in seq_len(n))v[i+1L]<-a+rho*v[i]+u[i]
    unname(coef(lm(v[-1]~head(v,-1)))[2])
  })
  check(length(draws)==B&&all(is.finite(draws)),"5000 corrected bootstrap draws; 54 fitted pairs each")
  olddraw<-rd(origboot)$rhoF_bootstrap
  probs<-c(.025,.5,.975)
  boot<-data.frame(method=c("original_53_pairs","corrected_54_pairs"),
    n_pairs=c(53L,54L),draws=c(length(olddraw),B),
    lower=c(quantile(olddraw,probs[1]),quantile(draws,probs[1])),
    median=c(quantile(olddraw,probs[2]),quantile(draws,probs[2])),
    upper=c(quantile(olddraw,probs[3]),quantile(draws,probs[3])),
    stationary_share=c(mean(abs(olddraw)<1),mean(abs(draws)<1)))
  wr(boot,"bootstrap_comparison.csv")
  wr(data.frame(draw=seq_len(B),rhoF_bootstrap=draws),"bootstrap_corrected_draws.csv")
  # Historical scenarios; pre-oil reference with full rho is a counterfactual
  # centering choice, not fitted zero-mean residuals.
  scen<-data.frame(scenario=c("full_fitted","full_rho_pre_oil_reference","pre_oil_fitted"),
    rho=c(rho,rho,unname(coef(pre)[2])),reference=c(mu,ref,mupre),
    reference_sd=c(sd0,sd0,sigma(pre)),stringsAsFactors=FALSE)
  hist<-do.call(rbind,lapply(seq_len(nrow(scen)),function(i){
    h<-panel[c("date","quarter","year","B639_log_inflation")]
    h$scenario<-scen$scenario[i];h$rho<-scen$rho[i];h$reference<-scen$reference[i]
    h$deviation<-h$B639_log_inflation-h$reference
    h$lag_deviation<-c(NA_real_,head(h$deviation,-1))
    h$innovation<-h$deviation-h$rho*h$lag_deviation
    h$innovation_in_reference_sd<-h$innovation/scen$reference_sd[i]
    h$status<-ifelse(is.na(h$innovation),"UNAVAILABLE","OBSERVED_PROXY_INNOVATION")
    check(sum(is.finite(h$innovation))==54L&&all(is.na(h$innovation[h$date<as.Date("1967-07-01")])),paste(h$scenario[1],"54 innovations, 14 unavailable quarters"))
    j<-which(is.finite(h$innovation))
    v<-numeric(length(j)+1L);v[1]<-h$lag_deviation[j[1]]
    for(k in seq_along(j))v[k+1L]<-h$rho[j[k]]*v[k]+h$innovation[j[k]]
    check(near(v[-1],h$deviation[j]),paste(h$scenario[1],"recursive reconstruction"))
    h
  }))
  check(near(hist$innovation[hist$scenario=="full_fitted"&is.finite(hist$innovation)],unname(residuals(fit))),"Full fitted path equals original residuals")
  wr(scen,"historical_scenario_definitions.csv")
  wr(hist,"historical_foreign_price_innovations.csv")
  # Serra table: compare levels and recompute annual log changes. 1981 partial
  # year is never treated as a full-year observation.
  s<-rd(sr);s2<-rd(sp)
  check(identical(as.integer(s$year),1963:1981)&&identical(as.integer(s2$year),1963:1981)&&
    identical(s$period_coverage,c(rep("full_year",18),"jan_oct")),"Serra exact annual calendar and partial-year flag")
  scols<-grep("_price_index$",names(s),value=TRUE)
  for(k in scols)check(near(s[[k]],s2[[k]]),paste("Serra",k,"original transcription reproduced"))
  ann<-data.frame(year=1964:1980)
  for(k in c("general_import","intermediate_goods","crude_oil","capital_goods")){
    v<-s[[paste0(k,"_price_index")]]
    ann[[paste0("serra_",k,"_log_inflation")]]<-diff(log(v))[match(ann$year,s$year[-1])]
  }
  annualize<-function(d,p){
    yrs<-as.integer(format(d,"%Y"))
    av<-vapply(1964:1980,function(y){v<-p[yrs==y];if(length(v)==4L&&all(is.finite(v)))mean(v)else NA_real_},numeric(1))
    data.frame(year=1964:1980,level=av,log_inflation=c(NA_real_,diff(log(av))))
  }
  for(k in names(prices)){
    z<-prices[[k]];v<-annualize(z$date,z$p)
    ann[[paste0(k,"_annual_average")]]<-v$level
    ann[[paste0(k,"_annual_log_inflation")]]<-v$log_inflation
  }
  val<-do.call(rbind,lapply(c("1968-1972","1973-1980","1968-1980","exclude_1974","exclude_1980"),function(k){
    yr<-switch(k,"1968-1972"=1968:1972,"1973-1980"=1973:1980,"1968-1980"=1968:1980,
      exclude_1974=setdiff(1968:1980,1974),exclude_1980=1968:1979)
    a<-ann[ann$year%in%yr,,drop=FALSE]
    data.frame(period=k,n=nrow(a),pearson=cor(a$B639_annual_log_inflation,a$serra_intermediate_goods_log_inflation))
  }))
  check(near(val$pearson,c(.783328602491608,.926397376576715,.939556932507479,.8310354107285756,.967423591844808)),"Annual proxy validation and two leave-year-out anchors")
  wr(val,"serra_proxy_validation.csv")
  # EIA official annual values are separate from equally weighted monthly
  # means (official annual may be volume-weighted; early estimates).
  m<-rd(em);m$date<-as.Date(m$date)
  e<-rd(ea)
  check(identical(m$date,seq(as.Date("1974-01-01"),as.Date("1980-12-01"),by="month"))&&
    identical(as.integer(e$year),1968:1980)&&all(is.finite(m$usd_per_barrel)&m$usd_per_barrel>0)&&
    all(is.finite(e$usd_per_barrel)&e$usd_per_barrel>0),"Official EIA snapshots: 84 months, 13 annual observations")
  check(near(c(m$usd_per_barrel[1],tail(m$usd_per_barrel,1),e$usd_per_barrel[e$year%in%c(1973,1974,1979,1980)]),
    c(9.59,35.63,4.08,12.52,21.67,33.89)),"EIA independent source anchors")
  monthly_to_quarter<-function(m){
    m$quarter<-qkey(m$date)
    q<-aggregate(usd_per_barrel~quarter,m,mean)
    counts<-table(m$quarter)
    check(all(counts==3L),"Oil quarterly means each contain exactly three months")
    q
  }
  eq<-monthly_to_quarter(m)
  panel$eia_imported_crude_usd<-eq$usd_per_barrel[match(panel$quarter,eq$quarter)]
  panel$eia_imported_crude_log_inflation<-c(NA_real_,diff(log(panel$eia_imported_crude_usd)))
  ann$eia_published_annual_usd<-e$usd_per_barrel[match(ann$year,e$year)]
  ann$eia_published_annual_log_inflation<-c(NA_real_,diff(log(ann$eia_published_annual_usd)))
  emean<-aggregate(usd_per_barrel~year,transform(m,year=as.integer(format(date,"%Y"))),mean)
  ann$eia_equal_month_average_usd<-emean$usd_per_barrel[match(ann$year,emean$year)]
  # World Bank workbook, not remotely inspectable. Exact unique header and
  # units plus consecutive months are required. Missing workbook is a blocker
  # for full audit acceptance, not a failure of the B639/EIA core.
  wb_status<-"PENDING_WORKBOOK"
  panel$wb_crude_average_usd<-NA_real_
  panel$wb_crude_average_log_inflation<-NA_real_
  ann$wb_crude_average_annual_usd<-NA_real_
  ann$wb_crude_average_annual_log_inflation<-NA_real_
  if(file.exists(wb)){
    check(requireNamespace("readxl",quietly=TRUE),"readxl available")
    check("Monthly Prices"%in%readxl::excel_sheets(wb),"World Bank Monthly Prices sheet")
    w<-as.matrix(readxl::read_excel(wb,sheet="Monthly Prices",col_names=FALSE,col_types="text",
      range=readxl::cell_limits(c(1,1),c(NA,NA)),.name_repair="minimal"))
    # locate published commodity label, not by guessed column number
    clean<-matrix(tolower(trimws(gsub("[[:space:]]+"," ",as.vector(w)))),nrow=nrow(w))
    h<-which(clean=="crude oil, average",arr.ind=TRUE)
    check(nrow(h)==1L,"Unique World Bank Crude oil, average header")
    k<-h[1,2];r<-h[1,1]
    date_tokens<-trimws(w[,1])
    ix<-which(!is.na(date_tokens)&grepl("^[0-9]{4}M(0[1-9]|1[0-2])$",date_tokens))
    check(length(ix)>0L&&min(ix)>r,"World Bank monthly period labels")
    unit<-paste(na.omit(w[seq.int(r+1L,min(ix)-1L),k]),collapse=" ")
    check(grepl("(\\$|usd|us dollar).*(bbl|barrel)",tolower(unit)),"World Bank nominal dollar/barrel units")
    d<-as.Date(paste0(sub("M","-",date_tokens[ix]),"-01"))
    v<-suppressWarnings(as.numeric(w[ix,k]))
    keep<-d>=as.Date("1963-01-01")&d<=as.Date("1980-12-01")
    b<-data.frame(date=d[keep],usd_per_barrel=v[keep])
    check(identical(b$date,seq(as.Date("1963-01-01"),as.Date("1980-12-01"),by="month"))&&
      all(is.finite(b$usd_per_barrel)&b$usd_per_barrel>0),"World Bank exact positive 216-month calendar including 1963 presample")
    wr(b,"world_bank_crude_monthly_1963_1980.csv")
    bq<-monthly_to_quarter(b)
    panel$wb_crude_average_usd<-bq$usd_per_barrel[match(panel$quarter,bq$quarter)]
    bq$log_inflation<-c(NA_real_,diff(log(bq$usd_per_barrel)))
    panel$wb_crude_average_log_inflation<-bq$log_inflation[match(panel$quarter,bq$quarter)]
    by<-aggregate(usd_per_barrel~year,transform(b,year=as.integer(format(date,"%Y"))),mean)
    by$log_inflation<-c(NA_real_,diff(log(by$usd_per_barrel)))
    ann$wb_crude_average_annual_usd<-by$usd_per_barrel[match(ann$year,by$year)]
    ann$wb_crude_average_annual_log_inflation<-by$log_inflation[match(ann$year,by$year)]
    check(all(is.finite(panel$wb_crude_average_log_inflation))&&all(is.finite(ann$wb_crude_average_annual_log_inflation)),"World Bank complete 68-quarter and 17-year inflation coverage")
    wb_status<-"IMPORTED_SCHEMA_AND_CALENDAR_PASS"
    wr(data.frame(sheet="Monthly Prices",header_row=r,column=k,unit=unit,md5=unname(tools::md5sum(wb))),"world_bank_source_manifest.csv")
  }else cat("PENDING: World Bank workbook not available; core outputs retained, full oil benchmark audit incomplete.\n")
  check(nrow(panel)==68L&&identical(panel$quarter,qkey(calendar))&&sum(is.finite(panel$B639_log_inflation))==55L&&
    sum(is.finite(panel$eia_imported_crude_usd))==28L,"Exact historical panel and source-specific coverage")
  wr(panel,"quarterly_foreign_price_oil_panel.csv")
  wr(ann,"annual_foreign_price_oil_serra_panel.csv")
  event<-ann[ann$year%in%c(1973,1974,1979,1980),,drop=FALSE]
  keys<-c("B639_annual_log_inflation","serra_intermediate_goods_log_inflation","serra_crude_oil_log_inflation",
    "eia_published_annual_log_inflation","wb_crude_average_annual_log_inflation")
  ev<-data.frame(year=event$year,100*expm1(event[keys]))
  names(ev)<-c("year","b639_pct","serra_intermediate_pct","serra_oil_pct","eia_published_pct","wb_oil_pct")
  check(near(ev$eia_published_pct[ev$year%in%c(1974,1980)],100*c(12.52/4.08-1,33.89/21.67-1)),"Two oil crises EIA annual comparison")
  wr(ev,"oil_crisis_annual_comparison.csv")
  wr(data.frame(source=c("B639","EIA monthly","EIA annual","World Bank"),
    status=c("VALIDATED_PROXY","VALIDATED_SNAPSHOT","VALIDATED_SNAPSHOT",wb_status)),"source_status.csv")
  check(identical(hashes,tools::md5sum(protected)),"All upstream source, calibration and model hashes unchanged")
  wr(data.frame(path=names(hashes),md5=unname(hashes)),"input_manifest.csv")
  back<-rd(file.path(out,"historical_foreign_price_innovations.csv"))
  check(nrow(back)==204L&&identical(is.na(back$innovation),is.na(hist$innovation))&&
    near(back$innovation[!is.na(back$innovation)],hist$innovation[!is.na(hist$innovation)]),"Historical path read-back")
  cat("\n--- ORIGINAL PROCESS AND REGIME SENSITIVITY ---\n");print(regimes,row.names=FALSE)
  cat("\n--- BOOTSTRAP ALIGNMENT ---\n");print(boot,row.names=FALSE)
  cat("\n--- HISTORICAL SCENARIOS ---\n");print(scen,row.names=FALSE)
  cat("\n--- SERRA ANNUAL VALIDATION ---\n");print(val,row.names=FALSE)
  cat("\n--- TWO OIL CRISES ---\n");print(ev,row.names=FALSE)
  cat("\n--- SOURCE STATUS ---\n");print(rd(file.path(out,"source_status.csv")),row.names=FALSE)
  cat("\nSCRIPT 05 CORE VALIDATION PASSED; World Bank status: ",wb_status,"\n",sep="")
})
