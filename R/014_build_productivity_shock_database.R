# =============================================================================
# SCRIPT 014 -- PRODUCTIVITY AND REMAINING SHOCK EVIDENCE (Paper I)
# Run from repository root. Base R; frozen public source snapshots, no network.
# Annual Brazilian productivity is NOT interpolated to quarterly observations.
# No live parameters selected. No registry, model or upstream edits.
# =============================================================================
local({
  root <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
  if (!dir.exists(file.path(root,"R"))) stop("Run from repository root (containing R/).")
  raw <- file.path(root,"data","raw","productivity_script014")
  out <- file.path(root,"data","processed","script014")
  est <- file.path(root,"output","estimates","script014")
  for (p in c(raw,out,est)) dir.create(p,recursive=TRUE,showWarnings=FALSE)
  check <- function(ok,msg) {
    if (!isTRUE(ok)) stop(msg,call.=FALSE)
    cat("PASS: ",msg,"\n",sep="")
  }
  wr <- function(x,p) write.csv(x,p,row.names=FALSE,na="")
  rd <- function(p) read.csv(p,stringsAsFactors=FALSE,check.names=FALSE)
  near <- function(x,y,tol=1e-9) isTRUE(all.equal(x,y,tolerance=tol,check.attributes=FALSE))
  lag1 <- function(x) c(NA_real_,head(x,-1L))
  # PWT 11.0, FRED tables, Feb 4 2026 release update; accessed 2026-12-04.
  # 1954-1980 training/context window; Paper I remains 1964-1980.
  # TFP at constant national prices (2021=1), not cross-country PPP TFP.
  yr <- 1954:1980
  tfp <- c(.952063620090485,.968268096446991,.963096022605896,1.004330039024350,
           1.016971826553340,1.032779932022090,1.057681202888490,1.149314641952510,
           1.154441118240360,1.182933688163760,1.184733271598820,1.213728666305540,
           1.204658865928650,1.223317027091980,1.296433091163640,1.292702555656430,
           1.350507616996770,1.405820727348330,1.468894720077510,1.508055448532100,
           1.536282777786250,1.522812247276310,1.578405499458310,1.516279339790340,
           1.501739621162410,1.561059117317200,1.660192370414730)
  gdp <- c(226481.796875,241101.546875,249853.703125,274940.406250,292487.031250,
           315040.781250,339493.781250,387271.468750,407305.250000,433560.937500,
           451610.531250,483087.343750,502236.281250,531033.687500,590508.437500,
           628390.437500,697031.625000,776075.000000,868738.375000,990101.187500,
           1070794.375000,1126154.500000,1241698.000000,1302913.750000,1367668.375000,
           1460122.750000,1594892.000000)
  emp <- c(17.5326728820801,18.0616817474365,18.6091060638428,19.1768646240234,
           19.7679214477539,20.3830833435059,21.0227394104004,21.5700263977051,
           22.1415843963623,22.7384376525879,23.3606548309326,24.0123405456543,
           24.6957607269287,25.4116783142090,26.1540565490723,26.9343070983887,
           27.7511119842529,29.4819374084473,31.2122459411621,35.0051422119141,
           35.9837989807129,37.0475997924805,38.1873855590820,42.0481796264648,
           43.7294235229492,43.1212692260742,42.1300430297852)
  hours <- c(2405.59,2416.21,2426.88,2437.60,2448.37,2459.18,2470.04,
             2471.31,2472.58,2473.85,2475.13,2476.40,2477.67,2478.95,2480.22,
             2481.50,2482.77,2463.72,2444.82,2426.06,2407.27,2388.63,2370.14,
             2351.79,2333.58,2315.51,2297.58)
  check(all(lengths(list(tfp,gdp,emp,hours))==length(yr)),"Four annual PWT snapshots have 27 observations each")
  a <- data.frame(year=yr,tfp_index_2021= tfp,real_gdp_million_2021_usd=gdp,
                  persons_engaged_million=emp,annual_hours_per_person=hours)
  check(all(is.finite(as.matrix(a))) && all(as.matrix(a)>0),"Annual source values finite and positive")
  check(near(a$tfp_index_2021[a$year==1968],1.29643309116364) && near(tail(tfp,1),1.66019237041473) && near(tail(gdp,1),1594892) && near(tail(emp,1),42.1300430297852),"PWT source anchors")
  wr(a,file.path(raw,"pwt11_brazil_1954_1980_snapshot.csv"))
  a$output_per_person <- gdp/emp
  a$output_per_hour <- gdp/(emp*hours)
  a$total_hours_million <- emp*hours
  a$paper1 <- a$year>=1964
  a$pre_shock_reference <- a$year>=1968 & a$year<=1972
  series <- c("tfp_index_2021","output_per_person","output_per_hour","real_gdp_million_2021_usd","persons_engaged_million","total_hours_million")
  for (nm in series) {
    z <- log(a[[nm]])
    a[[paste0(nm,"_log")]] <- z
    a[[paste0(nm,"_growth_log_a")]] <- z-lag1(z)
    a[[paste0(nm,"_index_1968_1972")]] <- exp(z-mean(z[a$pre_shock_reference]))
  }
  # Candidate trend treatments, NOT parameter estimates. Full-sample fits are
  # retrospective; pre-1973 trend extrapolation may confound regime changes.
  trend_sets <- list(presample_1954_1972=a$year<=1972,
                     preshock_1964_1972=a$year>=1964 & a$year<=1972,
                     full_1964_1980=a$paper1)
  annual_objects <- c("tfp_index_2021","output_per_person","output_per_hour")
  trends <- list(); gaps <- list()
  for (nm in annual_objects) {
    z <- log(a[[nm]])
    for (s in names(trend_sets)) {
      use <- trend_sets[[s]]
      f <- lm(z[use]~yr[use])
      b <- unname(coef(f))
      tr <- b[1]+b[2]*yr
      gaps[[length(gaps)+1L]] <- data.frame(year=yr,object=nm,method=s,
                                            log_level=z,log_trend=tr,log_deviation=z-tr,paper1=a$paper1,
                                            frequency="annual",role="proxy_not_structural_shock")
      trends[[length(trends)+1L]] <- data.frame(object=nm,method=s,
                                                start=min(yr[use]),end=max(yr[use]),n=sum(use),annual_log_trend=b[2],
                                                retrospective= s=="full_1964_1980")
    }
  }
  gap <- do.call(rbind,gaps); trend <- do.call(rbind,trends)
  check(nrow(gap)==27L*9L && all(is.finite(gap$log_deviation)),"Nine annual object/trend combinations")
  check(near(a$output_per_hour*a$total_hours_million,gdp),"Output per hour accounting identity")
  check(near(a$output_per_person*emp,gdp),"Output per person accounting identity")
  check(near(a$tfp_index_2021_growth_log_a[a$year==1964],log(tfp[yr==1964]/tfp[yr==1963])),"1964 growth uses actual 1963 observation")
  # BEA GDPC1, FRED table: quarterly SAAR billions of chained 2017 dollars.
  # 1954Q1-1980Q4. Foreign output proxy, not Brazil or world aggregate.
  us <- c(2845.192,2848.305,2880.482,2936.852,3020.746,3069.910,3111.379,3130.068,
          3117.922,3143.694,3140.874,3192.570,3213.011,3205.970,3237.386,3203.894,
          3120.724,3141.224,3213.884,3289.032,3352.129,3427.667,3430.057,3439.832,
          3517.181,3498.246,3515.385,3470.278,3493.703,3553.021,3621.252,3692.289,
          3758.147,3792.149,3838.776,3851.421,3893.482,3937.183,4023.755,4050.147,
          4135.553,4180.592,4245.918,4259.046,4362.111,4417.225,4515.427,4619.458,
          4731.888,4748.046,4788.254,4827.537,4870.299,4873.287,4919.392,4956.477,
          5057.553,5142.033,5181.859,5202.212,5283.597,5299.625,5334.600,5308.556,
          5300.652,5308.164,5357.077,5299.672,5443.619,5473.059,5518.072,5531.032,
          5632.649,5760.470,5814.854,5912.220,6058.544,6124.506,6092.301,6150.131,
          6097.258,6111.751,6053.978,6030.464,5957.035,5999.610,6102.326,6184.530,
          6323.649,6370.025,6404.895,6451.177,6527.703,6654.466,6774.457,6774.592,
          6796.260,7058.920,7129.915,7225.750,7238.727,7246.454,7300.281,7318.535,
          7341.557,7190.289,7181.743,7315.677)
  check(length(us)==108L && all(is.finite(us)&us>0),"108 genuine US quarterly GDP observations")
  q <- data.frame(quarter=paste0(rep(yr,each=4),"Q",rep(1:4,length(yr))),
                  year=rep(yr,each=4),us_real_gdp_saar=us)
  check(near(q$us_real_gdp_saar[q$quarter=="1964Q1"],4135.553) && near(tail(us,1),7315.677),"US GDP source anchors")
  wr(q,file.path(raw,"fred_GDPC1_1954Q1_1980Q4_snapshot.csv"))
  q$us_log_gdp <- log(us)
  q$us_growth_log_q <- q$us_log_gdp-lag1(q$us_log_gdp)
  q$paper1 <- q$year>=1964
  # Base R HP filter, solve penalized least squares; quarterly lambda=1600.
  # Two-sided historical diagnostic, not real-time estimate or a structural shock.
  hp <- function(z,lambda) {
    D <- diff(diag(length(z)),differences=2)
    z-as.numeric(solve(diag(length(z))+lambda*crossprod(D),z))
  }
  q$us_hp_gap_1954_1980 <- hp(q$us_log_gdp,1600)
  q$us_hp_gap_1964_1980 <- NA_real_
  q$us_hp_gap_1964_1980[q$paper1] <- hp(q$us_log_gdp[q$paper1],1600)
  q$us_pre1973_trend_gap <- q$us_log_gdp-as.numeric(predict(lm(us_log_gdp~t,data=data.frame(us_log_gdp=q$us_log_gdp[q$year<=1972],t=which(q$year<=1972))),newdata=data.frame(t=seq_len(nrow(q)))))
  check(all(is.finite(q$us_hp_gap_1954_1980)) && abs(sum(q$us_hp_gap_1954_1980))<1e-7,"Quarterly HP diagnostic finite and centered")
  check(sum(q$paper1)==68L && sum(a$paper1)==17L,"Exact Paper I annual and quarterly coverage")
  # Optional independent quarterly Brazilian productivity proxy. Strict schema,
  # no default automatic discovery; explicitly distinguish source and concept.
  # Columns: quarter,productivity_level,source,concept. A SINGLE series only.
  q$bra_productivity_level <- NA_real_
  q$bra_productivity_log <- NA_real_
  q$bra_productivity_source <- NA_character_
  q$bra_productivity_concept <- NA_character_
  opt <- Sys.getenv("SCRIPT014_BRA_QUARTERLY_CSV",unset="")
  optpath <- character()
  if (nzchar(opt)) {
    optpath <- normalizePath(opt,winslash="/",mustWork=TRUE)
    d <- rd(optpath)
    req <- c("quarter","productivity_level","source","concept")
    check(all(req %in% names(d)),"Optional Brazilian quarterly schema")
    check(!anyNA(d$quarter) && !anyDuplicated(d$quarter) && all(grepl("^[0-9]{4}Q[1-4]$",d$quarter)),"Optional quarterly keys valid")
    check(is.numeric(d$productivity_level) && all(is.na(d$productivity_level)|(is.finite(d$productivity_level)&d$productivity_level>0)),"Optional levels positive or missing")
    check(!anyNA(d$source) && !anyNA(d$concept) && length(unique(d$source))==1L && length(unique(d$concept))==1L && all(nzchar(trimws(d$source))) && all(nzchar(trimws(d$concept))),"Optional proxy has one documented source and concept")
    idx <- match(q$quarter,d$quarter)
    q$bra_productivity_level <- d$productivity_level[idx]
    q$bra_productivity_log <- log(q$bra_productivity_level)
    q$bra_productivity_source <- d$source[idx]
    q$bra_productivity_concept <- d$concept[idx]
    check(any(is.finite(q$bra_productivity_level[q$paper1])),"Optional proxy overlaps Paper I")
  } else {
    check(all(is.na(q$bra_productivity_level)),"No synthetic quarterly Brazilian productivity")
  }
  # Literature: preserve external benchmark in source-native quarterly units.
  bench <- data.frame(source_id="GM2005",object=c("domestic_productivity","world_output"),
                      proxy=c("Canada labor productivity","US real GDP"),rho=c(.66,.86),rho_se=c(.06,.04),
                      sigma=c(.0071,.0078),frequency="quarterly",sample="1963Q1-2002Q4",
                      transformation="HP-filtered log levels",page=723,role="external_benchmark_not_Brazil_estimate")
  check(all(bench$rho>=0 & bench$rho<1 & bench$sigma>0),"Literature benchmarks admissible")
  sources <- data.frame(source_id=c("PWT_TFP","PWT_GDP","PWT_EMP","PWT_HOURS","BEA_GDPC1","GM2005","GPV2003","GTBE2010","CAMARGO1985","ROCHA2007","FGV2020"),
                        title=c("PWT 11.0 TFP at constant national prices: Brazil","PWT 11.0 real GDP at constant national prices: Brazil","PWT 11.0 persons engaged: Brazil","PWT 11.0 annual hours per person: Brazil","BEA real GDP, US","Gali and Monacelli (2005), Monetary Policy and Exchange Rate Volatility in a Small Open Economy","Gomes, Pessoa and Veloso, Evolucao da produtividade total dos fatores na economia brasileira","Gomes et al. (2010), From a Miracle to a Disaster","Camargo (1985), NRB Products Boom and Industrial Growth in Brazil","Rocha (2007), Produtividade do trabalho e mudanca estrutural","FGV IBRE, PTF no Brasil: uma visao de longo prazo"),
                        url=c("https://fred.stlouisfed.org/data/RTFPNABRA632NRUG","https://fred.stlouisfed.org/data/RGDPNABRA666NRUG","https://fred.stlouisfed.org/data/EMPENGBRA148NRUG","https://fred.stlouisfed.org/data/AVHWPEBRA065NRUG","https://fred.stlouisfed.org/data/GDPC1","https://users.ssc.wisc.edu/~cengel/Econ872_2008/GaliMonacelli.pdf#page=17","https://epge.fgv.br/pt/pesquisa/ensaio-economico/92376","https://ideas.repec.org/a/sbe/breart/v30y2010i1a2823.html","https://www.econ.puc-rio.br/api/uploads/adm/trabalhos/files/td101.pdf","https://www.scielo.br/scielo.php?pid=S0101-31572007000200005&script=sci_arttext","https://ibre.fgv.br/observatorio-produtividade/artigos/produtividade-total-dos-fatores-no-brasil-uma-visao-de-longo"),
                        evidence=c(rep("frozen_annual_table",4),"frozen_quarterly_table","verified_page_723","abstract_context","abstract_context","prior_script013_context","article_context","coverage_context"),
                        role=c("aggregate TFP proxy","labor productivity numerator","headcount denominator","hours denominator","foreign output proxy","external quarterly calibration benchmark","alternative growth accounting","alternative TFP trajectory","credit and external constraints","sectoral composition","FGV modern annual series starts in early 1980s"),stringsAsFactors=FALSE)
  # Historical period summaries: growth assigned to destination year.
  periods <- list(pre_shock=1968:1972,first_shock=1973:1974,between_shocks=1975:1978,second_shock=1979:1980,full=1964:1980)
  summary_rows <- list()
  for (p in names(periods)) for (nm in series) {
    use <- a$year %in% periods[[p]]; z <- a[[paste0(nm,"_growth_log_a")]][use]
    summary_rows[[length(summary_rows)+1L]] <- data.frame(period=p,object=nm,n=sum(is.finite(z)),mean_annual_log_growth=mean(z),sd_annual_log_growth=sd(z),geometric_annual_growth_pct=100*expm1(mean(z)))
  }
  period <- do.call(rbind,summary_rows)
  # Local upstream inventory: read all parameter/estimate CSV headers under
  # output/estimates, plus exact registry. No automatic parameter selection.
  # Every matching record is retained, including competing values and aliases.
  reg <- file.path(root,"docs","parameter_registry.csv")
  ed <- file.path(root,"output","estimates")
  files <- sort(unique(c(if(file.exists(reg)) reg else character(),list.files(ed,pattern="[.]csv$",recursive=TRUE,full.names=TRUE,ignore.case=TRUE))))
  files <- files[!startsWith(files,paste0(est,"/"))]
  # Restrict scans to plausible output filenames; keep every such path visible.
  files <- files[grepl("parameter|calibrat|estimate|ar1|shock|candidate|registry",basename(files),ignore.case=TRUE)]
  rel <- function(p) ifelse(startsWith(p,paste0(root,"/")),substring(p,nchar(root)+2L),p)
  tracked <- sort(unique(c(files,optpath)))
  hashes <- tools::md5sum(tracked)
  inventory <- data.frame(file=character(),row=integer(),parameter=character(),value_column=character(),value_text=character(),numeric_value=double(),status=character(),units=character(),stringsAsFactors=FALSE)
  scan <- data.frame(file=character(),rows=integer(),name_column=character(),value_columns=character(),result=character(),stringsAsFactors=FALSE)
  for (p in files) {
    d <- tryCatch(rd(p),error=function(e) NULL)
    if (is.null(d)) { scan <- rbind(scan,data.frame(file=rel(p),rows=NA_integer_,name_column="",value_columns="",result="read_error")); next }
    name_keys <- c("dynare_name","parameter","parameter_name","param","name","symbol","parameter_id")
    name_col <- intersect(name_keys,names(d))
    val_keys <- c("estimate","quarterly_estimate","estimate_quarterly","annual_estimate","value","calibrated_value","selected_value","baseline_value","parameter_value","value_quarterly","value_annual","shock_sd","residual_sd","sigma","sigma_hat","sd_innovation","innovation_sd")
    val_cols <- intersect(val_keys,names(d))
    scan <- rbind(scan,data.frame(file=rel(p),rows=nrow(d),name_column=paste(name_col,collapse=";"),value_columns=paste(val_cols,collapse=";"),result=if(length(name_col)&&length(val_cols)) "records_retained" else "schema_unmapped"))
    if (!length(name_col)||!length(val_cols)||!nrow(d)) next
    nm <- trimws(as.character(d[[name_col[1L]]]))
    keep <- which(!is.na(nm)&nzchar(nm))
    if (!length(keep)) next
    st <- if("status" %in% names(d)) as.character(d$status) else rep("not_recorded",nrow(d))
    un <- if("units" %in% names(d)) as.character(d$units) else rep("not_recorded",nrow(d))
    for (v in val_cols) {
      textval <- as.character(d[[v]][keep])
      inventory <- rbind(inventory,data.frame(file=rel(p),row=keep,parameter=nm[keep],value_column=v,value_text=textval,numeric_value=suppressWarnings(as.numeric(textval)),status=st[keep],units=un[keep],stringsAsFactors=FALSE))
    }
  }
  # Pattern screen, not alias reconciliation or proof of structural shock mapping.
  shock_rows <- inventory[grepl("sigma|stderr|stddev|(^|_)sd($|_)|shock",inventory$parameter,ignore.case=TRUE),,drop=FALSE]
  # Collect model file paths ONLY; do not infer varexo from an obsolete model.
  mods <- list.files(root,pattern="[.]mod$",recursive=TRUE,full.names=TRUE,ignore.case=TRUE)
  modtab <- data.frame(file=rel(mods),role=rep("manual_live_model_review_required",length(mods)))
  queue <- data.frame(object=c("rho_a","sigma_a","rho_y_star / sigma_y_star","previous_fiscal_external_shock_scales","sigma_i","other_declared_varexo","omegaZ","shock_covariance","trend_and_frequency","productivity_double_counting"),
                      status=c("annual_proxy_and_quarterly_benchmark","annual_proxy_and_quarterly_benchmark","quarterly_US_proxy_check_existing","inventory_no_reestimate_yet","Script13_candidate_preserve","pending_live_model_inventory","pending_price_measurement","pending_joint_identification","pending_Script14","pending_structural_audit"),
                      action=c("compare stationary detrended annual proxies and GM quarterly reference","match innovation rather than growth volatility; annual aggregation assumption required","estimate only if not already covered; US is proxy, not global output","reuse valid upstream estimates after units and timing checks","retain 0.014 candidate, residual scale not identified innovation","reconcile every live exogenous shock with registry and stderrs","do not invent wedge history or variance","no imposed GM cross-country correlation for Brazil","compare pre-shock versus full trends; do not quarterize observed annual series","TFP and labor productivity may absorb imported-input, utilization and II PND effects"),stringsAsFactors=FALSE)
  mechanisms <- data.frame(mechanism=c("technology_efficiency","capital_deepening","sectoral_reallocation","capacity_utilization","external_input_constraint","public_investment","measurement"),
                           interpretation=c("Efficiency improvements can expand supply and reduce unit costs","GDP per worker rises with capital even without pure technology","Movement across sectors changes aggregate productivity","Demand and utilization change measured residual without technology","Oil/import costs can depress efficiency or alter input mix","II PND affects capital and productive capacity; omitted capital may load onto a","PWT historical estimates and hours may smooth or revise observed variation"),
                           test=c("compare TFP and labor proxies","compare output/hour and TFP","consider sector evidence; do not identify from aggregate alone","avoid treating residual as exogenous","oil-only versus productivity sensitivity; check overlap","separate fiscal investment experiment","compare trend windows and external benchmark"),stringsAsFactors=FALSE)
  coverage <- data.frame(variable=c("Brazil_TFP_annual","Brazil_GDP_annual","Brazil_employment_annual","Brazil_hours_annual","Brazil_output_per_person_annual","Brazil_output_per_hour_annual","Brazil_productivity_quarterly","US_GDP_quarterly","GM_quarterly_benchmarks","upstream_shock_rows"),
                         observations=c(rep(sum(a$paper1),6),sum(is.finite(q$bra_productivity_level[q$paper1])),sum(q$paper1),nrow(bench),nrow(shock_rows)),
                         frequency=c(rep("annual",6),"quarterly","quarterly","literature","inventory"))
  check(!anyDuplicated(a$year)&&!anyDuplicated(q$quarter),"Unique annual and quarterly keys")
  check(identical(unname(hashes),unname(tools::md5sum(tracked))),"Upstream input checksums unchanged before outputs")
  wr(a,file.path(out,"brazil_productivity_annual.csv")); wr(gap,file.path(out,"brazil_productivity_annual_gaps.csv")); wr(q,file.path(out,"foreign_output_quarterly.csv"))
  wr(bench,file.path(out,"productivity_literature_benchmarks.csv")); wr(sources,file.path(out,"sources.csv"))
  wr(trend,file.path(est,"annual_trend_diagnostics.csv")); wr(period,file.path(est,"historical_period_diagnostics.csv")); wr(coverage,file.path(est,"coverage.csv"))
  wr(inventory,file.path(est,"upstream_parameter_inventory.csv")); wr(shock_rows,file.path(est,"upstream_shock_inventory.csv")); wr(scan,file.path(est,"upstream_scan_log.csv")); wr(modtab,file.path(est,"model_file_queue.csv"))
  wr(queue,file.path(est,"model_mapping_queue.csv")); wr(mechanisms,file.path(est,"mechanisms_literature_comparison.csv"))
  wr(data.frame(file=rel(tracked),md5=unname(hashes)),file.path(est,"input_manifest.csv"))
  back <- rd(file.path(out,"brazil_productivity_annual.csv")); qb <- rd(file.path(out,"foreign_output_quarterly.csv"))
  check(identical(back$year,a$year)&&near(back$tfp_index_2021,a$tfp_index_2021)&&identical(qb$quarter,q$quarter)&&near(qb$us_real_gdp_saar,q$us_real_gdp_saar),"Annual and quarterly output read-back")
  check(identical(unname(hashes),unname(tools::md5sum(tracked))),"Upstream input checksums unchanged after outputs")
  cat("\n============================================================\nSCRIPT 014: PRODUCTIVITY AND SHOCK EVIDENCE DATABASE COMPLETE\n============================================================\n")
  print(coverage,row.names=FALSE)
  cat("\nANNUAL GROWTH DIAGNOSTICS (not quarterly innovations)\n")
  print(period[period$object %in% annual_objects,c("period","object","n","mean_annual_log_growth","geometric_annual_growth_pct")],row.names=FALSE)
  cat("\nANNUAL TREND DIAGNOSTICS\n"); print(trend,row.names=FALSE)
  cat("\nVERIFIED QUARTERLY BENCHMARKS\n"); print(bench[,c("object","rho","sigma","proxy")],row.names=FALSE)
  cat("\nUPSTREAM SHOCK INVENTORY (unreconciled)\n")
  if(nrow(shock_rows)) print(unique(shock_rows[,c("parameter","value_column","numeric_value","file")]),row.names=FALSE) else cat("No recognized shock-scale rows; inspect scan log and registry.\n")
  cat("\nScanned upstream files:",nrow(scan),"; model file paths:",nrow(modtab),"\n")
  cat("Registry present:",file.exists(reg),"\nProcessed:",out,"\nDiagnostics:",est,"\n")
  cat("No live parameters selected. No registry, Dynare, run_all.R or upstream changes.\nNext: Script 14 calibration, temporal aggregation sensitivity and shock reconciliation.\n")
})
