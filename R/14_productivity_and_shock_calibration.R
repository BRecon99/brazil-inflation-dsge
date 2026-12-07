# =============================================================================
# SCRIPT 14 -- PRODUCTIVITY AND REMAINING SHOCK CALIBRATION (Paper I)
# Revision 1. Run from canonical repository root; base R, no downloads.
# Inputs: validated Script 014; upstream CSVs and .mod files read only.
# Candidate calibration, NOT structural identification or registry integration.
# Annual productivity is never interpolated to quarterly observations.
# =============================================================================
local({
  root <- normalizePath(getwd(), winslash="/", mustWork=TRUE)
  if (!dir.exists(file.path(root,"R"))) stop("Run from repository root containing R/.")
  inp <- file.path(root,"data","processed","script014")
  est <- file.path(root,"output","estimates","script14")
  ed <- file.path(root,"output","estimates")
  reg <- file.path(root,"docs","parameter_registry.csv")
  dir.create(est,recursive=TRUE,showWarnings=FALSE)
  rd <- function(p) read.csv(p,stringsAsFactors=FALSE,check.names=FALSE)
  wr <- function(x,nm) write.csv(x,file.path(est,nm),row.names=FALSE,na="")
  check <- function(ok,msg) {if(!isTRUE(ok)) stop(msg,call.=FALSE); cat("PASS: ",msg,"\n",sep="")}
  near <- function(x,y,tol=1e-8) isTRUE(all.equal(x,y,tolerance=tol,check.attributes=FALSE))
  rel <- function(p) ifelse(startsWith(p,paste0(root,"/")),substring(p,nchar(root)+2L),p)
  bind <- function(x,empty=data.frame()) if(length(x)) do.call(rbind,x) else empty
  files <- file.path(inp,c("brazil_productivity_annual.csv","brazil_productivity_annual_gaps.csv","foreign_output_quarterly.csv","productivity_literature_benchmarks.csv","sources.csv"))
  check(all(file.exists(files)),"All validated Script 014 inputs exist")
  a <- rd(files[1]); g <- rd(files[2]); q <- rd(files[3]); b <- rd(files[4])
  check(all(c("year","tfp_index_2021","output_per_person","output_per_hour") %in% names(a)),"Annual source schema")
  check(all(c("year","object","method","log_deviation") %in% names(g)),"Annual gap schema")
  check(all(c("quarter","year","us_log_gdp","us_hp_gap_1954_1980","us_hp_gap_1964_1980","us_pre1973_trend_gap","bra_productivity_log") %in% names(q)),"Quarterly source schema")
  check(identical(as.integer(a$year),1954:1980),"Exact annual calendar")
  check(identical(q$quarter,paste0(rep(1954:1980,each=4),"Q",rep(1:4,27))),"Exact quarterly calendar")
  check(nrow(g)==243L && !anyDuplicated(g[c("year","object","method")]),"Nine complete annual proxy/trend combinations")
  check(all(is.finite(g$log_deviation)),"Annual log deviations finite")
  check(nrow(b)==2L && all(c("object","rho","sigma","frequency") %in% names(b)),"Quarterly literature benchmark schema")
  check(near(b$rho[match("domestic_productivity",b$object)],.66) && near(b$sigma[match("domestic_productivity",b$object)],.0071),"GM domestic benchmark reproduced")
  # All model and CSV scans are read-only, including unmatched schemas.
  norm <- function(p) gsub("\\\\","/",p)
  upstream <- sort(unique(norm(c(if(file.exists(reg)) reg else character(),list.files(ed,pattern="[.]csv$",recursive=TRUE,full.names=TRUE,ignore.case=TRUE)))))
  upstream <- upstream[!startsWith(upstream,paste0(est,"/")) & !startsWith(upstream,paste0(ed,"/script014/"))]
  # Avoid using diagnostics generated here or the uncorrected inventory as evidence.
  mods <- sort(norm(list.files(root,pattern="[.]mod$",recursive=TRUE,full.names=TRUE,ignore.case=TRUE)))
  tracked <- unique(c(files,upstream,mods)); hashes <- tools::md5sum(tracked)
  # OLS on observed consecutive pairs. Do not bridge missing dates.
  fit_ar <- function(x,k,min_n=8L) {
    ix <- which(is.finite(x[-1L]) & is.finite(head(x,-1L)) & diff(k)==1)+1L
    if(length(ix)<min_n) return(NULL)
    d <- data.frame(y=x[ix],lag=x[ix-1L]); fit <- lm(y~lag,d)
    if(fit$rank!=2L) return(NULL)
    X <- model.matrix(fit); u <- residuals(fit); n <- nrow(X); inv <- solve(crossprod(X))
    score <- X*as.numeric(u); Vhc <- (n/(n-2))*inv%*%crossprod(score)%*%inv
    S <- crossprod(score); L <- min(2L,n-1L)
    for(j in seq_len(L)) {
      # Newey-West sums only true consecutive-date separations.
      pairs <- match(k[ix]-j,k[ix]); ii <- which(!is.na(pairs))
      if(length(ii)) {G <- crossprod(score[ii,,drop=FALSE],score[pairs[ii],,drop=FALSE]); S <- S+(1-j/(L+1))*(G+t(G))}
    }
    Vnw <- inv%*%S%*%inv
    r <- unname(coef(fit)[2]); sd <- summary(fit)$sigma
    loo <- vapply(seq_len(n),function(i) {m <- lm(y~lag,d[-i,,drop=FALSE]); unname(coef(m)[2])},numeric(1))
    data.frame(n=n,start_key=k[ix[1]],end_key=tail(k[ix],1),intercept=unname(coef(fit)[1]),rho=r,
               rho_se_OLS=summary(fit)$coefficients[2,2],rho_se_HC1=sqrt(max(0,Vhc[2,2])),rho_se_NW2=sqrt(max(0,Vnw[2,2])),
               residual_sd=sd,r_squared=summary(fit)$r.squared,stationary=abs(r)<1,
               half_life_native=if(r>0&&r<1) log(.5)/log(r) else NA_real_,
               loo_rho_min=if(any(is.finite(loo))) min(loo[is.finite(loo)]) else NA_real_,
               loo_rho_max=if(any(is.finite(loo))) max(loo[is.finite(loo)]) else NA_real_,
               max_cooks_distance=max(cooks.distance(fit),na.rm=TRUE))
  }
  objects <- c("tfp_index_2021","output_per_person","output_per_hour")
  methods <- c("presample_1954_1972","preshock_1964_1972","full_1964_1980")
  ar <- list(); conv <- list(); boot <- list()
  # Temporal aggregation: average of 4 quarterly latent LOG deviations.
  # Match annual lag-1 autocorrelation and annual AR(1) projection residual variance.
  # The annual average is generally ARMA, not exactly AR(1).
  agg <- function(r) {
    v <- sum(r^abs(outer(1:4,1:4,"-")))/16
    c1 <- sum(r^(4+outer(1:4,1:4,"-")))/16
    c(acf1=c1/v,var_ratio=v)
  }
  convert <- function(r,s) {
    if(!is.finite(r)||!is.finite(s)||r<=0||r>=.995||s<=0) return(c(point_rho=NA,point_sd=NA,average_rho=NA,average_sd=NA))
    rq <- r^.25; sq <- s/sqrt(sum(rq^(2*(0:3))))
    rr <- uniroot(function(x) unname(agg(x)[1])-r,c(0,.999999),tol=1e-12)$root
    ss <- s*sqrt((1-rr^2)/((1-r^2)*unname(agg(rr)[2])))
    c(point_rho=rq,point_sd=sq,average_rho=rr,average_sd=ss)
  }
  for(ob in objects) for(me in methods) {
    d <- g[g$object==ob & g$method==me & g$year>=1964,,drop=FALSE]; d <- d[order(d$year),,drop=FALSE]
    check(identical(as.integer(d$year),1964:1980),paste("Annual panel",ob,me))
    f <- fit_ar(d$log_deviation,d$year); check(!is.null(f)&&f$n==16,paste("16 actual annual transitions",ob,me))
    ar[[length(ar)+1L]] <- cbind(data.frame(object=ob,method=me,frequency="annual"),f)
    cc <- convert(f$rho,f$residual_sd)
    conv[[length(conv)+1L]] <- data.frame(object=ob,method=me,rho_annual=f$rho,sd_annual=f$residual_sd,
                                          point_rho=unname(cc[1]),point_sd=unname(cc[2]),average_rho=unname(cc[3]),average_sd=unname(cc[4]),
                                          status="conditional_frequency_mapping_not_quarterly_estimate")
    # Leave-one-transition-out conversion uncertainty; not a confidence interval.
    for(j in seq_len(16)) {
      x <- data.frame(y=d$log_deviation[-1],lag=head(d$log_deviation,-1))[-j,,drop=FALSE]
      m <- lm(y~lag,x); rr <- unname(coef(m)[2]); sd <- summary(m)$sigma; cv <- convert(rr,sd)
      boot[[length(boot)+1L]] <- data.frame(object=ob,method=me,excluded_year=d$year[j+1],rho_annual=rr,sd_annual=sd,point_rho=unname(cv[1]),point_sd=unname(cv[2]),average_rho=unname(cv[3]),average_sd=unname(cv[4]))
    }
  }
  ar <- bind(ar); conv <- bind(conv); loo <- bind(boot)
  check(nrow(ar)==9L&&nrow(loo)==144L,"Nine annual regressions and 144 leave-one-transition-out diagnostics")
  t <- conv[conv$object=="tfp_index_2021" & conv$method=="presample_1954_1972",,drop=FALSE]
  check(near(t$rho_annual,.6863368507115,1e-6)&&near(t$sd_annual,.0268991516022,1e-6),"Independent pre-1973 TFP regression anchors")
  check(near(t$average_rho,.8670325259704,1e-6)&&near(t$average_sd,.0200526329528,1e-6),"Independent average-state conversion anchors")
  check(all(conv$point_rho>0 & conv$point_rho<1 & conv$point_sd>0 & conv$average_rho>0 & conv$average_rho<1 & conv$average_sd>0),"Mapped productivity candidates admissible")
  for(i in seq_len(nrow(conv))) {
    z <- conv[i,]; r <- z$average_rho; s <- z$average_sd
    check(near(unname(agg(r)[1]),z$rho_annual)&&near(s^2/(1-r^2)*unname(agg(r)[2])*(1-z$rho_annual^2),z$sd_annual^2),paste("Average-state moments reproduced",z$object,z$method))
  }
  # Foreign-output comparison. Script 02 is authoritative until full reconciliation.
  us <- list(); usvars <- c("us_hp_gap_1954_1980","us_hp_gap_1964_1980","us_pre1973_trend_gap")
  keep <- q$year>=1964; key <- seq_len(nrow(q))
  for(nm in usvars) {
    f <- fit_ar(q[[nm]][keep],key[keep]); check(!is.null(f)&&f$n==67,paste("67 observed US quarterly transitions",nm))
    us[[length(us)+1L]] <- cbind(data.frame(proxy=nm,frequency="quarterly",role="comparison_only_do_not_replace_Script02"),f)
  }
  us <- bind(us)
  check(near(us$rho[1],.8494645374669,1e-6)&&near(us$residual_sd[1],.009695648019,1e-6),"Independent US HP regression anchor")
  optional <- data.frame(coverage=sum(is.finite(q$bra_productivity_log[keep])),status="no_observed_Brazil_quarterly_productivity",stringsAsFactors=FALSE)
  if(optional$coverage>0) optional$status <- "optional_quarterly_proxy_present_review_concept_before_calibration"
  # Correct inventory: row labels AND value columns. In particular shock_sd on
  # a persistence row is innovation evidence, while parameter sigma alone is not.
  canonical <- function(x) tolower(gsub("[^a-zA-Z0-9]","",x))
  crosswalk <- list(domestic_productivity=c("rhoa","sigmaa","epsa"),foreign_output=c("rhoystar","rhoyw","sigmaystar","sigmayw","epsystar","epsyw"),
                    foreign_rate=c("rhoiw","rhoistar","sigmaiw","sigmaistar","epsiw","epsistar","epsvolcker"),foreign_price=c("rhof","sigmapf","sigmaf","epspf","epsf"),
                    taxes=c("rhotau","sigmatau","epstau"),government_consumption=c("rhog","sigmag","epsg"),public_investment=c("rhoig","sigmaig","epsig"),
                    risk_premium=c("rhorp","sigmarp","epsrp"),monetary_policy=c("rhoi","sigmai","epsi"))
  classify <- function(nm) {v <- canonical(nm); for(k in names(crosswalk)) if(v %in% crosswalk[[k]]) return(k); "unmapped"}
  metadata <- function(d,i,keys) {k <- intersect(keys,names(d)); if(!length(k)) return(""); paste(vapply(k,function(nm) paste0(nm,"=",as.character(d[[nm]][i])),character(1)),collapse="; ")}
  named <- c("dynare_name","parameter","parameter_name","param","name","symbol","parameter_id","shock_name","shock","process")
  scales <- c("shock_sd","residual_sd","sigma_hat","sd_innovation","innovation_sd","innov_sd","innovation_sd_quarterly","innovation_sd_annual","sigma_innovation","sigma_eps","sigma","stderr","stddev","resid_sd","residual_std","sigma_q","sigma_a","shock_std","shock_stdev","innovation_std","residual_standard_deviation","resid_sigma","residual_sigma","innovation_stddev")
  values <- c("estimate","quarterly_estimate","estimate_quarterly","annual_estimate","value","calibrated_value","selected_value","baseline_value","parameter_value","value_quarterly","value_annual","rho","rho_hat","rho_q","rho_a")
  fallback <- function(p) {n <- tolower(basename(p)); if(grepl("foreign_price|rhof_",n)) return("foreign_price"); if(grepl("world_interest_rate|foreign_interest_rate",n)) return("foreign_rate"); if(grepl("foreign_output",n)) return("foreign_output"); if(grepl("risk_premium",n)) return("risk_premium"); if(grepl("monetary_policy",n)) return("monetary_policy"); "unmapped"}
  inv <- list(); scan <- list()
  empty_inv <- data.frame(file=character(),row=integer(),parameter=character(),process=character(),value_column=character(),value=double(),kind=character(),metadata=character(),mapping_status=character(),stringsAsFactors=FALSE)
  for(p in upstream) {
    d <- tryCatch(rd(p),error=function(e) NULL)
    if(is.null(d)) {scan[[length(scan)+1L]] <- data.frame(file=rel(p),rows=NA_integer_,status="read_error",name_columns="",scale_columns=""); next}
    nc <- intersect(named,names(d)); sc <- intersect(scales,names(d)); vc <- intersect(values,names(d))
    scan[[length(scan)+1L]] <- data.frame(file=rel(p),rows=nrow(d),status=if(length(sc)||length(nc)) "inspected" else "no_recognized_schema",name_columns=paste(nc,collapse=";"),scale_columns=paste(sc,collapse=";"))
    if(!nrow(d)||(!length(nc)&&!length(sc)&&!length(vc))) next
    for(i in seq_len(nrow(d))) {
      label <- if(length(nc)) as.character(d[[nc[1]]][i]) else ""
      if(is.na(label)) label <- ""
      lab <- canonical(label); proc <- classify(label); named_proc <- proc!="unmapped"
      # File-name hints only for dedicated files; never automatic parameter mapping.
      if(!named_proc && !grepl("^(eps|sigma_|stderr_)",tolower(label))) proc <- fallback(p)
      for(v in unique(c(sc,vc))) {
        val <- suppressWarnings(as.numeric(as.character(d[[v]][i])))
        if(!is.finite(val)) next
        explicit <- lab!="sigma" && ( (grepl("^(sigma|eps|stderr|stddev)",lab) && named_proc) || grepl("^(eps|sigma_|stderr_)",tolower(label)) )
        # Bare sigma can be a regression residual column when it is NOT a named preference row.
        is_scale <- v %in% sc && !(lab=="sigma" && v=="sigma") && !(v=="sigma" && proc=="unmapped")
        kind <- if(explicit && v %in% vc) "named_shock_scale_candidate" else if(is_scale) "attached_residual_or_innovation_scale" else if(named_proc && grepl("^rho",lab) && v %in% vc) "persistence_candidate" else if(!length(nc)&&v %in% c("rho","rho_hat","rho_q")&&proc!="unmapped") "file_context_persistence" else "other"
        if(lab=="sigma" || kind=="other") next
        if(grepl("scale",kind)&&val<=0) next
        inv[[length(inv)+1L]] <- data.frame(file=rel(p),row=i,parameter=label,process=proc,value_column=v,value=val,kind=kind,
                                            metadata=metadata(d,i,c("sample","window","frequency","units","method","source_file","status","recommended_baseline","selected","baseline","recommended","classification","parameter_type","spec","specification","source","object")),
                                            mapping_status=if(named_proc) "name_crosswalk_review_units_and_selection" else "file_or_column_hint_only",stringsAsFactors=FALSE)
      }
    }
  }
  inv <- unique(bind(inv,empty_inv)); scan <- bind(scan,data.frame(file=character(),rows=integer(),status=character(),name_columns=character(),scale_columns=character()))
  check(!any(canonical(inv$parameter)=="sigma"),"Household preference sigma excluded from shock inventory")
  # .mod inspection: simple literal declarations only, not a Dynare parser.
  # Macro-generated/included declarations and expressions are deferred explicitly.
  modelq <- list(); stderrs <- list(); modstatus <- list()
  for(p in mods) {
    txt <- paste(readLines(p,warn=FALSE),collapse="\n")
    txt <- gsub("(?s)/\\*.*?\\*/","",txt,perl=TRUE); txt <- gsub("//[^\n]*|%[^\n]*","",txt,perl=TRUE)
    chunks <- regmatches(txt,gregexpr("(?is)\\bvarexo\\s+[^;]+;",txt,perl=TRUE))[[1]]
    ex <- character()
    for(ch in chunks) {body <- sub("(?is)^varexo\\s+","",ch,perl=TRUE); body <- sub(";$","",body); if(grepl("^[[:alnum:]_ ,\\r\\n\\t]+$",body)) ex <- c(ex,strsplit(trimws(body),"[[:space:],]+")[[1]])}
    ex <- unique(ex[nzchar(ex)])
    for(e in ex) modelq[[length(modelq)+1L]] <- data.frame(file=rel(p),shock=e,process=classify(e),status="literal_declaration_only_verify_live_model",stringsAsFactors=FALSE)
    ss <- regmatches(txt,gregexpr("(?is)\\bvar\\s+[A-Za-z_][A-Za-z0-9_]*\\s*;\\s*stderr\\s+[^;]+;",txt,perl=TRUE))[[1]]
    for(ch in ss) {e <- sub("(?is)^var\\s+([A-Za-z_][A-Za-z0-9_]*)\\s*;.*$","\\1",ch,perl=TRUE); expr <- trimws(sub("(?is)^.*?stderr\\s+([^;]+);$","\\1",ch,perl=TRUE)); stderrs[[length(stderrs)+1L]] <- data.frame(file=rel(p),shock=e,process=classify(e),stderr_expression=expr,numeric_literal=suppressWarnings(as.numeric(expr)),status="model_declaration_not_empirical_estimate",stringsAsFactors=FALSE)}
    modstatus[[length(modstatus)+1L]] <- data.frame(file=rel(p),literal_varexo=length(ex),literal_stderr=length(ss),macro_or_include=grepl("@#|\\binclude\\b",txt,perl=TRUE),status="manual_live_model_review_required")
  }
  modelq <- bind(modelq,data.frame(file=character(),shock=character(),process=character(),status=character()))
  stderrs <- bind(stderrs,data.frame(file=character(),shock=character(),process=character(),stderr_expression=character(),numeric_literal=double(),status=character()))
  modstatus <- bind(modstatus,data.frame(file=character(),literal_varexo=integer(),literal_stderr=integer(),macro_or_include=logical(),status=character()))
  queue <- bind(lapply(names(crosswalk),function(k) {
    z <- inv[inv$process==k,,drop=FALSE]; n <- sum(grepl("scale",z$kind)); pp <- sum(grepl("persistence",z$kind))
    data.frame(process=k,persistence_records=pp,scale_records=n,declared_shocks=paste(unique(modelq$shock[modelq$process==k]),collapse=";"),
               action=if(k=="domestic_productivity") "new Script14 candidate; reconcile final symbol and shock units" else if(k=="foreign_output") "preserve Script02; compare quarterly US diagnostics; recover original innovation scale" else if(k=="monetary_policy") "preserve Script13 sigma_i=0.014 candidate" else if(n>0) "review source row, sample, units and selected specification; do not average or overwrite" else "no recognized scale; inspect exact upstream residual output or estimate after mapping",stringsAsFactors=FALSE)
  }))
  unmapped <- unique(modelq$shock[modelq$process=="unmapped"])
  if(length(unmapped)) queue <- rbind(queue,data.frame(process="unmapped_declared_shocks",persistence_records=0,scale_records=0,declared_shocks=paste(unmapped,collapse=";"),action="live equation and shock units required; do not fabricate scale"))
  # Selected domestic productivity scenario: approximate average-state TFP
  # mapping, rounded toward full-window and long-presample TFP results.
  cand <- data.frame(dynare_name=c("rho_a","sigma_a"),estimate=c(.85,.020),frequency="quarterly",units=c("dimensionless","decimal_log_productivity"),classification=c("annual_proxy_informed_calibration","annual_proxy_informed_calibration"),status="candidate_pending_model_mapping",reason=c("TFP average-state mappings 0.846-0.917; presample 0.867; rounded scenario","TFP average-state innovation scales near 0.020; not identified quarterly shock"),stringsAsFactors=FALSE)
  scenarios <- data.frame(scenario=c("baseline_TFP_average","GM_quarterly_reference","TFP_presample_average","TFP_preshock_average","TFP_full_average","TFP_presample_point","TFP_preshock_point","TFP_full_point","labor_person_presample_average","labor_hour_presample_average","no_productivity_innovation_historical"),rho_a=c(.85,.66,conv$average_rho[1:3],conv$point_rho[1:3],conv$average_rho[4],conv$average_rho[7],.85),sigma_a=c(.020,.0071,conv$average_sd[1:3],conv$point_sd[1:3],conv$average_sd[4],conv$average_sd[7],0),role=c("baseline_candidate","external_literature_reference",rep("annual_proxy_mapping_sensitivity",8),"historical_experiment_disable_productivity_not_estimate"),stringsAsFactors=FALSE)
  check(nrow(cand)==2L&&all(is.finite(cand$estimate))&&cand$estimate[1]<1&&cand$estimate[2]>0,"Two domestic productivity candidate parameters")
  check(all(scenarios$rho_a>=0 & scenarios$rho_a<1 & scenarios$sigma_a>=0),"All productivity sensitivity scenarios admissible")
  check(near(unlist(scenarios[1,c("rho_a","sigma_a")],use.names=FALSE),cand$estimate),"Scenario baseline matches selected candidate")
  scenarios$half_life_quarters <- log(.5)/log(scenarios$rho_a)
  scenarios$unconditional_sd <- scenarios$sigma_a/sqrt(1-scenarios$rho_a^2)
  notes <- data.frame(object=c("domestic_productivity","annual_aggregation","foreign_output","foreign_output_pretrend","upstream_scales","live_shock_units","historical_shocks","optional_Brazil_quarterly_proxy"),decision=c("TFP principal proxy; labor productivity robustness; avoid double counting investment/import costs","annual mean log-state moment matching and endpoint sampling are assumptions; neither identifies quarterly technology","Script02 rhoystar preserved; US HP fits diagnostic only","nonstationary estimate not selected; do not force stationary result","recover attached shock_sd and residual_sd even when parameter is rho; do not treat sigma preference as shock","verify if Dynare uses stderr eps or sigma times unit shock; never both","separate one-SD IRFs from actual historical innovations; oil-only experiment switches productivity shocks off","inspect independent source and concept if available; no interpolation"),stringsAsFactors=FALSE)
  check(identical(unname(hashes),unname(tools::md5sum(tracked))),"Inputs unchanged before writing")
  wr(ar,"productivity_annual_ar1.csv"); wr(conv,"productivity_frequency_conversion.csv"); wr(loo,"productivity_annual_leave_one_out.csv")
  wr(us,"foreign_output_quarterly_diagnostics.csv"); wr(optional,"brazil_quarterly_proxy_coverage.csv"); wr(cand,"productivity_parameters_candidate.csv"); wr(scenarios,"productivity_sensitivity_scenarios.csv")
  wr(inv,"upstream_shock_and_persistence_evidence.csv"); wr(scan,"upstream_scan_log.csv"); wr(modelq,"model_varexo_inventory.csv"); wr(stderrs,"model_stderr_inventory.csv"); wr(modstatus,"model_file_scan.csv"); wr(queue,"shock_reconciliation_queue.csv"); wr(notes,"model_mapping_queue.csv")
  wr(data.frame(file=rel(tracked),md5=unname(hashes)),"input_manifest.csv")
  back <- rd(file.path(est,"productivity_parameters_candidate.csv"))
  check(identical(back$dynare_name,cand$dynare_name)&&near(back$estimate,cand$estimate),"Candidate CSV read-back")
  check(identical(unname(hashes),unname(tools::md5sum(tracked))),"Inputs unchanged after writing")
  cat("\n============================================================\nSCRIPT 14: PRODUCTIVITY CALIBRATION COMPLETE (CANDIDATES)\n============================================================\n")
  cat("\nANNUAL AR(1) DIAGNOSTICS\n"); print(ar[,c("object","method","n","rho","rho_se_HC1","rho_se_NW2","residual_sd","loo_rho_min","loo_rho_max")],row.names=FALSE)
  cat("\nCONDITIONAL FREQUENCY CONVERSIONS (NOT QUARTERLY ESTIMATES)\n"); print(conv[,setdiff(names(conv),"status")],row.names=FALSE)
  cat("\nQUARTERLY US OUTPUT DIAGNOSTICS (Script 02 not replaced)\n"); print(us[,c("proxy","n","rho","residual_sd","stationary")],row.names=FALSE)
  cat("\nCANDIDATES\n"); print(cand[,c("dynare_name","estimate","classification","status")],row.names=FALSE)
  cat("\nPRODUCTIVITY SCENARIOS\n"); print(scenarios[,c("scenario","rho_a","sigma_a","half_life_quarters")],row.names=FALSE)
  cat("\nSHOCK RECONCILIATION QUEUE (not automatic selection)\n"); print(queue,row.names=FALSE)
  cat("\nRECOVERED SCALE EVIDENCE (unique process, path, value; inspect CSV for provenance)\n")
  sc <- unique(inv[grepl("scale",inv$kind),c("process","parameter","value_column","value","file")]); if(nrow(sc)) print(head(sc,60),row.names=FALSE) else cat("No recognized scale evidence; review upstream schemas.\n")
  cat("\nLITERAL MODEL SHOCKS\n"); print(modelq,row.names=FALSE)
  cat("\nScanned CSVs:",nrow(scan),"; model paths:",length(mods),"; retained evidence rows:",nrow(inv),"\nOutputs:",est,"\n")
  cat("No registry, Dynare, Script 99, run_all.R or upstream changes.\nNext: review shock queue and selected productivity candidate; resolve independent missing scales before full audit.\n")
})
