# =============================================================================
# 99_update_parameter_registry.R -- PRE-MODEL AUDIT CHECKPOINT (revision 2026-12-05)
# Sole registry writer. Reads selected outputs, never re-estimates or edits Dynare.
# Research values are candidates, not authorization to use them in the old model.
# Run from repository root, after 01-14a. Base R only.
# =============================================================================
local({
  options(stringsAsFactors=FALSE, digits=15)
  regfile <- 'docs/parameter_registry.csv'
  est <- 'output/estimates'
  out <- file.path(est,'script99')
  model <- 'dynare/baseline/brazil_1964_1980_final_v1.mod'
  paths <- c(world='world_interest_rate_parameters.csv',foreign_output='foreign_output_parameters.csv',
             inflation='Pi_ss_calibration.csv',fiscal='fiscal_persistence_parameters.csv',
             fiscal_shares='steady_state_fiscal_share_parameters.csv',foreign_price='foreign_price_process_parameters.csv',
             trade_shares='trade_steady_state_share_parameters.csv',openness='alpha_mu_lambda_s_parameters.csv',
             external='external_financing_final_parameter_candidates.csv',domestic='domestic_debt_parameters.csv',
             money='money_parameters.csv',household='household_price_parameters.csv',
             trade='script12/trade_elasticity_parameters_candidate.csv',monetary='script13/monetary_policy_parameters_candidate.csv',
             productivity='script14/productivity_parameters_candidate.csv',fiscal_shocks='script14a/fiscal_shock_frequency_conversion.csv',
             risk='script14a/risk_premium_scale_review.csv')
  paths <- setNames(file.path(est,paths),names(paths))
  check <- function(ok,msg) {if(!isTRUE(ok)) stop(msg,call.=FALSE); cat('PASS:',msg,'\n')}
  read <- function(p) read.csv(p,check.names=FALSE,stringsAsFactors=FALSE,na.strings=c('','NA'),fileEncoding='UTF-8')
  number <- function(x,label) {v<-suppressWarnings(as.numeric(x)); if(length(v)!=1L||!is.finite(v)) stop('Not a finite scalar: ',label,call.=FALSE); v}
  near <- function(a,b,tol=1e-9) isTRUE(length(a)==length(b)&&all(is.finite(a))&&all(is.finite(b))&&all(abs(a-b)<=tol))
  val <- function(r,cols,default=NA) {for(k in intersect(cols,names(r))) {v<-r[[k]][1]; if(length(v)&&!is.na(v)&&nzchar(trimws(as.character(v)))) return(v)}; default}
  textval <- function(r,cols,default='') as.character(val(r,cols,default))
  check(file.exists(regfile),'Registry exists at repository root')
  check(all(file.exists(paths)),paste('Required candidate files exist; missing:',paste(paths[!file.exists(paths)],collapse='; ')))
  check(file.exists(model),'Existing Dynare model found (read-only)')
  hashes <- tools::md5sum(c(paths,model)); reg_hash <- tools::md5sum(regfile)
  d <- lapply(paths,read)
  registry <- read(regfile); original <- registry
  required <- c('dynare_name','symbol','block','classification','baseline_value','research_value','status','method','sample','raw_or_primary_data','source_or_literature','standard_error','shock_sd','notes')
  check(all(required%in%names(registry)),'Original registry schema preserved')
  check(!anyNA(registry$dynare_name)&&all(nzchar(registry$dynare_name))&&!anyDuplicated(registry$dynare_name),'Unique original registry names')
  for(k in c('baseline_value','research_value','standard_error','shock_sd')) {
    z <- suppressWarnings(as.numeric(registry[[k]])); check(all(is.na(registry[[k]])|is.finite(z)),paste('Numeric registry column',k)); registry[[k]]<-z
  }
  for(k in setdiff(required,c('baseline_value','research_value','standard_error','shock_sd'))) registry[[k]]<-as.character(registry[[k]])
  obsolete <- c('rho_tau','rho_g','rho_ig','phiDD')
  removed <- registry[registry$dynare_name%in%obsolete,,drop=FALSE]
  registry <- registry[!registry$dynare_name%in%obsolete,,drop=FALSE]
  # Names of candidate rows explicitly accepted below; no averaging or arbitrary selection.
  used <- data.frame(source=character(),source_row=integer(),source_name=character(),registry_name=character(),value=double())
  getrow <- function(src,key) {
    t <- d[[src]]; keys <- intersect(c('dynare_name','parameter','name'),names(t))
    if(!length(keys)) stop('No parameter key column in ',paths[[src]])
    hits <- which(trimws(as.character(t[[keys[1]]]))==key)
    if(length(hits)!=1) stop('Expected exactly one ',key,' in ',paths[[src]],'; found ',length(hits))
    r <- t[hits,,drop=FALSE]; attr(r,'source_row')<-hits; r
  }
  put <- function(name,x,src,r,source_name=name,block='',class=NULL,note='',sd=NULL,se=NULL,status='RESEARCH CANDIDATE - STRUCTURAL AUDIT PENDING',method=NULL) {
    x <- number(x,name)
    idx<-match(name,registry$dynare_name)
    if(is.na(idx)) {
      blank<-registry[NA_integer_,,drop=FALSE]; blank$dynare_name<-name; blank$symbol<-name; blank$block<-block
      registry<<-rbind(registry,blank); idx<-nrow(registry)
    }
    registry$research_value[idx]<<-x
    registry$classification[idx]<<-if(is.null(class)) textval(r,c('classification','parameter_type'),'Research candidate') else class
    registry$status[idx]<<-status
    registry$method[idx]<<-if(is.null(method)) textval(r,c('method','justification','interpretation'),'See selected source row') else method
    registry$sample[idx]<<-textval(r,'sample','See source output')
    registry$raw_or_primary_data[idx]<<-textval(r,c('raw_or_primary_data','source_file'),paths[[src]])
    registry$source_or_literature[idx]<<-textval(r,c('source_or_literature','source','literature'),paths[[src]])
    registry$standard_error[idx]<<-if(is.null(se)) suppressWarnings(as.numeric(val(r,'standard_error',NA_real_))) else se
    registry$shock_sd[idx]<<-if(is.null(sd)) suppressWarnings(as.numeric(val(r,'shock_sd',NA_real_))) else sd
    registry$notes[idx]<<-paste(c(textval(r,c('notes','note','justification','interpretation')),note,paste('Selected source:',paths[[src]],'; source name:',source_name)),collapse=' | ')
    used<<-rbind(used,data.frame(source=paths[[src]],source_row=if(is.null(attr(r,'source_row'))) NA_integer_ else attr(r,'source_row'),source_name=source_name,registry_name=name,value=x))
  }
  take <- function(src,key,target=key,expected=NULL,block='',note='',class=NULL,sd=NULL,se=NULL,status='RESEARCH CANDIDATE - STRUCTURAL AUDIT PENDING') {
    r<-getrow(src,key); x<-number(val(r,c('estimate','value','research_value','baseline_value','selected_value','candidate_value','calibrated_value','baseline'),NA_real_),paste(src,key))
    if(!is.null(expected)) check(near(x,expected,1e-7),paste('Accepted checkpoint',key))
    put(target,x,src,r,key,block,class,note,sd,se,status); invisible(x)
  }
  # Scripts 01-08: preserve previously accepted definitions and values.
  take('world','rhoiw',block='Foreign shocks',note='Quarterly effective rate; verify final rate convention')
  take('world','rstar_ss',block='Foreign shocks',note='Derived from selected pre-shock AR(1)')
  take('foreign_output','rhoystar',block='Foreign activity',note='Script 02 retained; Script 14 US GDP regressions are robustness only')
  inf<-d$inflation
  ix<-if('recommended_baseline'%in%names(inf)) which(toupper(trimws(inf$recommended_baseline))=='YES') else which(inf$sample=='1968Q1-1972Q4')
  check(length(ix)==1L,'Unique inflation baseline'); ir<-inf[ix,,drop=FALSE]; attr(ir,'source_row')<-ix
  check(identical(as.character(ir$sample),'1968Q1-1972Q4'),'Inflation sample 1968Q1-1972Q4')
  pi<-number(ir$Pi_ss,'Pi_ss'); inv<-number(ir$invPi,'invPi')
  check(near(pi,1.048995251092)&&near(inv,1/pi,1e-12),'Inflation anchor and inverse identity')
  put('Pi_ss',pi,'inflation',ir,block='Inflation / steady state',class='Historical calibration',method='Geometric mean quarterly gross IGPC inflation')
  put('invPi',inv,'inflation',ir,block='Inflation / steady state',class='Derived',method='1 / Pi_ss')
  check(setequal(d$fiscal$dynare_name,c('rhotau','rhoG','rhoIG')),'Canonical fiscal names in source')
  fs<-d$fiscal_shocks
  check(all(c('persistence_name','point_rho','point_sd_share','average_rho','average_sd_share')%in%names(fs)),'14a fiscal conversion schema')
  for(k in c('rhotau','rhoG','rhoIG')) {
    j<-which(fs$persistence_name==k); check(length(j)==1L,paste('Unique fiscal conversion',k))
    q<-number(fs$point_rho[j],k); s<-number(fs$point_sd_share[j],paste(k,'SD'))
    check(q>0&&q<1&&s>0,paste('Admissible fiscal pair',k))
    take('fiscal',k,expected=q,sd=s,note=paste('Conditional endpoint mapping; shock_sd in quarterly decimal GDP-share units. Source:',paths[['fiscal_shocks']],'; paired annual-average alternative:',fs$average_rho[j],fs$average_sd_share[j]))
  }
  for(k in c('g_y','ig_y')) {
    r<-getrow('fiscal_shares',k); check(textval(r,'sample')=='1968-1972',paste(k,'correct pre-shock window'))
    take('fiscal_shares',k,expected=c(g_y=.110279410789871,ig_y=.044702876856991)[[k]])
  }
  if(any(vapply(c('dynare_name','parameter','name'),function(k) k%in%names(d$fiscal_shares)&&'tau_y'%in%d$fiscal_shares[[k]],logical(1)))) take('fiscal_shares','tau_y',block='Fiscal steady state',note='Tax/GDP normalization to review')
  take('foreign_price','rhoF',expected=.723969948147024,note='Quarterly foreign price process; imported-input wedge and units pending')
  for(k in c('x_y','cf_y','z_y','cH_y')) take('trade_shares',k)
  for(k in c('alpha','mu','lambda_s')) take('openness',k,note='Old Cobb-Douglas/relative-price architecture; rederive under CES before use')
  check(!'phiDD'%in%d$external$parameter,'No obsolete phiDD in selected Script 08 output')
  take('external','dbar',expected=.0620343144288253,note='Net external debt/GDP; timing and denominator review')
  take('external','phiD',expected=.001,note='Stationarity calibration, not Brazil-specific estimated causal slope')
  get <- function(k,col='research_value') {i<-match(k,registry$dynare_name); if(is.na(i)) return(NA_real_); registry[[col]][i]}
  check(near(get('cH_y'),1-get('x_y')-get('g_y')-get('ig_y'),1e-10),'Existing domestic output share identity (audit pending)')
  check(near(get('lambda_s'),get('mu')+(1-get('mu'))*get('alpha'),1e-10),'Existing marginal-cost coefficient identity (audit pending)')
  # 09-11: only named selected rows. Never substitute a robustness estimate.
  take('domestic','bbar',expected=.045644106189,block='Domestic debt',note='Debt/GDP denominator and coverage to audit')
  take('domestic','rdom_ss',expected=.010191413285,block='Domestic debt',note='Rate and debt-service normalization to audit')
  take('money','mbar',expected=.249407431889,block='Money and seigniorage',note='Keep distinct from old money_y until stock/flow GDP denominator is reconciled')
  take('money','GammaY_ss',expected=1.015823808392,block='Steady-state growth',note='Growth convention to reconcile with Euler and debt equations')
  for(k in c('beta','sigma','varphi','nu','theta','epsilon')) {
    ex<-c(beta=.98,sigma=1.3,varphi=1,nu=1.3,theta=.541343375,epsilon=6)[[k]]
    take('household',k,expected=ex,block='Households / price setting',note='Literature candidate; positive trend inflation, growth and MIU mapping pending')
  }
  # Preserve any explicitly supplied indexation candidate, without endorsing its architecture.
  hkeys<-intersect(c('dynare_name','parameter','name'),names(d$household))
  hk<-intersect(c('gammaI','gamma_I'),as.character(d$household[[hkeys[1]]]))
  check(length(hk)<=1,'At most one household indexation candidate name')
  if(length(hk)==1) {
    hr<-getrow('household',hk); hv<-suppressWarnings(as.numeric(val(hr,c('estimate','value','research_value'),NA_real_)))
    if(length(hv)==1&&is.finite(hv)) {
      check(hv>=0&&hv<=1,'Indexation candidate admissible')
      put('gammaI',hv,'household',hr,hk,block='Price setting / indexation',note='Preserve literature/indexation scenario only; Paper I inclusion pending')
    }
  }
  # 12-14a: names map only when economic objects agree.
  for(k in c('eta','eta_x','xi_x','eta_z')) take('trade',k,expected=c(eta=1,eta_x=.7,xi_x=2,eta_z=.3)[[k]],block='Trade / production')
  take('monetary','rho_i','rhoi',expected=.8,block='Monetary policy')
  take('monetary','phi_pi','phiPi',expected=.5,block='Monetary policy',note='Long-run smoothed-rule response; not identified structural coefficient')
  take('monetary','phi_y',expected=0,block='Monetary policy',note='Unidentified neutral scenario')
  take('monetary','phi_E',expected=0,block='Monetary policy',note='Direct FX depreciation response; NOT old phiE on istar+rp')
  take('monetary','sigma_i',expected=.014,block='Monetary policy',note='Reduced-form scale, additive shock outside smoothing; decimal log-rate units')
  take('productivity','rho_a','rhoa',expected=.85,block='Technology',note='Annual-average proxy-based quarterly candidate')
  take('productivity','sigma_a',expected=.02,block='Technology',note='Quarterly log productivity innovation candidate')
  # No mapping of phi_E to old phiE, mbar to money_y, or nu to old MIU coefficients.
  deferred<-c(phiE='Old model response to istar+rp; new phi_E is a distinct FX response',money_y='Old money stock/GDP normalization differs or is unverified relative to mbar',eta_mc='Derive from MIU once utility and units fixed',eta_mi='Derive from MIU once rate convention fixed',gammaI='Paper I indexation architecture undecided; do not promote legacy baseline',kappa='Re-derive with positive trend inflation and final pricing equations',chi_m='Money utility scale depends on steady-state normalization',i_ss='Reconcile beta, GammaY_ss and Pi_ss with Euler; archival returns are benchmarks')
  for(k in setdiff(names(deferred),used$registry_name)) {
    idx<-match(k,registry$dynare_name)
    if(is.na(idx)) {blank<-registry[NA_integer_,,drop=FALSE];blank$dynare_name<-k;blank$symbol<-k;blank$block<-'Structural audit';registry<-rbind(registry,blank);idx<-nrow(registry)}
    # Preserve any previous research value as historical information, never label it selected.
    registry$status[idx]<-'DEFERRED - NOT APPROVED FOR MODEL'
    registry$notes[idx]<-paste(deferred[[k]],'Prior research value, if present, is not promoted.')
  }
  # Shock-scale crosswalk; old stderr values are for comparison, not overwritten.
  shock<-data.frame(shock=c('eps_pf','eps_iw','eps_rp','eps_i','eps_ig','eps_g','eps_tau','eps_a','eps_ystar'),
                    parameter=c('rhoF','rhoiw','phiD','sigma_i','rhoIG','rhoG','rhotau','sigma_a','rhoystar'),
                    candidate_sd=c(get('rhoF','shock_sd'),get('rhoiw','shock_sd'),.005,get('sigma_i'),get('rhoIG','shock_sd'),get('rhoG','shock_sd'),get('rhotau','shock_sd'),get('sigma_a'),get('rhoystar','shock_sd')),
                    units=c('quarterly foreign log inflation','quarterly effective foreign rate','quarterly model rate scenario','quarterly log domestic rate','quarterly decimal GDP share','quarterly decimal GDP share','quarterly decimal GDP share','quarterly log productivity','quarterly log foreign output'),
                    classification=c('recovered','recovered','provisional scenario NOT estimated','reduced-form scale','conditional endpoint','conditional endpoint','conditional endpoint','annual proxy calibration','recovered'),
                    structural_status='pending equation and units audit',stringsAsFactors=FALSE)
  check(all(is.finite(shock$candidate_sd)&shock$candidate_sd>0),'Nine finite positive shock working scales')
  check(near(shock$candidate_sd,c(.02429218331572,.00129777268139,.005,.014,.0029290296578133,.0047048778641486,.0041199449827213,.02,.00816522021118),1e-9),'Nine shock anchors reproduce validated research results')
  risk<-d$risk; check(all(c('object','value')%in%names(risk)),'Risk review schema')
  rr<-which(risk$object=='fixed_phiD_structural_residual_scale');check(length(rr)==1&&is.na(risk$value[rr]),'Risk structural innovation remains unidentified')
  # Keep risk scenario in shock crosswalk, not phiD shock_sd as if estimated.
  modlines<-readLines(model,warn=FALSE)
  shock$old_model_sd<-vapply(shock$shock,function(k){hits<-grep(paste0('var[[:space:]]+',k,'[[:space:]]*;[[:space:]]*stderr[[:space:]]+'),modlines,value=TRUE); if(length(hits)!=1L)return(NA_real_); suppressWarnings(as.numeric(sub('^.*stderr[[:space:]]+([^;]+);.*$','\\1',hits)))},numeric(1))
  check(all(is.finite(shock$old_model_sd)),'Nine original literal stderr declarations recovered')
  # Safety checks and report tables.
  check(!anyDuplicated(registry$dynare_name)&&!any(registry$dynare_name%in%obsolete),'Unique canonical registry; obsolete rows removed')
  retained<-match(original$dynare_name,registry$dynare_name); keep<-!is.na(retained)
  check(isTRUE(all.equal(as.numeric(original$baseline_value[keep]),registry$baseline_value[retained[keep]],check.attributes=FALSE)),'All retained original baseline values unchanged')
  check(!anyDuplicated(used$registry_name),'One selected source per integrated parameter')
  check(all(is.finite(registry$research_value[match(used$registry_name,registry$dynare_name)])),'All integrated research values finite')
  check(identical(unname(hashes),unname(tools::md5sum(c(paths,model)))),'Upstream outputs and model unchanged before write')
  check(identical(unname(reg_hash),unname(tools::md5sum(regfile))),'Registry unchanged before write')
  dir.create(out,recursive=TRUE,showWarnings=FALSE)
  audit<-registry[match(used$registry_name,registry$dynare_name),,drop=FALSE]
  unresolved<-registry[!registry$dynare_name%in%used$registry_name,,drop=FALSE]
  # Explicit source rows not integrated (including derived/diagnostic rows).
  extra<-do.call(rbind,lapply(names(d),function(src){t<-d[[src]];ix<-setdiff(seq_len(nrow(t)),used$source_row[used$source==paths[[src]]&!is.na(used$source_row)]);if(!length(ix))return(NULL);keys<-intersect(c('dynare_name','parameter','name','object','persistence_name'),names(t));data.frame(source=paths[[src]],source_row=ix,source_name=if(length(keys))as.character(t[[keys[1]]][ix]) else rep('',length(ix)),status='not integrated automatically; review original source')}))
  manifest<-data.frame(file=names(hashes),md5=unname(hashes))
  write<-function(t,p)write.csv(t,p,row.names=FALSE,na='',fileEncoding='UTF-8')
  tmp<-tempfile(pattern='registry99_',tmpdir='docs',fileext='.tmp')
  write(registry,tmp); back<-read(tmp)
  check(identical(back$dynare_name,registry$dynare_name)&&isTRUE(all.equal(back$research_value,registry$research_value,check.attributes=FALSE,tolerance=1e-12)),'Registry temporary read-back')
  write(original,file.path(out,'registry_before_checkpoint.csv'))
  write(removed,file.path(out,'removed_legacy_rows.csv'))
  write(audit,file.path(est,'parameter_registry_update_audit.csv'))
  write(used,file.path(out,'selected_source_rows.csv'))
  write(unresolved,file.path(out,'unresolved_registry_rows.csv'))
  write(extra,file.path(out,'unintegrated_source_rows.csv'))
  write(shock,file.path(out,'shock_scale_crosswalk.csv'))
  write(fs,file.path(out,'fiscal_paired_sensitivity.csv'))
  write(manifest,file.path(out,'input_manifest.csv'))
  check(identical(unname(hashes),unname(tools::md5sum(c(paths,model)))),'Upstream outputs and model unchanged after audit writes')
  check(file.copy(tmp,regfile,overwrite=TRUE),'Registry checkpoint written')
  check(identical(unname(tools::md5sum(tmp)),unname(tools::md5sum(regfile))),'Registry final file checksum verified')
  unlink(tmp)
  cat('\nSCRIPT 99: RESEARCH REGISTRY CHECKPOINT COMPLETE (PRE-MODEL AUDIT)\n')
  print(audit[,c('dynare_name','baseline_value','research_value','shock_sd','status')],row.names=FALSE)
  cat('\nSHOCK SCALE CROSSWALK\n');print(shock,row.names=FALSE)
  cat('\nUNRESOLVED / NOT AUTOMATICALLY INTEGRATED REGISTRY ROWS\n');print(unresolved[,c('dynare_name','research_value','status','notes')],row.names=FALSE)
  cat('\nSelected:',nrow(used),'; registry rows:',nrow(registry),'; unresolved/unselected:',nrow(unresolved),'\n')
  cat('Audit outputs:',out,'\nNo Dynare, upstream, run_all.R or raw-data changes.\nNext: Git checkpoint, script/output audit, then model.\n')
})
