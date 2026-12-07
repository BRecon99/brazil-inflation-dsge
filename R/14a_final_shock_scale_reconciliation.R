# =============================================================================
# 14a_final_shock_scale_reconciliation.R
# Paper I -- recover fiscal scales; review risk premium and shock declarations.
# Run from repository root. Base R only. No registry/model/upstream changes.
# Fiscal candidates are in GDP-share units; names are working labels.
# =============================================================================
local({
  check <- function(ok, msg) {
    if (!isTRUE(ok)) stop(msg, call.=FALSE)
    cat('PASS: ', msg, '\n', sep='')
  }
  near <- function(x,y,tol=1e-9) isTRUE(all.equal(as.numeric(x),as.numeric(y),tolerance=tol))
  paths <- c(fiscal='output/estimates/fiscal_persistence_ar1.csv',
             fiscal_parameters='output/estimates/fiscal_persistence_parameters.csv',
             risk_models='output/estimates/risk_premium_model_comparison.csv',
             risk_diagnostic='output/estimates/risk_premium_residual_volatility_diagnostic.csv',
             risk_candidates='output/estimates/risk_premium_phi_parameter_candidates.csv',
             productivity='output/estimates/script14/productivity_parameters_candidate.csv',
             monetary='output/estimates/script13/monetary_policy_parameters_candidate.csv',
             registry='docs/parameter_registry.csv',
             model='dynare/baseline/brazil_1964_1980_final_v1.mod')
  check(all(file.exists(paths)),paste('Required repository inputs exist; missing:',paste(paths[!file.exists(paths)],collapse=', ')))
  hashes <- tools::md5sum(paths)
  read <- function(k) read.csv(paths[[k]],stringsAsFactors=FALSE,check.names=FALSE)
  f <- read('fiscal'); p <- read('fiscal_parameters'); m <- read('risk_models')
  rd <- read('risk_diagnostic'); rc <- read('risk_candidates')
  expected <- c('rhotau','rhoG','rhoIG')
  required <- c('parameter','rho_annual','rho_quarterly_equivalent','annual_innovation_sd_share','annual_innovation_sd_pct_points','sample','treatment')
  check(all(required %in% names(f)), 'Fiscal AR1 schema')
  check(all(c('dynare_name','estimate') %in% names(p)), 'Fiscal parameter schema')
  check(all(vapply(expected,function(k)sum(f$parameter==k,na.rm=TRUE)==1,logical(1))), 'One fiscal AR1 row per process')
  check(all(vapply(expected,function(k)sum(p$dynare_name==k,na.rm=TRUE)==1,logical(1))), 'One fiscal candidate row per process')
  f <- f[match(expected,f$parameter),,drop=FALSE]; p <- p[match(expected,p$dynare_name),,drop=FALSE]
  r <- f$rho_annual; s <- f$annual_innovation_sd_share
  check(all(is.finite(r)&r>0&r<1&is.finite(s)&s>0),'Positive stationary annual point estimates and finite scales')
  check(near(100*s,f$annual_innovation_sd_pct_points),'Annual decimal shares and percentage points agree')
  point_r <- r^.25
  point_s <- s/sqrt(1+point_r^2+point_r^4+point_r^6)
  check(near(point_r,f$rho_quarterly_equivalent)&&near(point_r,p$estimate),'Existing quarterly persistence reproduced')
  check(near(point_s,c(.004119944982721259,.004704877864148616,.002929029657813272)), 'Independent endpoint scale anchors')
  agg <- function(x) {
    d <- outer(1:4,1:4,'-')
    v <- mean(x^abs(d)); c1 <- mean(x^(4+d))
    c(acf=c1/v,var_ratio=v)
  }
  avg_r <- vapply(r,function(z)uniroot(function(x)agg(x)[['acf']]-z,c(0,.999999),tol=1e-12)$root,numeric(1))
  avg_v <- vapply(avg_r,function(x)agg(x)[['var_ratio']],numeric(1))
  avg_s <- s*sqrt((1-avg_r^2)/((1-r^2)*avg_v))
  check(near(avg_r,c(.855152103892971,.5300417562959199,.7970898563222215))&&near(avg_s,c(.005433042959305592,.007593255732834361,.004004768626449389)), 'Independent annual-average anchors')
  check(near(point_s^2*(1+point_r^2+point_r^4+point_r^6),s^2),'Endpoint innovation variances reproduced')
  check(near(vapply(avg_r,function(x)agg(x)[['acf']],numeric(1)),r)&&near(avg_s^2/(1-avg_r^2)*avg_v*(1-r^2),s^2),'Annual-average moments reproduced')
  tab <- data.frame(process=c('taxes','government_consumption','public_investment'),persistence_name=expected,scale_working_name=c('sigma_tau','sigma_g','sigma_ig'),annual_rho=r,annual_sd_share=s,point_rho=point_r,point_sd_share=point_s,average_rho=avg_r,average_sd_share=avg_s,sample=f$sample,treatment=f$treatment,stringsAsFactors=FALSE)
  cand <- data.frame(process=rep(tab$process,2),scenario=rep(c('baseline_endpoint','robustness_annual_average'),each=3),rho=c(point_r,avg_r),innovation_sd_share=c(point_s,avg_s),units='quarterly_decimal_GDP_share_deviation',status='candidate_pending_model_mapping',stringsAsFactors=FALSE)
  check(all(cand$rho>0&cand$rho<1&cand$innovation_sd_share>0),'All fiscal candidate pairs admissible')
  # Preserve preference sigma and price-setting epsilon: neither is a shock SD.
  # M1 functional form matches current stock-only architecture, but its fitted slope
  # is NOT the fixed literature phiD. Its sigma is not the structural residual SD.
  check(all(c('model','sigma') %in% names(m)), 'Risk premium comparison schema')
  check(sum(m$model=='M1_stock_only',na.rm=TRUE)==1,'Unique stock-only risk regression')
  check(all(is.finite(m$sigma)&m$sigma>0),'Risk regression residual SDs finite and positive')
  stock <- m$sigma[m$model=='M1_stock_only']
  check(near(stock,.0045530504164579),'Stock-only residual SD anchor')
  risk_review <- data.frame(object=c('phiD','M1_stock_only_residual','rounded_stock_only_scale_scenario','fixed_phiD_structural_residual_scale'),value=c(.001,stock,.0045,NA_real_),units=c('quarterly_coefficient_as_previously_calibrated','source_regression_rate_units_verify','source_regression_rate_units_verify','quarterly_model_rate_units_pending'),status=c('preserve_existing_literature_calibration','descriptive_not_fixed_phiD','conditional_sensitivity_only_not_selected','pending_diagnostic_frequency_and_model_mapping'),stringsAsFactors=FALSE)
  check(nrow(rd)>0&&nrow(rc)>0,'Risk residual diagnostic and candidate files readable')
  # Read the actual .mod. Strip C/C++ comments for simple literal statements.
  # This is a lexical check, not a Dynare macro processor or structural parser.
  src <- readLines(paths[['model']],warn=FALSE)
  code <- paste(src,collapse='\n')
  code <- gsub('(?s)/\\*.*?\\*/',' ',code,perl=TRUE)
  code <- gsub('//[^\n]*','',code,perl=TRUE)
  code <- gsub('%[^\n]*','',code,perl=TRUE)
  stm <- trimws(strsplit(code,';',fixed=TRUE)[[1]])
  vx <- stm[grepl('^varexo[[:space:]]',stm,perl=TRUE)]
  tokens <- unique(unlist(lapply(vx,function(x)strsplit(trimws(sub('^varexo[[:space:]]+','',x,perl=TRUE)),'[[:space:],]+',perl=TRUE)[[1]])))
  tokens <- tokens[grepl('^[A-Za-z_][A-Za-z0-9_]*$',tokens)]
  # Also preserve all original lines mentioning stochastic shock scales.
  hit <- grep('varexo|stderr|(^|[^A-Za-z0-9_])(rhotau|rhoG|rhoIG|phiD|eps_rp|sigma_tau|sigma_g|sigma_ig|sigma_rp)([^A-Za-z0-9_]|$)',src,ignore.case=TRUE,perl=TRUE)
  model_lines <- data.frame(line=hit,text=src[hit],stringsAsFactors=FALSE)
  model_inventory <- data.frame(shock=as.character(tokens),status=rep('literal_declaration_verify_manually',length(tokens)),stringsAsFactors=FALSE)
  prod <- read('productivity'); mon <- read('monetary')
  getval <- function(d,k) { check(all(c('dynare_name','estimate')%in%names(d)),paste('Candidate schema for',k)); x<-d$estimate[d$dynare_name==k]; check(length(x)==1&&is.finite(x),paste('Unique candidate',k)); x }
  check(near(getval(prod,'rho_a'),.85)&&near(getval(prod,'sigma_a'),.02),'Script14 productivity unchanged')
  check(near(getval(mon,'sigma_i'),.014),'Script13 monetary scale unchanged')
  check(identical(unname(hashes),unname(tools::md5sum(paths))),'Input checksums unchanged before outputs')
  out <- 'output/estimates/script14a'; dir.create(out,recursive=TRUE,showWarnings=FALSE)
  write <- function(d,n) write.csv(d,file.path(out,n),row.names=FALSE,na='')
  write(tab,'fiscal_shock_frequency_conversion.csv'); write(cand,'fiscal_shock_candidate_pairs.csv')
  write(risk_review,'risk_premium_scale_review.csv'); write(rd,'risk_premium_residual_diagnostic_snapshot.csv')
  write(model_lines,'model_relevant_lines.csv'); write(model_inventory,'model_literal_varexo_review.csv')
  write(data.frame(file=unname(paths),md5=unname(hashes)),'input_manifest.csv')
  back <- read.csv(file.path(out,'fiscal_shock_candidate_pairs.csv'),stringsAsFactors=FALSE)
  check(nrow(back)==6&&near(back$innovation_sd_share,cand$innovation_sd_share)&&near(back$rho,cand$rho),'Fiscal candidate read-back')
  check(identical(unname(hashes),unname(tools::md5sum(paths))),'All upstream inputs unchanged after outputs')
  cat('\nSCRIPT 14a: FISCAL SHOCK RECONCILIATION COMPLETE (CONDITIONAL CANDIDATES)\n')
  print(tab[,c('process','point_rho','point_sd_share','average_rho','average_sd_share')],row.names=FALSE)
  cat('\nRISK PREMIUM: SOURCE DIAGNOSTIC (inspect units, frequency and fixed phiD)\n'); print(rd,row.names=FALSE)
  cat('\nRISK PREMIUM: ORIGINAL PARAMETER CANDIDATES\n'); print(rc,row.names=FALSE)
  cat('\nRISK PREMIUM: REVIEW (not live calibration)\n'); print(risk_review,row.names=FALSE)
  cat('\nMODEL LITERAL VAREXO STATEMENTS (manual verification still required)\n'); print(vx)
  cat('\nMODEL RELEVANT ORIGINAL LINES\n'); print(model_lines,row.names=FALSE,right=FALSE)
  cat('\nOutputs: ',normalizePath(out,winslash='/'),'\n',sep='')
  cat('No registry, Dynare, Script 99, run_all.R or upstream modifications.\n')
  cat('Next: confirm risk residual frequency/units and actual fiscal shock equations during reconciliation.\n')
})
