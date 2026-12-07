# =============================================================================
# 11_household_and_price_setting_parameters.R
# Paper I | Literature calibration after revised 011 | 2026-12-02
# Base R only. Run from repository root. No downloads, registry or Dynare edits.
# =============================================================================
# Seven model-facing candidates: beta, sigma, varphi, nu, theta, epsilon, gammaI.
# These are literature calibrations/restrictions, NOT new econometric estimates.
# Revised historical baseline: CPI-lag plus constant-trend price indexation.
# Unindexed and trend-only pricing are counterfactuals. Wage contracts are
# recorded separately as institutional inputs pending structural implementation.
# Growth-compatible utility, household asset returns, and positive-trend
# pricing must be derived before the parameters can be used in Dynare.
# =============================================================================
local({
  options(stringsAsFactors=FALSE, digits=12)
  out <- file.path('output','estimates')
  docs <- 'docs'
  candidates_dir <- file.path('outputs','household_price')
  check <- function(ok,msg) if (!isTRUE(ok)) stop(msg,call.=FALSE)
  close <- function(x,y,tol=1e-10) isTRUE(length(x)==1 && length(y)==1 && is.finite(x) && is.finite(y) && abs(x-y)<tol)
  read_required <- function(path,cols) {
    check(file.exists(path),paste('Missing upstream file:',path))
    d <- read.csv(path,stringsAsFactors=FALSE,check.names=FALSE,na.strings=c('','NA'),fileEncoding='UTF-8')
    check(all(cols %in% names(d)),paste('Unexpected schema:',path,'missing',paste(setdiff(cols,names(d)),collapse=', ')))
    check(nrow(d)>0,paste('Empty upstream file:',path))
    d
  }
  save_csv <- function(d,path) write.csv(d,path,row.names=FALSE,na='',fileEncoding='UTF-8')
  one <- function(d,key,id) {
    r <- d[!is.na(d[[key]]) & d[[key]]==id,,drop=FALSE]
    check(nrow(r)==1,paste('Expected exactly one row:',id))
    r
  }
  scalar <- function(d,key,id,col) {
    x <- as.numeric(one(d,key,id)[[col]])
    check(length(x)==1 && is.finite(x),paste('Nonfinite value:',id,col))
    x
  }
  ev <- function(d,id,object) {
    r <- one(d,'evidence_id',id)
    check(identical(as.character(r$object),object),paste('Unexpected evidence definition:',id))
    r
  }
  
  # 1. Read already validated 011, 03, 09 and 10 outputs ------------------------
  pp <- function(n) file.path('data','processed',paste0(n,'.csv'))
  h <- read_required(pp('household_literature_evidence'),c('evidence_id','source_id','object','value','source_frequency','conditional_quarterly_beta','verification','mapping_note','sample'))
  m <- read_required(pp('money_demand_literature_evidence'),c('evidence_id','source_id','object','value','conditional_nu_over_sigma','verification','mapping_note','sample'))
  p <- read_required(pp('price_setting_literature_evidence'),c('evidence_id','source_id','object','value','frequency','conditional_quarterly_calvo_price_nonreset','verification','mapping_note','sample'))
  s <- read_required(file.path('data','raw','household_price_literature','source_registry.csv'),c('source_id','authors','year','title','url','locator','verification'))
  queue <- read_required(pp('household_price_literature_verification_queue'),c('item','priority','status'))
  check(nrow(h)>=54 && nrow(m)>=9 && nrow(p)>=29 && nrow(s)>=27,'Run the REVISED Script 011 first (54 household, 9 money, 29 pricing and 27 sources).')
  check(!anyDuplicated(c(h$evidence_id,m$evidence_id,p$evidence_id)),'Duplicate evidence IDs')
  check(!anyDuplicated(s$source_id),'Duplicate source IDs')
  check(all(c(h$source_id,m$source_id,p$source_id) %in% s$source_id),'Missing bibliography link')
  pi_tab <- read_required(file.path(out,'Pi_ss_calibration.csv'),c('sample','Pi_ss'))
  pi_row <- one(pi_tab,'sample','1968Q1-1972Q4')
  Pi_ss <- as.numeric(pi_row$Pi_ss)
  mon <- read_required(file.path(out,'money_parameters.csv'),c('dynare_name','estimate'))
  dom <- read_required(file.path(out,'domestic_debt_parameters.csv'),c('dynare_name','estimate'))
  GammaY_ss <- scalar(mon,'dynare_name','GammaY_ss','estimate')
  mbar <- scalar(mon,'dynare_name','mbar','estimate')
  rdom_ss <- scalar(dom,'dynare_name','rdom_ss','estimate')
  check(close(Pi_ss,1.048995251092),'Script 03 baseline differs from accepted Pi_ss; review upstream')
  check(close(GammaY_ss,1.015823808392),'Script 10 trend differs from accepted GammaY_ss; review upstream')
  check(close(mbar,0.249407431889),'Script 10 mbar differs from accepted value; review upstream')
  check(close(rdom_ss,0.0101914132845,1e-8),'Script 09 rdom_ss differs from accepted value; review upstream')
  
  # 2. Literature-informed selections ------------------------------------------
  # beta is a rounded judgment, not an average of incompatible estimates.
  # H41 is annual-equivalent author recommendation; H45/H46 quarterly MIU;
  # H34 quarterly data annual-equivalent beta; H49 GM theoretical comparison.
  b41 <- ev(h,'H41','beta_annual_equivalent')
  b34 <- ev(h,'H34','beta_annual_equivalent')
  b45 <- ev(h,'H45','beta'); b46 <- ev(h,'H46','beta')
  b49 <- ev(h,'H49','beta')
  check(close(b41$conditional_quarterly_beta,0.90^(1/4)) && close(b34$conditional_quarterly_beta,0.96^(1/4)),'Annual beta conversion invalid')
  check(close(b45$value,0.9772) && close(b46$value,0.9695) && close(b49$value,0.99),'Unexpected beta evidence')
  beta <- 0.98
  sigma <- as.numeric(ev(h,'H28','inverse_IES')$value)
  varphi <- as.numeric(ev(h,'H29','inverse_Frisch')$value)
  check(close(sigma,1.30) && close(varphi,1),'Unexpected SAMBA evidence')
  nu_ratio <- as.numeric(ev(m,'M01','income_elasticity')$conditional_nu_over_sigma)
  check(close(nu_ratio,1),'Unexpected Cardoso mapping')
  nu <- sigma*nu_ratio
  costa <- ev(p,'P03','Calvo_price_nonreset')
  check(costa$frequency=='monthly' && close(costa$value,0.815),'Costa monthly hazard definition mismatch')
  theta <- as.numeric(costa$conditional_quarterly_calvo_price_nonreset)
  check(close(theta,costa$value^3),'Costa hazard conversion mismatch')
  epsilon <- as.numeric(ev(p,'P21','goods_substitution_elasticity')$value)
  check(close(epsilon,6),'Unexpected GM elasticity')
  check(beta>0 && beta<1 && sigma>0 && varphi>0 && nu>0 && theta>=0 && theta<1 && epsilon>1,'Invalid primitive calibration')
  check(close(nu,sigma),'Baseline MIU proportional-growth restriction failed')
  
  # Compact Script-99-compatible schema. Candidate status is deliberate.
  parameters <- data.frame(
    dynare_name=c('beta','sigma','varphi','nu','theta','epsilon'),
    symbol=c('beta','sigma','varphi','nu','theta','epsilon'),
    block=c('Households / preferences','Households / preferences','Households / preferences','Money demand / MIU','Price setting','Price setting'),
    estimate=c(beta,sigma,varphi,nu,theta,epsilon),
    classification=c('Calibrated','Calibrated','Calibrated','Derived','Calibrated','Calibrated'),
    sample=c('Quarterly literature benchmark','Post-1999 Brazil comparator','Post-1999 Brazil comparator','Brazil 1966Q1-1979Q4 conditional mapping','Costa 1999M07-2015M03 monthly hazard','GM theoretical benchmark'),
    method=c('Rounded literature judgment; no pooling','SAMBA posterior mean; prior-sensitive','SAMBA calibrated inverse labor elasticity','nu=sigma, unit scale elasticity conditional on C/Y and monetary aggregate','Monthly nonreset probability cubed; equivalent quarterly hazard','CES differentiated domestic goods benchmark'),
    raw_or_primary_data=rep('Revised Script 011 evidence tables and source registry',6),
    source_or_literature=c('Issler-Piqueira (2000); Alencar-Nakane (2003); Galí-Monacelli (2005)','Castro et al. (2015); Silveira (2008); Costa (2016)','Castro et al. (2015); Silveira (2008); Costa (2016)','Cardoso (1983); Galí (2008)','Costa (2016); Ascari-Sbordone (2014)','Galí-Monacelli (2005)'),
    evidence_ids=c('H41;H34;H45;H46;H49','H28;H16;H18;H50','H29;H17;H19;H51','M01;M02;M03','P03;P01;P14;P20','P21;P18;P19'),
    status=rep('CALIBRATION CANDIDATE - MODEL REVIEW REQUIRED',6),
    notes=c('Primitive quarterly subjective discount factor, not SAMBA effective beta or debt yield.',
            'Requires growth-compatible labor utility if household consumption grows and hours are stationary; no habit in historical baseline.',
            'No historical micro identification; conditional on labor utility specification.',
            'Not direct estimate of structural curvature; equal curvature preserves proportional growth under constant opportunity cost.',
            'Not identified for 1970s Brazil; conversion does not preserve all monthly dynamics; chosen jointly with epsilon and unindexed feasibility.',
            'Differentiated domestic goods, NOT Armington eta or export eta_x.'),stringsAsFactors=FALSE)
  
  # Price indexation is a literature candidate, NOT identified for the 1970s.
  # SAMBA freely-set rule: I_t=Pi_C(t-1)^gammaI * PiH_ss^(1-gammaI).
  # Common CPI/domestic steady inflation is conditional. gammaI=0 in this
  # rule is trend-only indexation, NOT unchanged nominal prices.
  gammaI <- as.numeric(ev(p,'P15','price_indexation')$value)
  gammaI_sil <- as.numeric(ev(p,'P02','price_indexation')$value)
  check(close(gammaI,0.33) && close(gammaI_sil,0.44),'Unexpected price indexation evidence')
  check(gammaI>=0 && gammaI<=1,'Invalid indexation weight')
  parameters <- rbind(parameters,data.frame(
    dynare_name='gammaI',symbol='gammaI',block='Price setting / indexation',estimate=gammaI,
    classification='Calibrated',sample='SAMBA 1999Q3-2010Q2 (modern comparator)',
    method='SAMBA lagged CPI weight; complement on constant domestic trend',
    raw_or_primary_data='Revised Script 011 evidence tables and source registry',
    source_or_literature='Castro et al. (2015); Silveira (2008)',evidence_ids='P15;P02',
    status='CALIBRATION CANDIDATE - MODEL REVIEW REQUIRED',
    notes='Modern Brazil prior, not a 1970s estimate. CPI lag, not automatically domestic price lag. Full steady-state indexation conditional on common inflation trends.',stringsAsFactors=FALSE))
  parameters$notes[parameters$dynare_name=='theta'] <- 'Keep previous candidate for controlled comparison; not a 1970s estimate. Independent monthly hazard conversion is conditional. Revisit jointly with indexation.'
  
  # 3. Price dispersion and reset price: exact conditional accounting ----------
  # P_reset/P = [(1-theta*G^(epsilon-1))/(1-theta)]^(1/(1-epsilon)),
  # D = (1-theta)*(P_reset/P)^(-epsilon)/(1-theta*G^epsilon).
  # G=PiH/Ibar; Ibar=1 for unindexed, Ibar=PiH for full trend indexation.
  # Hybrid and trend-only rules share the same steady-state indexation factor.
  # Common CPI/domestic trend is provisional.
  # Necessary conditions only, not proof of equilibrium/determinacy.
  price_diag <- function(th,ep,PiH,Ibar) {
    G <- PiH/Ibar
    q_index <- th*G^(ep-1)
    q_disp <- th*G^ep
    finite <- q_index<1 && q_disp<1 && th>=0 && th<1 && ep>1
    reset <- NA_real_; dispersion <- NA_real_
    if (finite) {
      reset <- ((1-q_index)/(1-th))^(1/(1-ep))
      dispersion <- (1-th)*reset^(-ep)/(1-q_disp)
    }
    data.frame(PiH_assumed=PiH,indexation_gross=Ibar,net_trend_factor=G,
               price_index_factor=q_index,dispersion_factor=q_disp,finite_dispersion=finite,
               reset_relative_price=reset,price_dispersion=dispersion,
               desired_gross_markup=ep/(ep-1),expected_quarterly_reset_interval=1/(1-th),
               theta_upper_bound=min(1,G^(-ep),G^(1-ep)),stringsAsFactors=FALSE)
  }
  unindexed_price <- price_diag(theta,epsilon,Pi_ss,1)
  base_price <- price_diag(theta,epsilon,Pi_ss,Pi_ss)
  check(base_price$finite_dispersion,'Proposed baseline price dispersion not finite')
  check(base_price$price_dispersion>=1-1e-10,'Invalid CES price dispersion')
  check(close(base_price$price_dispersion,1),'Indexed baseline dispersion must equal one')
  check(close(unindexed_price$price_dispersion,1.038010037,1e-8),'Unexpected unindexed counterfactual dispersion')
  check(close(price_diag(theta,epsilon,Pi_ss,Pi_ss)$price_dispersion,1),'Trend-indexation limit failed')
  check(!price_diag(0.89,6,Pi_ss,1)$finite_dispersion,'Infeasible Silveira comparator was not flagged')
  pricing <- expand.grid(theta=unique(c(theta,0.60,0.65,0.74,0.75,0.89)),epsilon=c(4,6,8,8.813,11),regime=c('unindexed','constant_trend_indexation','hybrid_indexation','zero_trend_benchmark'),stringsAsFactors=FALSE)
  price_results <- lapply(seq_len(nrow(pricing)),function(j) {
    r <- pricing[j,,drop=FALSE]
    piH <- if (r$regime=='zero_trend_benchmark') 1 else Pi_ss
    ib <- if (r$regime %in% c('constant_trend_indexation','hybrid_indexation')) piH else 1
    cbind(r,price_diag(r$theta,r$epsilon,piH,ib))
  })
  pricing <- do.call(rbind,price_results)
  pricing$role <- ifelse(pricing$regime=='hybrid_indexation' & abs(pricing$theta-theta)<1e-10 & pricing$epsilon==epsilon,'BASELINE CONDITIONAL','SENSITIVITY / DIAGNOSTIC')
  pricing$backward_indexation <- ifelse(pricing$regime=='hybrid_indexation',gammaI,0)
  # Distinct hybrid coefficients have identical steady-state dispersion; their
  # dynamics must be tested in the solved model, not in this static diagnostic.
  idx_sensitivity <- data.frame(regime=c('hybrid','hybrid','hybrid','hybrid','hybrid','trend_only','unindexed_calvo'),
                                gammaI=c(gammaI,0.08,gammaI_sil,0.57,1,0,0),
                                trend_anchor_weight=c(1-gammaI,0.92,1-gammaI_sil,0.43,0,1,0),
                                indexation_gross_ss=c(rep(Pi_ss,6),1),
                                role=c('BASELINE CANDIDATE','SAMBA lower interval','Silveira comparator','SAMBA upper interval','Full backward sensitivity','No lagged inflation feedback','No mechanical adjustment for non-resetters (not a legal freeze)'),stringsAsFactors=FALSE)
  idx_sensitivity$price_dispersion_ss <- vapply(idx_sensitivity$indexation_gross_ss,function(ib) price_diag(theta,epsilon,Pi_ss,ib)$price_dispersion,numeric(1))
  # Wage laws: separate structural inputs; NOT Calvo wage probabilities or a
  # single aggregate wage indexation estimate. Dates are monthly legal events.
  wage_rules <- data.frame(event=c('annual_contracts','1968_formula','1979_reform','1979_low_bracket','1979_middle_bracket','1979_upper_bracket','1980_amendment'),
                           effective_period=c('1965-Oct 1979','1968-06-12','1979-11','1979-11','1979-11','1979-11','1980-12-10'),
                           interval_quarters=c(4,4,2,2,2,2,NA_real_),
                           marginal_INPC_factor=c(NA_real_,NA_real_,NA_real_,1.1,1.0,0.8,NA_real_),
                           treatment=c('Annual staggered wage adjustments; pre-1968 formula differs','Previous 24 months real wages, inflation residual and productivity allowance; exact rule not reduced to scalar','Semiannual correction by occupational base date; annual collective bargaining retained','Marginal portion up to 3 minimum wages','Marginal portion above 3 through 10 minimum wages','Marginal portion above 10 minimum wages','Check original amendment before final 1980Q4 implementation'),
                           source=c('Barbosa-McNelis (1989); Gonzaga-Scandiuzi','Lei 5451/1968 arts 1-2','Lei 6708/1979 arts 1-4,10-11',rep('Lei 6708/1979 art 2',3),'Lei 6886/1980'),
                           url=c('https://doi.org/10.1093/wber/3.3.339','https://www2.camara.leg.br/legin/fed/lei/1960-1969/lei-5451-12-junho-1968-359228-publicacaooriginal-1-pl.html',rep('https://www2.camara.leg.br/legin/fed/lei/1970-1979/lei-6708-30-outubro-1979-365965-publicacaooriginal-1-pl.html',4),'https://www2.camara.leg.br/legin/fed/lei/1980-1987/lei-6886-10-dezembro-1980-356676-norma-pl.html'),
                           status=c(rep('DOCUMENTED INSTITUTION - MODEL MAPPING REQUIRED',6),'LEGAL AMENDMENT - VERIFY DETAILS'),stringsAsFactors=FALSE)
  check(close(idx_sensitivity$price_dispersion_ss[1],1),'Hybrid steady-state dispersion failed')
  check(close(idx_sensitivity$price_dispersion_ss[7],unindexed_price$price_dispersion),'Unindexed comparison failed')
  check(sum(pricing$role=='BASELINE CONDITIONAL')==1,'Nonunique pricing baseline')
  check(all(is.na(pricing$price_dispersion[!pricing$finite_dispersion])),'Invalid infeasible dispersion reporting')
  
  # 4. Household sensitivity: one-at-a-time, nu tracks sigma by default --------
  scenario <- function(label,b=beta,sig=sigma,v=varphi,ratio=1,growth=GammaY_ss) {
    # growth is a CONDITIONAL proxy for per-household consumption growth, NOT
    # an empirical estimate of it. No household return or chi_m is selected.
    nv <- sig*ratio
    R <- growth^sig/b
    I <- Pi_ss*R
    data.frame(scenario=label,beta=b,sigma=sig,varphi=v,nu=nv,nu_over_sigma=ratio,
               IES=1/sig,Frisch=1/v,eta_mc=sig/nv,consumption_growth_assumed=growth,
               beta_effective_utility=b*growth^(1-sig),Euler_discount=b*growth^(-sig),
               gross_real_household_return=R,gross_nominal_household_return=I,
               nominal_log_rate=log(I),nominal_effective_rate=I-1,
               eta_mi_log_rate=1/(nv*(I-1)),eta_mi_effective_rate=1/(nv*I*(I-1)),
               money_opportunity_cost=1-1/I,government_debt_real_return=rdom_ss,
               real_return_gap_decimal=(R-1)-rdom_ss,
               implied_beta_if_debt_is_Euler_return=growth^sig/(1+rdom_ss),
               labor_disutility_trend_exponent=1-sig,money_weight_trend_exponent=nv-sig,
               unscaled_constant_hours_compatible=close(sig,1) || close(growth,1),
               constant_money_weight_proportional_growth_compatible=close(nv,sig) || close(growth,1),
               role='CONDITIONAL DIAGNOSTIC; NOT FINAL HOUSEHOLD RETURN',stringsAsFactors=FALSE)
  }
  scenarios <- list(scenario('BASELINE proxy growth'))
  for (b in c(0.97,b41$conditional_quarterly_beta,0.99)) scenarios[[length(scenarios)+1]] <- scenario(paste0('beta_',format(b,digits=8)),b=b)
  for (sig in c(0.9,1,2.09,2.5,4.89)) scenarios[[length(scenarios)+1]] <- scenario(paste0('sigma_',sig),sig=sig)
  for (v in c(0.639,0.77,1.45,3)) scenarios[[length(scenarios)+1]] <- scenario(paste0('varphi_',v),v=v)
  for (id in c('M02','M03')) {
    ratio <- scalar(m,'evidence_id',id,'conditional_nu_over_sigma')
    scenarios[[length(scenarios)+1]] <- scenario(paste0('nu_ratio_',id,'_requires_trend_scaling'),ratio=ratio)
  }
  scenarios[[length(scenarios)+1]] <- scenario('zero_household_growth_diagnostic',growth=1)
  hh <- do.call(rbind,scenarios)
  check(all(is.finite(hh$eta_mi_log_rate) & hh$eta_mi_log_rate>0),'Invalid conditional opportunity cost')
  check(all(hh$beta>0 & hh$beta<1 & hh$sigma>0 & hh$varphi>0 & hh$nu>0),'Invalid sensitivity curvature')
  check(close(hh$eta_mc[1],1),'Unit MIU consumption elasticity failed')
  check(close(hh$gross_real_household_return[1],GammaY_ss^sigma/beta),'Euler return identity failed')
  check(!hh$unscaled_constant_hours_compatible[1],'Growth compatibility warning missing')
  base_hh <- hh[1,,drop=FALSE]
  
  # 5. Trace every selected calibration back to 011 evidence and bibliography --
  evidence <- do.call(rbind,lapply(seq_len(nrow(parameters)),function(j) {
    ids <- strsplit(parameters$evidence_ids[j],';',fixed=TRUE)[[1]]
    do.call(rbind,lapply(ids,function(id) {
      d <- if (startsWith(id,'H')) h else if (startsWith(id,'M')) m else p
      r <- one(d,'evidence_id',id); src <- one(s,'source_id',r$source_id)
      data.frame(dynare_name=parameters$dynare_name[j],evidence_id=id,source_id=r$source_id,
                 object=r$object,source_native_value=r$value,sample=r$sample,verification=r$verification,
                 mapping_note=r$mapping_note,authors=src$authors,year=src$year,title=src$title,url=src$url,locator=src$locator,
                 stringsAsFactors=FALSE)
    }))
  }))
  # 6. Dependent quantities: keep conditional vs derived vs deferred separate --
  derived <- data.frame(object=c('IES','Frisch','eta_mc','desired_gross_markup','quarterly_reset_interval','gammaI_baseline_candidate','price_dispersion_ss','reset_relative_price_ss','beta_effective_utility','gross_real_household_return','gross_nominal_household_return','eta_mi_log_rate','eta_mi_effective_rate','chi_m','kappa'),
                        value=c(1/sigma,1/varphi,sigma/nu,epsilon/(epsilon-1),1/(1-theta),gammaI,base_price$price_dispersion,base_price$reset_relative_price,base_hh$beta_effective_utility,base_hh$gross_real_household_return,base_hh$gross_nominal_household_return,base_hh$eta_mi_log_rate,base_hh$eta_mi_effective_rate,NA_real_,NA_real_),
                        role=c(rep('Derived from selected candidate',5),'Modern literature calibration, not historical estimate',rep('Conditional common domestic/CPI trend / hybrid indexation',2),rep('Conditional consumption-growth proxy, NOT live parameter',5),'Deferred: money aggregate, C normalization and household opportunity cost','Deferred: derive indexed pricing with growth and CPI lag; unindexed needs generalized positive-trend pricing'),stringsAsFactors=FALSE)
  check(all(is.na(derived$value[derived$object %in% c('chi_m','kappa')])), 'Premature dependent calibration')
  
  decisions <- data.frame(item=c('Household growth and labor','MIU growth compatibility','Household asset return and UIP','Household monetary aggregate','Positive trend pricing','Indexation history','Stock-flow normalization','Remaining calibrations','Literature gaps'),
                          status=c(rep('MODEL REVIEW REQUIRED',5),'HISTORICAL BASELINE / MODEL REVIEW REQUIRED','MODEL REVIEW REQUIRED','NEXT PARAMETER BLOCKS','DOCUMENTED LIMITATION'),
                          treatment=c('Use growth-compatible utility or explicitly trend-scaled labor disutility. Aggregate GDP growth is not established per-capita consumption growth. A possible deterministic trend Z scales labor disutility by Z^(1-sigma); derive Euler and labor FOCs consistently.',
                                      'nu=sigma permits proportional consumption and money growth with fixed money weight and constant opportunity cost. Alternative nu requires e.g. deterministic Z^(nu-sigma) money-weight scaling; not an unchanged primitive preference specification.',
                                      'Do not equate broad government real debt return with household marginal Euler return. Reconcile assets, risk premium, nominal rates and UIP; no wedge chosen here.',
                                      'mbar is M0 per quarterly GDP for government accounting. Household liquidity could differ; do not calculate chi_m without a justified money concept and normalization.',
                                      'Hybrid indexed Calvo baseline, with common CPI/domestic trend and no steady-state price dispersion. Derive reset pricing, growth-adjusted discounting, dispersion and the CPI-lag inflation equation. Unindexed counterfactual requires generalized positive-trend pricing.',
                                      'Historical baseline includes price and wage indexation; wage timing from laws (4 then 2 quarters), coverage and wage-weighted intensity unresolved. Explicitly derive staggered wage cohorts and replace flexible-wage closure. FX indexation belongs to policy block. Do not infer Calvo wage probability from fixed contract length.',
                                      'mbar uses quarterly GDP denominator; bbar and dbar use annual GDP ratios. Reconcile denominators, real versus nominal debt, and growth dilution in consolidated budget before Dynare.',
                                      'eta and eta_x, monetary rule rhoi/phiPi/phiE or revised rule, rhoa and relevant shock sizes, plus any steady-state closure parameters.',
                                      'Direct 1960-80 Calvo not established; Cardoso exact regression tables unavailable. SAMBA prior-sensitive; Costa modern frequency conversion conditional; no estimate pooled across models.'),stringsAsFactors=FALSE)
  
  # All checks above happen before writes. Script 99 remains sole registry writer.
  for (d in c(out,docs,candidates_dir)) dir.create(d,recursive=TRUE,showWarnings=FALSE)
  outputs <- list(household_price_parameters=parameters,household_price_derived_measures=derived,
                  household_preference_robustness=hh,price_setting_robustness=pricing,
                  household_price_calibration_evidence=evidence,household_price_model_review=decisions,
                  price_indexation_sensitivity=idx_sensitivity,wage_indexation_institutions=wage_rules)
  for (nm in names(outputs)) save_csv(outputs[[nm]],file.path(out,paste0(nm,'.csv')))
  lines <- c('// Script 11 literature candidates; NOT an executable complete model calibration.',
             '// Final model review required. chi_m, kappa, eta_mi and rates intentionally not assigned.',
             sprintf('%s = %.12f;',parameters$dynare_name,parameters$estimate),
             '// Hybrid price rule: CPI lag to gammaI, domestic trend to 1-gammaI. Re-derive pricing equations; do not paste into old domestic-lag NKPC unchanged.',
             '// Wage adjustment intervals recorded in wage_indexation_institutions.csv; not yet implemented in Dynare.',
             '// See household_price_model_review.csv and conditional sensitivity outputs.')
  writeLines(lines,file.path(candidates_dir,'household_price_dynare_candidates.txt'),useBytes=TRUE)
  md <- c('# Script 11: household preferences and price setting','',
          'Literature calibration, not new econometric estimation. Source evidence comes from revised 011; original definitions and limitations are retained. No registry or Dynare edits.','',
          '## Selected candidates',
          paste0('- ',parameters$dynare_name,' = ',format(parameters$estimate,digits=12,trim=TRUE),': ',parameters$method,' Evidence: ',parameters$evidence_ids,'. ',parameters$notes),'',
          '## Conditional steady-state diagnostics',
          sprintf('- Aggregate gross GDP trend: %.12f. CPI gross inflation: %.12f. M0/GDP quarterly: %.12f.',GammaY_ss,Pi_ss,mbar),
          sprintf('- Assuming consumption growth equals aggregate GDP trend, household real rate = %.6f%% quarterly, compared with government debt return %.6f%%. This is a diagnostic, not a solved return or calibrated wedge.',100*(base_hh$gross_real_household_return-1),100*rdom_ss),
          sprintf('- Hybrid baseline: gammaI %.2f; relative reset price %.6f; dispersion %.6f. Unindexed counterfactual dispersion %.6f.',gammaI,base_price$reset_relative_price,base_price$price_dispersion,unindexed_price$price_dispersion),
          '- Wage laws and interval inputs: see wage_indexation_institutions.csv. Aggregate indexation intensity, coverage, wage contract timing and transition require structural mapping.',
          '- Gross desired markup is epsilon/(epsilon-1); this is not necessarily the realized aggregate markup under trend inflation.',
          '- Household utility trend scaling is an option for review, not an implemented model. No money utility weight or generalized Phillips curve slope selected.','',
          '## Model review decisions',paste0('- **',decisions$item,'**: ',decisions$treatment),'',
          '## Source audit',
          'See household_price_calibration_evidence.csv for evidence IDs, source definitions, links and verification. Revised 011 verification queue remains unchanged. Source limitations must survive the paper write-up.','',
          '## Integration', 'Script 99 and run_all.R remain unchanged. Add this output only after the remaining blocks and model review; do not copy all diagnostic quantities into Dynare.')
  writeLines(enc2utf8(md),file.path(docs,'parameter_household_price_setting.md'),useBytes=TRUE)
  
  cat('\n============================================================\n')
  cat('SCRIPT 11: HOUSEHOLD / PRICE-SETTING CALIBRATION COMPLETE\n')
  cat('============================================================\n\n')
  cat('MODEL-FACING LITERATURE CANDIDATES (conditional on model review)\n')
  print(parameters[,c('dynare_name','estimate','classification','evidence_ids')],row.names=FALSE)
  cat('\nDERIVED AND CONDITIONAL MEASURES (not all live parameters)\n')
  print(derived,row.names=FALSE)
  cat('\nHOUSEHOLD SENSITIVITY (quarterly rates; conditional growth proxy)\n')
  print(hh[,c('scenario','beta','sigma','varphi','nu','eta_mc','gross_real_household_return','real_return_gap_decimal','constant_money_weight_proportional_growth_compatible')],row.names=FALSE)
  cat('\nUNINDEXED CALVO FEASIBILITY AT EPSILON=6\n')
  print(pricing[pricing$regime=='unindexed' & pricing$epsilon==6,c('theta','theta_upper_bound','finite_dispersion','reset_relative_price','price_dispersion')],row.names=FALSE)
  cat('\nPRICE INDEXATION SENSITIVITY (STEADY STATE ONLY)\n')
  print(idx_sensitivity,row.names=FALSE)
  cat('\nWAGE INDEXATION INSTITUTIONS (NOT LIVE CALVO PARAMETERS)\n')
  print(wage_rules[,c('event','effective_period','interval_quarters','marginal_INPC_factor','status')],row.names=FALSE)
  cat('\nMODEL REVIEW LEDGER\n')
  print(decisions[,c('item','status')],row.names=FALSE)
  cat('\nUpstream 011 verification ledger retained: ',nrow(queue),' items.\n',sep='')
  cat('\nFiles created:\n')
  for (nm in names(outputs)) cat(' - ',file.path(out,paste0(nm,'.csv')),'\n',sep='')
  cat(' - ',file.path(candidates_dir,'household_price_dynare_candidates.txt'),'\n',sep='')
  cat(' - ',file.path(docs,'parameter_household_price_setting.md'),'\n',sep='')
  cat('\nValidation checks passed. No new econometric estimates.\n')
  cat('Registry, Dynare, run_all.R and upstream scripts NOT modified.\n')
  cat('Next: trade elasticities, monetary policy, productivity/shocks, consolidation and full model review.\n')
  cat('============================================================\n')
})
