# =============================================================================
# 07_alpha_mu_lambda_s_audit.R | Paper I, 1964-1980
# Standalone, read-only canonical audit; run from repository root.
# Candidate outputs only. Never promote parameters or edit Dynare/registry.
# =============================================================================
local({
  out <- 'output/estimates/script07'
  dir.create(out, recursive=TRUE, showWarnings=FALSE)
  check <- function(ok,msg) {
    if(!isTRUE(ok)) stop('FAIL: ',msg,call.=FALSE)
    cat('PASS: ',msg,'\n',sep='')
  }
  near <- function(x,y,tol=1e-10) length(x)==length(y)&&length(x)>0&&all(is.finite(x)&is.finite(y))&&max(abs(x-y))<tol
  relnear <- function(x,y,tol=1e-10) length(x)==length(y)&&length(x)>0&&all(is.finite(x)&is.finite(y))&&max(abs(x-y)/pmax(abs(y),1e-20))<tol
  rd <- function(p) read.csv(p,stringsAsFactors=FALSE,check.names=FALSE,na.strings=c('','NA'))
  wr <- function(x,n) write.csv(x,file.path(out,n),row.names=FALSE,na='')
  norm <- function(x) {
    x <- as.character(x); x[is.na(x)] <- ''
    x <- tolower(enc2utf8(x))
    x <- chartr('\u00e1\u00e0\u00e2\u00e3\u00e4\u00e9\u00e8\u00ea\u00eb\u00ed\u00ec\u00ee\u00ef\u00f3\u00f2\u00f4\u00f5\u00f6\u00fa\u00f9\u00fb\u00fc\u00e7','aaaaaeeeeiiiiooooouuuuc',x)
    trimws(gsub('[^a-z0-9]+',' ',x))
  }
  book <- 'data/raw/1_2_scn_consolidado.xls'
  src <- 'data/raw/historical_sources/miebach_marquetti_2022_tables10_12_1964_1980.csv'
  oldsrc <- 'data/raw/miebach_marquetti_2022_labor_share_1967_1972_v1.csv'
  oldannual <- 'data/processed/alpha_mu_lambda_s_annual_1967_1972.csv'
  oldcons <- 'data/processed/brazil_private_consumption_share_1967_1972.csv'
  oldtrade <- 'data/processed/trade_steady_state_annual_1967_1972.csv'
  oldlabor <- 'data/processed/brazil_labor_share_miebach_marquetti_1967_1972.csv'
  oldparams <- 'output/estimates/alpha_mu_lambda_s_parameters.csv'
  oldrob <- 'output/estimates/alpha_mu_lambda_s_robustness.csv'
  s06 <- 'output/estimates/script06'
  panelp <- file.path(s06,'paper1_trade_expenditure_oil_panel.csv')
  bridgep <- file.path(s06,'doellinger_annual_bridge_reproduction.csv')
  candp <- file.path(s06,'trade_share_candidates.csv')
  fuelp <- file.path(s06,'fuel_weight_sensitivity.csv')
  manp <- file.path(s06,'input_manifest.csv')
  axisp <- file.path(s06,'ibge_I_2_1_year_axis.csv')
  statusp <- file.path(s06,'source_status.csv')
  protected <- c(book,src,oldsrc,oldannual,oldcons,oldtrade,oldlabor,oldparams,oldrob,
    panelp,bridgep,candp,fuelp,manp,axisp,statusp,
    'R/06_trade_fuel_accounting_audit.R','R/07_alpha_mu_lambda_s.R',
    'docs/parameter_registry.csv','dynare/baseline/brazil_1964_1980_final_v1.mod')
  check(all(file.exists(protected)),paste('Required inputs available; missing:',paste(protected[!file.exists(protected)],collapse=' ')))
  hashes <- tools::md5sum(protected)
  check(requireNamespace('readxl',quietly=TRUE),'readxl available')
  man <- rd(manp)
  check(!anyDuplicated(man$path)&&all(file.exists(man$path)),'Script06 input manifest valid and accessible')
  check(identical(unname(tools::md5sum(man$path)),as.character(man$md5)),'All Script06 upstream input hashes reproduced')
  st <- rd(statusp)
  check(identical(st$status[st$component=='GDP reporting-unit reconciliation'],'STRICT_PAPER1_AND_STEADY_STATE_MATCH')&&identical(st$status[st$component=='IBGE household consumption'],'DIRECT_SOURCE_MATCH'),'Validated Script06 GDP and consumption status')

  # 1. Published labor evidence. Tables 10 and 12, DOI 10.1590/0103-6351/7434.
  # cf = factor cost; pc = consumer prices, not a price index.
  # Table 12 includes an allocated labor component of mixed income.
  h <- rd(src); l <- rd(oldsrc); lp <- rd(oldlabor)
  yrs <- 1964:1980; short <- 1967:1972
  check(identical(as.integer(h$year),yrs)&&identical(as.integer(l$year),short)&&identical(as.integer(lp$year),short),'Exact historical and original labor calendars')
  keys <- c('employee_comp_share_fc','employee_comp_share_pc','mixed_income_to_employee_comp','labor_share_adjusted_fc')
  # Independently transcribed published anchors (column order as above).
  anchor <- matrix(c(
    .45651,.40050,.39817,.5579,
    .48814,.43028,.37097,.5961,
    .48253,.41385,.37083,.5877,
    .46025,.40023,.36913,.5544,
    .45250,.38557,.36169,.5411,
    .44739,.37918,.36074,.5335,
    .40734,.34228,.36458,.4784,
    .38523,.33100,.35585,.4464,
    .39734,.34022,.36644,.4651,
    .38452,.32918,.35794,.4459,
    .37593,.32479,.35845,.4345,
    .36553,.32456,.34000,.4174,
    .39320,.34626,.38651,.4637,
    .41567,.36632,.36010,.4888,
    .39175,.34660,.36759,.4577,
    .38429,.34471,.32767,.4396,
    .38367,.34698,.35331,.4417),nrow=17,byrow=TRUE)
  check(near(as.vector(as.matrix(h[keys])),as.vector(anchor)),'All 68 published Table10/12 cells reproduced')
  check(all(as.matrix(h[keys])>0&as.matrix(h[keys])<1),'Published labor measures admissible')
  ix <- match(short,h$year)
  check(near(h$employee_comp_share_pc[ix],l$employee_comp_share_pc)&&near(h$labor_share_adjusted_fc[ix],l$labor_share_adjusted),'All original 12 labor observations agree with published tables')
  check(near(l$employee_comp_share_pc,lp$employee_comp_share_pc)&&near(l$labor_share_adjusted,lp$labor_share_adjusted),'Original raw and processed labor data agree')
  h$mixed_income_share_fc <- h$employee_comp_share_fc*h$mixed_income_to_employee_comp
  h$adjusted_fc_reconstructed <- h$employee_comp_share_fc/(1-h$mixed_income_share_fc)
  h$table12_gap <- h$adjusted_fc_reconstructed-h$labor_share_adjusted_fc
  check(all(abs(h$table12_gap[h$year<1980])<.00006),'Table12 1964-1979 allocation reproduced within published precision')
  check(near(h$table12_gap[h$year==1980],.0021336214226364),'Published 1980 Table12 reconstruction gap preserved')
  h$table12_status <- ifelse(h$year==1980,'PUBLISHED_GAP_CAUSE_UNVERIFIED','WITHIN_PUBLISHED_PRECISION')
  h$fc_over_pc_MM <- h$employee_comp_share_pc/h$employee_comp_share_fc
  h$labor_share_adjusted_pc_MM <- h$labor_share_adjusted_fc*h$fc_over_pc_MM
  # Same numerator cancels in ratio, conditional on comparable published shares.
  check(all(h$fc_over_pc_MM>0&h$fc_over_pc_MM<1),'Source-consistent conversion ratios admissible')
  check(near(h$labor_share_adjusted_pc_MM/h$fc_over_pc_MM,h$labor_share_adjusted_fc),'Labor-share conversion reversible')

  # 2. Independent IBGE valuation cross-check. Do not change historical GDP.
  a <- as.matrix(readxl::read_excel(book,sheet='I.2.1',col_names=FALSE,col_types='text',
    range=readxl::cell_limits(c(1,1),c(NA,NA)),.name_repair='minimal'))
  check(nrow(a)>=24L&&ncol(a)>=44L,'IBGE source dimensions verified')
  ax <- rd(axisp)
  check(identical(as.integer(ax$year),1947:1989)&&identical(as.integer(ax$source_column),2:44),'Validated Script06 year coordinates reused')
  check(identical(trimws(as.character(a[3,2:44])),trimws(as.character(ax$raw_header))),'IBGE original year labels and footnotes agree')
  check(identical(norm(a[c(5,8,9,11),1]),c('produto interno bruto a custo de fatores','tributos indiretos','menos subsidios','produto interno bruto')),'IBGE factor cost, taxes, subsidies and market GDP labels verified')
  cols <- ax$source_column[match(yrs,ax$year)]
  val <- function(r) suppressWarnings(as.numeric(a[r,cols]))
  h$gdp_factor_cost_IBGE <- val(5)
  h$indirect_taxes_IBGE <- val(8)
  h$subsidies_IBGE <- val(9)
  h$gdp_market_IBGE <- val(11)
  p <- rd(panelp); b <- rd(bridgep); t <- rd(oldtrade); c <- rd(oldcons); o <- rd(oldannual)
  check(identical(as.integer(p$year),yrs)&&identical(as.integer(b$year),short)&&identical(as.integer(t$year),short)&&identical(as.integer(c$year),short)&&identical(as.integer(o$year),short),'Exact Script06 and canonical Script07 calendars')
  check(relnear(h$gdp_market_IBGE,p$gdp_current),'IBGE market GDP agrees with validated Script06')
  check(all(is.finite(h$gdp_factor_cost_IBGE)&h$gdp_factor_cost_IBGE>0&h$gdp_factor_cost_IBGE<h$gdp_market_IBGE),'IBGE factor-cost GDP admissible')
  h$IBGE_valuation_gap_y <- (h$gdp_market_IBGE-h$gdp_factor_cost_IBGE-h$indirect_taxes_IBGE+h$subsidies_IBGE)/h$gdp_market_IBGE
  check(all(is.finite(h$IBGE_valuation_gap_y)),'IBGE valuation reconciliation finite; retain any published gaps')
  h$fc_over_market_IBGE <- h$gdp_factor_cost_IBGE/h$gdp_market_IBGE
  h$conversion_gap_MM_minus_IBGE <- h$fc_over_pc_MM-h$fc_over_market_IBGE
  h$labor_share_adjusted_market_IBGE_bridge <- h$labor_share_adjusted_fc*h$fc_over_market_IBGE
  check(all(h$labor_share_adjusted_pc_MM>0&h$labor_share_adjusted_market_IBGE_bridge>0),'Both conversion candidates positive')
  h$source <- 'Miebach and Marquetti (2022), Tables 10 and 12; IBGE I.2.1 rows 5,8,9,11'
  h$source_doi <- '10.1590/0103-6351/7434'
  h$frequency <- 'annual_published_estimates'
  wr(h,'labor_share_history_1964_1980.csv')

  # 3. Reproduce original calibration with validated Script06 inputs.
  for(k in c('cf_y','z_y','m_y','x_y')) check(near(b[[k]],t[[k]]),paste('Original trade bridge:',k))
  check(relnear(b$gdp_current,t$gdp_current)&&relnear(b$gdp_current,c$gdp_current),'Original trade and consumption GDP denominators agree')
  check(near(b$household_consumption_y,c$c_y)&&near(c$c_y,c$personal_consumption_current/c$gdp_current),'Observed household denominator reproduced')
  d <- h[ix,,drop=FALSE]
  d$cf_y <- b$cf_y; d$z_y <- b$z_y; d$c_y <- b$household_consumption_y
  d$alpha <- d$cf_y/d$c_y
  d$mu_legacy <- d$z_y/(d$labor_share_adjusted_fc+d$z_y)
  d$mu_MM <- d$z_y/(d$labor_share_adjusted_pc_MM+d$z_y)
  d$mu_IBGE_bridge <- d$z_y/(d$labor_share_adjusted_market_IBGE_bridge+d$z_y)
  d$mu_employee_only <- d$z_y/(d$employee_comp_share_pc+d$z_y)
  d$lambda_s_legacy_annual <- d$mu_legacy+(1-d$mu_legacy)*d$alpha
  d$lambda_s_MM_annual <- d$mu_MM+(1-d$mu_MM)*d$alpha
  check(near(d$alpha,o$alpha)&&near(d$mu_legacy,o$mu_adjusted)&&near(d$mu_employee_only,o$mu_employee_only)&&near(d$lambda_s_legacy_annual,o$lambda_s_annual),'All six annual original alpha/mu/lambda estimates reproduced')
  check(all(as.matrix(d[c('alpha','mu_legacy','mu_MM','mu_IBGE_bridge','mu_employee_only')])>0&as.matrix(d[c('alpha','mu_legacy','mu_MM','mu_IBGE_bridge','mu_employee_only')])<1),'All candidate annual parameters admissible')
  d$z_over_simplified_gross_revenue <- d$z_y/(1+d$z_y)
  wr(d,'alpha_mu_annual_reconciliation.csv')
  w <- d$year%in%1968:1972
  check(sum(w)==5L,'Five pre-oil steady-state observations')
  af <- mean(d$alpha[w]); ml <- mean(d$mu_legacy[w]); mm <- mean(d$mu_MM[w]); mi <- mean(d$mu_IBGE_bridge[w]); me <- mean(d$mu_employee_only[w])
  lam <- function(alpha,mu) mu+(1-mu)*alpha
  op <- rd(oldparams); or <- rd(oldrob)
  check(near(c(af,ml,lam(af,ml)),op$value[match(c('alpha','mu','lambda_s'),op$parameter)]),'Original three canonical estimates reproduced')
  check(near(c(af,ml,lam(af,ml)),c(.0151301777615144,.0682787275040418,.0823758359810901)),'Independent original numerical anchors')
  check(near(c(mm,lam(af,mm),mi,lam(af,mi)),c(.07924498405379823,.09317617111987034,.07978387510889484,.09370690865750925)),'Independent denominator-correction numerical anchors')
  ratio <- function(z,l) mean(z)/(mean(z)+mean(l))
  old_a <- c(af,mean(d$alpha),median(d$alpha[w]),af,af)
  old_m <- c(ml,mean(d$mu_legacy),median(d$mu_legacy[w]),me,ratio(d$z_y[w],d$labor_share_adjusted_fc[w]))
  check(nrow(or)==5L&&near(old_a,or$alpha)&&near(old_m,or$mu)&&near(lam(old_a,old_m),or$lambda_s),'All five original robustness specifications reproduced')

  # 4. Competing calibration scenarios. Preserve legacy benchmark; source-
  # consistent conversion preferred for testing, not a final firm cost share.
  scenario <- c('legacy_mean_1968_1972','legacy_include_1967','legacy_medians','employee_only','legacy_mu_ratio_of_means',
    'MM_consistent_mean_1968_1972','IBGE_cross_source_mean_1968_1972','MM_include_1967','MM_medians','MM_mu_ratio_of_means','MM_alpha_ratio_of_means')
  av <- c(old_a,af,af,mean(d$alpha),median(d$alpha[w]),af,mean(d$cf_y[w])/mean(d$c_y[w]))
  mv <- c(old_m,mm,mi,mean(d$mu_MM),median(d$mu_MM[w]),ratio(d$z_y[w],d$labor_share_adjusted_pc_MM[w]),mm)
  rob <- data.frame(scenario=scenario,alpha=av,mu=mv,lambda_s_common=lam(av,mv),
    sample=c('1968-1972','1967-1972',rep('1968-1972',5),'1967-1972',rep('1968-1972',3)),
    status=c('original_retained','legacy_robustness','legacy_robustness','employee_only_robustness','legacy_robustness',
    'preferred_conditional_candidate','cross_source_diagnostic','conditional_robustness','conditional_robustness','conditional_robustness','conditional_robustness'))
  check(all(rob$alpha>0&rob$alpha<1&rob$mu>0&rob$mu<1),'Scenario estimates admissible')
  wr(rob,'alpha_mu_lambda_s_scenarios.csv')
  candidate <- data.frame(parameter=rep(c('alpha','mu','lambda_s'),3),
    scenario=rep(c('original_retained','MM_consistent_candidate','IBGE_cross_source_diagnostic'),each=3),
    estimate=c(af,ml,lam(af,ml),af,mm,lam(af,mm),af,mi,lam(af,mi)),sample='1968-1972',
    status=rep(c('original_retained','conditional_not_promoted','diagnostic_not_promoted'),each=3))
  wr(candidate,'parameter_candidates.csv')

  # 5. Fuel module: only Z definition changes; core sees aggregate Z and P_Z.
  fuel <- rd(fuelp); sc <- rd(candp)
  get <- function(k) { v <- sc$estimate[sc$parameter==k]; check(length(v)==1L&&is.finite(v),paste('Script06 candidate:',k)); v }
  omega <- get('omega_fuel'); zy <- get('z_y'); zf <- get('z_fuel_y'); zn <- get('z_nonfuel_y')
  check(near(omega,.21432101923182997)&&near(omega,fuel$omega_fuel[fuel$status=='preferred_candidate'])&&near(c(zf,zn),c(zy*omega,zy*(1-omega))),'Approved modular fuel decomposition reproduced')
  check(near(zf+zn,zy)&&near(zy,mean(d$z_y[w])),'Fuel/nonfuel shares exhaust original Z expenditure bridge')
  fuelout <- data.frame(parameter=c('omega_fuel','z_fuel_y','z_nonfuel_y'),estimate=c(omega,zf,zn),sample='1968-1972',
    status=c('approved_architecture_weight_candidate','conditional_GDP_share','conditional_GDP_share'),
    scope='Z_composite_definition_only')
  wr(fuelout,'fuel_module_candidates.csv')
  # Common-price lambda_s is an algebraic restriction, NOT a historical causal attribution.
  dec <- rob[c('scenario','alpha','mu','lambda_s_common')]
  dec$direct_input <- dec$mu; dec$indirect_consumption <- (1-dec$mu)*dec$alpha
  dec$direct_pct_common <- 100*dec$direct_input/dec$lambda_s_common
  dec$indirect_pct_common <- 100*dec$indirect_consumption/dec$lambda_s_common
  dec$conditional_fuel_loading <- dec$mu*omega
  dec$conditional_nonfuel_loading <- dec$mu*(1-omega)
  check(near(dec$direct_input+dec$indirect_consumption,dec$lambda_s_common)&&near(dec$direct_pct_common+dec$indirect_pct_common,rep(100,nrow(dec))),'Common-price coefficient decomposition exact')
  check(near(dec$conditional_fuel_loading+dec$conditional_nonfuel_loading,dec$mu),'Fuel coefficients sum to aggregate input coefficient; diagnostic only')
  wr(dec,'marginal_cost_channel_diagnostics.csv')
  # Do not confuse alpha with a CES distribution parameter at arbitrary prices;
  # do not confuse mu with Z/GDP or Z/gross revenue. Markup diagnostic conditional
  # on two variable inputs, constant returns, and the simplified revenue bridge.
  gross <- data.frame(scenario=c('legacy','MM_consistent','IBGE_cross_source'),mu=c(ml,mm,mi))
  gross$z_y <- zy; gross$gross_output_over_GDP <- 1+zy
  gross$z_over_gross_revenue <- zy/(1+zy)
  gross$implied_markup_ratio_of_baseline_means <- gross$mu/gross$z_over_gross_revenue
  gross$status <- 'diagnostic_only_aggregate_perimeter_and_markup_unverified'
  wr(gross,'gross_output_cost_share_diagnostics.csv')

  # 6. Source/identification limits, annual wage benchmarks, audit trail.
  status <- data.frame(component=c('Miebach Marquetti Tables 10 and 12','1980 adjusted labor allocation','original calibration','MM denominator conversion','IBGE valuation cross-check','alpha CES mapping','mu firm cost perimeter','fuel decomposition','lambda_s interpretation','historical wage indexation','structural accounting'),
    status=c('PUBLISHED_CELLS_VERIFIED','PUBLISHED_VALUE_RETAINED_GAP_UNRESOLVED','REPRODUCED_NOT_PROMOTED','PREFERRED_CONDITIONAL_CANDIDATE','CROSS_SOURCE_DIAGNOSTIC','STEADY_STATE_SHARE_CONDITIONAL','STRUCTURAL_REVIEW_REQUIRED','APPROVED_MODULAR_ARCHITECTURE','COMMON_PRICE_COEFFICIENT_ONLY','LABOR_SHARE_NOT_WAGE_INDEXATION_MEASURE','MANDATORY_LEVEL_ACCOUNTING_REVIEW'))
  wr(status,'source_status.csv')
  check(identical(hashes,tools::md5sum(protected)),'Protected canonical calibration, source data, Script06 outputs, registry and model unchanged')
  wr(data.frame(path=names(hashes),md5=unname(hashes)),'input_manifest.csv')
  # Validate every generated CSV by read-back, including labels, NA and numbers.
  tables <- list('labor_share_history_1964_1980.csv'=h,'alpha_mu_annual_reconciliation.csv'=d,
    'alpha_mu_lambda_s_scenarios.csv'=rob,'parameter_candidates.csv'=candidate,'fuel_module_candidates.csv'=fuelout,
    'marginal_cost_channel_diagnostics.csv'=dec,'gross_output_cost_share_diagnostics.csv'=gross,
    'source_status.csv'=status,'input_manifest.csv'=data.frame(path=names(hashes),md5=unname(hashes)))
  for(nm in names(tables)) {
    orig <- tables[[nm]]; back <- rd(file.path(out,nm))
    check(identical(names(orig),names(back))&&nrow(orig)==nrow(back),paste('Read-back schema:',nm))
    for(k in names(orig)) {
      x <- orig[[k]]; y <- back[[k]]
      check(identical(is.na(x),is.na(y)),paste('Read-back missingness:',nm,k))
      if(is.numeric(x)) {
        ok <- !is.na(x); if(any(ok)) check(near(x[ok],y[ok]),paste('Read-back numbers:',nm,k))
      } else check(identical(as.character(x),as.character(y)),paste('Read-back labels:',nm,k))
    }
  }
  check(all(file.exists(file.path(out,names(tables)))),'All nine Script07 outputs available')
  cat('\n--- CALIBRATION CANDIDATES ---\n'); print(candidate,row.names=FALSE)
  cat('\n--- ALL SCENARIOS ---\n'); print(rob,row.names=FALSE)
  cat('\n--- LABOR SHARE AND VALUATION HISTORY ---\n')
  print(h[c('year','employee_comp_share_fc','employee_comp_share_pc','labor_share_adjusted_fc','labor_share_adjusted_pc_MM','fc_over_pc_MM','fc_over_market_IBGE','conversion_gap_MM_minus_IBGE','table12_gap','IBGE_valuation_gap_y')],row.names=FALSE)
  cat('\n--- MARGINAL COST DIAGNOSTICS ---\n'); print(dec,row.names=FALSE)
  cat('\n--- FUEL MODULE ---\n'); print(fuelout,row.names=FALSE)
  cat('\n--- SOURCE STATUS ---\n'); print(status,row.names=FALSE)
  cat('\nSCRIPT 07 CORE VALIDATION PASSED -- candidates only; no canonical promotion.\n')
})
