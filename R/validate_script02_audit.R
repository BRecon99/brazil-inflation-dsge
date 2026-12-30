# Script 02 independent validation of frozen US and new audit outputs.
local({
  p <- "output/estimates/script02"
  rd <- function(n) read.csv(file.path(p,n),stringsAsFactors=FALSE,check.names=FALSE,na.strings=c("","NA"))
  check <- function(ok,msg){if(!isTRUE(ok))stop("FAIL: ",msg,call.=FALSE);cat("PASS: ",msg,"\n",sep="")}
  req <- c("output_gap_comparison.csv","trading_partner_coverage.csv","export_weights_1968_72.csv",
    "annual_trade_coverage.csv","basket_coverage_gate.csv","ar_model_comparison.csv","ar_coefficients_uncertainty.csv",
    "stationarity_tests.csv","leave_one_quarter_out.csv","bootstrap_draws.csv","bootstrap_intervals.csv",
    "historical_foreign_output_innovations.csv","structural_demand_quarterly.csv","structural_demand_mapping.csv",
    "foreign_shock_correlations.csv","experimental_parameter_candidates.csv","integration_gate.csv","input_manifest.csv",
    "endpoint_sensitivity.csv","export_volume_validation.csv","mechanisms_literature_comparison.csv")
  check(all(file.exists(file.path(p,req))),"Audit outputs available")
  d<-rd("output_gap_comparison.csv");keys<-paste0(rep(1947:1980,each=4),"Q",rep(1:4,34))
  check(identical(d$quarter,keys),"Exact 136 quarter calendar")
  a<-rd("ar_coefficients_uncertainty.csv")
  a<-a[a$series=="US__Hamilton_1980"&a$window=="pre1968_72"&a$center=="zero"&a$spec=="AR2",,drop=FALSE]
  check(nrow(a)==2L&&max(abs(a$estimate[match(c("l1","l2"),a$term)]-c(1.2232811505183676,-.34596813736312726)))<1e-6,"Independent AR2 coefficient anchors")
  m<-rd("ar_model_comparison.csv")
  z<-m[m$series=="US__Hamilton_1980"&m$window=="pre1968_72"&m$center=="zero"&m$spec=="AR2",,drop=FALSE]
  check(nrow(z)==1L&&z$n==18L&&abs(z$sd-.012566680629371267)<1e-7&&abs(z$root_modulus-.7793786327782156)<1e-6,"Independent innovation and stationarity anchors")
  w<-rd("export_weights_1968_72.csv")
  if(nrow(w)&&any(w$eligible))check(abs(sum(w$fixed_weight)-1)<1e-10&&all(w$fixed_weight>=0),"Fixed weights normalized")
  g<-rd("basket_coverage_gate.csv")
  if(isTRUE(g$coverage_gate))check(g$share_observed_bilateral>=.7&&g$ratio_to_national_exports>=.7&&g$min_annual_national_ratio>=.6,"Prespecified coverage rules")
  h<-rd("historical_foreign_output_innovations.csv");s<-rd("structural_demand_quarterly.csv")
  check(identical(h$quarter,keys)&&identical(s$quarter,keys),"Historical output and structural calendars aligned")
  check(all(is.na(s$global_demand_24[d$year<1973])),"No pre-1973 structural backfill")
  if(any(is.finite(s$global_demand_24)))check(all(is.na(s$global_demand_24[d$year<1975])),"24-month burn-in preserved")
  check(nrow(rd("bootstrap_draws.csv"))==2000L&&nrow(rd("leave_one_quarter_out.csv"))==20L,"All bootstrap and omission diagnostics")
  c<-rd("experimental_parameter_candidates.csv")
  check(nrow(c)==3L&&!anyDuplicated(c$parameter)&&all(is.finite(c$value)),"Three finite empirical candidates (not structural promotion)")
  print(g);print(c,digits=10);print(rd("integration_gate.csv"))
  cat("SCRIPT 02 AUDIT VALIDATION PASSED -- conditional gates may remain unresolved\n")
})
