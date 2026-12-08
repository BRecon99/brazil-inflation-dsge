# Run on the Script 01 audit branch after acquiring sources.
# Independent anchor checks, not a live promotion test.
local({
  out <- "output/estimates/script01"
  check <- function(ok,msg){if(!isTRUE(ok))stop("FAIL: ",msg,call.=FALSE);cat("PASS: ",msg,"\n",sep="")}
  rd <- function(n)read.csv(file.path(out,n),stringsAsFactors=FALSE,check.names=FALSE,na.strings=c("","NA"))
  files <- c("monthly_source_panel.csv","quarterly_rate_comparison.csv","source_coverage.csv",
    "ar_model_comparison.csv","ar_coefficients_uncertainty.csv","steady_state_comparison.csv",
    "stationarity_tests.csv","leave_one_quarter_out.csv","bootstrap_intervals.csv","bootstrap_draws.csv",
    "narrative_shock_quarterly.csv","narrative_transmission_mapping.csv",
    "historical_foreign_rate_and_narrative_innovations.csv","experimental_parameter_candidates.csv",
    "input_manifest.csv","integration_gate.csv")
  check(all(file.exists(file.path(out,files))),"All audit outputs exist")
  p <- rd("quarterly_rate_comparison.csv")
  m <- rd("monthly_source_panel.csv")
  check(nrow(p)==68L&&!anyDuplicated(p$quarter)&&nrow(m)==204L&&!anyDuplicated(m$date),"Exact calendar keys")
  a <- rd("ar_coefficients_uncertainty.csv")
  a <- a[a$series=="IR3TED01USM156N__legacy"&a$window=="pre1968_72"&a$spec=="AR2_centered",,drop=FALSE]
  s <- rd("steady_state_comparison.csv")
  s <- s[s$series=="IR3TED01USM156N__legacy"&s$window=="pre1968_72",,drop=FALSE]
  z <- rd("ar_model_comparison.csv")
  z <- z[z$series=="IR3TED01USM156N__legacy"&z$window=="pre1968_72"&z$spec=="AR2_centered",,drop=FALSE]
  check(nrow(a)==2L&&nrow(s)==1L&&nrow(z)==1L&&z$n==18L,"Unique proxy anchor rows")
  check(max(abs(a$estimate[match(c("l1","l2"),a$term)]-c(1.19559166039313,-0.441941549625576)))<1e-8,
        "Independent OECD proxy AR(2) anchors reproduced")
  check(abs(s$historical_mean-0.017874074908509906)<1e-10&&
        abs(z$sd-0.002272873216288009)<1e-10,"Independent mean and innovation scale reproduced")
  check(abs(z$companion_modulus-0.6647868452561134)<1e-8,"Independent stationarity anchor reproduced")
  rr <- rd("narrative_shock_quarterly.csv")
  check(sum(is.finite(rr$original_pp))==44L&&all(is.na(rr$original_pp[p$year<1969])),
        "Original RR coverage and early missingness preserved")
  check(setequal(rr$quarter[p$year>=1969&is.na(rr$original_pp)],c("1969Q1","1971Q3","1972Q3","1972Q4")),
        "All four partially observed narrative quarters flagged")
  h <- rd("historical_foreign_rate_and_narrative_innovations.csv")
  ok <- is.finite(h$projected_policy_component)&is.finite(h$unexplained_component)
  check(any(ok)&&all(abs(h$rate_innovation[ok]-h$projected_policy_component[ok]-h$unexplained_component[ok])<1e-10),
        "Historical decomposition identity")
  check(all(is.na(h$projected_policy_component[is.na(h$rr_original_annual_decimal)])),
        "No artificial policy component for missing narrative observations")
  check(nrow(rd("bootstrap_draws.csv"))==2000L&&nrow(rd("leave_one_quarter_out.csv"))==20L,"Bootstrap and leave-one-quarter-out complete")
  c <- rd("experimental_parameter_candidates.csv")
  check(nrow(c)==7L&&!anyDuplicated(c$parameter)&&all(is.finite(c$value)),"Seven finite experimental candidates")
  print(rd("source_coverage.csv"));print(c,digits=10);print(rd("integration_gate.csv"))
  cat("\nSCRIPT 01 AUDIT VALIDATION PASSED (NOT LIVE PROMOTION)\n")
})
