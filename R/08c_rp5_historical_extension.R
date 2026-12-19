# Standalone audit. Run from repository root after 008 and 08b.
raw <- "data/raw/historical_external_debt"
out <- "output/estimates/script08"
a <- read.csv(file.path(raw, "rp5_annual_inputs.csv"))
q <- read.csv(file.path(raw, "rp5_quarterly_inputs.csv"))
m <- read.csv("data/processed/brazil_external_debt_master_1964_1980.csv")
d <- read.csv(file.path(out, "debt_gdp_reconciliation.csv"))
stopifnot(identical(a$year, 1967:1980), !anyDuplicated(d$year), !anyDuplicated(m$year),
          all(q$year == rep(1969:1980, each=4)), nrow(q)==48,
          all(q$quarter == rep(1:4,12)), !anyNA(q$ca_usd_m))
m <- m[match(a$year,m$year),]
d <- d[match(a$year,d$year),]
stopifnot(all(a$gross-a$res==a$net), all(a$res>0), all(a$exports>0),
          all(a$service>0), all(a$gdp_wdi>0),
          all(abs(a$gdp_wdi-d$gdp_wdi_usd_m)<1e-6),
          all(a$gross==d$gross_usd_m), all(a$res==d$reserves_usd_m),
          all(a$net==d$net_usd_m),
          all(a$gross==m$serra_gross_external_debt_usd_million),
          all(a$res==m$serra_international_reserves_usd_million),
          all(a$net==m$serra_net_external_debt_usd_million),
          all(a$cad==m$serra_current_account_deficit_usd_million),
          all(a$interest==m$serra_net_interest_payments_usd_million),
          all(a$service==m$serra_debt_service_usd_million),
          all(a$exports==m$bresser1983_exports_usd_million),
          all(a$imports==m$bresser1983_imports_usd_million),
          all(a$tb==m$bresser1983_trade_balance_usd_million),
          all(-a$cad_bresser==m$bresser1983_current_account_balance_usd_million),
          identical(which(!is.na(a$bacha)),8:14),
          all(a$af[2:7]==1), all(a$splice[2:7]==a$af[2:7]),
          all(a$splice[8:14]==a$bacha[8:14]),
          identical(which(!is.na(q$spread_all)),22:42),
          identical(which(!is.na(q$gross)),8:48),
          all(q$gross[seq(8,48,4)]==m$bcb_registered_external_debt_usd_million[4:14]))
lag1 <- function(x) c(NA,head(x,-1))
g <- a$gdp_wdi[match(q$year-1,a$year)]
flow <- as.numeric(stats::filter(q$ca_usd_m,rep(1,4),sides=1))
Q <- with(q,data.frame(year,quarter,post79=as.integer(year>=1979),
  ca_usd_m,gross_registered_usd_m=gross,ca_4q_usd_m=flow,
  gross_prior_gdp_pct=100*gross/g,ca_4q_prior_gdp_pct=100*flow/g,
  spread63,spread4131,spread_all,alt_pp=ifelse(year==1978 & quarter==3,1.48,spread_all)))
oecd <- c(NA,NA,flow[seq(4,48,4)])
A <- with(a,data.frame(year,post79=as.integer(year>=1979),
  gross_pct=100*gross/gdp_wdi,reserves_pct=100*res/gdp_wdi,
  net_pct=100*net/gdp_wdi,ca_pct=-100*cad/gdp_wdi,log_gross_res=log(gross/res),
  service_exports_pct=100*service/exports,reserves_service=res/service,
  delta_res_usd_m=res-lag1(res),ca_serra_usd_m=-cad,ca_bresser_usd_m=-cad_bresser,
  ca_oecd_usd_m=oecd,oecd_minus_serra_usd_m=oecd+cad,
  bacha,sachs,af,splice,splice_sachs,fgv_nonfinancial,effective))
for (v in names(A)[3:7]) A[[paste0("lag_",v)]] <- lag1(A[[v]])
A <- A[-1,]
stopifnot(all(complete.cases(A[,c(3:7,22:26)])),sum(!is.na(A$bacha))==7,
          sum(!is.na(A$splice))==13, sum(Q$post79[!is.na(Q$spread_all)])==2,
          A$oecd_minus_serra_usd_m[A$year==1977]==-1012)
emit <- function(x,name) {
  x[] <- lapply(x, function(z) round(z,8))
  write.csv(x,file.path(out,name),quote=FALSE,row.names=FALSE,na="")
}
emit(A,"rp5_annual.csv")
emit(Q,"rp5_quarterly.csv")
