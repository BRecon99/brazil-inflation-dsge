# Standalone audit from repository root. No registry or pipeline writes.
# Sources and data definitions: docs/script08_debt_gdp_reconciliation.md
x <- read.csv("data/processed/brazil_external_debt_master_1964_1980.csv")
stopifnot(identical(x$year, 1964:1980))
# World Bank NY.GDP.MKTP.CD via FRED MKTGDPBRA646NWDB (2026-07-07 vintage).
Y <- c(20963.733694975,
       22465.522884099,
       28283.323733111,
       31086.389194961,
       33930.457425261,
       37171.640818586,
       42327.664793693,
       48869.830901788,
       58434.858374870,
       83592.275862998,
       109794.519727538,
       129203.555238827,
       153168.949208207,
       176344.101401941,
       200278.646123581,
       221338.204480222,
       237393.489892637) # USD millions
# FGV Conjuntura Economica Table I, provisional 1964-66 only. Retain matched pairs.
D <- c(3101.1,3478.4,3702.4,x$serra_gross_external_debt_usd_million[4:17])
R <- c(245,484,425,x$serra_international_reserves_usd_million[4:17])
N <- D-R
stopifnot(all(Y>0), all(D>R), all(R>=0),
          all(N[4:17]==x$serra_net_external_debt_usd_million[4:17]))
B <- x$bresser1983_gross_external_debt_usd_million
V <- x$bresser1983_international_reserves_usd_million
m <- x$bresser1983_imports_usd_million
h <- x$bresser1983_import_coefficient_pct
t5 <- x$bresser1983_external_debt_to_gdp_pct
a <- data.frame(year=x$year,stock_source=ifelse(x$year<1967,"FGV_T1_provisional","Serra_T7"),
  gdp_wdi_usd_m=Y,bcb_registered_usd_m=x$bcb_registered_external_debt_usd_million,
  gross_usd_m=D,reserves_usd_m=R,net_usd_m=N,
  gross_pct=100*D/Y,reserves_pct=100*R/Y,net_pct=100*N/Y,
  bresser_t5_pct=t5,legacy_net_pct=t5*N/D,gross_if_t5_net_pct=t5*D/N,
  import_proxy_gross_pct=h*B/m,import_proxy_net_pct=h*(B-V)/m,
  bresser_t4_net_wdi_pct=100*(B-V)/Y)
keep <- x$year>=1970
err <- function(z) abs(z[keep]-t5[keep])
stopifnot(sum(keep)==11, all(err(a$net_pct)<err(a$gross_pct)),
          all(err(a$import_proxy_net_pct)<err(a$import_proxy_gross_pct)))
print(sapply(a[c("gross_pct","net_pct","import_proxy_gross_pct","import_proxy_net_pct")],
             function(z) mean(err(z))))
for (start in c(1970,1968,1967)) {
  use <- x$year>=start & x$year<=1972
  print(c(start=start,colMeans(a[use,c("gross_pct","reserves_pct","net_pct","legacy_net_pct")])))
}
# Independent reference generated separately. Check all columns, including missingness.
ref <- read.csv("output/estimates/script08/debt_gdp_reconciliation.csv")
stopifnot(identical(names(a),names(ref)),identical(a$stock_source,ref$stock_source))
for (j in setdiff(names(a),"stock_source")) {
  stopifnot(identical(is.na(a[[j]]),is.na(ref[[j]])),
            all(abs(a[[j]]-ref[[j]])<1e-7,na.rm=TRUE))
}
message("PASS: 1964-80 reference reconciliation")
