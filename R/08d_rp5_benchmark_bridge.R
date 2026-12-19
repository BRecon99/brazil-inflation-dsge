# Standalone audit from repository root. No live parameter writes.
raw <- "data/raw/historical_external_debt"
ed <- read.csv(file.path(raw,"IR3TED01USM156N_1968_1980.csv"))
b <- read.csv(file.path(raw,"bacha_diaz_alejandro_1982_table4_brazil_libor_spreads_1974_1980.csv"))
t <- read.csv("data/processed/world_interest_rate_quarterly.csv")
t <- subset(t,year>=1968 & year<=1980)
old <- read.csv("data/processed/paper1_marginal_external_financing_wedge_1974_1980.csv")
a <- read.csv("output/estimates/script08/rp5_annual.csv")
yr <- 1968:1980
stopifnot(identical(as.Date(ed$observation_date),seq(as.Date("1968-01-01"),by="month",length.out=156)),
          identical(t$quarter,paste0(rep(yr,each=4),"Q",1:4)),identical(b$year,1974:1980),
          identical(old$year,b$year),identical(a$year,yr),all(is.finite(ed$IR3TED01USM156N)))
f <- function(r) (1+r/100)^0.25-1
avg <- function(x,n) colMeans(matrix(x,nrow=n))
stopifnot(abs(mean(f(avg(ed$IR3TED01USM156N,3)[1:20]))-0.01787407490851)<1e-12)
tb <- avg(t$annual_percent,4)
e <- avg(ed$IR3TED01USM156N,12)
idx <- match(yr,b$year)
l <- b$libor_annual_pct[idx]
s <- b$brazil_spread_over_libor_pp[idx]
# Bacha and Diaz-Alejandro (1982), Table 4, All LDCs column
ldc <- c(1.13,1.68,1.72,1.55,1.20,0.87,0.80)[idx]
p <- l+s
h <- 91/360
x <- data.frame(year=yr,tb_pct=tb,ed_pct=e,libor_pct=l,br_pp=s,ldc_pp=ldc,
  br_minus_ldc_pp=s-ldc,loan_pct=p,libor_minus_tb_pp=l-tb,libor_minus_ed_pp=l-e,
  loan_minus_tb_pp=p-tb,loan_minus_ed_pp=p-e,br_q_bp=1e4*(f(p)-f(l)),
  loan_minus_tb_q_bp=1e4*(f(p)-f(tb)),loan_minus_ed_q_bp=1e4*(f(p)-f(e)),
  br_91d_bp=100*s*h,loan_minus_bill_91d_bp=1e4*(1+p*h/100-1/(1-tb*h/100)))
stopifnot(identical(is.na(s),yr<1974),isTRUE(all.equal(a$bacha,s)),
          max(abs(x$loan_minus_tb_q_bp[7:13]-old$rp_model_quarterly_bp))<1e-7,
          max(abs(x$loan_minus_tb_pp[7:13]-old$rp_model_annual_pp))<1e-7,
          max(abs(x$loan_minus_ed_pp[7:13]-s[7:13]-(l-e)[7:13]))<1e-10)
write.csv(round(x,8),"output/estimates/script08/rp5_benchmark_bridge.csv",
          row.names=FALSE,quote=FALSE,na="")
