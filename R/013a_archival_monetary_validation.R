# =============================================================================
# 013a_archival_monetary_validation.R
# Paper I: Conjuntura Economica, April 1977 archival addendum
# Run from repository root AFTER Script 013. Base R only.
# No existing inputs, registry, model or Script 13 outputs are overwritten.
# =============================================================================
local({
  root <- normalizePath(getwd(), winslash="/", mustWork=TRUE)
  raw <- file.path(root,"data","raw","conjuntura_1977_04")
  basefile <- file.path(root,"data","processed","script013","monetary_policy_quarterly.csv")
  out <- file.path(root,"data","processed","script013a")
  est <- file.path(root,"output","estimates","script013a")
  check <- function(ok,msg) {
    if (!isTRUE(ok)) stop(msg,call.=FALSE)
    cat("PASS: ",msg,"\n",sep="")
  }
  read <- function(p) read.csv(p,stringsAsFactors=FALSE,check.names=FALSE,na.strings=c("","NA"))
  wr <- function(x,p) write.csv(x,p,row.names=FALSE,na="")
  check(file.exists(basefile),"Validated Script 013 quarterly file exists")
  check(file.exists(file.path(raw,"monthly_panel.csv")),"Archival monthly panel exists")
  check(file.exists(file.path(raw,"quarterly_reference.csv")),"Archival quarterly reference exists")
  rawfiles <- list.files(raw,recursive=TRUE,full.names=TRUE)
  sourcefiles <- c(basefile,rawfiles)
  hash0 <- tools::md5sum(sourcefiles)
  m <- read(file.path(raw,"monthly_panel.csv"))
  q <- read(file.path(raw,"quarterly_reference.csv"))
  old <- read(basefile)
  dates <- format(seq(as.Date("1963-12-01"),as.Date("1980-12-01"),by="month"),"%Y-%m-%d")
  keys <- paste0(rep(1964:1980,each=4),"Q",rep(1:4,17))
  check(identical(as.character(m$date),dates),"Exact monthly calendar Dec 1963-Dec 1980")
  check(identical(as.character(q$quarter),keys) && identical(as.character(old$quarter),keys),"Exact 68-quarter calendar and alignment")
  check(sum(is.finite(m$ORTN_return))==135L,"135 observed ORTN monthly returns")
  check(sum(is.finite(m$Overnight_monthly_pct))==84L,"84 direct overnight observations")
  check(sum(is.finite(m$LTN91_monthly_pct_provisional))==120L,"120 provisional LTN monthly observations")
  ann <- function(x) if(length(x)==3L && all(is.finite(x))) sum(log1p(x/100))/12 else NA_real_
  mon <- function(x) if(length(x)==3L && all(is.finite(x))) sum(log1p(x/100)) else NA_real_
  same <- function(a,b,tol=1e-10) identical(is.na(a),is.na(b)) && all(abs(a[!is.na(a)]-b[!is.na(b)])<tol)
  conv <- list(ortn_log_q=c("ORTN_return","ann"),lc_log_q=c("Letras_cambio_return","ann"),
    savings_log_q=c("Savings_return","ann"),igp_log_q=c("IGP_ann_pct_script013","ann"),
    overnight_log_q=c("Overnight_monthly_pct","mon"),ltn91_log_q_provisional=c("LTN91_monthly_pct_provisional","mon"))
  for (n in names(conv)) {
    def <- conv[[n]]
    f <- if(def[2]=="ann") ann else mon
    v <- vapply(keys,function(k) f(m[[def[1]]][m$quarter==k]),numeric(1))
    check(same(unname(v),q[[n]]),paste("Independent quarterly reconstruction",n))
    q[[n]] <- unname(v)
  }
  check(sum(is.finite(q$ortn_log_q))==45L,"45 complete ORTN quarters, no earlier backfill")
  check(sum(is.finite(q$overnight_log_q))==28L,"28 complete overnight quarters, no earlier backfill")
  check(same(q$igp_log_q,old$igp_log_q,1e-9),"IGP matches Script 013")
  check(identical(is.na(q$overnight_log_q),is.na(old$i_log_q_avg)),"Overnight missingness matches Script 013")
  dd <- abs(q$overnight_log_q-old$i_log_q_avg)
  check(max(dd,na.rm=TRUE)<0.00001,"Direct monthly overnight agrees with annualized Script 013 within rounding")
  q$ortn_then_overnight_log_q_hybrid <- ifelse(as.integer(substr(keys,1,4))<1974,q$ortn_log_q,q$overnight_log_q)
  check(sum(is.finite(q$ortn_then_overnight_log_q_hybrid))==61L,"61 hybrid quarters (instrument switch 1974Q1)")
  # Preserve old series and prefix all archival fields to avoid replacing established definitions.
  combined <- old
  for(n in setdiff(names(q),"quarter")) combined[[paste0("archive_",n)]] <- q[[n]]
  combined$archive_fx_minus_existing_log_q <- q$fx_depreciation_log_q-old$fx_log_depreciation_q
  lag1 <- function(x) c(NA_real_,head(x,-1L))
  yrs <- as.integer(substr(keys,1,4))
  windows <- list(available=c(1964,1980),pre_shock=c(1968,1972),common_1974_76=c(1974,1976),`1974_80`=c(1974,1980))
  series <- c("ortn_log_q","lc_log_q","savings_log_q","overnight_log_q","ltn91_log_q_provisional","ortn_then_overnight_log_q_hybrid")
  rows <- list()
  for(n in series) for(w in names(windows)) for(sp in c("AR1","current_IGP","lagged_IGP")) {
    a <- q[[n]]
    z <- data.frame(i=a,lag_i=lag1(a),pi=if(sp=="lagged_IGP") lag1(q$igp_log_q) else q$igp_log_q)
    range <- windows[[w]]
    take <- yrs>=range[1] & yrs<=range[2] & lag1(yrs)>=range[1]
    take[is.na(take)] <- FALSE
    z <- z[take,,drop=FALSE]
    form <- if(sp=="AR1") i~lag_i else i~lag_i+pi
    mf <- model.frame(form,data=z,na.action=na.omit)
    if(nrow(mf)<8L) next
    fit <- lm(form,data=mf)
    X <- model.matrix(fit); u <- residuals(fit); N <- nrow(X); K <- ncol(X)
    if(fit$rank!=K) next
    b <- coef(fit); rho <- unname(b["lag_i"])
    B <- solve(crossprod(X))
    V <- (N/(N-K))*B %*% crossprod(X*u) %*% B
    impact <- lr <- se <- NA_real_
    if(sp!="AR1" && abs(1-rho)>1e-8) {
      impact <- unname(b["pi"]); lr <- impact/(1-rho)
      g <- c(0,impact/(1-rho)^2,1/(1-rho))
      se <- sqrt(max(0,as.numeric(t(g)%*%V%*%g)))
    }
    rows[[length(rows)+1L]] <- data.frame(series=n,window=w,spec=sp,n=N,rho=rho,
      impact=impact,long_run=lr,HC1_delta_se=se,R_squared=summary(fit)$r.squared,
      residual_SD=summary(fit)$sigma,stationary=abs(rho)<1,
      status=if(grepl("hybrid",n)) "instrument_splice_descriptive" else if(grepl("provisional",n)) "provisional_LTN" else "descriptive_only")
  }
  reg <- do.call(rbind,rows)
  pre <- yrs>=1968 & yrs<=1972
  ss <- do.call(rbind,lapply(c("ortn_log_q","lc_log_q","savings_log_q","ltn91_log_q_provisional","igp_log_q"),function(n) {
    v <- q[[n]][pre]; v <- v[is.finite(v)]
    data.frame(series=n,n_quarters=length(v),mean_log_q=mean(v),effective_q=expm1(mean(v)))
  }))
  bss <- ss$mean_log_q[ss$series=="ortn_log_q"]
  check(abs(bss-0.05649790217308614)<1e-10,"ORTN steady-state benchmark reproduced")
  rr <- reg[reg$series=="ortn_then_overnight_log_q_hybrid" & reg$window=="available" & reg$spec=="current_IGP",,drop=FALSE]
  check(nrow(rr)==1L && rr$n==60L && abs(rr$long_run-0.4759487158680622)<1e-8,"Hybrid regression reference reproduced")
  param <- data.frame(dynare_name=c("rho_i","phi_pi","phi_y","phi_E","sigma_i"),
    estimate=c(.8,.5,0,0,.014),status="retain_script13_candidate_pending_structural_audit",
    reason=c("Hybrid conditional persistence near 0.8","Hybrid responses near 0.5; not causal",
      "Domestic quarterly activity still absent","FX regime/mapping pending",
      "Alternative residual scales are instrument dependent"))
  ov <- do.call(rbind,lapply(setdiff(series,c("overnight_log_q","ortn_then_overnight_log_q_hybrid")),function(n) {
    a <- q[[n]]; b <- q$overnight_log_q; ok <- is.finite(a)&is.finite(b)
    data.frame(series=n,n=sum(ok),correlation=cor(a[ok],b[ok]),mean_overnight_minus_comparator=mean(b[ok]-a[ok]))
  }))
  for(p in c(out,est)) dir.create(p,recursive=TRUE,showWarnings=FALSE)
  wr(q,file.path(out,"archival_quarterly.csv"))
  wr(combined,file.path(out,"monetary_policy_quarterly_augmented.csv"))
  wr(reg,file.path(est,"interest_rate_regressions.csv"))
  wr(ss,file.path(est,"pre_shock_interest_rate_benchmarks.csv"))
  wr(ov,file.path(est,"instrument_overlap.csv"))
  wr(param,file.path(est,"monetary_policy_parameters_review.csv"))
  wr(data.frame(file=names(hash0),md5=unname(hash0)),file.path(est,"input_manifest.csv"))
  check(identical(hash0,tools::md5sum(sourcefiles)),"All archival and Script 013 inputs unchanged")
  cat("\nSCRIPT 013a: ARCHIVAL MONETARY REVIEW COMPLETE\n")
  print(ss,row.names=FALSE)
  print(reg[reg$window=="available" & reg$spec!="AR1",,drop=FALSE],row.names=FALSE)
  print(ov,row.names=FALSE)
  print(param,row.names=FALSE)
  cat("\nNo live registry, Dynare, Script 13 or upstream modifications.\n")
})
