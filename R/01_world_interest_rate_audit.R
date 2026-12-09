# Script 01 audit -- USD bank-funding benchmark, centered AR(2), narrative shocks.
# Run from repository root. Standalone until the benchmark and cross-script
# mapping are verified. Never overwrites frozen Script 01, registry or Dynare.
local({
  stopifnot(file.exists("R/01_world_interest_rate.R"))
  for (p in c("sandwich","tseries"))
    if (!requireNamespace(p, quietly=TRUE)) stop("Install package: ",p)
  raw <- "data/raw/script01_audit"
  out <- "output/estimates/script01"
  dir.create(raw,recursive=TRUE,showWarnings=FALSE)
  dir.create(out,recursive=TRUE,showWarnings=FALSE)
  read <- function(p) read.csv(p,stringsAsFactors=FALSE,check.names=FALSE,
                               na.strings=c("","NA","."))
  wr <- function(x,n) write.csv(x,file.path(out,n),row.names=FALSE,na="")
  check <- function(ok,msg) {
    if (!isTRUE(ok)) stop("FAIL: ",msg,call.=FALSE)
    cat("PASS: ",msg,"\n",sep="")
  }
  protected <- c("R/01_world_interest_rate.R",
    "data/raw/TB3MS.csv","data/processed/world_interest_rate_quarterly.csv",
    "output/estimates/world_interest_rate_parameters.csv",
    "output/estimates/world_interest_rate_ar1.csv",
    "docs/parameter_registry.csv","dynare/baseline/brazil_1964_1980_final_v1.mod")
  check(all(file.exists(protected)),"Original checkpoint files available")
  hash0 <- tools::md5sum(protected)
  ids <- c("IUMAED3O","IUMAED3A","IR3TED01USM156N","rrshocks")
  paths <- setNames(file.path(raw,paste0(ids,".csv")),ids)
  boe <- function(id) paste0("https://www.bankofengland.co.uk/boeapps/database/",
    "_iadb-fromshowcolumns.asp?csv.x=yes&Datefrom=01/Jan/1964&Dateto=31/Dec/1980",
    "&SeriesCodes=",id,"&CSVF=TN&UsingCodes=Y&VPD=Y&VFD=N")
  urls <- c(IUMAED3O=boe("IUMAED3O"),IUMAED3A=boe("IUMAED3A"),
    IR3TED01USM156N="https://fred.stlouisfed.org/graph/fredgraph.csv?id=IR3TED01USM156N&cosd=1964-01-01&coed=1980-12-31",
    rrshocks=paste0("https://raw.githubusercontent.com/miguel-acosta/RomerRomer2004/",
       "05a6c7a0b976deaffe89d3542150bed2ba1e185f/output/rrshocks.csv"))
  acquire <- function(id) {
    p <- paths[[id]]
    if (file.exists(p)) return(TRUE)
    tmp <- tempfile(fileext=".csv")
    ok <- tryCatch({
      status <- utils::download.file(urls[[id]],tmp,mode="wb",method="libcurl",quiet=TRUE)
      if(status!=0 || !file.exists(tmp) || file.info(tmp)$size<30) stop("Download empty")
      tab <- read(tmp)
      if (id!="rrshocks" && !id %in% names(tab)) {
        # Explicit schema check below also handles BoE exports.
        stop("Series column absent")
      }
      if(id=="rrshocks" && !all(c("fomc","rr_original","rr_update")%in%names(tab))) stop("RR schema absent")
      file.copy(tmp,p,overwrite=FALSE)
    },error=function(e){message(id,": ",conditionMessage(e));FALSE})
    unlink(tmp)
    isTRUE(ok)
  }
  # BoE retrieval is optional; never relabel a fallback as actual LIBOR.
  availability <- setNames(vapply(ids,acquire,logical(1)),ids)
  check(availability[["IR3TED01USM156N"]],"OECD/FRED proxy snapshot available")
  check(availability[["rrshocks"]],"Pinned narrative-shock data available")
  months <- seq(as.Date("1964-01-01"),as.Date("1980-12-01"),by="month")
  keys <- paste0(rep(1964:1980,each=4),"Q",rep(1:4,17))
  qkey <- function(d) paste0(format(d,"%Y"),"Q",(as.integer(format(d,"%m"))-1L)%/%3L+1L)
  # Slash dates are source-specific, never inferred row by row:
  # frozen TB3MS is US M/D/YYYY; FRED downloads use ISO; BoE uses UK dates.
  parse_date <- function(x,id) {
    x <- trimws(as.character(x))
    ans <- as.Date(rep(NA_character_,length(x)))
    iso <- grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$",x)
    slash <- grepl("^[0-9]{1,2}/[0-9]{1,2}/[0-9]{4}$",x)
    named <- grepl("^[0-9]{1,2}[- ][A-Za-z]{3}[- ][0-9]{4}$",x)
    if(any(iso)) ans[iso] <- as.Date(x[iso],format="%Y-%m-%d")
    if(id=="TB3MS" && any(slash))
      ans[slash] <- as.Date(x[slash],format="%m/%d/%Y")
    if(id %in% c("IUMAED3O","IUMAED3A")) {
      if(any(slash)) ans[slash] <- as.Date(x[slash],format="%d/%m/%Y")
      if(any(named)) ans[named] <- as.Date(gsub("-"," ",x[named],fixed=TRUE),format="%d %b %Y")
    }
    ans
  }
  check(identical(format(parse_date(c("1/1/1964","2/1/1964","12/1/1964"),"TB3MS"),"%Y-%m-%d"),
    c("1964-01-01","1964-02-01","1964-12-01")),"US Treasury date parser regression test")
  check(identical(format(parse_date(c("1964-01-01","1964-02-01"),"IR3TED01USM156N"),"%Y-%m-%d"),
    c("1964-01-01","1964-02-01")),"FRED ISO date parser regression test")
  check(identical(format(parse_date(c("01/02/1964","29-Feb-1964"),"IUMAED3O"),"%Y-%m-%d"),
    c("1964-02-01","1964-02-29")),"BoE UK date parser regression test")
  monthly <- function(p,id) {
    x <- read(p); names(x) <- trimws(names(x))
    dcol <- intersect(c("observation_date","DATE","Date","date"),names(x))
    check(length(dcol)==1L && id%in%names(x),paste("Schema",id))
    dates <- parse_date(x[[dcol]],id)
    check(all(!is.na(dates)),paste("Dates parsed",id))
    dates <- as.Date(format(dates,"%Y-%m-01"))
    v <- suppressWarnings(as.numeric(x[[id]]))
    check(!anyDuplicated(dates),paste("No duplicate months",id))
    v <- v[match(months,dates)]
    check(all(is.na(v)|is.finite(v)&v>=0&v<100),paste("Admissible percent rates",id))
    v
  }
  old <- monthly("data/raw/TB3MS.csv","TB3MS")
  check(sum(is.finite(old))==204L,"Frozen Treasury series has 204 months")
  frozen_q <- read("data/processed/world_interest_rate_quarterly.csv")
  rebuilt_q <- as.numeric(tapply(old,qkey(months),mean))
  check(identical(as.character(frozen_q$quarter),keys) &&
        length(rebuilt_q)==68L &&
        max(abs(rebuilt_q-frozen_q$annual_percent))<1e-9,
        "Treasury calendar reproduces all 68 frozen quarterly discount quotes")
  m <- data.frame(date=months,quarter=qkey(months),TB3MS=old)
  for(id in ids[1:3]) {
    m[[id]] <- rep(NA_real_,length(months))
    if(availability[[id]]) {
      m[[id]] <- tryCatch(monthly(paths[[id]],id),error=function(e){
        message("Input rejected: ",id," ",conditionMessage(e));rep(NA_real_,length(months))
      })
    }
  }
  check(sum(is.finite(m$IR3TED01USM156N))==204L,"OECD proxy full 1964-1980 calendar")
  # Historical dollar offered rate is the preferred historical LIBOR-family
  # benchmark; confirm its contractual maturity/basis before structural use.
  qmean <- function(v) vapply(keys,function(k) {
    a <- v[m$quarter==k]; if(length(a)==3L&&all(is.finite(a))) mean(a) else NA_real_
  },numeric(1))
  transform_rate <- function(v,id,conv) {
    if(conv=="legacy") return((1+qmean(v)/100)^.25-1)
    if(id=="TB3MS") return(qmean(1/(1-v/100*91/360)-1))
    qmean(v/100*91/360)
  }
  panel <- data.frame(quarter=keys,year=rep(1964:1980,each=4))
  rates <- list()
  for(id in c("TB3MS",ids[1:3])) for(conv in c("legacy","quote_sensitivity")) {
    name <- paste(id,conv,sep="__")
    rates[[name]] <- unname(transform_rate(m[[id]],id,conv))
    panel[[name]] <- rates[[name]]
  }
  wr(m,"monthly_source_panel.csv");wr(panel,"quarterly_rate_comparison.csv")
  coverage <- data.frame(series=c("TB3MS",ids[1:3]),
    months=vapply(m[c("TB3MS",ids[1:3])],function(v) sum(is.finite(v)),integer(1)),
    baseline_quarters=vapply(c("TB3MS",ids[1:3]),function(id)
      sum(is.finite(rates[[paste0(id,"__legacy")]][panel$year%in%1968:1972])),integer(1)))
  wr(coverage,"source_coverage.csv")
  selected <- if(coverage$baseline_quarters[coverage$series=="IUMAED3O"]==20L)
    "IUMAED3O" else "IR3TED01USM156N"
  role <- if(selected=="IUMAED3O") "OFFERED_RATE_CANDIDATE_CONTRACT_MAPPING_PENDING" else
    "EURODOLLAR_PROXY_DIAGNOSTIC_NOT_LIBOR"
  # User requested historical mean as center. Centered regressions impose zero
  # intercept after centering; standard errors conditional on estimated mean.
  lagv <- function(z,j) c(rep(NA_real_,j),head(z,-j))
  design <- function(z) data.frame(y=z,l1=lagv(z,1),l2=lagv(z,2),quarter=keys)
  rootmod <- function(b) max(Mod(eigen(matrix(c(b[1],1,b[2],0),2,2),only.values=TRUE)$values))
  windows <- list(pre1968_72=c(1968,1972),pre1964_72=c(1964,1972),
                  through1978=c(1964,1978),full=c(1964,1980))
  fits <- list(); coefrows <- list(); tests <- list(); skips <- list(); steady <- list()
  for(nm in names(rates)) for(w in names(windows)) {
    v <- rates[[nm]]; range <- windows[[w]]; ii <- which(panel$year>=range[1]&panel$year<=range[2])
    if(any(!is.finite(v[ii]))) {skips[[length(skips)+1L]] <- data.frame(series=nm,window=w,reason="Incomplete quarterly window");next}
    mu <- mean(v[ii]); d <- design(v-mu)
    jj <- ii[-c(1,2)]; dd <- d[jj,,drop=FALSE]
    f1 <- lm(y~l1-1,dd);f2 <- lm(y~l1+l2-1,dd)
    f1i <- lm(y~l1,dd);f2i <- lm(y~l1+l2,dd)
    b <- unname(coef(f2)); mod <- rootmod(b)
    key <- paste(nm,w,sep="/")
    fits[[key]] <- list(fit=f2,mu=mu,ii=ii,jj=jj,dd=dd,v=v,b=b)
    steady[[length(steady)+1L]] <- data.frame(series=nm,window=w,historical_mean=mu,
      unconstrained_ar1_mean=if(abs(coef(f1i)[2])<1) mu+coef(f1i)[1]/(1-coef(f1i)[2]) else NA_real_,
      unconstrained_ar2_mean=if(rootmod(unname(coef(f2i)[2:3]))<1) mu+coef(f2i)[1]/(1-sum(coef(f2i)[2:3])) else NA_real_)
    for(spec in c("AR1_centered","AR2_centered","AR1_intercept","AR2_intercept")) {
      f <- switch(spec,AR1_centered=f1,AR2_centered=f2,AR1_intercept=f1i,AR2_intercept=f2i)
      co <- coef(f); ord <- if(grepl("AR2",spec)) 2L else 1L
      cm <- if(ord==2L) rootmod(unname(co[tail(seq_along(co),2)])) else abs(tail(co,1))
      tests[[length(tests)+1L]] <- data.frame(series=nm,window=w,spec=spec,n=nobs(f),aic=AIC(f),bic=BIC(f),
        sd=summary(f)$sigma,companion_modulus=cm,stationary=cm<1,
        residual_acf1=as.numeric(acf(resid(f),plot=FALSE,lag.max=1)$acf[2]),
        ljung_box_p=Box.test(resid(f),lag=4,type="Ljung-Box",fitdf=ord)$p.value)
      for(j in seq_along(co)) coefrows[[length(coefrows)+1L]] <- data.frame(series=nm,window=w,spec=spec,
        term=names(co)[j],estimate=unname(co[j]),ols_se=sqrt(diag(vcov(f)))[j],
        hc1_se=sqrt(diag(sandwich::vcovHC(f,type="HC1")))[j],
        nw2_se=sqrt(diag(sandwich::NeweyWest(f,lag=2,prewhite=FALSE,adjust=TRUE)))[j])
    }
  }
  wr(do.call(rbind,tests),"ar_model_comparison.csv")
  wr(do.call(rbind,coefrows),"ar_coefficients_uncertainty.csv")
  wr(do.call(rbind,steady),"steady_state_comparison.csv")
  if(length(skips)) wr(do.call(rbind,skips),"skipped_specifications.csv")
  st <- list()
  for(nm in names(rates)) for(w in names(windows)) {
    v <- rates[[nm]]; range <- windows[[w]]; v <- v[panel$year>=range[1]&panel$year<=range[2]]
    if(any(!is.finite(v))) next
    for(t in c("ADF_k1","KPSS_level")) {
      test <- tryCatch(suppressWarnings(if(t=="ADF_k1") tseries::adf.test(v,k=1) else tseries::kpss.test(v,null="Level")),error=function(e)NULL)
      st[[length(st)+1L]] <- data.frame(series=nm,window=w,test=t,
        statistic=if(is.null(test))NA_real_ else unname(test$statistic),
        p_value=if(is.null(test))NA_real_ else test$p.value,
        note="Small sample; tabulated p-value may be bounded")
    }
  }
  wr(do.call(rbind,st),"stationarity_tests.csv")
  f <- fits[[paste0(selected,"__legacy/pre1968_72")]]
  check(!is.null(f) && nobs(f$fit)==18L,"1968-1972 centered AR(2): 18 transitions")
  b <- f$b; sd0 <- summary(f$fit)$sigma
  check(all(is.finite(c(b,sd0,f$mu)))&&sd0>0&&rootmod(b)<1,"Selected AR(2) candidate stationary")
  # Delete each observed quarter AND equations using its lagged value.
  loo <- lapply(f$ii,function(k) {
    keep <- !(f$jj%in%c(k,k+1L,k+2L))
    h <- lm(y~l1+l2-1,f$dd[keep,,drop=FALSE]); a <- unname(coef(h))
    data.frame(omitted=keys[k],n=nobs(h),rho1=a[1],rho2=a[2],root_modulus=rootmod(a))
  })
  wr(do.call(rbind,loo),"leave_one_quarter_out.csv")
  # Conditional residual bootstrap; re-estimate the historical mean in each draw.
  # Keep nonstationary estimates in the reported distribution, do not trim them.
  set.seed(19681972)
  B <- 2000L; n <- length(f$ii); e <- resid(f$fit)-mean(resid(f$fit))
  boot <- replicate(B,{
    z <- f$v[f$ii]-f$mu
    for(t in 3:n) z[t] <- b[1]*z[t-1]+b[2]*z[t-2]+sample(e,1)
    y <- z+f$mu; mu <- mean(y); z <- y-mu
    h <- lm(z[3:n]~z[2:(n-1)]+z[1:(n-2)]-1); a <- unname(coef(h))
    c(rho1=a[1],rho2=a[2],mean=mu,sd=summary(h)$sigma,root_modulus=rootmod(a))
  })
  boot <- as.data.frame(t(boot));wr(boot,"bootstrap_draws.csv")
  wr(data.frame(term=names(boot),lower=vapply(boot,quantile,numeric(1),probs=.025),
    median=vapply(boot,median,numeric(1)),upper=vapply(boot,quantile,numeric(1),probs=.975),
    stationary_fraction=mean(boot$root_modulus<1)),"bootstrap_intervals.csv")
  # Original RR shock per FOMC meeting in annual target-rate percentage points.
  # No unobserved meeting shocks are set to zero. Original and updated separate.
  rr <- read(paths[["rrshocks"]]); dates <- as.Date(rr$fomc)
  check(all(!is.na(dates))&&!anyDuplicated(dates),"Narrative meeting dates valid")
  rr$quarter <- qkey(dates)
  rrq <- do.call(rbind,lapply(keys,function(k) {
    x <- rr[rr$quarter==k,,drop=FALSE]
    a <- as.numeric(x$rr_original); u <- as.numeric(x$rr_update)
    data.frame(quarter=k,meetings=nrow(x),original_observed=sum(is.finite(a)),
      updated_observed=sum(is.finite(u)),original_pp=if(length(a)&&all(is.finite(a)))sum(a) else NA_real_,
      updated_pp=if(length(u)&&all(is.finite(u)))sum(u) else NA_real_,
      observed_only_original_pp=if(any(is.finite(a)))sum(a[is.finite(a)]) else NA_real_)
  }))
  check(all(is.na(rrq$original_pp[panel$year<1969])),"Pre-1969 narrative shocks missing, not zero")
  check(sum(is.finite(rrq$original_pp))==44L,"Original narrative coverage: 44 complete quarters of 1969-1980")
  wr(rrq,"narrative_shock_quarterly.csv")
  hist <- design(f$v-f$mu); hist$rate <- f$v
  hist$rate_innovation <- hist$y-b[1]*hist$l1-b[2]*hist$l2
  hist$rr_original_annual_decimal <- rrq$original_pp/100
  hist$rr_updated_annual_decimal <- rrq$updated_pp/100
  # Contemporaneous projection is a transmission estimate under conditional
  # exogeneity, not proof of structural identification. Full-period and
  # pre-shock sensitivities, with original/updated narrative series separately.
  maps <- list()
  for(w in names(windows)) for(s in c("original","updated")) {
    rng <- windows[[w]]
    x <- hist; x$mp <- x[[paste0("rr_",s,"_annual_decimal")]]
    x <- x[panel$year>=rng[1]&panel$year<=rng[2],,drop=FALSE]
    x <- x[complete.cases(x[c("rate_innovation","mp")]),,drop=FALSE]
    if(nrow(x)<10L||sd(x$mp)==0) next
    h <- lm(rate_innovation~mp,x)
    maps[[length(maps)+1L]] <- data.frame(window=w,shock=s,n=nobs(h),
      intercept=unname(coef(h)[1]),loading=unname(coef(h)[2]),
      hc1_se=sqrt(diag(sandwich::vcovHC(h,type="HC1")))[2],
      residual_sd=summary(h)$sigma,narrative_sd=sd(x$mp),r2=summary(h)$r.squared)
  }
  mapping <- do.call(rbind,maps);check(!is.null(mapping),"Narrative transmission projections estimable")
  wr(mapping,"narrative_transmission_mapping.csv")
  h <- mapping[mapping$window=="full"&mapping$shock=="original",,drop=FALSE]
  check(nrow(h)==1L,"Unique full-period original narrative projection")
  hist$projected_policy_component <- h$loading*hist$rr_original_annual_decimal
  hist$unexplained_component <- hist$rate_innovation-hist$projected_policy_component
  ok <- is.finite(hist$unexplained_component)
  check(all(abs(hist$projected_policy_component[ok]+hist$unexplained_component[ok]-hist$rate_innovation[ok])<1e-12),
        "Historical decomposition adds up on matched observations")
  wr(hist,"historical_foreign_rate_and_narrative_innovations.csv")
  cand <- data.frame(parameter=c("rhoiw","rhoiw2","i_star_nominal_ss","sigma_eps_iw_total","beta_usmp","sigma_usmp","sigma_eps_iw_conditional"),
    value=c(b,f$mu,sd0,h$loading,h$narrative_sd,h$residual_sd),
    source=selected,status=role,sample=c(rep("1968Q1-1972Q4",4),rep("1969-1980 complete narrative quarters",3)),
    units=c("dimensionless","dimensionless","quarterly nominal decimal","quarterly nominal decimal","quarterly rate per annual decimal narrative shock","annual target rate decimal","quarterly rate decimal"))
  wr(cand,"experimental_parameter_candidates.csv")
  wr(data.frame(series=ids,url=unname(urls),path=unname(paths),available=unname(availability),
    md5=vapply(paths,function(p)if(file.exists(p))unname(tools::md5sum(p))else NA_character_,character(1))),"input_manifest.csv")
  wr(data.frame(item=c("Benchmark","Quote convention","Lag order","Historical mean","Narrative identification","Script 08","Script 99 and Dynare"),
    decision=c(role,"User-selected legacy effective annual assumption; simple ACT/360 comparison",
      "Centered AR(2)","1968-1972 arithmetic mean","Original RR complete quarters; projection conditional on exogeneity",
      "Rebase contractual spread and benchmark basis before promotion",
      "Frozen pending verified offered-rate source and accounting/identification audit")),"integration_gate.csv")
  check(identical(hash0,tools::md5sum(protected)),"Original estimates, registry and Dynare untouched")
  print(coverage); print(cand,digits=10); print(mapping,digits=7)
  cat("SCRIPT 01 AUDIT DIAGNOSTICS COMPLETE -- ",role,"\n",sep="")
  cat("LIVE PROMOTION NOT PERFORMED: inspect integration_gate.csv and source coverage.\n")
})
