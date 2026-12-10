# Script 02 audit: fixed export weights, Hamilton forecast errors, AR(2)
# Separate research experiment; canonical files are deliberately protected.
local({
  for(p in c("sandwich","tseries")) if(!requireNamespace(p,quietly=TRUE)) stop("Install ",p)
  raw <- "data/raw/script02_audit"; out <- "output/estimates/script02"
  dir.create(raw,recursive=TRUE,showWarnings=FALSE);dir.create(out,recursive=TRUE,showWarnings=FALSE)
  rd <- function(p) read.csv(p,stringsAsFactors=FALSE,check.names=FALSE,na.strings=c("","NA","."))
  wr <- function(x,n) write.csv(x,file.path(out,n),row.names=FALSE,na="")
  check <- function(ok,msg) {if(!isTRUE(ok))stop("FAIL: ",msg,call.=FALSE);cat("PASS: ",msg,"\n",sep="")}
  protected <- c("R/02_foreign_output.R","data/raw/GDPC1.csv","data/processed/foreign_output_gap_quarterly.csv",
    "output/estimates/foreign_output_ar1.csv","output/estimates/foreign_output_parameters.csv",
    "docs/parameter_registry.csv","dynare/baseline/brazil_1964_1980_final_v1.mod")
  check(all(file.exists(protected)),"Frozen checkpoint files exist"); hashes <- tools::md5sum(protected)
  dates <- seq(as.Date("1947-01-01"),as.Date("1980-10-01"),by="quarter")
  qkey <- function(d) paste0(format(d,"%Y"),"Q",(as.integer(format(d,"%m"))-1L)%/%3L+1L)
  keys <- qkey(dates); year <- as.integer(format(dates,"%Y")); N <- length(keys)
  lagv <- function(x,k) c(rep(NA_real_,k),head(x,-k))
  manifest <- data.frame(id=character(),url=character(),path=character(),available=logical(),md5=character())
  note <- function(id,url,p) {
    manifest <<- rbind(manifest,data.frame(id=id,url=url,path=p,available=file.exists(p),
      md5=if(file.exists(p))unname(tools::md5sum(p))else NA_character_))
  }
  get <- function(id,url,p,valid=function(x) file.info(x)$size>50) {
    if(!file.exists(p)) {
      tmp <- tempfile()
      ok <- tryCatch({
        status <- utils::download.file(url,tmp,mode="wb",method="libcurl",quiet=TRUE)
        status==0&&file.exists(tmp)&&isTRUE(valid(tmp))
      },error=function(e){message(id,": ",conditionMessage(e));FALSE})
      if(ok) file.copy(tmp,p,overwrite=FALSE)
      unlink(tmp)
    }
    note(id,url,p);file.exists(p)
  }
  read_gdp <- function(p,id,us=FALSE) {
    z <- rd(p); dc <- intersect(c("observation_date","DATE","date"),names(z))
    stopifnot(length(dc)==1L,id%in%names(z))
    d <- as.Date(z[[dc]],format=if(us)"%m/%d/%Y"else "%Y-%m-%d")
    stopifnot(all(!is.na(d)),!anyDuplicated(qkey(d)),
      all(as.integer(format(d,"%m"))%in%c(1,4,7,10)),all(format(d,"%d")=="01"))
    v <- suppressWarnings(as.numeric(z[[id]]));stopifnot(all(is.na(v)|is.finite(v)&v>0))
    v[match(keys,qkey(d))]
  }
  us <- read_gdp("data/raw/GDPC1.csv","GDPC1",TRUE)
  check(length(us)==136L&&all(is.finite(us)&us>0),"Exact 1947Q1-1980Q4 US GDP calendar")
  note("GDPC1","https://fred.stlouisfed.org/series/GDPC1","data/raw/GDPC1.csv")
  # Official COW archive: flow1 = imports of country1 from country2,
  # so when Brazil is country2 use flow1; when Brazil is country1 use flow2.
  # Missing negative sentinels are never zeros. National export totals are separate.
  cow_url <- "https://correlatesofwar.org/wp-content/uploads/COW_Trade_4.0.zip"
  cow <- file.path(raw,"COW_Trade_4.0.zip")
  get("COW_v4",cow_url,cow,function(p) {
    x <- tryCatch(unzip(p,list=TRUE),error=function(e)NULL)
    !is.null(x)&&any(grepl("Dyadic.*\\.csv$",x$Name,ignore.case=TRUE))
  })
  # Country codes: historical West Germany 260; modern Germany is NOT
  # automatically spliced to it. Later-start series tested for coverage only.
  partners <- data.frame(ccode=c(2,20,200,220,740,325,210,225,900,260),
    country=c("United States","Canada","United Kingdom","France","Japan","Italy","Netherlands","Switzerland","Australia","West Germany"),
    series=c("GDPC1","NAEXKP01CAQ661S","NAEXKP01GBQ661S","NAEXKP01FRQ661S","NAEXKP01JPQ661S",
      "NAEXKP01ITQ661S","NAEXKP01NLQ661S","NAEXKP01CHQ661S","NAEXKP01AUQ661S","NAEXKP01DEQ661S"),
    historical_entity_ok=c(rep(TRUE,9),FALSE),stringsAsFactors=FALSE)
  levels <- list("2"=us)
  for(i in seq_len(nrow(partners))[-1]) {
    id <- partners$series[i]; p <- file.path(raw,paste0(id,".csv"))
    url <- paste0("https://fred.stlouisfed.org/graph/fredgraph.csv?id=",id,"&cosd=1947-01-01&coed=1980-12-31")
    v <- rep(NA_real_,N)
    if(get(id,url,p,function(x)id%in%names(rd(x)))) {
      v <- tryCatch(read_gdp(p,id),error=function(e){message(id," rejected: ",conditionMessage(e));rep(NA_real_,N)})
    }
    levels[[as.character(partners$ccode[i])]] <- v
  }
  # Optional genuinely quarterly source supplement, manually sourced and
  # documented. Never interpolate annual GDP; never replace US frozen series.
  supplemental <- file.path(raw,"partner_gdp_quarterly.csv")
  if(file.exists(supplemental)) {
    note("supplemental_GDP","user-supplied historical quarterly GDP; see source column",supplemental)
    g <- rd(supplemental)
    check(all(c("ccode","quarter","real_gdp","source")%in%names(g)),"Supplement schema")
    check(!anyDuplicated(paste(g$ccode,g$quarter))&&all(g$quarter%in%keys)&&
      all(is.finite(g$real_gdp)&g$real_gdp>0)&&all(!is.na(g$source)&nzchar(g$source)),
      "Supplement unique, positive, provenance present")
    check(!any(g$ccode==2),"Supplement does not overwrite frozen US GDP")
    for(cc in unique(g$ccode)) {
      a <- g[g$ccode==cc,,drop=FALSE]
      levels[[as.character(cc)]] <- a$real_gdp[match(keys,a$quarter)]
      ix <- match(cc,partners$ccode)
      if(is.na(ix)) partners <- rbind(partners,data.frame(ccode=cc,country=paste("COW",cc),series="supplement",historical_entity_ok=TRUE))
      else {partners$series[ix]<-"supplement";partners$historical_entity_ok[ix]<-TRUE}
    }
  }
  # Fixed panel, no changing weights as GDP becomes available. 1961 start
  # provides 11 quarters of lag history by 1964. A shorter-than-US window is
  # explicitly recorded. Germany proxy excluded without West-German evidence.
  common <- year>=1961; baseline <- year%in%1968:1972; paper <- year>=1964
  partners$n_quarters <- vapply(partners$ccode,function(cc)sum(is.finite(levels[[as.character(cc)]])),integer(1))
  partners$eligible <- vapply(partners$ccode,function(cc)all(is.finite(levels[[as.character(cc)]][common])),logical(1))&partners$historical_entity_ok
  partners$first <- vapply(partners$ccode,function(cc){i<-which(is.finite(levels[[as.character(cc)]]));if(length(i))keys[min(i)]else NA_character_},character(1))
  weighted <- rep(NA_real_,N); weighted_alt <- weighted
  trade_ok <- FALSE; coverage <- NA_real_; coverage_alt <- NA_real_; national_ratio <- NA_real_; min_year_coverage <- NA_real_
  trade_status <- if(file.exists(cow))"COW_ARCHIVE_IMPORT_BLOCKED"else "COW_DATA_UNAVAILABLE"; weights <- data.frame(ccode=integer(),exports_usd_m=double(),observed_years=integer(),eligible=logical(),fixed_weight=double())
  annual <- data.frame(year=1968:1972,national_exports=NA_real_,observed_bilateral=NA_real_,included_bilateral=NA_real_,bilateral_share=NA_real_,national_share=NA_real_)
  if(file.exists(cow)) {
    res <- tryCatch({
      zip <- unzip(cow,list=TRUE)
      wr(zip,"cow_archive_inventory.csv")
      # Select actual documented v4 files, excluding macOS resource forks,
      # hidden entries and supplementary tables. Never choose an arbitrary match.
      valid_member <- !grepl("(^|/)(__MACOSX|\\._[^/]*)(/|$)",zip$Name) & zip$Length>0
      candidates <- zip$Name[valid_member]
      dn <- candidates[tolower(basename(candidates))=="dyadic_cow_4.0.csv"]
      nn <- candidates[tolower(basename(candidates))=="national_cow_4.0.csv"]
      # read.csv may seek backwards while reading a header. ZIP connections
      # do not support seek; extract only verified members to a temporary
      # directory, read regular files, and clean up even if parsing fails.
      read_members <- function(members,headers_only=FALSE) {
        stopifnot(length(members)>0L,all(members%in%candidates),
          !any(grepl("(^|/)[.][.](/|$)|^/|^[A-Za-z]:|\\\\",members)))
        tmp<-tempfile("cow_");dir.create(tmp)
        on.exit(unlink(tmp,recursive=TRUE),add=TRUE)
        unzip(cow,files=members,exdir=tmp)
        paths<-file.path(tmp,members)
        stopifnot(all(file.exists(paths)),
          all(file.info(paths)$size==zip$Length[match(members,zip$Name)]))
        lapply(paths,function(p){
          if(headers_only)return(tryCatch(tolower(trimws(names(read.csv(p,nrows=0,check.names=FALSE)))),error=function(e)character()))
          read.csv(p,stringsAsFactors=FALSE,check.names=FALSE,na.strings=c("","NA","."))
        })
      }
      if(length(dn)!=1L||length(nn)!=1L) {
        csv <- candidates[grepl("\\.csv$",candidates,ignore.case=TRUE)]
        headers <- read_members(csv,headers_only=TRUE)
        dn <- csv[vapply(headers,function(h)all(c("ccode1","ccode2","year","flow1","flow2")%in%h),logical(1))]
        nn <- csv[vapply(headers,function(h)all(c("ccode","year","exports")%in%h)&&!"ccode1"%in%h,logical(1))]
      }
      if(length(dn)!=1L||length(nn)!=1L)stop("Ambiguous master tables: dyadic=",paste(dn,collapse=";"),
        "; national=",paste(nn,collapse=";"),". See cow_archive_inventory.csv")
      wr(data.frame(role=c("dyadic","national"),member=c(dn,nn)),"cow_selected_members.csv")
      tables<-read_members(c(dn,nn))
      d<-tables[[1]];nat<-tables[[2]]
      check(nrow(d)>0L&&nrow(nat)>0L,"COW master tables extracted and read from regular files")
      names(d)<-tolower(trimws(names(d)));names(nat)<-tolower(trimws(names(nat)))
      stopifnot(all(c("ccode1","ccode2","year","flow1","flow2")%in%names(d)),all(c("ccode","year","exports")%in%names(nat)))
      d <- d[d$year%in%1964:1972&(d$ccode1==140|d$ccode2==140),,drop=FALSE]
      f <- ifelse(d$ccode1==140,d$flow2,d$flow1);f[!is.finite(f)|f<0]<-NA_real_
      tr <- data.frame(ccode=ifelse(d$ccode1==140,d$ccode2,d$ccode1),year=d$year,exports=f)
      stopifnot(nrow(tr)>0,!anyDuplicated(paste(tr$ccode,tr$year)))
      nat <- nat[nat$ccode==140&nat$year%in%1964:1972,,drop=FALSE]
      stopifnot(!anyDuplicated(nat$year))
      eligible <- partners$ccode[partners$eligible]
      get_weights <- function(yrs) {
        tt<-tr[tr$year%in%yrs,,drop=FALSE]
        a<-do.call(rbind,lapply(sort(unique(tt$ccode)),function(cc){
          x<-tt[tt$ccode==cc,,drop=FALSE];n<-sum(is.finite(x$exports))
          data.frame(ccode=cc,exports_usd_m=if(n)sum(x$exports,na.rm=TRUE)else NA_real_,
            observed_years=n,eligible=cc%in%eligible&&n==length(yrs))
        }))
        a$eligible<-a$eligible&is.finite(a$exports_usd_m)&a$exports_usd_m>0
        den<-sum(a$exports_usd_m,na.rm=TRUE);inc<-sum(a$exports_usd_m[a$eligible])
        a$fixed_weight<-if(inc>0)ifelse(a$eligible,a$exports_usd_m/inc,0)else 0
        yy<-do.call(rbind,lapply(yrs,function(y) {
          x<-tt[tt$year==y,,drop=FALSE];nv<-nat$exports[match(y,nat$year)]
          total<-sum(x$exports,na.rm=TRUE);incl<-sum(x$exports[x$ccode%in%a$ccode[a$eligible]],na.rm=TRUE)
          data.frame(year=y,national_exports=nv,observed_bilateral=total,included_bilateral=incl,
            bilateral_share=if(total>0)incl/total else NA_real_,
            national_share=if(length(nv)==1&&is.finite(nv)&&nv>0)incl/nv else NA_real_)
        }))
        list(a=a,year=yy,share=if(den>0)inc/den else NA_real_)
      }
      w <- get_weights(1968:1972); w0 <- get_weights(1964:1967)
      index <- function(w) {
        a <- w$a[w$a$eligible,,drop=FALSE];v<-rep(NA_real_,N)
        if(nrow(a)>0) {
          M<-sapply(a$ccode,function(cc)log(levels[[as.character(cc)]]))
          if(is.null(dim(M)))M<-matrix(M,ncol=1)
          # Geometric index normalized at 1968Q1. No averaging currency levels.
          M<-sweep(M,2,M[match("1968Q1",keys),],"-")
          v[common]<-as.numeric(M[common,,drop=FALSE]%*%a$fixed_weight)
        }
        v
      }
      list(w=w,w0=w0,index=index(w),index0=index(w0),tr=tr)
    },error=function(e){message("COW construction blocked: ",conditionMessage(e));NULL})
    if(!is.null(res)) {
      weights<-res$w$a;annual<-res$w$year;weighted<-res$index;weighted_alt<-res$index0
      coverage<-res$w$share;coverage_alt<-res$w0$share
      national_ratio<-sum(annual$included_bilateral)/sum(annual$national_exports)
      min_year_coverage<-if(all(is.finite(annual$national_share)))min(annual$national_share)else NA_real_
      # Prespecified engineering gates, not statistical proof of representativeness.
      trade_ok<-isTRUE(sum(weights$eligible)>=2&&coverage>=.70&&coverage_alt>=.60&&
        national_ratio>=.70&&national_ratio<=1.15&&min_year_coverage>=.60&&
        all(annual$national_exports>0)&&all(is.finite(weighted[common])))
      trade_status<-if(trade_ok)"COVERAGE_GATE_PASS_REVIEW_EXPORT_VALIDATION"else "PARTIAL_BASKET_COVERAGE_GATE_FAIL"
      wr(res$tr,"bilateral_trade_observations.csv");wr(res$w0$a,"export_weights_1964_67.csv")
      if(any(weights$eligible))check(abs(sum(weights$fixed_weight)-1)<1e-10,"Included fixed weights sum to one")
    }
  }
  wr(partners,"trading_partner_coverage.csv");wr(weights,"export_weights_1968_72.csv")
  wr(annual,"annual_trade_coverage.csv")
  wr(data.frame(status=trade_status,share_observed_bilateral=coverage,share_early_weights=coverage_alt,
    ratio_to_national_exports=national_ratio,min_annual_national_ratio=min_year_coverage,
    coverage_gate=trade_ok),"basket_coverage_gate.csv")
  # Cycle methods: preserve missing prefix and refuse internal gaps.
  contiguous <- function(z) {i<-which(is.finite(z));if(length(i)<24L||any(diff(i)!=1L))return(integer());i}
  hp <- function(z,l=1600,end=1980,recursive=FALSE) {
    i<-contiguous(z);i<-i[year[i]<=end];ans<-rep(NA_real_,N)
    if(length(i)<24L)return(ans)
    calc<-function(x){n<-length(x);D<-diff(diag(n),differences=2);x-as.numeric(solve(diag(n)+l*crossprod(D),x))}
    if(recursive)for(j in 20:length(i))ans[i[j]]<-tail(calc(z[i[seq_len(j)]]),1)
    else ans[i]<-calc(z[i])
    ans
  }
  ham <- function(z,end=1980,h=8,p=4) {
    d<-data.frame(y=z);for(j in 0:(p-1))d[[paste0("l",j)]]<-lagv(z,h+j)
    ok<-complete.cases(d);train<-ok&year<=end;ans<-rep(NA_real_,N)
    if(sum(train)<20)return(ans)
    f<-lm(y~.,d[train,,drop=FALSE]);if(any(!is.finite(coef(f))))return(ans)
    ans[ok]<-d$y[ok]-predict(f,newdata=d[ok,,drop=FALSE])
    ans
  }
  linear <- function(z) {
    t<-seq_along(z);ok<-is.finite(z)&year<=1972;ans<-rep(NA_real_,N)
    if(sum(ok)<20)return(ans)
    b<-coef(lm(z[ok]~t[ok]));ans<-z-b[1]-b[2]*t;ans
  }
  series<-list(US=log(us))
  if(all(is.finite(weighted[common])))series$weighted<-weighted
  if(all(is.finite(weighted_alt[common])))series$weighted_early_weights<-weighted_alt
  cycles<-list()
  for(id in names(series)){
    z<-series[[id]]
    for(l in c(400,1600,6400))cycles[[paste0(id,"__HP",l,"_1980")]]<-hp(z,l)
    cycles[[paste0(id,"__HP1600_pre1973")]]<-hp(z,end=1972)
    cycles[[paste0(id,"__HP1600_recursive")]]<-hp(z,recursive=TRUE)
    cycles[[paste0(id,"__Hamilton_1980")]]<-ham(z)
    cycles[[paste0(id,"__Hamilton_pre1973")]]<-ham(z,end=1972)
    cycles[[paste0(id,"__Hamilton_h4_sensitivity")]]<-ham(z,h=4)
    cycles[[paste0(id,"__linear_pre1973")]]<-linear(z)
  }
  panel<-data.frame(quarter=keys,year=year,US_log_GDP=log(us),weighted_log_index=weighted)
  for(nm in names(cycles))panel[[nm]]<-cycles[[nm]]
  wr(panel,"output_gap_comparison.csv")
  orig<-rd("data/processed/foreign_output_gap_quarterly.csv")
  check(identical(as.character(orig$quarter),keys)&&max(abs(orig$ystar-cycles$US__HP1600_1980))<1e-8,
    "Original 136 HP gaps reproduced")
  rootmod<-function(b)if(length(b)==1)abs(b)else max(Mod(eigen(matrix(c(b[1],1,b[2],0),2,2),only.values=TRUE)$values))
  windows<-list(pre1968_72=c(1968,1972),pre1964_72=c(1964,1972),through1978=c(1964,1978),full=c(1964,1980))
  rows<-list();coefs<-list();station<-list();fits<-list();skips<-list()
  for(nm in names(cycles))for(w in names(windows)) {
    v<-cycles[[nm]];r<-windows[[w]];ii<-which(year>=r[1]&year<=r[2])
    if(any(!is.finite(v[ii]))) {skips[[length(skips)+1L]]<-data.frame(series=nm,window=w,reason="Incomplete window");next}
    for(test in c("ADF","KPSS")) {
      a<-tryCatch(suppressWarnings(if(test=="ADF")tseries::adf.test(v[ii],k=1)else tseries::kpss.test(v[ii],null="Level")),error=function(e)NULL)
      station[[length(station)+1L]]<-data.frame(series=nm,window=w,test=test,
        statistic=if(is.null(a))NA_real_ else unname(a$statistic),p=if(is.null(a))NA_real_ else a$p.value)
    }
    for(center in c("zero","sample_mean")){
      mu<-if(center=="zero")0 else mean(v[ii]);z<-v-mu
      d<-data.frame(y=z,l1=lagv(z,1),l2=lagv(z,2))
      jj<-ii[-c(1,2)];dd<-d[jj,,drop=FALSE]
      for(spec in c("AR1","AR2","AR1_intercept","AR2_intercept")) {
        f<-switch(spec,AR1=lm(y~l1-1,dd),AR2=lm(y~l1+l2-1,dd),
          AR1_intercept=lm(y~l1,dd),AR2_intercept=lm(y~l1+l2,dd))
        if(any(!is.finite(coef(f))))next
        b<-unname(coef(f)[grepl("^l[12]$",names(coef(f)))]);ord<-length(b)
        rows[[length(rows)+1L]]<-data.frame(series=nm,window=w,center=center,spec=spec,n=nobs(f),mean=mean(v[ii]),
          aic=AIC(f),bic=BIC(f),sd=summary(f)$sigma,root_modulus=rootmod(b),stationary=rootmod(b)<1,
          residual_acf1=as.numeric(acf(resid(f),plot=FALSE,lag.max=1)$acf[2]),
          ljung_box_p=Box.test(resid(f),lag=4,type="Ljung-Box",fitdf=ord)$p.value)
        V<-list(OLS=vcov(f),HC1=sandwich::vcovHC(f,type="HC1"),NW2=sandwich::NeweyWest(f,lag=2,prewhite=FALSE,adjust=TRUE))
        coefs[[length(coefs)+1L]]<-data.frame(series=nm,window=w,center=center,spec=spec,term=names(coef(f)),
          estimate=unname(coef(f)),ols_se=sqrt(diag(V$OLS)),hc1_se=sqrt(diag(V$HC1)),nw2_se=sqrt(diag(V$NW2)))
        if(spec=="AR2")fits[[paste(nm,w,center,sep="/")]]<-list(f=f,b=b,v=v,ii=ii,jj=jj,dd=dd,mu=mu)
      }
    }
  }
  wr(do.call(rbind,rows),"ar_model_comparison.csv");wr(do.call(rbind,coefs),"ar_coefficients_uncertainty.csv")
  wr(do.call(rbind,station),"stationarity_tests.csv")
  if(length(skips))wr(do.call(rbind,skips),"skipped_specifications.csv")
  f0<-lm(ystar~0+lagged,data=data.frame(ystar=orig$ystar[70:104],lagged=orig$ystar[69:103]))
  check(abs(unname(coef(f0))-.823526254909138)<1e-9&&abs(summary(f0)$sigma-.00816522021117688)<1e-9,"Original AR1 anchors")
  usf<-fits[["US__Hamilton_1980/pre1968_72/zero"]]
  check(max(abs(usf$b-c(1.2232811505183676,-.34596813736312726)))<1e-6&&
    abs(summary(usf$f)$sigma-.012566680629371267)<1e-7&&nobs(usf$f)==18L,"Independent Hamilton US AR2 anchors")
  # Matched-sample independent validation before selecting preferred benchmark.
  # Quarterly real exports, if provided; otherwise annual WDI real exports.
  # Annual observations stay annual and cannot establish quarterly dynamics.
  expfile<-file.path(raw,"brazil_real_exports_quarterly.csv")
  export_validation<-data.frame(test=character(),benchmark=character(),n=integer(),correlation=double())
  basket_valid<-FALSE; validation_status<-"NO_INDEPENDENT_MATCHED_EXPORT_VALIDATION"
  if("weighted__Hamilton_1980"%in%names(cycles)){
    u<-cycles$US__Hamilton_1980;w<-cycles$weighted__Hamilton_1980
    if(file.exists(expfile)){
      x<-rd(expfile);stopifnot(all(c("quarter","real_exports","source")%in%names(x)),!anyDuplicated(x$quarter),
        all(x$quarter%in%keys),all(is.finite(x$real_exports)&x$real_exports>0),all(!is.na(x$source)&nzchar(x$source)))
      note("Brazil_real_exports","user-supplied independent quarterly export volume",expfile)
      ev<-ham(log(x$real_exports[match(keys,x$quarter)]))
      ok<-paper&is.finite(u)&is.finite(w)&is.finite(ev)
      if(sum(ok)>=20&&all(c(sd(u[ok]),sd(w[ok]),sd(ev[ok]))>0)){
        export_validation<-data.frame(test="quarterly_Hamilton",benchmark=c("US","weighted"),n=sum(ok),
          correlation=c(cor(u[ok],ev[ok]),cor(w[ok],ev[ok])))
      }
    }
    # WDI annual national-accounts real exports, goods and services, not nominal merchandise.
    wb<-file.path(raw,"WDI_BRA_NE.EXP.GNFS.KD_1960_1980.json")
    wb_url<-"https://api.worldbank.org/v2/country/BRA/indicator/NE.EXP.GNFS.KD?date=1960:1980&format=json&per_page=100"
    if(requireNamespace("jsonlite",quietly=TRUE)){
      if(get("WDI_real_exports",wb_url,wb,function(p){
        x<-jsonlite::fromJSON(p);is.list(x)&&length(x)==2L&&is.data.frame(x[[2]])&&all(c("date","value")%in%names(x[[2]]))
      })){
        tryCatch({
          x<-jsonlite::fromJSON(wb)[[2]]
          stopifnot(all(c("date","value","countryiso3code","indicator")%in%names(x)),
            all(x$countryiso3code=="BRA"),all(x$indicator$id=="NE.EXP.GNFS.KD"))
          yy<-1963:1980
          re<-as.numeric(x$value[match(yy,as.integer(x$date))])
          re[!is.finite(re)|re<=0]<-NA_real_
          annual_level<-function(z)vapply(yy,function(y){a<-z[year==y];if(length(a)==4L&&all(is.finite(a)))log(mean(exp(a)))else NA_real_},numeric(1))
          r<-diff(log(re));ug<-diff(annual_level(log(us)));wg<-diff(annual_level(weighted))
          wr(data.frame(year=1964:1980,real_export_log_growth=r,US_log_growth=ug,weighted_log_growth=wg),"annual_export_validation_data.csv")
          ok<-is.finite(r)&is.finite(ug)&is.finite(wg)
          if(sum(ok)>=14&&all(c(sd(r[ok]),sd(ug[ok]),sd(wg[ok]))>0)){
            export_validation<-rbind(export_validation,data.frame(test="annual_growth_WDI",benchmark=c("US","weighted"),
              n=sum(ok),correlation=c(cor(ug[ok],r[ok]),cor(wg[ok],r[ok]))))
          }
        },error=function(e)message("WDI validation blocked: ",conditionMessage(e)))
      }
    }
    preferred_test<-if(any(export_validation$test=="quarterly_Hamilton"))"quarterly_Hamilton"else "annual_growth_WDI"
    z<-export_validation[export_validation$test==preferred_test,,drop=FALSE]
    if(nrow(z)==2L){
      a<-z$correlation[match("weighted",z$benchmark)];u0<-z$correlation[match("US",z$benchmark)]
      basket_valid<-isTRUE(trade_ok&&is.finite(a)&&is.finite(u0)&&a>0&&a>=u0)
      validation_status<-paste0(preferred_test,if(basket_valid)"_PRELIMINARY_PASS"else "_GATE_FAIL")
    }
  }
  wr(export_validation,"export_volume_validation.csv")
  # A basket passing annual validation is only a preferred experimental
  # candidate, not an independently verified quarterly structural benchmark.
  selected<-if(basket_valid)"weighted__Hamilton_1980"else "US__Hamilton_1980"
  f<-fits[[paste(selected,"pre1968_72","zero",sep="/")]]
  check(!is.null(f)&&nobs(f$f)==18L,"Selected 1968-72 AR2 candidate")
  b<-f$b;mod<-rootmod(b);sd0<-summary(f$f)$sigma
  loo<-do.call(rbind,lapply(f$ii,function(k){
    h<-lm(y~l1+l2-1,f$dd[!f$jj%in%c(k,k+1L,k+2L),,drop=FALSE]);a<-unname(coef(h))
    data.frame(omitted=keys[k],rho1=a[1],rho2=a[2],root_modulus=rootmod(a),n=nobs(h))
  }))
  wr(loo,"leave_one_quarter_out.csv")
  # Conditional AR bootstrap holding estimated cycle fixed; trend uncertainty
  # is not captured. No selective removal of nonstationary bootstrap estimates.
  set.seed(19681972);n<-length(f$ii);e<-resid(f$f)-mean(resid(f$f))
  boot<-t(replicate(2000L,{
    z<-f$v[f$ii]
    for(t in 3:n)z[t]<-b[1]*z[t-1]+b[2]*z[t-2]+sample(e,1)
    h<-lm(z[3:n]~z[2:(n-1)]+z[1:(n-2)]-1);a<-unname(coef(h))
    c(rho1=a[1],rho2=a[2],sd=summary(h)$sigma,root_modulus=rootmod(a))
  }))
  boot<-as.data.frame(boot);wr(boot,"bootstrap_draws.csv")
  wr(data.frame(term=names(boot),lower=vapply(boot,quantile,numeric(1),probs=.025),
    median=vapply(boot,median,numeric(1)),upper=vapply(boot,quantile,numeric(1),probs=.975),
    stationary_fraction=mean(boot$root_modulus<1)),"bootstrap_intervals.csv")
  hist<-data.frame(quarter=keys,year=year,ystar=f$v,
    output_innovation=f$v-b[1]*lagv(f$v,1)-b[2]*lagv(f$v,2))
  endpoint<-data.frame(quarter=keys,original_HP=cycles$US__HP1600_1980,
    pre1973_HP=ifelse(year<=1972,cycles$US__HP1600_pre1973,NA_real_),
    recursive_HP=cycles$US__HP1600_recursive,Hamilton_full=cycles$US__Hamilton_1980,
    Hamilton_pre1973=ifelse(year<=1972,cycles$US__Hamilton_pre1973,NA_real_))
  wr(endpoint,"endpoint_sensitivity.csv")
  # Structural global commodity-demand shocks: original Kilian oil-market
  # data (Hansen textbook copy). 419 rows Feb1973-Dec2007, 3 documented columns.
  # Monthly VAR with 24 lags, Cholesky ordering [oil growth, activity, oil price].
  # The first two rows of the impact matrix restrict the contemporaneous
  # response to shocks ordered later. This is conditional identification.
  ku<-"https://www.ssc.wisc.edu/~bhansen/econometrics/Econometrics%20Data.zip"
  kz<-file.path(raw,"Econometrics_Data.zip");kt<-file.path(raw,"Kilian2009.txt")
  if(!file.exists(kt)){
    get("Hansen_data_zip",ku,kz,function(p){
      a<-tryCatch(unzip(p,list=TRUE),error=function(e)NULL)
      !is.null(a)&&any(grepl("Kilian2009\\.txt$",a$Name,ignore.case=TRUE))
    })
    if(file.exists(kz))tryCatch({
      a<-unzip(kz,list=TRUE);ix<-a$Name[grepl("Kilian2009\\.txt$",a$Name,ignore.case=TRUE)]
      if(length(ix)==1L){tmp<-tempfile();dir.create(tmp);unzip(kz,files=ix,exdir=tmp);file.copy(file.path(tmp,ix),kt);unlink(tmp,recursive=TRUE)}
    },error=function(e)message("Kilian extraction: ",conditionMessage(e)))
  }
  note("Kilian2009","https://users.ssc.wisc.edu/~behansen/econometrics/",kt)
  structural<-data.frame(quarter=keys,global_demand_24=NA_real_,global_demand_12=NA_real_,global_demand_6=NA_real_)
  svar_status<-if(file.exists(kt))"KILIAN_IMPORT_BLOCKED"else "KILIAN_INPUT_UNAVAILABLE";svar_diag<-data.frame()
  if(file.exists(kt)) {
    v<-tryCatch({
      md0<-seq(as.Date("1973-02-01"),as.Date("2007-12-01"),by="month")
      preview<-readLines(kt,n=8L,warn=FALSE)
      writeLines(preview,file.path(out,"kilian_input_preview.txt"))
      # Hansen describes Oil, Output, Price and an optional monthly time index.
      # Try whitespace, comma and tab layouts, with and without headers.
      parse_month <- function(x){
        x<-tolower(trimws(as.character(x)));x<-gsub('"',"",x,fixed=TRUE)
        expected<-format(md0,"%Y-%m")
        ym<-paste0(format(md0,"%Y"),"m",as.integer(format(md0,"%m")))
        ym0<-paste0(format(md0,"%Y"),"m",format(md0,"%m"))
        ymslash<-paste0(format(md0,"%Y"),"/",as.integer(format(md0,"%m")))
        if(identical(x,ym)||identical(x,ym0)||identical(x,expected)||
          identical(x,format(md0,"%Y-%m-%d"))||identical(x,ymslash))return(TRUE)
        z<-suppressWarnings(as.numeric(x))
        stata<-12*(as.integer(format(md0,"%Y"))-1960)+as.integer(format(md0,"%m"))-1L
        yyyymm<-as.integer(format(md0,"%Y%m"))
        isTRUE(all(is.finite(z))&&(all(z==stata)||all(z==yyyymm)))
      }
      ans<-NULL;chosen_layout<-NULL
      for(sep in c("","\\t",","))for(header in c(TRUE,FALSE)){
        x<-tryCatch(read.table(kt,header=header,sep=if(sep=="\\t")"\t"else sep,
          stringsAsFactors=FALSE,check.names=FALSE,comment.char="",fill=FALSE),error=function(e)NULL)
        if(is.null(x)||nrow(x)!=419L||!ncol(x)%in%c(3L,4L))next
        nm<-tolower(trimws(names(x)))
        if(all(c("oil","output","price")%in%nm)){
          idx<-match(c("oil","output","price"),nm)
          timeidx<-setdiff(seq_len(ncol(x)),idx)
          if(length(timeidx)&&!parse_month(x[[timeidx]]))next
        }else if(!header&&ncol(x)==3L){
          # Documented headerless text order; exact row count required.
          idx<-1:3
        }else if(!header&&ncol(x)==4L&&parse_month(x[[1]])){
          idx<-2:4
        }else next
        y<-suppressWarnings(sapply(x[idx],function(a)as.numeric(as.character(a))))
        if(!identical(dim(y),c(419L,3L))||!all(is.finite(y)))next
        ans<-y;chosen_layout<-data.frame(header=header,separator=if(sep=="")"whitespace"else sep,
          input_columns=ncol(x),source_columns=paste(names(x)[idx],collapse=";"),
          time_index=if(ncol(x)==4L)"verified against exact calendar"else "documented row order")
        break
      }
      if(is.null(ans))stop("No verified 419-row Oil/Output/Price layout. See kilian_input_preview.txt; do not guess columns.")
      wr(chosen_layout,"kilian_import_layout.csv")
      check(nrow(ans)==419L&&ncol(ans)==3L,"Kilian 419 monthly observations and three documented variables")
      ans
    },error=function(e){message("Kilian input rejected: ",conditionMessage(e));NULL})
    if(!is.null(v)){
      md<-seq(as.Date("1973-02-01"),as.Date("2007-12-01"),by="month")
      stopifnot(length(md)==nrow(v))
      colnames(v)<-c("oil_production_growth","global_real_activity","real_oil_price")
      ms<-data.frame(date=md,quarter=qkey(md))
      for(p in c(24,12,6)) {
        X<-do.call(cbind,lapply(seq_len(p),function(k)v[(p+1L-k):(nrow(v)-k),,drop=FALSE]))
        X<-cbind(1,X);Y<-v[(p+1L):nrow(v),,drop=FALSE]
        ff<-lm.fit(X,Y);U<-ff$residuals
        check(ff$rank==ncol(X),paste("SVAR full-rank regressors, lag",p))
        A<-t(ff$coefficients[-1,,drop=FALSE]);comp<-rbind(A,cbind(diag(3*(p-1)),matrix(0,3*(p-1),3)))
        var_root<-max(Mod(eigen(comp,only.values=TRUE)$values))
        S<-crossprod(U)/nrow(U);B<-t(chol(S));E<-t(solve(B,t(U)))
        check(max(abs(E%*%t(B)-U))<1e-8,paste("SVAR innovations reconstruct reduced form, lag",p))
        check(max(abs(crossprod(E)/nrow(E)-diag(3)))<1e-8,paste("SVAR standardized shocks orthogonal, lag",p))
        z<-rep(NA_real_,nrow(v));z[(p+1L):nrow(v)]<-E[,2]
        ms[[paste0("demand_",p)]]<-z
        structural[[paste0("global_demand_",p)]]<-vapply(keys,function(k){
          a<-z[ms$quarter==k];if(length(a)==3L&&all(is.finite(a)))sum(a)/sqrt(3)else NA_real_
        },numeric(1))
        svar_diag<-rbind(svar_diag,data.frame(lags=p,n=nrow(U),first_month=as.character(md[p+1L]),
          max_companion_modulus=var_root,stationary=var_root<1,impact_activity=B[2,2],impact_real_oil_price=B[3,2],complete_paper_quarters=sum(is.finite(structural[[paste0("global_demand_",p)]]))))
      }
      wr(ms,"structural_monthly_shocks.csv");wr(svar_diag,"structural_var_diagnostics.csv")
      svar_status<-"RECURSIVELY_IDENTIFIED_COMMODITY_DEMAND_NOT_GENERIC_GDP_SHOCK"
    }
  }
  check(all(is.na(structural$global_demand_24[year<1973])),"No invented pre-1973 structural demand shocks")
  wr(structural,"structural_demand_quarterly.csv")
  hist<-merge(hist,structural,by="quarter",sort=FALSE);hist<-hist[match(keys,hist$quarter),,drop=FALSE]
  # Link the identified commodity demand shock to output innovations as a
  # conditional projection. Do not treat loading as independently identified.
  maps<-data.frame(lags=integer(),n=integer(),loading=double(),hc1_se=double(),r2=double(),conditional_sd=double())
  for(p in c(24,12,6)){
    z<-hist[[paste0("global_demand_",p)]];ok<-paper&is.finite(z)&is.finite(hist$output_innovation)
    if(sum(ok)>=12L){
      h<-lm(hist$output_innovation[ok]~z[ok])
      maps<-rbind(maps,data.frame(lags=p,n=nobs(h),loading=unname(coef(h)[2]),
        hc1_se=sqrt(diag(sandwich::vcovHC(h,type="HC1")))[2],r2=summary(h)$r.squared,conditional_sd=summary(h)$sigma))
    }
  }
  wr(maps,"structural_demand_mapping.csv")
  # Cross-shock correlations: original and experimental foreign-rate
  # innovations; use only matching observed quarters, never missing=zero.
  oldrate<-rd("data/processed/world_interest_rate_quarterly.csv")
  if(all(c("quarter","quarterly_rate")%in%names(oldrate))){
    a<-oldrate$quarterly_rate[match(keys,oldrate$quarter)]
    hist$tbill_innovation<-a-.00171666437468201-.862905157460886*lagv(a,1)
  }
  pp<-rd("data/processed/foreign_price_quarterly.csv")
  pf<-pp$B639_log_inflation[match(keys,pp$quarter)]
  # Fit intercept to the same observed sample/lag specification as Script05
  # only when recoverable; otherwise compare measured price inflation, not label a shock.
  hist$foreign_price_inflation<-pf
  rfile<-"output/estimates/script01/historical_foreign_rate_and_narrative_innovations.csv"
  if(file.exists(rfile)){
    r<-rd(rfile)
    if(all(c("quarter","rate_innovation","rr_original_annual_decimal")%in%names(r))){
      hist$eurodollar_innovation<-r$rate_innovation[match(keys,r$quarter)]
      hist$rr_narrative<-r$rr_original_annual_decimal[match(keys,r$quarter)]
    }
  }
  corr<-do.call(rbind,lapply(setdiff(names(hist),c("quarter","year","ystar","output_innovation")),function(nm){
    z<-hist[[nm]];ok<-paper&is.finite(z)&is.finite(hist$output_innovation)
    data.frame(series=nm,n=sum(ok),correlation=if(sum(ok)>=8&&sd(z[ok])>0)cor(z[ok],hist$output_innovation[ok])else NA_real_)
  }))
  wr(corr,"foreign_shock_correlations.csv");wr(hist,"historical_foreign_output_innovations.csv")
  candidate<-data.frame(parameter=c("rhoystar","rhoystar2","sigma_eps_ystar_total"),value=c(b,sd0),
    source=selected,sample="1968Q1-1972Q4",status=if(mod<1)"EXPERIMENTAL_REDUCED_FORM_NOT_STRUCTURAL"else "NONSTATIONARY_DO_NOT_PROMOTE",units=c("dimensionless","dimensionless","quarterly log output"))
  wr(candidate,"experimental_parameter_candidates.csv")
  allcand<-do.call(rbind,lapply(intersect(c("US__Hamilton_1980","weighted__Hamilton_1980","weighted_early_weights__Hamilton_1980"),names(cycles)),function(id){
    ff<-fits[[paste(id,"pre1968_72","zero",sep="/")]]
    if(is.null(ff))return(NULL)
    data.frame(series=id,rho1=ff$b[1],rho2=ff$b[2],shock_sd=summary(ff$f)$sigma,root_modulus=rootmod(ff$b),
      selected=id==selected,coverage_gate=if(id=="US__Hamilton_1980")NA else trade_ok,
      export_validation_gate=if(id=="weighted__Hamilton_1980")basket_valid else NA)
  }))
  wr(allcand,"benchmark_candidates.csv")
  wr(data.frame(item=c("basket coverage","independent export validation","AR2 stationarity","structural demand source",
    "structural promotion","integration"),
    result=c(trade_status,validation_status,as.character(mod<1),svar_status,
      "BLOCKED: commodity-demand identification does not cover pre-1973; no direct mapping to independent DSGE innovation",
      "Preserve canonical Script02 and coordinate AR2, Script12 elasticity, Script14 inventory, Script99 and Dynare")),
    "integration_gate.csv")
  wr(data.frame(mechanism=c("Foreign activity","External constraint","Oil/monetary joint shocks"),
    conventional=c("Export demand and marginal cost","Relative-price substitution","Independent primitive shocks only after identification"),
    alternative=c("Export-market composition","Foreign exchange availability limits imports","Common drivers of foreign output, oil price and rates"),
    validation=c("Independent export volumes; fixed-weight coverage","Trade balance and import capacity","Matched correlations and conditional SVAR"),
    limitation=c("Goods shares not services; GDP not actual import demand","No structural identification from correlation","Kilian is commodity demand, not generic international GDP shock")),"mechanisms_literature_comparison.csv")
  wr(manifest,"input_manifest.csv")
  check(identical(hashes,tools::md5sum(protected)),"Frozen original Script02, registry and Dynare untouched")
  print(partners);print(annual);print(candidate,digits=10);print(maps);print(corr)
  cat("SCRIPT 02 AUDIT COMPLETE -- ",trade_status,"; ",svar_status,"\n",sep="")
  cat("LIVE PROMOTION NOT PERFORMED -- review integration_gate.csv\n")
})
