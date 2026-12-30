# Script 03 targeted audit. Run from repository root.
# Preserve canonical Script03, its outputs, registry and Dynare.
local({
  out <- "output/estimates/script03"
  dir.create(out, recursive=TRUE, showWarnings=FALSE)
  rawfile <- "data/raw/IGPC_ipeadata.csv"
  inpcfile <- "data/raw/script03_inpc_sgs188_1979_1980.csv"
  oldq <- "data/processed/brazil_igpc_quarterly.csv"
  oldp <- "output/estimates/Pi_ss_calibration.csv"
  protected <- c(rawfile,inpcfile,oldq,oldp,"R/03_brazil_inflation_steady_state.R",
    "docs/parameter_Pi_ss.md","docs/parameter_registry.csv",
    "dynare/baseline/brazil_1964_1980_final_v1.mod")
  check <- function(ok,msg) {
    if(!isTRUE(ok)) stop("FAIL: ",msg,call.=FALSE)
    cat("PASS: ",msg,"\n",sep="")
  }
  wr <- function(x,n) write.csv(x,file.path(out,n),row.names=FALSE,na="")
  check(all(file.exists(protected)),"Original files and official INPC snapshot exist")
  hashes <- tools::md5sum(protected)
  x <- read.csv(rawfile,stringsAsFactors=FALSE,check.names=FALSE,colClasses="character")
  nm <- trimws(sub("^\ufeff","",names(x)))
  dc <- which(tolower(nm)%in%c("data","date","date_raw"))
  pc <- grep("GAMMA12_IGPCMTB12|IGPC",nm,ignore.case=TRUE)
  if(length(pc)==0L) pc <- which(tolower(nm)%in%c("igpc","value"))
  check(length(dc)==1L && length(pc)==1L && dc!=pc,"Unique IGPC and date columns")
  # Preserve original header as source evidence. Exact Ipeadata metadata
  # unavailable at preparation; do not assume late IGPC observations are homogeneous.
  date_raw <- trimws(x[[dc]])
  val_raw <- trimws(x[[pc]])
  dn <- suppressWarnings(as.numeric(date_raw))
  ds <- sprintf("%.2f",dn)
  yy <- suppressWarnings(as.integer(substr(ds,1,4)))
  mm <- suppressWarnings(as.integer(substr(ds,6,7)))
  check(all(is.finite(dn)&abs(dn-round(dn,2))<1e-8&yy>=1900&yy<=2100&mm%in%1:12),
    "Valid Ipeadata YYYY.MM dates")
  p <- suppressWarnings(as.numeric(gsub(",","",val_raw,fixed=TRUE)))
  check(all(is.finite(p)&p>0),"Positive finite monthly price levels")
  d <- as.Date(sprintf("%04d-%02d-01",yy,mm))
  o <- order(d);d <- d[o];p <- p[o]
  check(!anyDuplicated(d),"Unique monthly dates")
  calendar <- seq(min(d),max(d),by="month")
  gaps <- calendar[!calendar%in%d]
  wr(data.frame(missing_month=as.character(gaps)),"missing_months.csv")
  # For every quarter require prior December/March/June/September plus all three months.
  first <- as.Date("1948-01-01")
  qstart <- seq(first,as.Date("1979-10-01"),by="quarter")
  keys <- function(z) paste0(format(z,"%Y"),"Q",(as.integer(format(z,"%m"))-1L)%/%3L+1L)
  prior <- function(z) seq(z,by="-1 month",length.out=2L)[2L]
  q <- do.call(rbind,lapply(seq_along(qstart),function(i) {
    t <- qstart[i]
    m <- seq(t,by="month",length.out=3L)
    ii <- match(m,d);b <- match(prior(t),d)
    complete <- all(!is.na(c(b,ii)))
    g <- if(complete)p[ii[3L]]/p[b] else NA_real_
    prodg <- if(complete)prod(p[ii]/p[c(b,ii[1:2])])else NA_real_
    data.frame(quarter=keys(t),year=as.integer(format(t,"%Y")),
      quarter_number=(as.integer(format(t,"%m"))-1L)%/%3L+1L,
      igpc_end=if(is.na(ii[3L]))NA_real_ else p[ii[3L]],
      gross_quarterly=g,inflation_quarterly=g-1,n_months=sum(!is.na(ii)),
      complete_interval=complete,monthly_product=prodg,
      source="Ipeadata GAMMA12_IGPCMTB12 (IGPC-MTb historical series; late-series metadata unverified)",
      stringsAsFactors=FALSE)
  }))
  good <- q$complete_interval
  check(all(abs(q$gross_quarterly[good]-q$monthly_product[good])<1e-12),
    "Quarter-end ratios equal products of three monthly gross rates")
  check(all(is.na(q$gross_quarterly[!good])),"Incomplete intervals not treated as full-quarter inflation")
  old <- read.csv(oldq,stringsAsFactors=FALSE)
  ix <- match(q$quarter,old$quarter)
  check(all(!is.na(ix))&&!anyDuplicated(q$quarter),"Original quarterly calendar matched")
  check(all(abs(q$igpc_end[good]-old$igpc_end[ix[good]])<1e-8),
    "Original complete quarter-end levels reproduced")
  check(all(abs(q$gross_quarterly[good]-old$gross_quarterly[ix[good]])<1e-10),
    "Original complete quarterly inflation reproduced")
  check(abs(q$gross_quarterly[q$quarter=="1977Q2"]-1086.1/984.3)<1e-10,
    "Independent 1977Q2 anchor")
  period <- q[q$year>=1964,,drop=FALSE]
  check(nrow(period)==64L&&all(period$complete_interval),"64 exact complete IGPC quarters 1964-79")
  cal <- function(start,label,baseline=FALSE) {
    z <- q[q$year>=start&q$year<=1972,,drop=FALSE]
    valid <- z$complete_interval
    if(start>=1964)check(all(valid)&&nrow(z)==4L*(1973L-start),paste(label,"exact complete sample"))
    z <- z[valid,,drop=FALSE]
    g <- exp(mean(log(z$gross_quarterly)))
    data.frame(sample=label,n_quarters=nrow(z),first_quarter=z$quarter[1L],
      Pi_ss=g,quarterly_inflation=g-1,annual_inflation=g^4-1,invPi=1/g,
      recommended_baseline=if(baseline)"YES"else "NO")
  }
  par <- rbind(cal(1968,"1968Q1-1972Q4",TRUE),cal(1967,"1967Q1-1972Q4"),
    cal(1964,"1964Q1-1972Q4"),cal(1948,"1948-1972 complete intervals"))
  original <- read.csv(oldp,stringsAsFactors=FALSE)
  check(max(abs(par$Pi_ss[1:3]-original$Pi_ss[1:3]))<1e-12,
    "Baseline and two policy-window robustness calibrations unchanged")
  check(abs(par$Pi_ss[1]-1.0489952510915777)<1e-12&&
    abs(par$invPi[1]-.953293162156269)<1e-12,"Independent Pi_ss and invPi anchors")
  check(abs(par$Pi_ss[1]-(314.7/120.9)^(1/20))<1e-12,
    "Baseline cumulative price-level identity")
  # Official published SGS table, transcribed once and versioned.
  # No dependency on the API, which may be blocked. Overlap is diagnostic only.
  b <- read.csv(inpcfile,stringsAsFactors=FALSE)
  b$date <- as.Date(b$date)
  b <- b[order(b$date),,drop=FALSE]
  check(identical(b$date,seq(as.Date("1979-04-01"),as.Date("1980-12-01"),by="month"))&&
    all(b$series_code==188)&&all(is.finite(b$inpc_monthly_pct)&b$inpc_monthly_pct> -100),
    "Official SGS 188 snapshot exact 21-month calendar")
  b$quarter <- keys(b$date)
  b$gross_monthly <- 1+b$inpc_monthly_pct/100
  a <- aggregate(gross_monthly~quarter,b,prod)
  names(a)[2] <- "gross_inpc"
  a$gross_igpc <- q$gross_quarterly[match(a$quarter,q$quarter)]
  a$difference_pp <- 100*(a$gross_inpc-a$gross_igpc)
  wr(a[a$quarter%in%paste0("1979Q",2:4),,drop=FALSE],"1979_overlap_comparison.csv")
  ex <- a[a$quarter%in%paste0("1980Q",1:4),,drop=FALSE]
  expected <- c(1.16664530688,1.16755985916,1.158807625425,1.2650982786)
  check(identical(ex$quarter,paste0("1980Q",1:4))&&
    max(abs(ex$gross_inpc-expected))<1e-12,"Four independent 1980 quarterly INPC anchors")
  check(abs(prod(ex$gross_inpc)-1-.996887520962012)<1e-12,"1980 compounded INPC annual anchor")
  # Keep IGPC levels distinct from an explicitly linked index, not an original 1980 IGPC.
  hist <- data.frame(quarter=period$quarter,year=period$year,quarter_number=period$quarter_number,
    gross_quarterly=period$gross_quarterly,inflation_quarterly=period$inflation_quarterly,
    log_inflation=log(period$gross_quarterly),igpc_end=period$igpc_end,
    linked_price_index=period$igpc_end,source_series="GAMMA12_IGPCMTB12",
    source_transition=FALSE,stringsAsFactors=FALSE)
  extension <- data.frame(quarter=ex$quarter,year=1980L,quarter_number=1:4,
    gross_quarterly=ex$gross_inpc,inflation_quarterly=ex$gross_inpc-1,
    log_inflation=log(ex$gross_inpc),igpc_end=NA_real_,
    linked_price_index=tail(hist$linked_price_index,1)*cumprod(ex$gross_inpc),
    source_series="IBGE INPC / BCB SGS 188",source_transition=c(TRUE,FALSE,FALSE,FALSE))
  hist <- rbind(hist,extension)
  check(identical(hist$quarter,keys(seq(as.Date("1964-01-01"),as.Date("1980-10-01"),by="quarter")))&&
    all(is.finite(hist$gross_quarterly)&hist$gross_quarterly>0),"68 complete historical consumer-inflation quarters")
  check(all(is.na(hist$igpc_end[hist$year==1980]))&&sum(hist$source_transition)==1L,
    "No synthetic 1980 IGPC levels; explicit source transition")
  check(max(abs(diff(log(hist$linked_price_index))-hist$log_inflation[-1L]))<1e-10,
    "Linked index reproduces historical log inflation")
  hist$log_deviation_from_ss <- hist$log_inflation-log(par$Pi_ss[1])
  wr(q,"igpc_quarterly_audit.csv")
  wr(par,"Pi_ss_calibration_audit.csv")
  wr(hist,"consumer_inflation_1964_1980.csv")
  wr(data.frame(path=names(hashes),md5=unname(hashes)),"source_manifest.csv")
  writeLines(c(paste("Original IGPC header:",nm[pc]),
    "INPC producer: IBGE; distributor: BCB SGS series 188; monthly percentage change.",
    "Source: https://www3.bcb.gov.br/sgspub/consultarvalores/consultarValoresSeries.do?method=consultarSeries&series=188",
    "Accessed 2026-12-10; 21 historical observations transcribed from official table.",
    "1980 extension only. 1979 overlap not used to revise the original series."),file.path(out,"source_notes.txt"))
  check(identical(hashes,tools::md5sum(protected)),"Frozen source, calibration, registry and Dynare checksums unchanged")
  # Read-back validation, not a second estimation exercise.
  zz <- read.csv(file.path(out,"consumer_inflation_1964_1980.csv"))
  pp <- read.csv(file.path(out,"Pi_ss_calibration_audit.csv"))
  check(identical(zz$quarter,hist$quarter)&&max(abs(zz$gross_quarterly-hist$gross_quarterly))<1e-12&&
    abs(pp$Pi_ss[1]-par$Pi_ss[1])<1e-12,"Output read-back")
  cat("\n--- CALIBRATION ---\n");print(par,row.names=FALSE)
  cat("\n--- 1979 SOURCE OVERLAP (percentage points) ---\n");print(a[a$quarter%in%paste0("1979Q",2:4),],row.names=FALSE)
  cat("\n--- 1980 HISTORICAL EXTENSION ---\n");print(tail(hist,4),row.names=FALSE)
  cat("\nSCRIPT 03 AUDIT VALIDATION PASSED -- original parameters preserved; historical extension ready for coordinated integration.\n")
})
