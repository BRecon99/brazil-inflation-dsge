# Script 002a: Dallas Fed/OECD quarterly vintage reconstruction for Script 02.
# Diagnostic candidates ONLY. Never overwrite partner_gdp_quarterly.csv.
local({
  if(!requireNamespace("readxl",quietly=TRUE))stop("Install readxl")
  raw<-"data/raw/script02_audit/dallas_oecd"
  out<-"output/estimates/script02/dallas_oecd"
  dir.create(out,recursive=TRUE,showWarnings=FALSE)
  countries<-data.frame(ccode=c(211,390,325,740,210,230,380),
    country=c("Belgium","Denmark","Italy","Japan","Netherlands","Spain","Sweden"),
    file=c("belrealGDP.xls","denrealGDP.xls","itarealGDP.xls","japrealGDP.xls","netrealGDP.xls","sparealGDP.xls","swerealGDP.xls"),
    stringsAsFactors=FALSE)
  paths<-file.path(raw,countries$file)
  stopifnot(all(file.exists(paths)))
  protected<-c(paths,"R/02_foreign_output.R","data/raw/GDPC1.csv",
    "data/processed/foreign_output_gap_quarterly.csv","output/estimates/foreign_output_parameters.csv",
    "docs/parameter_registry.csv","dynare/baseline/brazil_1964_1980_final_v1.mod")
  stopifnot(all(file.exists(protected)))
  hashes<-tools::md5sum(protected)
  wr<-function(x,n)write.csv(x,file.path(out,n),row.names=FALSE,na="")
  check<-function(ok,msg){if(!isTRUE(ok))stop("FAIL: ",msg,call.=FALSE);cat("PASS: ",msg,"\n",sep="")}
  qkey<-function(d)paste0(format(d,"%Y"),"Q",(as.integer(format(d,"%m"))-1L)%/%3L+1L)
  qindex<-function(y,q)4L*as.integer(y)+as.integer(q)-1L
  cal<-seq(as.Date("1961-01-01"),as.Date("1980-10-01"),by="quarter")
  keys<-qkey(cal);N<-length(keys)
  stopifnot(N==80L)
  parse_vintage<-function(x){
    x<-trimws(x)
    z<-suppressWarnings(as.numeric(x))
    d<-as.Date(rep(NA_real_,length(x)),origin="1899-12-30")
    ok<-is.finite(z)&z>20000&z<40000&z==floor(z)
    d[ok]<-as.Date(z[ok],origin="1899-12-30")
    iso<-!is.na(x)&grepl("^\\d{4}-\\d{2}-\\d{2}$",x)
    d[iso]<-as.Date(x[iso],format="%Y-%m-%d")
    d
  }
  check(identical(as.character(parse_vintage(c("22678","1962-05-01"))),c("1962-02-01","1962-05-01")),"Excel date and ISO parser anchors")
  num<-function(x)suppressWarnings(as.numeric(trimws(x)))
  notes_rows<-list();inventory<-list();links<-list();sums<-list();panels<-list()
  empty<-data.frame(ccode=integer(),quarter=character(),real_gdp=double(),source=character())
  strict<-empty
  broad<-data.frame(ccode=integer(),quarter=character(),real_activity=double(),source=character(),mode=character())
  # New metadata updates attributes separately, with explicit ambiguous notes
  # resetting those attributes to unknown. Forward carry is an interpretation,
  # not direct proof; the raw notes and column of last evidence are retained.
  classify<-function(M){
    nc<-ncol(M);c0<-"UNSPECIFIED";s0<-"UNKNOWN";m0<-"UNKNOWN"
    cs<-ss<-ms<-rep(NA_character_,nc);ce<-se<-me<-rep(NA_integer_,nc)
    lastc<-lasts<-lastm<-NA_integer_
    for(j in seq_len(nc)){
      note<-tolower(paste(M[,j][!is.na(M[,j])],collapse=" ; "))
      gdp<-grepl("gross domestic product|\\bgdp\\b",note,perl=TRUE)
      gnp<-grepl("gross national product|\\bgnp\\b",note,perl=TRUE)
      if(gdp||gnp){c0<-if(gdp&&gnp)"UNSPECIFIED"else if(gdp)"GDP"else "GNP";lastc<-j+3L}
      ambiguous_sa<-grepl("does not state|not clear|unknown|whether.*(adj|orig)",note)
      nsa<-grepl("not seasonally adjusted|non.?seasonally adjusted|unadjusted|\\bnsa\\b",note,perl=TRUE)
      sa<-grepl("seasonally adjusted|\\bsa\\b|\\bs\\.a\\.",note,perl=TRUE)
      adj<-grepl("\\badj\\b|\\badjusted\\b",note,perl=TRUE)
      if(ambiguous_sa||nsa||sa||adj){
        s0<-if(ambiguous_sa)"UNKNOWN"else if(nsa)"NSA"else if(sa)"SA"else "ADJUSTED_UNSPECIFIED"
        lasts<-j+3L
      }
      rate<-grepl("percentage change|percent change|\\bper cent change|growth rate|% change|over four quarters",note,perl=TRUE)
      level<-grepl("billion|biillion|thousand|trillion|\\bbln\\b|\\bbil\\b|\\btln\\b|\\bmln\\b|\\bindex\\b|\\bconstant prices\\b|[0-9]+bil",note,perl=TRUE)
      if(rate||level){m0<-if(rate)"RATE_OR_MIXED"else "LEVEL";lastm<-j+3L}
      cs[j]<-c0;ss[j]<-s0;ms[j]<-m0;ce[j]<-lastc;se[j]<-lasts;me[j]<-lastm
    }
    data.frame(concept=cs,seasonality=ss,measure=ms,concept_evidence_column=ce,seasonality_evidence_column=se,measure_evidence_column=me)
  }
  # Tests on synthetic metadata and same-vintage base-year invariance.
  test<-classify(matrix(c("Gross domestic product","Seasonally adjusted","billion 1970 lire",
    NA,NA,"billion 1980 lire",NA,NA,"quarterly figures are percentage changes over four quarters",
    "Gross national product","does not state whether adj or orig","billion 1985 lire"),nrow=3))
  check(identical(test$concept,c("GDP","GDP","GDP","GNP"))&&
    identical(test$seasonality,c("SA","SA","SA","UNKNOWN"))&&
    identical(test$measure,c("LEVEL","LEVEL","RATE_OR_MIXED","LEVEL")),"Metadata classification regression tests")
  check(abs(log(105/100)-log(1050/1000))<1e-14,"Within-vintage growth invariant to multiplicative rebasing")
  for(i in seq_len(nrow(countries))){
    cc<-countries$ccode[i];country<-countries$country[i];p<-paths[i]
    check(identical(readxl::excel_sheets(p),"Real GDP"),paste(country,"single expected worksheet"))
    # Explicit range origin avoids shifting the row-4 vintage header.
    a<-as.matrix(readxl::read_excel(p,sheet="Real GDP",range=readxl::cell_limits(c(1,1),c(NA,NA)),
      col_names=FALSE,col_types="text",.name_repair="minimal",na=c("",".")))
    check(ncol(a)==151L&&nrow(a)>4L&&identical(unname(trimws(a[1,1])),country)&&
      identical(unname(trimws(a[3,1:3])),c("Time","Q","Y")),paste(country,"workbook schema"))
    vi<-parse_vintage(a[4,4:151])
    check(length(vi)==148L&&all(!is.na(vi))&&!anyDuplicated(vi)&&
      identical(unname(as.character(vi)),as.character(seq(as.Date("1962-02-01"),as.Date("1998-11-01"),by="quarter"))),
      paste(country,"148 vintage dates"))
    yy<-num(a[,3]);qq<-num(a[,2])
    ix<-which(seq_len(nrow(a))>=5L&is.finite(yy)&yy==floor(yy)&yy>=1950&yy<=1999&qq%in%1:4)
    kk<-paste0(yy[ix],"Q",qq[ix]);check(!anyDuplicated(kk),paste(country,"unique observation keys"))
    M<-a[1:3,4:151,drop=FALSE]
    md<-classify(M)
    md$ccode<-cc;md$country<-country;md$vintage<-as.character(vi);md$excel_column<-4:151
    md$raw_note_1<-M[1,];md$raw_note_2<-M[2,];md$raw_note_3<-M[3,]
    v<-matrix(num(as.vector(a[ix,4:151,drop=FALSE])),nrow=length(ix),ncol=148L)
    gdp<-v[match(keys,kk),,drop=FALSE]
    # Exclude observations whose release precedes the END of the observation quarter.
    # cal is quarter start; enforce next-quarter boundary, not just quarter start.
    nextq<-seq(as.Date("1961-04-01"),as.Date("1981-01-01"),by="quarter")
    future_obs<-outer(as.numeric(nextq),as.numeric(vi),">")
    n_future<-sum(is.finite(gdp)&future_obs)
    gdp[future_obs]<-NA_real_
    md$n_positive_target<-colSums(is.finite(gdp)&gdp>0)
    md$n_other_numeric_target<-colSums(is.finite(gdp)&gdp<=0)
    notes_rows[[length(notes_rows)+1L]]<-md
    inventory[[length(inventory)+1L]]<-data.frame(ccode=cc,country=country,file=basename(p),
      md5=unname(hashes[p]),rows=nrow(a),vintages=ncol(gdp),target_rows_present=sum(keys%in%kk),
      vintages_with_target_data=sum(md$n_positive_target+md$n_other_numeric_target>0),
      numeric_cells_in_future_quarters=n_future,stringsAsFactors=FALSE)
    modes<-c("STRICT_GDP_SA","GDP_REVIEW","GNP_PROXY_REVIEW","UNSPECIFIED_OUTPUT_REVIEW")
    for(mode in modes)for(cut in c("all_vintages","by_1981Q2")){
      # Keep GDP and GNP separate. Unknown adjustment is provisional only;
      # known unadjusted and growth-rate vintages are always excluded.
      allow<-switch(mode,STRICT_GDP_SA=md$concept=="GDP"&md$seasonality=="SA",
        GDP_REVIEW=md$concept=="GDP"&md$seasonality!="NSA",
        GNP_PROXY_REVIEW=md$concept=="GNP"&md$seasonality!="NSA",
        UNSPECIFIED_OUTPUT_REVIEW=md$concept=="UNSPECIFIED"&md$seasonality!="NSA")
      allow<-allow&md$measure=="LEVEL"
      if(cut=="by_1981Q2")allow<-allow&vi<=as.Date("1981-05-01")
      rec<-data.frame(ccode=cc,country=country,mode=mode,cutoff=cut,quarter=keys[-1L],
        vintage=rep(NA_character_,N-1L),excel_column=NA_integer_,concept=NA_character_,seasonality=NA_character_,
        prev_level=NA_real_,current_level=NA_real_,log_growth=NA_real_,available_pairs=0L,
        earliest_vintage=NA_character_,earliest_log_growth=NA_real_,min_log_growth=NA_real_,max_log_growth=NA_real_,
        metadata_note=NA_character_,stringsAsFactors=FALSE)
      for(t in 2:N){
        jj<-which(allow&is.finite(gdp[t-1L,])&gdp[t-1L,]>0&is.finite(gdp[t,])&gdp[t,]>0)
        r<-t-1L;rec$available_pairs[r]<-length(jj)
        if(!length(jj))next
        gr<-log(gdp[t,jj])-log(gdp[t-1L,jj]);j<-tail(jj,1L)
        rec$vintage[r]<-as.character(vi[j]);rec$excel_column[r]<-j+3L
        rec$concept[r]<-md$concept[j];rec$seasonality[r]<-md$seasonality[j]
        rec$prev_level[r]<-gdp[t-1L,j];rec$current_level[r]<-gdp[t,j];rec$log_growth[r]<-tail(gr,1L)
        rec$earliest_vintage[r]<-as.character(vi[min(jj)]);rec$earliest_log_growth[r]<-gr[1L]
        rec$min_log_growth[r]<-min(gr);rec$max_log_growth[r]<-max(gr)
        note_cols<-unique(na.omit(c(md$concept_evidence_column[j],md$seasonality_evidence_column[j],md$measure_evidence_column[j])))
        rec$metadata_note[r]<-paste(vapply(note_cols,function(k)paste0("column ",k,": ",paste(a[1:3,k][!is.na(a[1:3,k])],collapse=" ; ")),character(1)),collapse=" | ")
      }
      ok<-is.finite(rec$log_growth)
      complete<-all(ok)
      extreme<-sum(abs(rec$log_growth)>log(1.20),na.rm=TRUE)
      # No silently winsorized or imputed observations. Extreme movements
      # are flagged, not removed from diagnostics.
      idx<-if(complete)100*exp(c(0,cumsum(rec$log_growth)))else rep(NA_real_,N)
      if(complete)check(all(is.finite(idx)&idx>0)&&max(abs(diff(log(idx))-rec$log_growth))<1e-10,
        paste(country,mode,cut,"growth chaining identity"))
      sums[[length(sums)+1L]]<-data.frame(ccode=cc,country=country,mode=mode,cutoff=cut,
        growth_pairs=sum(ok),required_pairs=N-1L,complete=complete,extreme_growth_flags=extreme,
        first_missing=if(complete)NA_character_ else rec$quarter[which(!ok)[1L]],
        latest_selected_vintage=if(any(ok))max(rec$vintage[ok])else NA_character_,
        unknown_or_unspecified_adjustment=sum(ok&rec$seasonality!="SA",na.rm=TRUE),
        max_revision_range=if(any(ok))max(rec$max_log_growth[ok]-rec$min_log_growth[ok])else NA_real_)
      links[[length(links)+1L]]<-rec
      panels[[length(panels)+1L]]<-data.frame(ccode=cc,country=country,mode=mode,cutoff=cut,quarter=keys,index=idx)
      if(complete&&extreme==0L&&cut=="all_vintages"){
        src<-paste0("Dallas Fed OECD ",basename(p),"; latest same-vintage observed level ratios; ",mode,
          "; 1961Q1=100; details in dallas_oecd/growth_links.csv")
        if(mode=="STRICT_GDP_SA")strict<-rbind(strict,data.frame(ccode=cc,quarter=keys,real_gdp=idx,source=src))
        else broad<-rbind(broad,data.frame(ccode=cc,quarter=keys,real_activity=idx,source=src,mode=mode))
      }
    }
  }
  s<-do.call(rbind,sums);l<-do.call(rbind,links)
  check(!anyDuplicated(paste(l$ccode,l$mode,l$cutoff,l$quarter)),"Unique country-mode-cutoff-growth keys")
  ok<-is.finite(l$log_growth)
  check(all(l$prev_level[ok]>0&l$current_level[ok]>0)&&
    max(c(0,abs(log(l$current_level[ok]/l$prev_level[ok])-l$log_growth[ok])))<1e-10,
    "Every retained growth rate reconstructed from two positive same-vintage cells")
  check(!anyDuplicated(paste(strict$ccode,strict$quarter))&&all(strict$quarter%in%keys),
    "Strict candidate unique country-quarter keys")
  wr(do.call(rbind,inventory),"workbook_inventory.csv")
  wr(do.call(rbind,notes_rows),"vintage_metadata.csv")
  wr(l,"growth_links.csv");wr(s,"coverage_summary.csv");wr(do.call(rbind,panels),"reconstructed_indices.csv")
  wr(strict,"partner_gdp_quarterly_candidate.csv");wr(broad,"partner_real_activity_provisional.csv")
  # Compute mechanical historical export coverage for existing + candidate countries.
  # No rerun of Script02 or relaxed coverage/validation thresholds here.
  old<-"output/estimates/script02"
  needed<-file.path(old,c("export_weights_1968_72.csv","bilateral_trade_observations.csv","annual_trade_coverage.csv"))
  if(all(file.exists(needed))){
    w<-read.csv(needed[1]);tr<-read.csv(needed[2]);a<-read.csv(needed[3])
    base<-w$ccode[w$eligible]
    strict_codes<-unique(strict$ccode);broad_codes<-unique(c(strict$ccode,broad$ccode))
    sets<-list(previous_basket=base,strict_candidate=c(base,strict_codes),
      all_complete_provisional=c(base,broad_codes),all_seven_hypothetical=c(base,countries$ccode))
    cov<-do.call(rbind,lapply(names(sets),function(nm){
      x<-tr[tr$year%in%1968:1972,,drop=FALSE];cs<-unique(sets[[nm]])
      valid<-vapply(cs,function(cc)sum(x$ccode==cc&is.finite(x$exports))==5L,logical(1))
      cs<-cs[valid]
      i<-x$ccode%in%cs;total<-sum(x$exports[i],na.rm=TRUE)
      yn<-vapply(a$year,function(y)sum(x$exports[i&x$year==y],na.rm=TRUE),numeric(1))
      e<-tr[tr$year%in%1964:1967,,drop=FALSE]
      eok<-vapply(cs,function(cc)sum(e$ccode==cc&is.finite(e$exports))==4L,logical(1))
      er<-sum(e$exports[e$ccode%in%cs[eok]],na.rm=TRUE)/sum(e$exports,na.rm=TRUE)
      data.frame(scenario=nm,countries=length(cs),added_codes=paste(setdiff(cs,base),collapse=";"),
        pooled_bilateral=total/sum(x$exports,na.rm=TRUE),pooled_national=total/sum(a$national_exports),
        min_annual_national=min(yn/a$national_exports),early_bilateral=er,stringsAsFactors=FALSE)
    }))
    wr(cov,"potential_trade_coverage.csv");print(cov,row.names=FALSE)
  }
  check(identical(hashes,tools::md5sum(protected)),"Original workbooks and frozen calibration checksums preserved")
  print(s,row.names=FALSE)
  cat("\nSTRICT CANDIDATE COUNTRIES:",paste(unique(strict$ccode),collapse=", "),"\n")
  cat("PROVISIONAL COMPLETE COUNTRIES:",paste(unique(broad$ccode),collapse=", "),"\n")
  cat("DALLAS OECD RECONSTRUCTION COMPLETE -- CANDIDATES ONLY; review metadata and coverage before integrating.\n")
})
