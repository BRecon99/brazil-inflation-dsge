# Script04 targeted audit: preserve canonical AR1 and source evidence.
# Run from repository root. Only output/estimates/script04 is written.
local({
  out <- "output/estimates/script04"
  dir.create(out,recursive=TRUE,showWarnings=FALSE)
  check <- function(ok,msg) {
    if(!isTRUE(ok))stop("FAIL: ",msg,call.=FALSE)
    cat("PASS: ",msg,"\n",sep="")
  }
  near <- function(x,y,tol=1e-10) length(x)==length(y)&&all(is.finite(x)&is.finite(y))&&max(abs(x-y))<tol
  wr <- function(x,n)write.csv(x,file.path(out,n),row.names=FALSE,na="")
  rd <- function(p)read.csv(p,stringsAsFactors=FALSE,check.names=FALSE)
  raw <- "data/raw/fiscal_raw_1947_1980.csv"
  workbooks <- c("data/raw/4_setor_publico.xls","data/raw/1_2_scn_consolidado.xls")
  soe <- "data/raw/script04_soe_investment_evidence.csv"
  original <- "output/estimates/fiscal_persistence_ar1.csv"
  freq <- "output/estimates/script14a/fiscal_shock_frequency_conversion.csv"
  shares <- "output/estimates/steady_state_fiscal_share_parameters.csv"
  protected <- c(raw,workbooks,soe,original,freq,shares,
    "R/04_fiscal_processes.R","R/04i_steady_state_fiscal_shares.R",
    "R/14a_final_shock_scale_reconciliation.R","output/estimates/fiscal_persistence_parameters.csv",
    "docs/parameter_registry.csv","dynare/baseline/brazil_1964_1980_final_v1.mod")
  check(all(file.exists(protected)),"Original sources and frozen pipeline files exist")
  hashes <- tools::md5sum(protected)
  d <- rd(raw);d <- d[order(d$year),,drop=FALSE]
  check(identical(as.integer(d$year),1947:1980)&&!anyDuplicated(d$year),
    "Exact 34-year fiscal calendar; no missing or duplicate years")
  cols <- c("tax_burden_global_pct_gdp","government_consumption_pct_gdp","government_investment_pct_gdp")
  noms <- c("government_consumption_nominal_r_thousand","government_investment_nominal_r_thousand","nominal_gdp_reconstructed_r_thousand")
  check(all(c(cols,noms)%in%names(d))&&all(is.finite(as.matrix(d[c(cols,noms)])))&&
    all(as.matrix(d[c(cols,noms)])>0),"All required fiscal values finite and positive")
  check(near(100*d[[noms[1]]]/d[[noms[3]]],d[[cols[2]]])&&
    near(100*d[[noms[2]]]/d[[noms[3]]],d[[cols[3]]]),"Nominal expenditure/GDP identities")
  # Independently fit exactly the original within-regime AR1, guarding all lag pairs.
  fit <- function(col,regimes) {
    pieces <- lapply(regimes,function(r){
      z <- d[d$year>=r[1]&d$year<=r[2],,drop=FALSE]
      check(identical(as.integer(z$year),seq.int(r[1],r[2])),"Consecutive years within estimation regime")
      v <- z[[col]]-mean(z[[col]])
      data.frame(year=z$year[-1],lag_year=head(z$year,-1),x=tail(v,-1),lag=head(v,-1))
    })
    a <- do.call(rbind,pieces)
    stopifnot(all(a$year-a$lag_year==1L))
    m <- lm(x~0+lag,data=a)
    r <- unname(coef(m)[1])
    data.frame(n=nrow(a),annual_rho=r,annual_se=unname(coef(summary(m))[1,2]),
      annual_sd_share=sigma(m)/100,endpoint_rho=if(r>0&&r<1)r^.25 else NA_real_)
  }
  nm <- c("rhotau","rhoG","rhoIG")
  regimes <- list(list(c(1947,1963),c(1968,1980)),list(c(1947,1973),c(1974,1980)),list(c(1947,1978)))
  estimates <- do.call(rbind,lapply(1:3,function(i)cbind(parameter=nm[i],fit(cols[i],regimes[[i]]))))
  old <- rd(original);old <- old[match(nm,old$parameter),,drop=FALSE]
  check(near(estimates$annual_rho,old$rho_annual)&&near(estimates$endpoint_rho,old$rho_quarterly_equivalent)&&
    near(estimates$annual_sd_share,old$annual_innovation_sd_share)&&
    near(estimates$annual_se,old$rho_annual_se)&&all(estimates$n==old$n_ar_observations),
    "Original persistence, uncertainty, residual scales and sample sizes reproduced")
  sensitivity <- do.call(rbind,lapply(1:3,function(i){
    ss <- list(selected=regimes[[i]],full_no_break=list(c(1947,1980)),
      pre_oil=list(c(1947,1972)),post_reform=list(c(1968,1980)),baseline_window=list(c(1968,1972)))
    do.call(rbind,lapply(names(ss),function(k)cbind(parameter=nm[i],scenario=k,fit(cols[i],ss[[k]]))))
  }))
  # Negative annual rho is a result, not silently truncated to a quarterly root.
  wr(estimates,"ar1_reproduction.csv");wr(sensitivity,"sample_sensitivity.csv")
  # Reuse Script14a paired candidates and verify the original moments.
  f <- rd(freq);f <- f[match(nm,f$persistence_name),,drop=FALSE]
  r <- estimates$annual_rho;s <- estimates$annual_sd_share
  rq <- estimates$endpoint_rho
  check(near(rq,f$point_rho)&&near(s,f$annual_sd_share)&&
    near(f$point_sd_share^2*(1+rq^2+rq^4+rq^6),s^2),"Script14a endpoint variance and persistence")
  agg <- function(x){h<-outer(1:4,1:4,"-");v<-mean(x^abs(h));c(acf=mean(x^(4+h))/v,var_ratio=v)}
  av <- vapply(f$average_rho,function(x)agg(x)[["var_ratio"]],numeric(1))
  check(near(vapply(f$average_rho,function(x)agg(x)[["acf"]],numeric(1)),r)&&
    near(f$average_sd_share^2/(1-f$average_rho^2)*av*(1-r^2),s^2),
    "Existing Script14a annual-average moment pairs reproduced")
  z <- d[d$year%in%1968:1972,,drop=FALSE]
  share <- colMeans(z[cols])/100
  p <- rd(shares)
  check(near(unname(share[2:3]),p$estimate[match(c("g_y","ig_y"),p$dynare_name)]),
    "Script04.1 existing general-government share anchors")
  map <- data.frame(parameter=nm,steady_share=unname(share),
    endpoint_rho=f$point_rho,endpoint_sd_share=f$point_sd_share,
    average_rho=f$average_rho,average_sd_share=f$average_sd_share,
    endpoint_sd_if_expenditure_proportional=c(NA_real_,f$point_sd_share[2:3]/share[2:3]),
    average_sd_if_expenditure_proportional=c(NA_real_,f$average_sd_share[2:3]/share[2:3]),
    current_mod_sd=c(.005,.010,.020),
    mapping_status=c("GDP-share tax deviation; confirm consolidated revenue coverage",
      "illustrative division by steady share, fixed GDP and prices only",
      "illustrative division by steady share, fixed GDP and prices only"))
  wr(map,"fiscal_unit_mapping.csv")
  # Original Excel reconciliation: scan year-aligned rows/columns in both
  # workbooks; identify exact proportional numerical matches with source labels.
  # A constant scale is allowed for currency denominations/percent units.
  # Matching values alone do NOT establish institutional coverage.
  if(!requireNamespace("readxl",quietly=TRUE))stop("Install readxl before running")
  targets <- d[c(cols,noms)]
  targets$tax_nominal_implied <- d[[cols[1]]]*d[[noms[3]]]/100
  result <- list();inventory <- list();series <- list()
  clean_num <- function(x)suppressWarnings(as.numeric(trimws(x)))
  label <- function(x)paste(unique(x[!is.na(x)&nzchar(trimws(x))]),collapse=" | ")
  for(path in workbooks)for(sh in readxl::excel_sheets(path)){
    a <- as.matrix(readxl::read_excel(path,sheet=sh,range=readxl::cell_limits(c(1,1),c(NA,NA)),
      col_names=FALSE,col_types="text",.name_repair="minimal"))
    if(!length(a))next
    n <- matrix(clean_num(as.vector(a)),nrow=nrow(a),ncol=ncol(a))
    inventory[[length(inventory)+1L]] <- data.frame(file=basename(path),sheet=sh,rows=nrow(a),cols=ncol(a),
      header=label(as.vector(a[seq_len(min(5,nrow(a))),seq_len(min(8,ncol(a))),drop=FALSE])))
    for(orientation in c("years_down","years_across")){
      b <- if(orientation=="years_down")n else t(n)
      tx <- if(orientation=="years_down")a else t(a)
      for(j in seq_len(ncol(b))){
        ix <- match(1947:1980,b[,j])
        if(anyNA(ix)||any(diff(ix)<=0))next
        for(k in setdiff(seq_len(ncol(b)),j)){
          v <- b[ix,k]
          if(any(!is.finite(v)))next
          headrows <- seq_len(min(ix)-1L)
          hdr <- label(c(tx[headrows,k],tx[headrows,j]))
          loc <- paste0(if(orientation=="years_down")"column "else "row ",k)
          id <- paste(basename(path),sh,orientation,j,k,sep=":")
          series[[id]] <- list(v=v,file=basename(path),sheet=sh,orientation=orientation,axis=j,location=loc,label=hdr)
          for(targ in names(targets)){
            y <- targets[[targ]]
            scale <- median(v/y)
            if(!is.finite(scale)||scale<=0)next
            err <- max(abs(v/(scale*y)-1))
            if(err<1e-6)result[[length(result)+1L]] <- data.frame(target=targ,file=basename(path),sheet=sh,
              orientation=orientation,year_axis=j,series_location=loc,source_label=hdr,
              workbook_units_per_csv_unit=scale,max_relative_error=err,match_type="direct_constant_scale",stringsAsFactors=FALSE)
          }
        }
      }
    }
  }
  matches <- if(length(result))do.call(rbind,result)else data.frame(target=character(),file=character(),
    sheet=character(),orientation=character(),year_axis=integer(),series_location=character(),
    source_label=character(),workbook_units_per_csv_unit=double(),max_relative_error=double(),match_type=character())
  # When taxes are supplied as nominal revenue, reconcile tax ratio using
  # a matched GDP series or the documented common CSV currency scale.
  # No arbitrary year-varying scaling, no circular inference from stored ratios.
  wr(do.call(rbind,inventory),"ibge_workbook_inventory.csv")
  wr(matches,"ibge_source_matches.csv")
  status <- data.frame(target=names(targets),direct_numeric_matches=vapply(names(targets),function(k)sum(matches$target==k),integer(1)))
  status$status <- ifelse(status$direct_numeric_matches>0,"NUMERIC_MATCH_REVIEW_LABEL","NOT_DIRECTLY_RECONCILED")
  wr(status,"ibge_source_status.csv")
  cat("\n--- ORIGINAL WORKBOOK SOURCE RECONCILIATION ---\n")
  print(status,row.names=FALSE)
  if(nrow(matches))print(matches,row.names=FALSE)
  if(any(status$direct_numeric_matches[match(noms,status$target)]==0L))
    cat("REVIEW: GDP may be reconstructed from expenditure components; unmatched source lines are not validated.\n")
  # Bounded annual evidence panel. Values copied as published, no splice.
  e <- rd(soe)
  check(identical(as.integer(e$year),1970:1980),"Exact 11-year SOE evidence calendar")
  check(near(e$werneck_2h_federal_fixed_investment_pct_gdp,c(2.84,2.24,3.65,2.19,4.11,4.66,6.56,6.2,8.02,12.33,8.2))&&
    near(e$werneck_2c_federal_fixed_investment_pct_gdp,c(2.54,2.24,3.65,2.19,4.11,4.65,6.56,6.2,8.02,12.33,8.2)),
    "Werneck table-image transcription anchors (separate source columns)")
  check(near(e$coes_a15_soe_real_investment_pct_real_gdp,c(3.1,2.4,4,2.4,4.4,4.8,7.2,6.7,8.4,8.7,4.3)),
    "Coes A15 provisional text transcription anchors; image verification pending")
  check(sum(!is.na(e$werneck_3g_federal_fixed_investment_pct_gdp))==1L&&
    near(tail(e$werneck_3g_federal_fixed_investment_pct_gdp,1),4.5),"Werneck 1980 alternative preserved")
  panel <- merge(d[c("year",cols)],e,by="year",all.x=TRUE,sort=TRUE)
  check(identical(as.integer(panel$year),1947:1980)&&all(is.na(panel$werneck_2h_federal_fixed_investment_pct_gdp[panel$year<1970])),
    "No fabricated pre-1970 SOE observations")
  panel$werneck_2c_minus_2h_pp <- panel$werneck_2c_federal_fixed_investment_pct_gdp-panel$werneck_2h_federal_fixed_investment_pct_gdp
  panel$werneck_2h_minus_coes_a15_pp <- panel$werneck_2h_federal_fixed_investment_pct_gdp-panel$coes_a15_soe_real_investment_pct_real_gdp
  panel$werneck_2h_minus_3g_pp <- panel$werneck_2h_federal_fixed_investment_pct_gdp-panel$werneck_3g_federal_fixed_investment_pct_gdp
  wr(panel,"annual_fiscal_soe_evidence.csv")
  # Compare within source; do not add nominal and real shares or interpret gross
  # enterprise investment as government's borrowing requirement.
  period <- list(pre_oil_overlap=1970:1972,first_shock_pnd=1974:1978,full_pnd_window=1974:1979,second_shock=1979:1980)
  summary <- do.call(rbind,lapply(names(period),function(k){
    a <- panel[panel$year%in%period[[k]],,drop=FALSE]
    data.frame(period=k,n=nrow(a),government_investment_pct=mean(a[[cols[3]]]),
      werneck_2h_soe_pct=mean(a$werneck_2h_federal_fixed_investment_pct_gdp),
      coes_a15_soe_real_pct_provisional=mean(a$coes_a15_soe_real_investment_pct_real_gdp))
  }))
  wr(summary,"soe_period_comparison.csv")
  wr(data.frame(source="A Monetary and Fiscal History of Brazil, Table 2 (IBGE historical statistics)",
    period=c("1960-1972","1973-1980"),soe_pct_gdp=c(2.2,4.7),
    use="period-level cross-check only; not annual data"),"soe_literature_period_crosscheck.csv")
  check(near(summary$werneck_2h_soe_pct[1:3],c(2.91,5.91,6.98))&&
    near(summary$coes_a15_soe_real_pct_provisional[1:3],c(3.166666666666667,6.3,6.7)),"Within-source period means")
  check(identical(hashes,tools::md5sum(protected)),"All original source and model checksums unchanged")
  check(nrow(rd(file.path(out,"annual_fiscal_soe_evidence.csv")))==34L&&
    near(rd(file.path(out,"ar1_reproduction.csv"))$endpoint_rho,estimates$endpoint_rho),"Output read-back")
  cat("\n--- ORIGINAL PERSISTENCE ---\n");print(estimates,row.names=FALSE)
  cat("\n--- TARGETED SAMPLE SENSITIVITY ---\n");print(sensitivity,row.names=FALSE)
  cat("\n--- SCRIPT14a UNIT MAPPING (illustrative, not promoted) ---\n");print(map,row.names=FALSE)
  cat("\n--- SOE PERIOD COMPARISON ---\n");print(summary,row.names=FALSE)
  cat("\n--- SOURCE DISAGREEMENT ---\n");print(panel[panel$year%in%c(1970,1975,1979,1980),c("year","werneck_2c_minus_2h_pp","werneck_2h_minus_coes_a15_pp","werneck_2h_minus_3g_pp")],row.names=FALSE)
  cat("\nSCRIPT 04 NUMERICAL AUDIT COMPLETE; inspect source matches and provisional evidence before final source acceptance.\n")
})
