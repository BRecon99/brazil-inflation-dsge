# =============================================================================
# SCRIPT 13 -- MONETARY POLICY DIAGNOSTICS AND CANDIDATE CALIBRATION (Paper I)
# ARCHIVAL REVISION 2 -- December 2026; requires revised Script 013.
# Review 13-R1 through 13-R4 and D04 in docs/paper1_monetary_external_review_register.md
# before adopting rdom_ss. Reopen Script 09 if return mappings conflict.
# Base R. Run from repository root after Script 013. No live model changes.
# Observed overnight rate is a market proxy, NOT an identified policy instrument.
# All rates/log inflation/depreciation: quarterly decimal log units.
# Candidates below are deliberately rounded scenarios, not structural estimates.
# =============================================================================
local({
  root <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
  if (!dir.exists(file.path(root, "R"))) stop("Run from repository root (containing R/).")
  upstream <- file.path(root,"data","processed","script013")
  inp <- file.path(upstream,"monetary_policy_quarterly.csv")
  if (!file.exists(inp)) stop("Run Script 013 first: ",inp)
  out <- file.path(root,"output","estimates","script13")
  dir.create(out, recursive=TRUE, showWarnings=FALSE)
  check <- function(ok,msg) {
    if (!isTRUE(ok)) stop(msg,call.=FALSE)
    cat("PASS: ",msg,"\n",sep="")
  }
  wr <- function(x,n) write.csv(x,file.path(out,n),row.names=FALSE,na="")
  rd <- function(p) read.csv(p,stringsAsFactors=FALSE,check.names=FALSE)
  # Record all upstream CSV checksums, including snapshots and diagnostics.
  tracked <- c(list.files(upstream,pattern="[.]csv$",full.names=TRUE),
               list.files(file.path(root,"data","raw","monetary_policy_script013"),pattern="[.]csv$",full.names=TRUE),
               list.files(file.path(root,"output","estimates","script013"),pattern="[.]csv$",full.names=TRUE))
  tracked <- sort(unique(c(tracked, list.files(file.path(root,"data","raw","conjuntura_1977_04"),recursive=TRUE,full.names=TRUE), list.files(file.path(root,"data","processed","script013a"),pattern="[.]csv$",full.names=TRUE))))
  before <- tools::md5sum(tracked)
  q <- rd(inp)
  req <- c("quarter","year","i_log_q_avg","igp_log_q","fx_log_depreciation_q","cpi_log_q","output_gap")
  check(all(req %in% names(q)),"Script 013 quarterly schema")
  calendar <- paste0(rep(1964:1980,each=4),"Q",rep(1:4,17))
  check(identical(q$quarter,calendar) && all(q$year==rep(1964:1980,each=4)),"Exact 68-quarter calendar and order")
  # read.csv can return logical columns for all-missing optional series.
  cols <- setdiff(req,c("quarter","year"))
  for (nm in cols) {
    x <- q[[nm]]
    if (is.logical(x) && all(is.na(x))) x <- as.numeric(x)
    check(is.numeric(x) && all(is.na(x)|is.finite(x)),paste("Numeric or missing:",nm))
    q[[nm]] <- x
  }
  check(all(is.na(q$i_log_q_avg[q$year<1974])) && all(is.finite(q$i_log_q_avg[q$year>=1974])),"Exactly 28 rate observations; no fabricated pre-1974 rates")
  check(all(is.finite(q$igp_log_q)),"Complete IGP-DI series")
  # Explicit optional override, no automatic ambiguous file selection.
  # Contracts identical to Script 013: quarter,cpi_log_q or quarter,output_gap.
  optional <- function(env,col) {
    p <- Sys.getenv(env,unset="")
    if (!nzchar(p)) return(if (any(is.finite(q[[col]]))) "Script013_panel" else "not_mapped")
    d <- rd(p)
    if (!all(c("quarter",col) %in% names(d))) stop(env,": expected quarter and ",col)
    check(!anyNA(d$quarter) && !anyDuplicated(d$quarter) && all(grepl("^[0-9]{4}Q[1-4]$",d$quarter)),paste(env,"valid quarter keys"))
    check(is.numeric(d[[col]]) && all(is.na(d[[col]])|is.finite(d[[col]])),paste(env,"valid numeric values"))
    z <- d[[col]][match(q$quarter,d$quarter)]
    check(any(is.finite(z)),paste(env,"matched observations"))
    q[[col]] <<- z
    p <- normalizePath(p,winslash="/",mustWork=TRUE)
    tracked <<- sort(unique(c(tracked,p)))
    before <<- tools::md5sum(tracked)
    p
  }
  cpi_status <- optional("SCRIPT013_CPI_CSV","cpi_log_q")
  gap_status <- optional("SCRIPT013_GAP_CSV","output_gap")
  lag1 <- function(x) c(NA_real_,head(x,-1L))
  for (nm in cols) q[[paste0(nm,"_l1")]] <- lag1(q[[nm]])
  q$t <- seq_len(nrow(q))
  rate_fields <- c(overnight_original="i_log_q_avg", overnight_direct="archive_overnight_log_q",
                   ORTN="archive_ortn_log_q", letras_cambio="archive_lc_log_q", savings="archive_savings_log_q",
                   LTN91_provisional="archive_ltn91_log_q_provisional", hybrid="archive_ortn_then_overnight_log_q_hybrid")
  expected <- c(28L,28L,45L,48L,46L,40L,61L)
  check(all(rate_fields %in% names(q)),"Revised Script 013 archival rate schema; do not use old core database")
  for (j in seq_along(rate_fields)) {
    x <- q[[rate_fields[j]]]
    check(is.numeric(x) && all(is.na(x)|is.finite(x)) && sum(is.finite(x))==expected[j],paste("Archival coverage",names(rate_fields)[j],expected[j]))
  }
  check(identical(is.na(q$archive_overnight_log_q),is.na(q$i_log_q_avg)) && max(abs(q$archive_overnight_log_q-q$i_log_q_avg),na.rm=TRUE)<1e-5,"Direct monthly overnight agrees within rounding")
  hy <- ifelse(q$year<1974,q$archive_ortn_log_q,q$archive_overnight_log_q)
  check(isTRUE(all.equal(hy,q$archive_ortn_then_overnight_log_q_hybrid,tolerance=1e-10)),"Explicit ORTN/overnight splice, no fabricated observations")
  if (!nzchar(Sys.getenv("SCRIPT013_CPI_CSV",""))) {
    check(sum(is.finite(q$cpi_log_q))==64L,"Project IGPC coverage: 64 observed quarters")
    ss <- q$year %in% 1968:1972
    check(all(is.finite(q$cpi_log_q[ss])) && abs(exp(mean(q$cpi_log_q[ss]))-1.0489952511)<1e-8,"Project IGPC reproduces steady-state gross inflation")
  }
  # OLS covariance matrices; Newey-West Bartlett weights with exact calendar
  # distances (never treat observations separated by missing quarters as adjacent).
  vcovs <- function(X,e,t) {
    n <- nrow(X); k <- ncol(X)
    bread <- solve(crossprod(X))
    U <- X*as.numeric(e)
    meat <- crossprod(U)
    nw <- meat
    for (l in 1:2) {
      idx <- match(t-l,t)
      good <- which(!is.na(idx))
      if (length(good)) {
        G <- crossprod(U[good,,drop=FALSE],U[idx[good],,drop=FALSE])
        nw <- nw+(1-l/3)*(G+t(G))
      }
    }
    list(OLS=bread*sum(e^2)/(n-k),HC1=bread%*%meat%*%bread*n/(n-k),NW2=bread%*%nw%*%bread*n/(n-k))
  }
  specs <- data.frame(id=c("AR1","IGP_current","IGP_lagged","IGP_FX_current","IGP_FX_lagged","CPI_current","CPI_lagged","CPI_FX_current","CPI_FX_lagged","IGP_gap_current","CPI_gap_current","IGP_full_current","CPI_full_current","IGP_full_lagged","CPI_full_lagged"),
                      inflation=c("none","igp","igp","igp","igp","cpi","cpi","cpi","cpi","igp","cpi","igp","cpi","igp","cpi"),
                      timing=c("none","current","lagged","current","lagged","current","lagged","current","lagged","current","current","current","current","lagged","lagged"),
                      fx=c(FALSE,FALSE,FALSE,TRUE,TRUE,FALSE,FALSE,TRUE,TRUE,FALSE,FALSE,TRUE,TRUE,TRUE,TRUE),
                      gap=c(FALSE,FALSE,FALSE,FALSE,FALSE,FALSE,FALSE,FALSE,FALSE,TRUE,TRUE,TRUE,TRUE,TRUE,TRUE),stringsAsFactors=FALSE)
  windows <- list(full=1974:1980,exclude_1980=1974:1979,post_1974=1975:1980,pre_second_shock=1974:1978)
  summaries <- list(); coefficients <- list(); mapped <- list(); skipped <- list(); residuals <- list()
  fit_one <- function(s,w,yrs,omit=NA_integer_,store=TRUE,rate="i_log_q_avg",instrument="overnight_original",eligible=rep(TRUE,nrow(q))) {
    vars <- "i_log_q_avg_l1"
    suffix <- if(s$timing=="lagged") "_l1" else ""
    if(s$inflation!="none") vars <- c(vars,paste0(s$inflation,"_log_q",suffix))
    if(s$fx) vars <- c(vars,paste0("fx_log_depreciation_q",suffix))
    if(s$gap) vars <- c(vars,paste0("output_gap",suffix))
    f <- reformulate(vars,response="i_log_q_avg")
    z <- q
    z$i_log_q_avg <- q[[rate]]
    z$i_log_q_avg_l1 <- lag1(q[[rate]])
    z <- z[z$year %in% yrs & eligible & (is.na(omit)|z$t!=omit),,drop=FALSE]
    z <- z[complete.cases(z[,c("i_log_q_avg",vars),drop=FALSE]),,drop=FALSE]
    n <- nrow(z); k <- length(vars)+1L
    fail <- function(reason) {
      if(store) skipped[[length(skipped)+1L]] <<- data.frame(instrument=instrument,spec=s$id,window=w,n=n,k=k,reason=reason)
      NULL
    }
    # Conservative minimum: at least 15 observations and 10 residual df.
    if(n<max(15L,k+10L)) return(fail("insufficient_complete_observations"))
    X <- model.matrix(f,z)
    if(qr(X)$rank<k) return(fail("rank_deficient"))
    cond <- kappa(X,exact=TRUE)
    if(!is.finite(cond)||cond>1e8) return(fail("ill_conditioned_design"))
    m <- lm(f,data=z); b <- coef(m); e <- residuals(m); df <- df.residual(m)
    V <- tryCatch(vcovs(X,e,z$t),error=function(e) NULL)
    if(is.null(V)) return(fail("covariance_failure"))
    rho <- unname(b["i_log_q_avg_l1"])
    # Near-unit-root ratios unstable; do not publish mapped ratios if denominator small.
    admiss <- is.finite(rho) && abs(rho)<1 && (1-rho)>=0.05
    ids <- setdiff(names(b),c("(Intercept)","i_log_q_avg_l1"))
    sm <- summary(m)
    cooks <- cooks.distance(m)
    result <- data.frame(instrument=instrument,spec=s$id,window=w,n=n,k=k,df=df,start=z$quarter[1],end=tail(z$quarter,1),rho=rho,
                         r_squared=sm$r.squared,adj_r_squared=sm$adj.r.squared,residual_sd=sm$sigma,condition_number=cond,
                         residual_lag1_cor=if(all(diff(z$t)==1)) cor(head(e,-1),tail(e,-1)) else NA_real_,
                         max_cooks_distance=max(cooks),max_cooks_quarter=z$quarter[which.max(cooks)],
                         mapping_status=if(admiss) "conditional_mapping_only" else "rho_near_unit_or_nonstationary",stringsAsFactors=FALSE)
    if(!store) return(c(rho=rho,phi_pi=if(admiss && s$inflation!="none") unname(b[paste0(s$inflation,"_log_q",suffix)]/(1-rho)) else NA_real_,sigma=sm$sigma))
    summaries[[length(summaries)+1L]] <<- result
    residuals[[length(residuals)+1L]] <<- data.frame(instrument=instrument,spec=s$id,window=w,quarter=z$quarter,actual=z$i_log_q_avg,fitted=fitted(m),residual=e,cooks_distance=cooks)
    for(v in names(V)) {
      se <- sqrt(pmax(diag(V[[v]]),0)); crit <- qt(.975,df)
      coefficients[[length(coefficients)+1L]] <<- data.frame(instrument=instrument,spec=s$id,window=w,covariance=v,term=names(b),estimate=unname(b),se=unname(se),ci_low=unname(b-crit*se),ci_high=unname(b+crit*se),n=n,df=df)
      for(term in ids) {
        phi <- sphi <- NA_real_
        if(admiss) {
          phi <- unname(b[term]/(1-rho))
          g <- setNames(rep(0,k),names(b)); g[term] <- 1/(1-rho); g["i_log_q_avg_l1"] <- b[term]/(1-rho)^2
          vv <- as.numeric(t(g)%*%V[[v]]%*%g)
          if(is.finite(vv)&&vv>=-1e-12) sphi <- sqrt(max(vv,0))
        }
        mapped[[length(mapped)+1L]] <<- data.frame(instrument=instrument,spec=s$id,window=w,covariance=v,term=term,rho=rho,impact_coefficient=unname(b[term]),conditional_long_run=phi,delta_se=sphi,ci_low=phi-crit*sphi,ci_high=phi+crit*sphi,status=result$mapping_status)
      }
    }
    invisible(result)
  }
  for(j in seq_len(nrow(specs))) for(w in names(windows)) fit_one(specs[j,,drop=FALSE],w,windows[[w]])
  fit_table <- do.call(rbind,summaries); coef_table <- do.call(rbind,coefficients); map_table <- do.call(rbind,mapped); resid_table <- do.call(rbind,residuals)
  skip_table <- if(length(skipped)) do.call(rbind,skipped) else data.frame(instrument=character(),spec=character(),window=character(),n=integer(),k=integer(),reason=character())
  core <- fit_table[fit_table$window=="full" & fit_table$spec %in% c("AR1","IGP_current","IGP_lagged"),,drop=FALSE]
  check(nrow(core)==3L && all(core$n==27L),"Three core regressions use 27 observed quarters")
  # Regression anchors independently reconstructed from Script 013 snapshots.
  # Tolerance allows CSV serialization; fail if inputs/conversion unexpectedly change.
  get_core <- function(s,col) core[[col]][match(s,core$spec)]
  check(abs(get_core("AR1","rho")-0.87065696)<1e-6 && abs(get_core("IGP_current","rho")-0.80874212)<1e-6 && abs(get_core("IGP_lagged","rho")-0.81517579)<1e-6,"Independent snapshot regression anchors")
  get_phi <- function(s) {
    v <- map_table[map_table$spec==s & map_table$window=="full" & map_table$covariance=="OLS",,drop=FALSE]
    v$conditional_long_run[1]
  }
  check(abs(get_phi("IGP_current")-0.42944378)<1e-6 && abs(get_phi("IGP_lagged")-0.54000514)<1e-6,"Independent inflation-response mapping anchors")
  # Leave-one-quarter-out diagnostic for the two core conditional specifications.
  loo <- list()
  for(sid in c("IGP_current","IGP_lagged")) {
    s <- specs[specs$id==sid,,drop=FALSE]
    for(tt in q$t[q$year>=1974 & is.finite(q$i_log_q_avg_l1)]) {
      a <- fit_one(s,"full",windows$full,omit=tt,store=FALSE)
      if(!is.null(a)) loo[[length(loo)+1L]] <- data.frame(spec=sid,omitted_quarter=q$quarter[q$t==tt],rho=unname(a["rho"]),phi_pi=unname(a["phi_pi"]),sigma=unname(a["sigma"]))
    }
  }
  loo_table <- do.call(rbind,loo)
  check(nrow(loo_table)==54L,"Leave-one-quarter-out diagnostics complete")
  # ---- Archival extension: distinct instruments; no pooling of raw returns ----
  # The legacy tables above remain exact overnight-only outputs for compatibility.
  summaries <- list(); coefficients <- list(); mapped <- list(); skipped <- list(); residuals <- list()
  aw <- list(available=1964:1980,pre_shock=1968:1972,pre_1974=1964:1973,
             overlap_1974_1976=1974:1976,overnight_window=1974:1980,exclude_1980=1964:1979,
             pre_second_shock=1964:1978,first_shock=1973:1974,between_shocks=1975:1978,second_shock=1979:1980)
  # Calendar gaps never create false adjacent lags. For restricted regimes, both
  # current and lagged observations must lie inside the window (unlike legacy windows).
  inside <- function(yrs) q$year %in% yrs & c(FALSE,head(q$year %in% yrs,-1L))
  arch_specs <- specs[specs$id %in% c("AR1","IGP_current","IGP_lagged","IGP_FX_current","IGP_FX_lagged","CPI_current","CPI_lagged","CPI_FX_current","CPI_FX_lagged","IGP_full_current","CPI_full_current"),,drop=FALSE]
  for (inst in names(rate_fields)) {
    for (w in names(aw)) for (j in seq_len(nrow(arch_specs))) {
      fit_one(arch_specs[j,,drop=FALSE],w,aw[[w]],rate=rate_fields[[inst]],instrument=inst,eligible=inside(aw[[w]]))
    }
  }
  # Identical observation sets for comparing IGP-DI against project IGPC.
  # No inference from differing missingness or timing.
  for (inst in names(rate_fields)) for (timing in c("current","lagged")) {
    suffix <- if(timing=="lagged") "_l1" else ""
    mask <- is.finite(q[[paste0("igp_log_q",suffix)]]) & is.finite(q[[paste0("cpi_log_q",suffix)]])
    for (infl in c("IGP","CPI")) {
      sid <- paste(infl,timing,sep="_")
      fit_one(specs[specs$id==sid,,drop=FALSE],"matched_inflation_available",1964:1980,rate=rate_fields[[inst]],instrument=inst,eligible=mask)
    }
  }
  # Pairwise common-sample comparisons with direct overnight. Require BOTH
  # current and lagged values of each rate, including the post-splice lag.
  for (inst in c("ORTN","letras_cambio","savings","LTN91_provisional","hybrid","overnight_original")) {
    x <- q[[rate_fields[[inst]]]]; b <- q$archive_overnight_log_q
    mask <- is.finite(x)&is.finite(lag1(x))&is.finite(b)&is.finite(lag1(b))&inside(1974:1980)
    for (who in c("overnight_direct",inst)) for (sid in c("AR1","IGP_current","IGP_lagged","CPI_current","CPI_lagged")) {
      fit_one(specs[specs$id==sid,,drop=FALSE],paste0("common_with_",inst),1974:1980,rate=rate_fields[[who]],instrument=who,eligible=mask)
    }
  }
  # Splice sensitivity: omit first mixed-instrument transition observation.
  for (sid in c("AR1","IGP_current","IGP_lagged","CPI_current","CPI_lagged")) {
    fit_one(specs[specs$id==sid,,drop=FALSE],"hybrid_drop_switch",1964:1980,rate=rate_fields[["hybrid"]],instrument="hybrid",eligible=q$quarter!="1974Q1")
  }
  arch_fit <- do.call(rbind,summaries); arch_coef <- do.call(rbind,coefficients)
  arch_map <- do.call(rbind,mapped); arch_resid <- do.call(rbind,residuals)
  arch_skip <- if(length(skipped)) do.call(rbind,skipped) else skip_table[FALSE,,drop=FALSE]
  # Independently verified 013a anchors (IGP regressions).
  anchor <- function(inst,sid,n,rho,phi) {
    a <- arch_fit[arch_fit$instrument==inst & arch_fit$window=="available" & arch_fit$spec==sid,,drop=FALSE]
    b <- arch_map[arch_map$instrument==inst & arch_map$window=="available" & arch_map$spec==sid & arch_map$covariance=="HC1",,drop=FALSE]
    check(nrow(a)==1L && nrow(b)==1L && a$n==n && abs(a$rho-rho)<1e-6 && abs(b$conditional_long_run-phi)<1e-6,paste("013a independent anchor",inst,sid))
  }
  anchor("overnight_direct","IGP_current",27,.808779155717,.4294657847825)
  anchor("ORTN","IGP_lagged",44,.773428698440,.2906493558234)
  anchor("hybrid","IGP_current",60,.797258494038,.4759487158681)
  anchor("hybrid","IGP_lagged",60,.798575611357,.5542528681526)
  anchor("LTN91_provisional","IGP_current",39,.909484456180,.7542661731811)
  # Mark source status on all archival regression tables; LTN not promoted.
  source_status <- function(x) ifelse(x=="LTN91_provisional","provisional_table_transcription",ifelse(x=="hybrid","mixed_instrument_robustness_only",ifelse(x %in% c("overnight_direct","overnight_original"),"observed_market_proxy","distinct_financial_return_annualization_assumed")))
  arch_fit$source_status <- source_status(arch_fit$instrument)
  arch_map$source_status <- source_status(arch_map$instrument)
  arch_coef$source_status <- source_status(arch_coef$instrument)
  arch_resid$source_status <- source_status(arch_resid$instrument)
  # Leave-one-quarter-out for each successfully estimated full simple rule.
  alo <- list(); expected_loo <- 0L
  simple <- c("IGP_current","IGP_lagged","CPI_current","CPI_lagged")
  for (inst in names(rate_fields)) for (sid in simple) {
    rr <- arch_resid[arch_resid$instrument==inst & arch_resid$window=="available" & arch_resid$spec==sid,,drop=FALSE]
    expected_loo <- expected_loo+nrow(rr)
    for (qq in rr$quarter) {
      a <- fit_one(specs[specs$id==sid,,drop=FALSE],"available",1964:1980,omit=match(qq,q$quarter),store=FALSE,rate=rate_fields[[inst]],instrument=inst)
      alo[[length(alo)+1L]] <- data.frame(instrument=inst,spec=sid,omitted_quarter=qq,rho=if(is.null(a)) NA_real_ else unname(a["rho"]),phi_pi=if(is.null(a)) NA_real_ else unname(a["phi_pi"]),sigma=if(is.null(a)) NA_real_ else unname(a["sigma"]),status=if(is.null(a)) "fit_failed" else "diagnostic_only")
    }
  }
  arch_loo <- do.call(rbind,alo)
  check(nrow(arch_loo)==expected_loo,"Archival leave-one-out attempts cover every fitted observation")
  # Break diagnostics on the hybrid: classical nested F test is descriptive,
  # NOT causal or robust to heteroskedasticity. Date is chosen by instrument switch.
  # Exclude the mixed transition row, fit same complete observations to all models.
  breaks <- list()
  for (infl in c("igp","cpi")) for (timing in c("current","lagged")) {
    z <- data.frame(rate=hy,lagrate=lag1(hy),infl=q[[paste0(infl,"_log_q",if(timing=="lagged") "_l1" else "")]],post=as.integer(q$year>=1974),quarter=q$quarter)
    z <- z[complete.cases(z)&z$quarter!="1974Q1",,drop=FALSE]
    if(nrow(z)>=25 && all(table(factor(z$post,levels=0:1))>=12)) {
      m0 <- lm(rate~lagrate+infl,z); m1 <- lm(rate~lagrate+infl+post,z); m2 <- lm(rate~post*(lagrate+infl),z)
      if(m2$rank==6L) {
        aa <- anova(m0,m1,m2)
        breaks[[length(breaks)+1L]] <- data.frame(inflation=infl,timing=timing,n=nrow(z),n_pre=sum(z$post==0),n_post=sum(z$post==1),step_intercept=unname(coef(m1)["post"]),F_intercept=aa$F[2],p_intercept=aa$`Pr(>F)`[2],F_slopes_given_intercept=aa$F[3],p_slopes_given_intercept=aa$`Pr(>F)`[3],status="classical_nested_F_descriptive_instrument_and_regime_change_confounded")
      }
    }
  }
  break_table <- if(length(breaks)) do.call(rbind,breaks) else data.frame(status="insufficient_data_or_rank")
  # Historical steady-state reconciliation; use matched inflation quarters per
  # instrument, especially LTN (1971-72 only). This is NOT a selection of beta.
  ss_window <- q$year %in% 1968:1972
  ss_table <- do.call(rbind,lapply(names(rate_fields),function(inst) {
    x <- q[[rate_fields[[inst]]]]
    do.call(rbind,lapply(c("igp_log_q","cpi_log_q"),function(infl) {
      ok <- ss_window & is.finite(x)&is.finite(q[[infl]])
      n <- sum(ok); r <- if(n) mean(x[ok]) else NA_real_; p <- if(n) mean(q[[infl]][ok]) else NA_real_
      data.frame(instrument=inst,inflation=infl,n=n,start=if(n) q$quarter[which(ok)[1]] else NA_character_,end=if(n) tail(q$quarter[ok],1) else NA_character_,mean_log_rate=r,mean_log_inflation=p,gross_nominal=exp(r),gross_inflation=exp(p),implied_beta_stationary=exp(p-r),realized_log_rate_proxy=r-p,status="historical_matched_benchmark_not_live_beta_or_i_ss")
    }))
  }))
  # Instrument overlap: not a test of structural equivalence.
  overlap_table <- do.call(rbind,lapply(setdiff(names(rate_fields),c("overnight_direct","hybrid")),function(inst) {
    a <- q[[rate_fields[[inst]]]]; b <- q$archive_overnight_log_q; ok <- is.finite(a)&is.finite(b)
    data.frame(instrument=inst,n=sum(ok),correlation=if(sum(ok)>2) cor(a[ok],b[ok]) else NA_real_,mean_overnight_minus_comparator=if(any(ok)) mean(b[ok]-a[ok]) else NA_real_,status=source_status(inst))
  }))
  # Monetary-quantity evidence kept descriptive: a real balance decline is not
  # itself an exogenous tightening. Compare log growth with contemporaneous prices.
  check(all(c("archive_base_growth_log_q","archive_base_growth_yoy_pct","archive_base_eoq_mn","archive_ortn_correction_log_q") %in% names(q)),"Archival monetary quantity and indexation fields present")
  money_table <- data.frame(quarter=q$quarter,base_eoq_mn=q$archive_base_eoq_mn,base_growth_log_q=q$archive_base_growth_log_q,base_growth_yoy_pct=q$archive_base_growth_yoy_pct,igp_log_q=q$igp_log_q,project_IGPC_log_q=q$cpi_log_q,real_base_growth_IGP=q$archive_base_growth_log_q-q$igp_log_q,real_base_growth_IGPC=q$archive_base_growth_log_q-q$cpi_log_q,ortn_correction_log_q=q$archive_ortn_correction_log_q,status="descriptive_growth_not_identified_policy_shock")
  # A full-sample compact comparison and candidate-review inputs. Keep uncertainty
  # in the CSV and flag unavailable mappings (near-unit or nonstationary rho).
  review <- arch_map[arch_map$window=="available" & arch_map$spec %in% simple & arch_map$covariance=="HC1",,drop=FALSE]
  review$rho_candidate <- .8; review$phi_candidate <- .5
  review$phi_candidate_in_approx_interval <- with(review,ifelse(is.finite(ci_low)&is.finite(ci_high),ci_low<=.5 & ci_high>=.5,NA))
  review$unit_in_approx_interval <- with(review,ifelse(is.finite(ci_low)&is.finite(ci_high),ci_low<=1 & ci_high>=1,NA))
  review$decision <- "review_after_local_IGPC_results_no_automatic_recalibration"
  # Matched sample identity checks, including missing/insufficient regressions.
  for (inst in names(rate_fields)) for(timing in c("current","lagged")) {
    zz <- arch_resid[arch_resid$instrument==inst & arch_resid$window=="matched_inflation_available",,drop=FALSE]
    a <- zz$quarter[zz$spec==paste0("IGP_",timing)]; b <- zz$quarter[zz$spec==paste0("CPI_",timing)]
    if(length(a)&&length(b)) check(identical(a,b),paste("Matched inflation dates",inst,timing))
  }
  for(inst in c("ORTN","letras_cambio","savings","LTN91_provisional","hybrid","overnight_original")) for(sid in c("AR1","IGP_current","IGP_lagged","CPI_current","CPI_lagged")) {
    zz <- arch_resid[arch_resid$window==paste0("common_with_",inst)&arch_resid$spec==sid,,drop=FALSE]
    a <- zz$quarter[zz$instrument==inst]; b <- zz$quarter[zz$instrument=="overnight_direct"]
    if(length(a)&&length(b)) check(identical(a,b),paste("Matched instrument dates",inst,sid))
  }
  check(all(arch_fit$n>=15),"Archival regressions enforce minimum complete observations")
  check(all(is.na(q$i_log_q_avg[q$year<1974])),"Original observed rate not backfilled by archive")
  
  # Candidate choices deliberately fixed and transparent; not an automatic average
  # of endogenous regressions or an assertion of a pre-1974 policy regime.
  candidates <- data.frame(dynare_name=c("rho_i","phi_pi","phi_y","phi_E","sigma_i"),estimate=c(.8,.5,0,0,.014),
                           classification=c("diagnostic_informed_calibration","diagnostic_informed_regime_scenario","neutral_scenario_unidentified","excluded_direct_response_scenario","reduced_form_scale_calibration"),
                           status="candidate_pending_model_mapping",units=c("dimensionless","dimensionless","dimensionless","dimensionless","quarterly_decimal_log_rate_innovation"),
                           justification=c("Retain 0.80: overnight conditional IGP persistence near 0.81 and mixed-instrument hybrid near 0.80; review local IGPC evidence; not structural identification","Retain 0.50: overnight IGP responses 0.429 and 0.540; hybrid 0.476 and 0.554; review local IGPC evidence; not identified structural reaction","No validated quarterly gap or policy identification; zero avoids imposing an output response","Zero direct depreciation term until UIP/crawling-peg closure reviewed; not evidence of no exchange-rate policy","Retain overnight residual scale 0.014; hybrid near 0.010 as robustness; contains nonpolicy variation"),stringsAsFactors=FALSE)
  sensitivities <- data.frame(dynare_name=rep(candidates$dynare_name,c(5,6,5,4,5)),value=c(0,.5,.8,.87,.9,0,.25,.5,.75,1,1.5,-.25,-.125,0,.125,.25,0,.25,.5,1,.007,.009,.010,.014,.028))
  sensitivities$is_baseline <- sensitivities$value==candidates$estimate[match(sensitivities$dynare_name,candidates$dynare_name)]
  sensitivities$role <- ifelse(sensitivities$is_baseline,"selected_candidate","counterfactual_not_confidence_interval")
  # A rate-rule scenario with no smoothing is compatible with older architecture;
  # coefficients are interpreted as LR only in the smoothed rule.
  scenarios <- data.frame(scenario=c("baseline_smoothed","weak_no_smoothing","low_response","stronger_subunit","unit_response","active_rate_counterfactual"),rho_i=c(.8,0,.8,.8,.8,.8),phi_pi=c(.5,.5,.25,.75,1,1.5),phi_y=0,phi_E=0,sigma_i=.014)
  scenarios$impact_phi_pi <- (1-scenarios$rho_i)*scenarios$phi_pi
  scenarios$interpretation <- c("candidate; no historical extrapolation claim","alternative for original unsmoothed rule","weak response sensitivity","higher but below unity response","boundary comparison; not a determinacy result","Taylor coefficient above one; not sufficient for determinacy in full model")
  # Keep sigma_i defined as additive innovation OUTSIDE smoothing. If final model
  # puts shock inside (1-rho_i), convert scale accordingly, not now.
  mapping <- data.frame(object=c("rho_i","phi_pi","phi_y","phi_E","sigma_i","i_ss","CPI","output_gap","pre_1974_regime","FX_closure","innovation_identification","rate_units"),
                        status=c(rep("candidate_pending_model_mapping",5),"pending_steady_state_audit",if(cpi_status=="not_mapped") "pending" else "mapped_diagnostic_only",if(gap_status=="not_mapped") "pending" else "mapped_diagnostic_only",rep("pending_structural_review",4)),
                        action=c("Compare smoothed and unsmoothed equations; check actual Dynare name","Match CPI versus IGP and coefficient timing; no causal passivity claim","Check output definition, sign and trend; zero is neutral scenario","Check depreciation sign and joint UIP/peg closure; zero is baseline exclusion","Shock outside smoothing; inside smoothing divide by 1-rho; separate structural identification","Derive consistent nominal steady state from Euler and trend inflation; do not use post-1974 rate mean","Join project CPI in decimal quarterly log gross inflation; no silent IGP substitution","Join documented log output gap; no annual interpolation as observed quarterly GDP","Use separate historical returns and mixed-instrument splice as robustness; do not backfill observed overnight or claim homogeneous policy series","Nominal FX movements may be endogenous and mechanically linked to inflation; not separate independently imposed rule","Residual SD is not a pure monetary shock; no historical shock path identified","Direct monthly overnight verifies annualized conversion; archival return annualization remains assumed; log vs effective rate and timing review"),stringsAsFactors=FALSE)
  coverage <- data.frame(variable=c("overnight","IGP","FX","CPI","output_gap"),observations=sapply(q[,c("i_log_q_avg","igp_log_q","fx_log_depreciation_q","cpi_log_q","output_gap")],function(x) sum(is.finite(x))),source=c("Script013","Script013","Script013",cpi_status,gap_status),row.names=NULL)
  mechanisms <- data.frame(mechanism=c("nominal rate accommodation","fiscal dominance and financing","directed credit and administered rates","exchange-rate constraint","external costs and inertia"),
                           monetary_fiscal_view=c("subunit inflation response can amplify shocks in some regimes","fiscal backing and financing constrain policy","credit expansion can stimulate demand","depreciation raises import prices and changes real returns","nominal policy can influence propagation"),
                           structuralist_or_alternative_view=c("rates may respond endogenously to cost inflation","development financing and external debt constrain adjustment","segmentation and allocation matter beyond overnight rate","crawling peg and external constraint shape domestic prices","cost and indexation mechanisms may sustain inflation despite real credit slowdown"),
                           test=c("compare weak and strong policy scenarios; do not infer causality from OLS","combine with fiscal counterfactuals at whole-model audit","retain historical money and credit series as descriptive evidence","review UIP and peg closure before adding direct response","compare cost shocks and policy regimes holding other assumptions fixed"),stringsAsFactors=FALSE)
  check(nrow(candidates)==5L && !anyDuplicated(candidates$dynare_name) && all(is.finite(candidates$estimate)),"Five finite candidate parameters")
  check(candidates$estimate[1]>=0 && candidates$estimate[1]<1 && candidates$estimate[5]>0,"Smoothing and innovation scale admissible")
  check(all(table(sensitivities$dynare_name[sensitivities$is_baseline])==1L) && sum(sensitivities$is_baseline)==5L,"Exactly one sensitivity baseline per candidate")
  check(all(scenarios$impact_phi_pi==(1-scenarios$rho_i)*scenarios$phi_pi),"Scenario impact mapping consistent")
  check(all(is.na(q$i_log_q_avg[q$year<1974])),"Pre-1974 missing rates preserved")
  check(identical(before,tools::md5sum(tracked)),"Upstream inputs unchanged before output")
  wr(candidates,"monetary_policy_parameters_candidate.csv"); wr(sensitivities,"monetary_policy_sensitivity.csv"); wr(scenarios,"monetary_policy_regime_scenarios.csv")
  wr(fit_table,"monetary_policy_regression_summary.csv"); wr(coef_table,"monetary_policy_regression_coefficients.csv"); wr(map_table,"monetary_policy_conditional_long_run.csv"); wr(resid_table,"monetary_policy_regression_residuals.csv"); wr(skip_table,"monetary_policy_skipped_specifications.csv"); wr(loo_table,"monetary_policy_leave_one_out.csv")
  wr(q,"monetary_policy_diagnostic_panel.csv"); wr(coverage,"monetary_policy_coverage.csv"); wr(mapping,"model_mapping_queue.csv"); wr(mechanisms,"mechanisms_literature_comparison.csv")
  wr(arch_fit,"archive_regression_summary.csv"); wr(arch_coef,"archive_regression_coefficients.csv"); wr(arch_map,"archive_conditional_long_run.csv"); wr(arch_resid,"archive_regression_residuals.csv"); wr(arch_skip,"archive_skipped_specifications.csv"); wr(arch_loo,"archive_leave_one_out.csv")
  wr(break_table,"archive_hybrid_break_diagnostics.csv"); wr(ss_table,"archive_euler_steady_state_benchmarks.csv"); wr(overlap_table,"archive_instrument_overlap.csv"); wr(money_table,"archive_monetary_quantity_diagnostics.csv"); wr(review,"archive_candidate_review.csv")
  wr(data.frame(path=names(before),md5=unname(before)),"input_manifest.csv")
  check(identical(before,tools::md5sum(tracked)),"Upstream inputs unchanged after writing")
  back <- rd(file.path(out,"monetary_policy_parameters_candidate.csv"))
  check(identical(back$dynare_name,candidates$dynare_name) && isTRUE(all.equal(back$estimate,candidates$estimate)),"Candidate output read-back")
  cat("\n============================================================\nSCRIPT 13: MONETARY POLICY CALIBRATION COMPLETE (ARCHIVAL REVISION 2)\n============================================================\n")
  print(coverage,row.names=FALSE)
  cat("\nFULL-SAMPLE REGRESSIONS (DESCRIPTIVE)\n")
  print(fit_table[fit_table$window=="full",c("spec","n","rho","r_squared","residual_sd","mapping_status")],row.names=FALSE,digits=6)
  cat("\nFULL-SAMPLE CONDITIONAL LONG-RUN RESPONSES (HC1; approximate intervals)\n")
  print(map_table[map_table$window=="full" & map_table$covariance=="HC1",c("spec","term","impact_coefficient","conditional_long_run","delta_se","ci_low","ci_high")],row.names=FALSE,digits=6)
  cat("\nCORE SUBSAMPLE DIAGNOSTICS\n")
  print(fit_table[fit_table$spec %in% c("AR1","IGP_current","IGP_lagged"),c("spec","window","n","rho","residual_sd")],row.names=FALSE,digits=6)
  cat("\nLEAVE-ONE-OUT RANGES (core conditional regressions)\n")
  safe_range <- function(x) if(any(is.finite(x))) range(x[is.finite(x)]) else c(NA_real_,NA_real_)
  print(do.call(rbind,lapply(split(loo_table,loo_table$spec),function(z) data.frame(spec=z$spec[1],rho_min=safe_range(z$rho)[1],rho_max=safe_range(z$rho)[2],phi_min=safe_range(z$phi_pi)[1],phi_max=safe_range(z$phi_pi)[2]))),row.names=FALSE,digits=6)
  cat("\nCANDIDATES (NOT STRUCTURALLY IDENTIFIED)\n"); print(candidates[,c("dynare_name","estimate","classification","status")],row.names=FALSE)
  cat("\nPOLICY SCENARIOS\n"); print(scenarios[,c("scenario","rho_i","phi_pi","phi_y","phi_E","sigma_i","impact_phi_pi")],row.names=FALSE)
  cat("\nARCHIVAL FULL-SAMPLE CONDITIONAL REGRESSIONS (HC1; descriptive only)\n")
  print(merge(arch_fit[arch_fit$window=="available" & arch_fit$spec %in% simple,c("instrument","spec","n","rho","residual_sd")],review[,c("instrument","spec","conditional_long_run","delta_se","ci_low","ci_high","phi_candidate_in_approx_interval","unit_in_approx_interval")],by=c("instrument","spec"),sort=FALSE),row.names=FALSE,digits=6)
  cat("\nMATCHED INFLATION COMPARISONS (HC1)\n")
  print(arch_map[arch_map$window=="matched_inflation_available" & arch_map$covariance=="HC1",c("instrument","spec","rho","conditional_long_run","delta_se")],row.names=FALSE,digits=6)
  cat("\nCOMMON SAMPLE AND SWITCH ROBUSTNESS (IGP and IGPC; HC1)\n")
  print(arch_map[(arch_map$window %in% c("common_with_LTN91_provisional","hybrid_drop_switch")) & arch_map$covariance=="HC1",c("instrument","window","spec","rho","conditional_long_run","delta_se")],row.names=FALSE,digits=6)
  cat("\nHYBRID BREAK DIAGNOSTICS (descriptive)\n"); print(break_table,row.names=FALSE,digits=6)
  cat("\nMATCHED STEADY-STATE BENCHMARKS (not live parameters)\n"); print(ss_table,row.names=FALSE,digits=6)
  cat("\nArchival regressions:",nrow(arch_fit),"; skipped:",nrow(arch_skip),"; leave-one-out attempts:",nrow(arch_loo),"\n")
  cat("\nSkipped specifications:",nrow(skip_table),"(see CSV; missing optional data are not errors).\n")
  cat("Outputs:",out,"\nNo registry, Dynare, run_all.R or upstream modifications.\n")
  cat("Next: review local IGPC results and candidate decisions; update study notes; then productivity and remaining shocks.\n")
})
