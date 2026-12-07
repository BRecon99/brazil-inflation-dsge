# =============================================================================
# SCRIPT 013 -- MONETARY POLICY HISTORICAL EVIDENCE DATABASE (Paper I) -- ARCHIVAL REVISION 2
# Run from repository root. Base R core; optional jsonlite for Ipeadata FX API.
# No parameter selection, registry, Dynare, or upstream modifications.
# Source snapshots are deliberately frozen and missing observations remain NA.
# Integrates the validated April 1977 archive directly; 013a remains an independent audit.
# Run from the canonical repository root; no dependency on 013a generated outputs.
# =============================================================================
local({
  root <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
  if (!dir.exists(file.path(root, "R"))) stop("Run from the repository root (directory containing R/).")
  out <- file.path(root, "data", "processed", "script013")
  raw <- file.path(root, "data", "raw", "monetary_policy_script013")
  est <- file.path(root, "output", "estimates", "script013")
  for (p in c(out, raw, est)) dir.create(p, recursive = TRUE, showWarnings = FALSE)
  check <- function(ok, msg) {
    if (!isTRUE(ok)) stop(msg, call. = FALSE)
    cat("PASS: ", msg, "\n", sep = "")
  }
  wr <- function(x, p) write.csv(x, p, row.names = FALSE, na = "")
  lag1 <- function(x) c(NA_real_, head(x, -1L))
  lg <- function(x) log1p(x / 100)
  mdates <- seq(as.Date("1963-12-01"), as.Date("1980-12-01"), by = "month")
  qkey <- function(d) paste0(format(d, "%Y"), "Q", (as.integer(format(d, "%m")) - 1L) %/% 3L + 1L)
  m <- data.frame(date = mdates, quarter = qkey(mdates), stringsAsFactors = FALSE)
  # Validate immutable archival inputs before writing any outputs.
  archive_raw <- file.path(root,"data","raw","conjuntura_1977_04")
  archive_required <- c("monthly_panel.csv","quarterly_reference.csv","sources.csv","quality_checks.csv","Monetary_base.csv")
  check(all(file.exists(file.path(archive_raw,archive_required))),"Required archival files in canonical raw directory")
  archive_files <- list.files(archive_raw,recursive=TRUE,full.names=TRUE)
  archive_files <- sort(archive_files[!dir.exists(archive_files)])
  archive_hash <- tools::md5sum(archive_files)
  rd_archive <- function(n) read.csv(file.path(archive_raw,n),stringsAsFactors=FALSE,check.names=FALSE,na.strings=c("","NA"))
  am <- rd_archive("monthly_panel.csv")
  aq <- rd_archive("quarterly_reference.csv")
  asources <- rd_archive("sources.csv")
  aquality <- rd_archive("quality_checks.csv")
  check(identical(as.character(am$date),format(mdates,"%Y-%m-%d")) && identical(as.character(am$quarter),m$quarter),"Archive monthly dates and quarter keys aligned")
  # Ipeadata PAN12_TJOVER12, monthly annualized %, Jan 1974-Dec 1980.
  # Displayed source values (2 decimal places), not post-1996 Selic target.
  over <- c(
    19.00,14.71,14.84,15.53,15.94,19.70,21.27,12.68,17.88,14.30,19.00,22.85,
    23.73,20.98,13.08,15.25,19.00,23.29,21.70,20.98,20.56,26.08,32.15,26.68,
    32.30,35.75,34.96,42.91,35.91,36.39,48.67,39.29,48.16,45.76,42.08,53.22,
    50.23,47.13,44.92,36.71,29.99,44.08,47.47,37.19,50.93,27.12,28.17,63.84,
    52.87,41.42,42.24,46.10,34.65,41.09,54.65,31.07,52.87,43.41,49.36,71.15,
    53.93,49.89,58.45,53.40,40.27,38.80,25.19,34.49,51.28,29.99,28.02,52.34,
    41.75,34.02,52.34,26.08,27.27,33.70,46.10,43.24,49.89,59.37,60.84,93.39)
  # Ipeadata PAN12_IGPDIG12: annualized monthly IGP-DI inflation (%).
  # Dec 1963 included for context. NOT the project's baseline CPI.
  igp <- c(99.82,
           259.96,118.96,136.47,67.51,37.66,66.29,111.64,41.31,55.61,68.92,124.16,100.77,
           75.86,44.67,101.44,32.21,22.61,14.76,38.27,15.37,26.45,27.16,11.44,25.68,
           142.70,40.84,36.23,73.68,31.77,24.63,48.02,29.71,32.60,27.56,12.33,8.51,
           68.64,33.34,31.38,34.78,17.14,10.08,39.56,10.53,19.75,19.60,20.31,6.74,
           47.46,31.99,27.94,30.12,19.66,37.44,18.37,15.30,24.29,30.71,19.39,8.12,
           22.29,18.47,6.53,16.21,14.64,29.35,31.43,22.32,29.93,21.47,19.09,3.52,
           16.06,18.48,25.60,3.92,21.00,29.94,22.68,31.30,26.67,19.48,9.73,9.66,
           21.14,20.21,26.68,22.87,24.41,31.13,19.45,11.72,18.70,15.63,12.94,10.53,
           21.88,26.31,21.23,13.70,10.84,13.67,17.86,18.53,14.28,11.84,10.94,8.90,
           21.76,14.90,18.67,18.88,13.48,11.81,13.08,12.77,13.13,19.07,15.92,13.53,
           41.49,37.00,69.79,82.41,51.27,26.54,15.23,16.61,21.80,19.62,20.54,29.78,
           30.37,30.93,20.59,23.79,28.73,30.21,28.50,39.09,31.50,30.64,29.15,29.54,
           44.13,62.90,54.46,55.66,49.47,37.19,56.59,61.88,49.94,32.23,25.41,31.30,
           55.31,45.39,62.93,61.52,52.54,26.28,27.80,16.74,23.46,38.34,36.24,28.44,
           37.03,49.36,47.55,48.61,46.09,53.42,39.65,37.14,35.33,40.44,38.48,19.83,
           54.24,55.51,96.13,55.98,31.99,50.16,66.85,97.49,143.38,84.77,91.56,132.92,
           106.76,63.78,114.66,95.04,110.31,98.14,164.60,123.13,85.44,142.11,139.51,98.81)
  check(length(over) == 84L && length(igp) == nrow(m), "Monthly source snapshot lengths")
  m$overnight_ann_pct <- NA_real_
  m$overnight_ann_pct[m$date >= as.Date("1974-01-01")] <- over
  m$igp_ann_pct <- igp
  check(all(over > -100) && all(igp > -100), "Gross rates positive")
  check(identical(m$overnight_ann_pct[m$date >= as.Date("1974-01-01") & format(m$date,"%m") == "12"], c(22.85,26.68,53.22,63.84,71.15,52.34,93.39)), "December overnight anchors")
  # Explicit effective annualization assumption; not a fixed-maturity bond yield.
  m$overnight_log_month <- lg(m$overnight_ann_pct) / 12
  m$igp_log_month <- lg(m$igp_ann_pct) / 12
  wr(m[, c("date", "overnight_ann_pct", "igp_ann_pct")], file.path(raw,"ipeadata_display_snapshot.csv"))
  
  # Optional FX. The official series normalizes previous currencies to R$.
  # Never join unadjusted Cruzeiro units across currency redenominations.
  # An explicit local override is a CSV with date (YYYY-MM-DD) and fx_level.
  fx_path <- Sys.getenv("SCRIPT013_FX_CSV", unset = "")
  fx_cache <- file.path(raw, "fx_BM12_ERVF12_api_snapshot.csv")
  fx_url <- "https://www.ipeadata.gov.br/api/odata4/ValoresSerie(SERCODIGO='BM12_ERVF12')"
  fx_status <- "unavailable"
  fx <- NULL
  normalize_fx <- function(z) {
    stopifnot(all(c("date","fx_level") %in% names(z)))
    dates <- as.Date(paste0(substr(as.character(z$date),1L,7L),"-01"))
    ans <- data.frame(date = dates, fx_level = as.numeric(z$fx_level))
    stopifnot(!anyNA(ans$date), !anyDuplicated(ans$date))
    ans <- ans[ans$date >= min(mdates) & ans$date <= max(mdates), , drop = FALSE]
    stopifnot(nrow(ans) > 0L, all(is.na(ans$fx_level) | (is.finite(ans$fx_level) & ans$fx_level > 0)))
    ans[order(ans$date), , drop = FALSE]
  }
  if (nzchar(fx_path)) {
    fx <- normalize_fx(read.csv(fx_path, stringsAsFactors = FALSE))
    fx_status <- "user_supplied_normalized_FX"
  } else if (file.exists(fx_cache)) {
    fx <- normalize_fx(read.csv(fx_cache, stringsAsFactors = FALSE))
    fx_status <- "cached_Ipeadata_API"
  } else if (requireNamespace("jsonlite", quietly = TRUE)) {
    fx <- tryCatch({
      old_timeout <- getOption("timeout")
      options(timeout = 45)
      a <- tryCatch(jsonlite::fromJSON(fx_url), finally = options(timeout = old_timeout))
      z <- a$value
      stopifnot(is.data.frame(z), all(c("VALDATA","VALVALOR","SERCODIGO") %in% names(z)))
      stopifnot(all(z$SERCODIGO == "BM12_ERVF12"))
      normalize_fx(data.frame(date = z$VALDATA, fx_level = z$VALVALOR))
    }, error = function(e) { message("FX API unavailable: ", conditionMessage(e)); NULL })
    if (!is.null(fx)) {
      wr(fx, fx_cache)
      fx_status <- "downloaded_Ipeadata_API"
    }
  }
  m$fx_level <- NA_real_
  if (!is.null(fx)) m$fx_level <- fx$fx_level[match(m$date, fx$date)]
  m$fx_log_change <- log(m$fx_level) - lag1(log(m$fx_level))
  m$fx_source_status <- fx_status
  
  # Correa do Lago (1989), Quadro 8 p.37. 12-month NOMINAL growth, not q/q.
  # Original source: BCB via Valdir Ramalho, FGV/IBRE/CEMEI (1985).
  money <- data.frame(quarter = paste0(rep(1964:1973, each = 4), "Q", rep(1:4,10)),
                      m1_yoy_pct = c(77.7,91.8,91.1,81.6,81.9,82.5,85.8,79.5,57.2,40.0,23.1,13.8,
                                     24.8,36.8,45.2,45.7,50.4,40.0,38.3,39.0,35.5,32.7,29.5,32.5,26.5,31.1,27.0,25.8,
                                     24.8,28.3,35.3,32.3,35.7,31.5,28.6,38.3,37.6,48.2,52.8,47.0),
                      base_yoy_pct = c(82,95,88.1,78.5,78.7,77.4,79.2,72.7,54.5,39.9,27.3,23.1,
                                       33.0,36.5,37.8,30.8,37.4,37.3,31.8,42.0,28.1,25.3,23.8,28.7,19.5,25.2,22.3,16.9,
                                       21.4,23.2,30.4,36.3,40.7,35.8,22.4,18.5,19.5,29.2,43.1,47.1),
                      source_id = "LAGO1989_Q8", stringsAsFactors = FALSE)
  # Quadro 11 p.53: source-native December annualized rates; maturity and
  # borrower/product change in 1971. No splice with the overnight series.
  early_rates <- data.frame(year = 1967:1973,
                            borrower_ann_pct = c(62,57.5,53.2,54.5,53.6,49,44.6),
                            letra_cambio_ann_pct = c(35.4,34.2,32.1,32.9,32.0,27.0,24.3),
                            igp_dec_dec_pct = c(24.3,25.4,20.2,19.2,19.8,15.5,15.7),
                            maturity_days = c(rep(180,4),rep(360,3)),
                            borrower_product = c(rep("working_capital",4),rep("consumer_credit",3)),
                            source_id = "LAGO1989_Q11", stringsAsFactors = FALSE)
  # Camargo (1985), Table 6.4 p.35: annual REAL growth rates, GPI-deflated.
  credit <- data.frame(year = 1964:1980,
                       financial_sector_private_credit_real_growth_pct = c(-13.5,12.4,6.2,16.1,45.5,28.7,30.7,24.5,30.2,36.3,20.4,22.3,12.7,6.3,9.7,2.1,-12.5),
                       monetary_authorities_private_credit_real_growth_pct = c(-9.4,-0.3,0.6,13.6,15.8,27.1,26.1,17,19.3,31.8,46.8,40.2,13.2,7.4,2.7,-4.6,-11.8),
                       money_supply_real_growth_pct = c(-3.2,17,-1.9,5.3,15.1,9.6,7.1,8.4,11.6,27.9,7.4,4,-0.2,-3.6,1.1,-0.8,-12.2),
                       source_id = "CAMARGO1985_T64", stringsAsFactors = FALSE)
  wr(money, file.path(raw,"lago1989_quadro8.csv"))
  wr(early_rates, file.path(raw,"lago1989_quadro11_rates.csv"))
  wr(credit, file.path(raw,"camargo1985_table64.csv"))
  check(nrow(money) == 40L && !anyDuplicated(money$quarter), "Early quarterly money observations")
  check(nrow(credit) == 17L && !anyDuplicated(credit$year), "Annual credit observations")
  check(money$m1_yoy_pct[40] == 47 && money$base_yoy_pct[40] == 47.1, "1973Q4 money anchors")
  
  # Quarterly panel: 1964Q1-1980Q4. Quarterly log rates, not annualized %.
  q <- data.frame(quarter = paste0(rep(1964:1980, each = 4),"Q",rep(1:4,17)), stringsAsFactors = FALSE)
  q$year <- as.integer(substr(q$quarter,1,4))
  q$quarter_number <- as.integer(substr(q$quarter,6,6))
  q$overnight_n_months <- 0L
  for (v in c("i_log_q_avg","i_log_q_eoq","i_log_q_beg","igp_log_q","fx_log_depreciation_q")) q[[v]] <- NA_real_
  for (j in seq_len(nrow(q))) {
    z <- m[m$quarter == q$quarter[j], , drop = FALSE]
    check_months <- nrow(z) == 3L
    if (!check_months) stop("Incomplete monthly calendar: ", q$quarter[j])
    n <- sum(is.finite(z$overnight_log_month))
    q$overnight_n_months[j] <- n
    if (n == 3L) {
      q$i_log_q_avg[j] <- sum(z$overnight_log_month)
      q$i_log_q_eoq[j] <- 3 * tail(z$overnight_log_month,1L)
      q$i_log_q_beg[j] <- 3 * head(z$overnight_log_month,1L)
    }
    q$igp_log_q[j] <- sum(z$igp_log_month)
    if (all(is.finite(z$fx_log_change))) q$fx_log_depreciation_q[j] <- sum(z$fx_log_change)
  }
  q$i_eff_q_avg <- expm1(q$i_log_q_avg)
  q$igp_eff_q <- expm1(q$igp_log_q)
  q$realized_rate_proxy_igp_log <- q$i_log_q_avg - q$igp_log_q
  q$igp_log_q_lag1 <- lag1(q$igp_log_q)
  q$fx_log_depreciation_q_lag1 <- lag1(q$fx_log_depreciation_q)
  q$i_log_q_avg_lag1 <- lag1(q$i_log_q_avg)
  q$m1_yoy_pct <- money$m1_yoy_pct[match(q$quarter,money$quarter)]
  q$base_yoy_pct <- money$base_yoy_pct[match(q$quarter,money$quarter)]
  # Actual quarterly CPI and output gap may be joined via explicit contract.
  # Never silently substitute IGP-DI for CPI or industrial output for GDP.
  # CSV columns: quarter (YYYYQn), cpi_log_q (decimal log gross inflation)
  # or quarter, output_gap (decimal log deviation from documented trend).
  optional_join <- function(env, col) {
    p <- Sys.getenv(env, unset = "")
    if (!nzchar(p)) return(list(values = rep(NA_real_,nrow(q)), status = "not_mapped"))
    d <- read.csv(p, stringsAsFactors = FALSE)
    if (!all(c("quarter",col) %in% names(d))) stop(env, ": expected quarter and ", col)
    if (anyNA(d$quarter) || anyDuplicated(d$quarter) || any(!grepl("^[0-9]{4}Q[1-4]$", d$quarter))) stop(env, ": invalid quarters")
    if (!is.numeric(d[[col]]) || any(!is.na(d[[col]]) & !is.finite(d[[col]]))) stop(env, ": invalid numeric values")
    vals <- d[[col]][match(q$quarter,d$quarter)]
    if (!any(is.finite(vals))) stop(env, ": no matching observations")
    list(values = vals, status = normalizePath(p, winslash = "/", mustWork = TRUE))
  }
  # Use the exact upstream IGPC output of the Pi_ss calibration if present.
  # IGPC is the project's inflation proxy, not asserted to be a pure household CPI.
  # An explicit override still takes precedence, and must already be log q/q.
  cpi_path <- file.path(root,"data","processed","brazil_igpc_quarterly.csv")
  cpi_input <- character(0)
  if (nzchar(Sys.getenv("SCRIPT013_CPI_CSV",unset=""))) {
    cpi <- optional_join("SCRIPT013_CPI_CSV","cpi_log_q")
    cpi_input <- cpi$status
  } else if (file.exists(cpi_path)) {
    d <- read.csv(cpi_path,stringsAsFactors=FALSE,check.names=FALSE)
    check(all(c("quarter","gross_quarterly") %in% names(d)),"Project IGPC schema: quarter and gross_quarterly")
    check(!anyNA(d$quarter) && !anyDuplicated(d$quarter) && all(grepl("^[0-9]{4}Q[1-4]$",d$quarter)),"Project IGPC quarter keys valid")
    g <- d$gross_quarterly
    check(is.numeric(g) && all(is.na(g)|(is.finite(g)&g>0)),"Project IGPC gross rates positive or missing")
    if ("inflation_quarterly" %in% names(d)) {
      f <- d$inflation_quarterly
      check(is.numeric(f),"Project IGPC effective-rate column numeric")
      ok <- is.finite(f)&is.finite(g)
      check(any(ok) && all(abs(f[ok]-(g[ok]-1))<1e-7),"Project IGPC effective and gross inflation agree")
    }
    vals <- log(g[match(q$quarter,d$quarter)])
    check(any(is.finite(vals)),"Project IGPC matches the Paper I calendar")
    cpi <- list(values=vals,status="project_IGPC_gross_quarterly_log_transform")
    cpi_input <- normalizePath(cpi_path,winslash="/",mustWork=TRUE)
  } else {
    cpi <- list(values=rep(NA_real_,nrow(q)),status="not_mapped_project_IGPC_file_absent")
  }
  gap <- optional_join("SCRIPT013_GAP_CSV", "output_gap")
  # Keep the conventional not_mapped token for Script 13 compatibility.
  if (startsWith(cpi$status,"not_mapped")) cpi$status <- "not_mapped"
  extra_inputs <- c(cpi_input,if (gap$status!="not_mapped") gap$status else character(0))
  extra_hash <- tools::md5sum(extra_inputs)
  q$cpi_log_q <- cpi$values
  q$output_gap <- gap$values
  q$cpi_log_q_lag1 <- lag1(q$cpi_log_q)
  q$output_gap_lag1 <- lag1(q$output_gap)
  q$regime_context <- ifelse(q$year <= 1966,"PAEG",ifelse(q$year <= 1972,"pre_oil_shock",ifelse(q$year <= 1973,"first_shock_onset",ifelse(q$year <= 1978,"post_first_shock_II_PND","second_shock_adjustment"))))
  q$rate_available <- is.finite(q$i_log_q_avg)
  check(nrow(q) == 68L && !anyDuplicated(q$quarter), "Full 1964Q1-1980Q4 quarterly calendar")
  check(sum(q$rate_available) == 28L && all(is.na(q$i_log_q_avg[q$year < 1974])), "28 observed overnight quarters; no pre-1974 backfill")
  check(sum(is.finite(q$m1_yoy_pct)) == 40L, "40 early money observations retained at original horizon")
  check(all(is.finite(q$igp_log_q)), "68 IGP-DI quarters")
  check(isTRUE(all.equal(q$i_log_q_avg[q$quarter == "1974Q1"], sum(log1p(over[1:3]/100))/12)), "Rate conversion verified")
  check(all(abs(q$i_eff_q_avg[q$rate_available] - expm1(q$i_log_q_avg[q$rate_available])) < 1e-12), "Effective and log rates consistent")
  # ---------------------------------------------------------------------------
  # ARCHIVAL ADDENDUM: reproduce 013a rates, preserve distinct instruments.
  # Keep the existing core columns (including original annualized overnight)
  # unchanged for backward compatibility. All archival fields are prefixed.
  # ---------------------------------------------------------------------------
  check(identical(as.character(aq$quarter),q$quarter),"Archive quarterly keys aligned with core 68-quarter panel")
  same_num <- function(a,b,tol=1e-9) {
    if(length(a)!=length(b) || !identical(is.na(a),is.na(b))) return(FALSE)
    ok <- !is.na(a)
    all(is.finite(a[ok]) & is.finite(b[ok]) & abs(a[ok]-b[ok])<tol)
  }
  ann <- function(x) if(length(x)==3L && all(is.finite(x)) && all(x> -100)) sum(log1p(x/100))/12 else NA_real_
  mon <- function(x) if(length(x)==3L && all(is.finite(x)) && all(x> -100)) sum(log1p(x/100)) else NA_real_
  defs <- list(ortn_log_q=c("ORTN_return","ann"),lc_log_q=c("Letras_cambio_return","ann"),
               savings_log_q=c("Savings_return","ann"),igp_log_q=c("IGP_ann_pct_script013","ann"),
               overnight_log_q=c("Overnight_monthly_pct","mon"),ltn91_log_q_provisional=c("LTN91_monthly_pct_provisional","mon"))
  for (nm in names(defs)) {
    def <- defs[[nm]]
    check(def[1] %in% names(am) && nm %in% names(aq),paste("Archive rate fields",nm))
    f <- if(def[2]=="ann") ann else mon
    v <- vapply(q$quarter,function(k) f(am[[def[1]]][am$quarter==k]),numeric(1))
    check(same_num(unname(v),aq[[nm]]),paste("Archive quarterly rate reconstructed",nm))
    aq[[nm]] <- unname(v)
  }
  check(sum(is.finite(am$ORTN_return))==135L && sum(is.finite(aq$ortn_log_q))==45L,"ORTN coverage 135 months / 45 quarters")
  check(sum(is.finite(am$Overnight_monthly_pct))==84L && sum(is.finite(aq$overnight_log_q))==28L,"Direct overnight coverage 84 months / 28 quarters")
  check(sum(is.finite(am$LTN91_monthly_pct_provisional))==120L && sum(is.finite(aq$ltn91_log_q_provisional))==40L,"Provisional LTN coverage 120 months / 40 quarters")
  check(same_num(aq$igp_log_q,q$igp_log_q),"Archive IGP matches frozen Script 013 series")
  check(identical(is.na(aq$overnight_log_q),is.na(q$i_log_q_avg)),"Direct and annualized overnight missingness identical")
  check(max(abs(aq$overnight_log_q-q$i_log_q_avg),na.rm=TRUE)<1e-5,"Direct overnight matches original within rounding")
  hybrid <- ifelse(q$year<1974,aq$ortn_log_q,aq$overnight_log_q)
  check(same_num(hybrid,aq$ortn_then_overnight_log_q_hybrid) && sum(is.finite(hybrid))==61L,"Hybrid 61 quarters; explicit 1974Q1 instrument switch")
  aq$ortn_then_overnight_log_q_hybrid <- hybrid
  # Rebuild monetary base levels and growth from the original wide stock table.
  # The original units are Cr$ million as printed; denomination comparability
  # remains a historical check before interpreting this as seigniorage.
  base_wide <- rd_archive("Monetary_base.csv")
  bm_names <- month.abb
  check(all(c("year",bm_names)%in%names(base_wide)) && !anyDuplicated(base_wide$year),"Original monetary base table schema")
  bd <- data.frame(date=as.Date(sprintf("%04d-%02d-01",rep(base_wide$year,each=12),rep(1:12,nrow(base_wide)))),
                   level=as.numeric(t(as.matrix(base_wide[,bm_names,drop=FALSE]))))
  check(all(is.na(bd$level)|(is.finite(bd$level)&bd$level>0)),"Archival monetary base levels positive or missing")
  check(same_num(am$Monetary_base,bd$level[match(mdates,bd$date)]),"Monthly monetary base agrees with original table")
  qend <- as.Date(sprintf("%04d-%02d-01",q$year,3L*q$quarter_number))
  prior <- seq(as.Date("1963-12-01"),as.Date("1980-09-01"),by="3 months")
  prevyear <- as.Date(sprintf("%04d-%02d-01",q$year-1L,3L*q$quarter_number))
  b0 <- bd$level[match(qend,bd$date)]; b1 <- bd$level[match(prior,bd$date)]; by <- bd$level[match(prevyear,bd$date)]
  check(same_num(b0,aq$base_eoq_mn),"Quarter-end monetary base levels reproduced")
  check(same_num(log(b0/b1),aq$base_growth_log_q),"Quarterly monetary base growth reproduced")
  check(same_num(100*(b0/by-1),aq$base_growth_yoy_pct),"Year-over-year monetary base growth reproduced")
  # Distinguish nominal indexation of principal from reported financial return.
  face <- am$ORTN_face_value[match(qend,mdates)]
  # The source says monthly-corrected ORTNs began in September 1965.
  # Keep the raw September face value, but the quarterly reference requires
  # three complete months; 1965Q3 is partial and Q4 has no comparable lag.
  face[seq_len(nrow(q))<which(q$quarter=="1965Q4")] <- NA_real_
  face_lag <- lag1(face)
  check(same_num(face,aq$ortn_face_eoq) && same_num(log(face/face_lag),aq$ortn_correction_log_q),"ORTN face-value and monetary correction reproduced separately")
  # Carry through all other archive panel fields without replacing prior series.
  # Other blocks' data are supplemental archival transcriptions, not newly
  # certified estimates. Preserve source notes and quality flags below.
  for (nm in setdiff(names(aq),"quarter")) q[[paste0("archive_",nm)]] <- aq[[nm]]
  for (nm in setdiff(names(am),c("date","quarter"))) m[[paste0("archive_",nm)]] <- am[[nm]]
  q$archive_fx_minus_existing_log_q <- aq$fx_depreciation_log_q-q$fx_log_depreciation_q
  q$archive_overnight_minus_original_log_q <- aq$overnight_log_q-q$i_log_q_avg
  q$archive_hybrid_instrument <- ifelse(is.finite(hybrid),ifelse(q$year<1974,"ORTN_indexed_return","overnight_direct"),NA_character_)
  q$archive_m1_yoy_minus_lago_pct <- aq$m1_yoy_eoq_pct-q$m1_yoy_pct
  q$archive_base_yoy_minus_lago_pct <- aq$base_growth_yoy_pct-q$base_yoy_pct
  # The two source series may differ due to vintage or methodology. Do not splice.
  # Coverage and steady state diagnostics for Script 13, not live parameters.
  series <- c("ortn_log_q","lc_log_q","savings_log_q","overnight_log_q","ltn91_log_q_provisional","ortn_then_overnight_log_q_hybrid")
  statuses <- c("indexed_return_annualization_assumed","private_return_annualization_assumed","savings_return_annualization_assumed","observed_direct_monthly_market_rate","provisional_auction_yield","instrument_splice_robustness_only")
  rate_dict <- data.frame(series=paste0("archive_",series),status=statuses,
                          units="quarterly_decimal_log_equivalent",baseline_role=c("robustness","robustness","robustness","direct_validation_of_core","provisional_robustness","robustness_only"),
                          source=c(rep("Conjuntura Economica April 1977 / BCB",3),"Ipeadata BM12_TJOVER12 / BCB","Martins Brandao Faro 1987 Table 10 provisional","Conjuntura ORTN then direct overnight"),stringsAsFactors=FALSE)
  sswin <- q$year>=1968 & q$year<=1972
  ssnames <- c(series,"igp_log_q")
  ss <- do.call(rbind,lapply(ssnames,function(nm) {
    v <- aq[[nm]][sswin]; v <- v[is.finite(v)]
    avg <- if(length(v)) mean(v) else NA_real_
    data.frame(series=nm,n_quarters=length(v),mean_log_q=avg,effective_q=expm1(avg),gross_q=exp(avg),status="historical_benchmark_not_live_steady_state")
  }))
  cpi_ss <- q$cpi_log_q[sswin]; cpi_ss <- cpi_ss[is.finite(cpi_ss)]
  ss <- rbind(ss,data.frame(series="project_IGPC_or_explicit_CPI",n_quarters=length(cpi_ss),mean_log_q=if(length(cpi_ss)) mean(cpi_ss) else NA_real_,effective_q=if(length(cpi_ss)) expm1(mean(cpi_ss)) else NA_real_,gross_q=if(length(cpi_ss)) exp(mean(cpi_ss)) else NA_real_,status="inflation_benchmark_check_units_and_window"))
  check(abs(ss$mean_log_q[ss$series=="ortn_log_q"]-0.05649790217308614)<1e-9,"ORTN 1968-1972 steady-state reference reproduced")
  overlap <- do.call(rbind,lapply(setdiff(series,c("overnight_log_q","ortn_then_overnight_log_q_hybrid")),function(nm) {
    a <- aq[[nm]]; b <- aq$overnight_log_q; ok <- is.finite(a)&is.finite(b)
    data.frame(series=nm,n=sum(ok),correlation=cor(a[ok],b[ok]),mean_overnight_minus_comparator=mean(b[ok]-a[ok]),status="descriptive_not_instrument_equivalence")
  }))
  check(abs(overlap$correlation[overlap$series=="ortn_log_q"]-0.352725521404)<1e-8,"ORTN overlap reference reproduced")
  archive_coverage <- data.frame(variable=setdiff(names(aq),"quarter"),observations=vapply(aq[,setdiff(names(aq),"quarter"),drop=FALSE],function(x) sum(is.finite(x)),integer(1)),role="archival_supplement",row.names=NULL)
  wr(rate_dict,file.path(out,"archive_rate_dictionary.csv"))
  wr(asources,file.path(out,"archive_sources.csv"))
  wr(aquality,file.path(out,"archive_quality_checks.csv"))
  wr(archive_coverage,file.path(est,"archive_coverage.csv"))
  wr(ss,file.path(est,"archive_pre_shock_benchmarks.csv"))
  wr(overlap,file.path(est,"archive_instrument_overlap.csv"))
  wr(data.frame(path=names(archive_hash),md5=unname(archive_hash)),file.path(est,"archive_input_manifest.csv"))
  wr(data.frame(path=as.character(names(extra_hash)),md5=as.character(unname(extra_hash))),file.path(est,"optional_input_manifest.csv"))
  wr(m, file.path(out,"monetary_policy_monthly.csv"))
  wr(q, file.path(out,"monetary_policy_quarterly.csv"))
  wr(credit, file.path(out,"annual_credit_real_growth.csv"))
  wr(early_rates, file.path(out,"early_finance_rates.csv"))
  wr(money, file.path(out,"early_money_growth_yoy.csv"))
  
  # Document the institutional evidence and scope of future estimates.
  sources <- data.frame(
    source_id = c("IPEA_OVER","IPEA_IGP","IPEA_FX","LAGO1989_Q8","LAGO1989_Q11","CAMARGO1985_T64","IMF1995_OMO","MINELLA2003","AYRES_ETAL2019","BCB_SELIC"),
    citation = c("Ipeadata/BCB PAN12_TJOVER12","Ipeadata/FGV PAN12_IGPDIG12","Ipeadata/BCB BM12_ERVF12","Correa do Lago (1989), Quadro 8 p.37","Correa do Lago (1989), Quadro 11 p.53","Camargo (1985), TD101 Table 6.4 p.35","IMF (1995), Transformation of Markets and Policy Instruments for Open Market Operations","Minella (2003), Monetary Policy and Inflation in Brazil (1975-2000)","Ayres, Garcia, Guillen and Kehoe (2019), The Monetary and Fiscal History of Brazil, 1960-2016","BCB SGS 11 and 432"),
    url = c("https://www.ipeadata.gov.br/exibeserie.aspx?serid=38402","https://www.ipeadata.gov.br/exibeserie.aspx?serid=38390","https://www.ipeadata.gov.br/ExibeSerie.aspx?serid=32102","https://www.econ.puc-rio.br/api/uploads/adm/trabalhos/files/td235.pdf#page=44","https://www.econ.puc-rio.br/api/uploads/adm/trabalhos/files/td235.pdf#page=60","https://www.econ.puc-rio.br/api/uploads/adm/trabalhos/files/td101.pdf#page=35","https://www.elibrary.imf.org/view/journals/001/1995/146/article-A001-en.xml","https://doi.org/10.1590/S0034-71402003000300005","https://www.nber.org/papers/w25421","https://dadosabertos.bcb.gov.br/dataset/11-taxa-de-juros---selic"),
    use = c("overnight market proxy; not a policy target","alternative price measure; not baseline CPI","normalized end-month BRL/USD; positive depreciation","nominal 12-month growth, quarterly sampling","early market-rate context only; maturity break","annual real credit and money diagnostics","institutional history of open market operations","VAR evidence; not Taylor coefficients","fiscal and monetary regime interpretation","modern series boundary; do not backdate"), stringsAsFactors = FALSE)
  sources <- rbind(sources,data.frame(source_id=c("CONJ1977_04","IPEA_OVER_DIRECT","MARTINS1987_T10","PROJECT_IGPC"),
                                      citation=c("Conjuntura Economica April 1977 archival tables","Ipeadata/BCB BM12_TJOVER12","Martins Brandao Faro (1987) Table 10 provisional","Project IGPC quarterly output used for Pi_ss"),
                                      url=c("https://periodicos.fgv.br/rce/issue/view/3973","https://www.ipeadata.gov.br/ExibeSerie.aspx?serid=32241&module=M","https://hdl.handle.net/10438/638",""),
                                      use=c("Distinct historical rates and monetary quantities; see archive_sources and quality checks","Independent monthly-return validation","Provisional auction yield; not an observed overnight rate","Project inflation proxy; gross converted to log; check availability"),stringsAsFactors=FALSE))
  wr(sources, file.path(out,"sources.csv"))
  mapping <- data.frame(object = c("rho_i","phi_pi","phi_y","phi_E","sigma_i","i_ss","money_and_credit","FX_regime"),
                        evidence = c("lagged overnight proxy","overnight and CPI; IGP alternative","quarterly output gap","nominal depreciation; crawling peg context","conditional regression residuals","early domestic rates and household Euler consistency","early M1/base, annual real credit, archive monthly base and rates","exchange rate history and institutional evidence"),
                        status = c("overnight_1974_1980; archive_robustness_1965_1980",if(cpi$status=="not_mapped") "project_inflation_pending; IGP_available" else "project_inflation_mapped; IGP_alternative","output_gap_pending_unless_supplied","FX_pending_if_API_unavailable","not_structurally_identified","archive_benchmarks_available; Euler_reconciliation_pending","descriptive_not_rate_rule","do_not_impose_second_independent_policy_rule"),
                        caveat = c("unconditional AR1 is not structural smoothing","simultaneity and regime dependence","no annual interpolation as observed GDP","joint determination via UIP and policy","not pure monetary shocks","hybrid is diagnostic only; reconcile Euler and inflation before selecting beta or i_ss","overlapping yoy growth and annual real rates not quarterly innovations","review exchange regime closure jointly"),stringsAsFactors = FALSE)
  wr(mapping,file.path(out,"parameter_mapping_queue.csv"))
  mechanisms <- data.frame(
    mechanism = c("monetary accommodation","fiscal financing and debt","credit allocation and controls","external constraint and crawling peg","measurement and regime shifts"),
    conventional_view = c("weak nominal response can amplify inflation","fiscal backing and financing constrain monetary control","credit expansion can raise aggregate demand","external shocks and exchange-rate policy affect prices and demand","market rate can reflect stance but also expectations"),
    structuralist_or_alternative_view = c("money may accommodate cost and income adjustments","development expenditure and external financing sustain investment","directed credit changes sectoral capacity and distribution","import dependence and balance-of-payments limits can dominate","administered and segmented rates limit representativeness"),
    comparison = c("compare rates, prices and money growth without causal claim","link fiscal/debt block; avoid assuming dominance","preserve directed credit evidence without adding a new shock","compare depreciation and external shock chronology","test pre/post windows; no fabricated early interest rate"), stringsAsFactors = FALSE)
  wr(mechanisms,file.path(out,"mechanisms_literature_comparison.csv"))
  coverage <- data.frame(variable=c("overnight_monthly","overnight_quarterly","igp_quarterly","fx_quarterly","cpi_quarterly","output_gap","m1_yoy_quarterly","base_yoy_quarterly","annual_credit"),
                         observations=c(sum(is.finite(m$overnight_ann_pct)),sum(q$rate_available),sum(is.finite(q$igp_log_q)),sum(is.finite(q$fx_log_depreciation_q)),sum(is.finite(q$cpi_log_q)),sum(is.finite(q$output_gap)),sum(is.finite(q$m1_yoy_pct)),sum(is.finite(q$base_yoy_pct)),nrow(credit)),
                         provenance=c("IPEA_OVER","IPEA_OVER","IPEA_IGP",fx_status,cpi$status,gap$status,"LAGO1989_Q8","LAGO1989_Q8","CAMARGO1985_T64"),stringsAsFactors=FALSE)
  wr(coverage,file.path(est,"coverage.csv"))
  # Descriptive diagnostics only, not parameter estimates or statistical tests.
  period <- list(pre_shock=1968:1972,first_shock=1973:1974,between_shocks=1975:1978,second_shock=1979:1980,overnight_sample=1974:1980)
  safe_mean <- function(x) if (any(is.finite(x))) mean(x,na.rm=TRUE) else NA_real_
  diagnostics <- do.call(rbind,lapply(names(period),function(nm){
    z <- q[q$year %in% period[[nm]], ,drop=FALSE]
    matched <- is.finite(z$i_log_q_avg) & is.finite(z$igp_log_q)
    data.frame(period=nm,n_quarters=nrow(z),n_rate=sum(matched),
               mean_i_log_q=safe_mean(z$i_log_q_avg[matched]),mean_igp_log_q_matched=safe_mean(z$igp_log_q[matched]),
               mean_igp_log_q_all=safe_mean(z$igp_log_q),mean_realized_proxy=safe_mean(z$realized_rate_proxy_igp_log[matched]),
               n_money_yoy=sum(is.finite(z$m1_yoy_pct)),mean_m1_yoy_pct=safe_mean(z$m1_yoy_pct),stringsAsFactors=FALSE)
  }))
  wr(diagnostics,file.path(est,"period_diagnostics.csv"))
  qb <- read.csv(file.path(out,"monetary_policy_quarterly.csv"),stringsAsFactors=FALSE)
  check(identical(qb$quarter,q$quarter) && isTRUE(all.equal(qb$i_log_q_avg,q$i_log_q_avg,tolerance=1e-10)), "Quarterly output read-back")
  check(same_num(qb$archive_ortn_log_q,q$archive_ortn_log_q) && same_num(qb$archive_ortn_then_overnight_log_q_hybrid,q$archive_ortn_then_overnight_log_q_hybrid),"Archival quarterly output read-back")
  check(identical(archive_hash,tools::md5sum(archive_files)),"All archival raw files unchanged")
  if(length(extra_inputs)) check(identical(extra_hash,tools::md5sum(extra_inputs)),"Optional mapped inputs unchanged")
  cat("\n============================================================\nSCRIPT 013: MONETARY POLICY DATABASE COMPLETE (ARCHIVAL REVISION)\n============================================================\n")
  print(coverage,row.names=FALSE)
  cat("\nPERIOD DIAGNOSTICS (descriptive; rate/inflation means matched)\n")
  print(diagnostics,row.names=FALSE,digits=6)
  cat("\nARCHIVAL COVERAGE (quarterly)\n"); print(archive_coverage,row.names=FALSE)
  cat("\n1968-1972 HISTORICAL BENCHMARKS (NOT LIVE PARAMETERS)\n"); print(ss,row.names=FALSE,digits=9)
  cat("\nINSTRUMENT OVERLAP (DESCRIPTIVE)\n"); print(overlap,row.names=FALSE,digits=7)
  cat("\nARCHIVAL QUALITY FLAGS: ",nrow(aquality),"; retained in archive_quality_checks.csv\n",sep="")
  cat("\nFX source status: ",fx_status,"\n",sep="")
  cat("CPI mapping: ",cpi$status,"\nOutput gap mapping: ",gap$status,"\n",sep="")
  cat("Processed: ",out,"\nDiagnostics: ",est,"\n",sep="")
  cat("No live parameters selected. No registry, Dynare or upstream modifications.\n")
  cat("Next: revised Script 13 instrument-specific regressions and candidate review.\n")
})
