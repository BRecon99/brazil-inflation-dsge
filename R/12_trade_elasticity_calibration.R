# =============================================================================
# SCRIPT 12 -- TRADE ELASTICITY CALIBRATION (Paper I)
# Run from the repository root, after Script 012.
# Base R only. No registry, Dynare, upstream data or Script 012 writes.
# Candidate values require structural mapping review before integration.
# =============================================================================
local({
  root <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
  if (!dir.exists(file.path(root, "R"))) stop("Run from the repository root (directory containing R/).")
  out <- file.path(root, "output", "estimates", "script12")
  expected_ids <- sprintf("T%02d", 1:33)
  near <- function(a, b, tol = 1e-7) isTRUE(all.equal(as.numeric(a), as.numeric(b), tolerance = tol))
  check <- function(ok, msg) { if (!isTRUE(ok)) stop(msg, call. = FALSE); cat("PASS: ", msg, "\n", sep = "") }
  read_evidence <- function(p) {
    tryCatch(read.csv(p, stringsAsFactors = FALSE, check.names = FALSE), error = function(e) NULL)
  }
  is_evidence <- function(x) {
    is.data.frame(x) && all(c("evidence_id", "value") %in% names(x)) && all(expected_ids %in% x$evidence_id)
  }
  # Use the validated downstream output of Script 012, never the raw database.
  # An explicit environment-variable override remains available for alternate runs.
  processed_path <- file.path(root, "data", "processed", "trade_elasticity_literature_evidence.csv")
  override <- Sys.getenv("SCRIPT012_EVIDENCE_CSV", unset = "")
  evidence_path <- if (nzchar(override)) override else processed_path
  if (!file.exists(evidence_path)) {
    stop(paste0("Script 012 evidence CSV not found: ", evidence_path,
                "\nRun Script 012 first or set SCRIPT012_EVIDENCE_CSV to the correct processed CSV."), call. = FALSE)
  }
  old <- read_evidence(evidence_path)
  if (!is_evidence(old)) {
    stop(paste0("Invalid Script 012 evidence CSV (expected T01-T33 and value): ", evidence_path), call. = FALSE)
  }
  evidence_path <- normalizePath(evidence_path, winslash = "/", mustWork = TRUE)
  input_hash <- unname(tools::md5sum(evidence_path))
  check(!anyDuplicated(old$evidence_id), "Script 012 evidence IDs unique")
  get_value <- function(id) as.numeric(old$value[match(id, old$evidence_id)])
  check(near(get_value("T01"), 1), "T01 household Armington benchmark matches Script 012")
  check(near(get_value("T14"), -0.148) && near(get_value("T15"), 2.447), "T14/T15 Reinhart rows match Script 012")
  check(near(get_value("T32"), 0.4) && near(get_value("T33"), 1.1), "T32/T33 final oil/non-oil calibration rows match Script 012")
  
  # 1. Primary-image addendum: source-native values, NOT model estimates.
  # Zini Table 15: aggregate export income scan reads about 2.89; flagged.
  # Zini import values from Tables 11-14 equation 2 are reconstructed below.
  # Lemgruber: attached sector tables; exact specification/sample labels not
  # visible in the images. 1965-1974 is a secondary-reported study window.
  zsrc <- "Zini Jr. (1988), Funcoes de exportacao e de importacao para o Brasil"
  lsrc <- "Lemgruber (1976), O balanco de pagamentos do Brasil - uma analise quantitativa"
  make_rows <- function(prefix, source, table, sample, object, sectors, price, income, horizon, role) {
    n <- length(sectors)
    stopifnot(length(price) == n, length(income) == n)
    data.frame(evidence_id = paste0(prefix, rep(seq_len(n), each = 2L), rep(c("P", "Y"), n)),
               source = source, table = table, sample = sample,
               object = paste0(object, rep(c("_price", "_income"), n)),
               sector = rep(sectors, each = 2L), horizon = horizon,
               value = as.vector(rbind(price, income)),
               verification = "primary_image", role = rep(role, length.out = 2L * n),
               stringsAsFactors = FALSE)
  }
  zexp <- make_rows("S12_ZX", zsrc, "Table 15 (Table 10 eq. 1 for aggregate)", "1970Q1-1986Q3 (study window)", "export_demand", c("industrial", "agricultural", "mineral", "aggregate"), c(-0.31, -0.71, -0.05, -0.95), c(4.92, -0.19, 1.85, 2.89), "long_run", "sectoral_context")
  zexp$role[zexp$evidence_id == "S12_ZX4P"] <- "conditional_calibration_anchor"
  zexp$role[zexp$evidence_id == "S12_ZX4Y"] <- "approximate_context_only"
  zexp$verification[zexp$evidence_id == "S12_ZX4Y"] <- "primary_image_digits_uncertain"
  lexp <- make_rows("S12_LX", lsrc, "Exportacoes (uploaded image 8)", "1965-1974 (secondary-reported study window; verify exact regression sample)", "export_demand", c("aggregate", "excluding_coffee", "extractive_industry", "manufacturing", "nonindustrial", "sugar", "coffee"), c(-0.4109, -0.8702, -2.0429, -0.6829, 0.1698, -0.9454, 0.4188), c(1.9661, 2.4141, 5.1283, 2.5297, 1.0102, 1.2126, 0.4234), "unspecified", "sectoral_context")
  lexp$role[lexp$evidence_id %in% c("S12_LX1P", "S12_LX1Y")] <- "conditional_calibration_anchor"
  lexp$role[lexp$evidence_id %in% c("S12_LX5P", "S12_LX7P")] <- "nonstandard_sign_do_not_map"
  limp <- make_rows("S12_LM", lsrc, "Importacoes p.331 (uploaded image 7)", "1965-1974 (secondary-reported study window; verify exact regression sample)", "import_demand", c("aggregate", "final_consumption", "intermediate_consumption", "capital", "crude_oil"), c(-0.4949, 0.2128, -0.0234, -0.7268, 0.6630), c(1.4930, 1.0949, 1.1264, 1.9331, 1.1491), "unspecified", "reduced_form_context_not_CES")
  limp$role[limp$evidence_id %in% c("S12_LM2P", "S12_LM5P")] <- "nonstandard_sign_do_not_map"
  # Import reconstruction: equation 2 in each table; price is e*PM, not
  # a constrained common relative price. Homogeneity rejected in Table 15.
  imp <- data.frame(sector = c("industrial", "agricultural", "mineral", "aggregate"), table = 11:14, equation = 2L, n = 67L,
                    import_price_sr = c(-0.558, -0.263, -0.045, -0.181),
                    domestic_price_sr = c(0.406, 0.124, 0.251, 0.099),
                    income_sr = c(1.19, 1.98, 3.21, 1.28),
                    lag_imports = c(0.698, 0.390, 0.048, 0.610),
                    price_se_sr = c(0.151, 0.120, 0.052, 0.083),
                    homogeneity = "rejected", stringsAsFactors = FALSE)
  check(all(imp$lag_imports >= 0 & imp$lag_imports < 1), "Import partial-adjustment coefficients admissible")
  imp$import_price_lr <- imp$import_price_sr / (1 - imp$lag_imports)
  imp$domestic_price_lr <- imp$domestic_price_sr / (1 - imp$lag_imports)
  imp$income_lr <- imp$income_sr / (1 - imp$lag_imports)
  imp$half_life_quarters <- log(0.5) / log(imp$lag_imports)
  imp$mapping <- "Reduced-form demand; not a production CES substitution elasticity"
  check(max(abs(imp$import_price_lr - c(-1.85, -0.43, -0.05, -0.46))) < 0.01, "Reconstructed price coefficients match Table 15 to rounding")
  check(max(abs(imp$income_lr - c(3.94, 3.25, 3.37, 3.28))) < 0.02, "Reconstructed income coefficients match Table 15 to rounding")
  zimp <- make_rows("S12_ZM", zsrc, "Tables 11-14 eq. 2 reconstructed", "1970Q1-1986Q3 (67 quarters)", "import_demand", imp$sector, imp$import_price_lr, imp$income_lr, "long_run", "reduced_form_context_not_CES")
  zimp$verification <- "derived_from_primary_image"
  zimp_sr <- make_rows("S12_ZMS", zsrc, "Tables 11-14 eq. 2", "1970Q1-1986Q3 (67 quarters)", "import_demand", imp$sector, imp$import_price_sr, imp$income_sr, "short_run", "reduced_form_context_not_CES")
  zsup <- data.frame(evidence_id = paste0("S12_ZS", 1:4, "P"), source = zsrc, table = "Table 15", sample = "1970Q1-1986Q3 (study window)", object = "export_supply_price", sector = c("industrial", "agricultural", "mineral", "aggregate"), horizon = "long_run", value = c(1.39, 0.54, 0.98, 0.91), verification = "primary_image", role = "supply_not_export_demand", stringsAsFactors = FALSE)
  add <- rbind(zexp, lexp, limp, zimp, zimp_sr, zsup)
  # Unlabelled summary and disequilibrium Table 6: retain separately and do
  # not assign them to a paper or specification until captions are verified.
  extra <- data.frame(object = c("export_income", "import_income", "export_price", "import_price", "sum_price"), reported_minimum_column = c(1.2689, 1.3933, -0.5935, -0.4735, -1.0670), estimate_column = c(1.9699, 1.5486, -1.1900, -0.8405, -2.0305), reported_maximum_column = c(2.6709, 1.7039, -1.7865, -1.2075, -2.9940), status = "unlabelled_image_6; source/specification/interval_definition_pending", stringsAsFactors = FALSE)
  adjust6 <- data.frame(equation = c("3.1", "3.3", "3.5", "3.7", "3.2", "3.4", "3.6", "3.8"), adjustment_type = rep(c("quantity", "price"), each = 4L), coefficient = c(0.35, 0.35, 0.32, 0.32, 1.07, 1.10, 1.21, 1.25), reported_mean_time = c(2.85, 2.85, 3.12, 3.10, 0.93, 0.90, 0.83, 0.80), status = "image_9_Table_6; provenance, time units and equation definitions pending", stringsAsFactors = FALSE)
  check(!anyDuplicated(c(as.character(old$evidence_id), add$evidence_id)), "New primary evidence IDs are unique and do not overlap Script 012")
  check(all(is.finite(add$value)), "New primary evidence values are finite")
  
  # 2. Preserve old evidence; mark its disposition separately.
  disposition <- data.frame(evidence_id = old$evidence_id, role = "context_only", rationale = "Preserve source-native evidence; do not pool unlike objects or horizons.", stringsAsFactors = FALSE)
  flag <- function(ids, role, reason) {
    idx <- disposition$evidence_id %in% ids
    disposition$role[idx] <<- role
    disposition$rationale[idx] <<- reason
  }
  flag("T01", "household_anchor", "Structural household Armington benchmark")
  flag(c("T11", "T12"), "household_sensitivity_context", "Industrial Armington evidence, not household-specific")
  flag(c("T14", "T15"), "excluded_baseline", "Reinhart Brazil export equation: cointegration not established")
  flag(c("T17", "T18", "T19", "T20", "T21", "T22", "T23", "T24"), "secondary_not_pooled", "Original specifications unresolved; possible overlap with primary addendum")
  flag(c("T28", "T29", "T32", "T33"), "external_structural_context", "Oil/non-oil calibration; not direct Brazilian imported-input CES estimates")
  flag(c("T02", "T03", "T04", "T05", "T06", "T07", "T08", "T09", "T10", "T16"), "reduced_form_context", "Import demand elasticities cannot be equated to eta or eta_z")
  flag(c("T25", "T26", "T27"), "different_substitution_object", "Translog cross-factor estimates are not the proposed CES nest")
  flag(c("T30", "T31"), "institutional_context", "Import duty percentages are not elasticities")
  
  # 3. Calibration candidates. Dimensionless: no annual-to-quarterly division.
  # export demand x = xi_x*y_star - eta_x*q_x, q_x = p_H - e - p_Xcomp_star.
  # Equivalent +eta_x*st only if p_Xcomp_star = p_Fstar (assumption to review).
  # Household eta=1 is not a restriction on eta_x or eta_z.
  params <- data.frame(
    dynare_name = c("eta", "eta_x", "xi_x", "eta_z"),
    symbol = c("eta", "eta_x", "xi_x", "eta_z"),
    block = c("households_trade", "export_demand", "export_demand", "production"),
    estimate = c(1.00, 0.70, 2.00, 0.30),
    classification = c("literature_calibration", "literature_informed_calibration", "literature_informed_calibration", "structural_scenario"),
    sample = c("not applicable", "historical studies 1965-1986; different horizons", "historical studies 1965-1986; different horizons", "not applicable"),
    method = c("unit elasticity benchmark", "rounded midpoint of 0.4109 and 0.95; conditional mapping", "round Lemgruber aggregate 1.9661; Zini approximate long-run context", "low-substitution scenario; oil evidence supports testing, not identification"),
    raw_or_primary_data = c("Script 012", "Zini Table 15 and Lemgruber Exportacoes image", "Lemgruber Exportacoes image; Zini Table 15 context", "Script 012 oil/non-oil evidence"),
    source_or_literature = c("Gali and Monacelli (2005)", paste(zsrc, lsrc, sep = "; "), paste(lsrc, zsrc, sep = "; "), "Script 012 T28/T32; oil substitution literature"),
    evidence_ids = c("T01", "S12_ZX4P;S12_LX1P", "S12_LX1Y", "T28;T32"),
    status = "candidate_pending_model_mapping",
    notes = c("Industrial Armington sensitivity not household estimation", "Not a direct quarterly impact estimate; test export adjustment separately", "Zini aggregate income is approximate context only; foreign activity proxy and specification still require review", "Not Brazil-specific estimate; Cobb-Douglas comparison eta_z=1"), stringsAsFactors = FALSE)
  sensitivity <- data.frame(dynare_name = rep(params$dynare_name, c(3, 5, 4, 3)),
                            scenario = c("low_context", "baseline", "high_context", "slow_impact_stress", "low_historical", "baseline", "high_historical", "high_stress", "low_stress", "baseline", "high_long_run_context", "low_historical_secondary_stress", "baseline", "oil_literature_context", "cobb_douglas"),
                            value = c(0.93, 1, 1.24, 0.15, 0.4109, 0.70, 0.95, 1.50, 1, 2, 2.9, 0.60, 0.30, 0.40, 1), stringsAsFactors = FALSE)
  sensitivity$interpretation <- "Sensitivity scenario, not confidence bound"
  sensitivity$interpretation[sensitivity$scenario == "baseline"] <- "Selected candidate"
  sensitivity$interpretation[sensitivity$scenario == "slow_impact_stress"] <- "Small immediate response scenario; not Reinhart-based structural estimate"
  # Zini reported 3.9 quarters to 50% adjustment. Only if a geometric
  # partial-adjustment model is appropriate, infer rho_x and impact slopes.
  half_life_x <- 3.9
  rho_x_illustrative <- 0.5^(1 / half_life_x)
  dynamic <- data.frame(half_life_quarters = half_life_x, implied_rho_x = rho_x_illustrative, implied_adjustment_share = 1 - rho_x_illustrative,
                        zini_price_lr_abs = 0.95, implied_price_impact_abs = 0.95 * (1 - rho_x_illustrative),
                        candidate_price_lr_abs = 0.70, candidate_price_impact_abs = 0.70 * (1 - rho_x_illustrative),
                        candidate_income_lr = 2, candidate_income_impact = 2 * (1 - rho_x_illustrative),
                        status = "diagnostic_only; no new live rho_x parameter", stringsAsFactors = FALSE)
  experiments <- data.frame(experiment = c("A", "B", "C", "D"), production = c("Cobb-Douglas", "Cobb-Douglas", "CES", "CES"), eta_z = c(1, 1, 0.3, 0.3), input_price = c("st", "st + omegaZ", "st", "st + omegaZ"), use_wedge = c(FALSE, TRUE, FALSE, TRUE), eta = 1, eta_x = 0.7, xi_x = 2, stringsAsFactors = FALSE)
  mapping <- data.frame(object = c("st", "omegaZ", "sZ", "export_relative_price", "export_adjustment", "import_CES", "trade_balance", "foreign_price_process"), definition = c("e + pFstar - pH", "pZstar - pFstar", "st + omegaZ", "q_x = pH - e - pXcompstar; x = xi_x*y_star - eta_x*q_x", "Optional geometric diagnostic; do not introduce rho_x yet", "Relative conditional input quantity ratio responds with elasticity -eta_z", "Value exports and each import flow at consistent relative prices; avoid double counting", "Retain Script 05 broad foreign price process; construct incremental wedge separately"), status = c("retained", "measurement_pending", "architecture_accepted", "competitor_price_mapping_pending", "architecture_review_pending", "production_accounting_review_pending", "accounting_review_pending", "data_mapping_pending"), stringsAsFactors = FALSE)
  mechanisms <- data.frame(mechanism = c("Imported-input rigidity", "Export competitiveness", "Export demand and foreign activity", "External purchasing power vs input cost", "Trade controls and export composition"), orthodox_channel = c("Relative prices induce substitution conditional on technology", "Relative price changes induce export demand responses", "Foreign activity shifts export demand", "Distinct relative prices affect household demand and firm costs", "Policy distortions affect allocation and observed elasticities"), structuralist_channel = c("Import dependence and industrial constraints limit substitution", "Export composition and supply constraints limit adjustment", "External demand and export structure condition growth", "Imported energy/intermediates transmit external costs even without matching competitiveness changes", "Administrative restrictions and commodity composition make aggregate trade coefficients regime dependent"), test = c("Compare C-A and D-B", "Sensitivity to eta_x and competitor price mapping", "Sensitivity to xi_x; review foreign activity proxy", "Compare B-A and D-C; interaction D-C-B+A", "Retain sector evidence; reserve explicit controls for later work"), limitation = c("No Brazilian structural eta_z estimate", "Long-run estimates not immediate impact elasticities", "Income proxy and sample comparability incomplete", "Quarterly omegaZ not constructed", "No causal identification from sector table alone"), stringsAsFactors = FALSE)
  
  # 4. Validation before any writes.
  check(identical(params$dynare_name, c("eta", "eta_x", "xi_x", "eta_z")), "Exactly four intended candidate parameters")
  check(all(is.finite(params$estimate) & params$estimate > 0), "Candidate elasticities positive, finite and dimensionless")
  baseline <- sensitivity[sensitivity$scenario == "baseline", ]
  check(near(baseline$value[match(params$dynare_name, baseline$dynare_name)], params$estimate), "Sensitivity baselines equal selected candidates")
  check(identical(experiments$eta_z, c(1, 1, 0.3, 0.3)) && identical(experiments$use_wedge, c(FALSE, TRUE, FALSE, TRUE)), "A-D design preserves production/wedge factorial")
  check(near(0.5, rho_x_illustrative^half_life_x), "Illustrative export adjustment reproduces reported half-life")
  check(near(input_hash == unname(tools::md5sum(evidence_path)), TRUE), "Original Script 012 evidence remains unchanged")
  
  # 5. Save candidate-only outputs; Script 99 remains sole registry writer.
  dir.create(out, recursive = TRUE, showWarnings = FALSE)
  write <- function(x, name) write.csv(x, file.path(out, name), row.names = FALSE, na = "")
  write(add, "primary_evidence_addendum.csv")
  write(imp, "zini_import_elasticity_reconstruction.csv")
  write(extra, "unlabelled_elasticity_summary_pending.csv")
  write(adjust6, "disequilibrium_table6_pending.csv")
  write(disposition, "script012_evidence_disposition.csv")
  write(params, "trade_elasticity_parameters_candidate.csv")
  write(sensitivity, "trade_elasticity_sensitivity.csv")
  write(dynamic, "export_adjustment_diagnostic.csv")
  write(experiments, "trade_experiments_ABCD.csv")
  write(mapping, "model_mapping_queue.csv")
  write(mechanisms, "mechanisms_literature_comparison.csv")
  write(data.frame(input_path = evidence_path, md5 = input_hash, n_original = nrow(old), n_addendum = nrow(add), stringsAsFactors = FALSE), "input_manifest.csv")
  check(identical(unname(tools::md5sum(evidence_path)), input_hash), "Original Script 012 evidence hash unchanged after writing")
  roundtrip <- read.csv(file.path(out, "trade_elasticity_parameters_candidate.csv"), stringsAsFactors = FALSE)
  check(near(roundtrip$estimate, params$estimate), "Candidate CSV read-back matches selected values")
  cat("\n============================================================\nSCRIPT 12: TRADE ELASTICITY CALIBRATION COMPLETE (CANDIDATES)\n============================================================\n")
  cat("Script 012 input: ", evidence_path, "\n", sep = "")
  cat("New primary/derived evidence rows: ", nrow(add), "\n", sep = "")
  print(params[, c("dynare_name", "estimate", "classification", "status")], row.names = FALSE)
  cat("\nZINI IMPORT RECONSTRUCTION\n")
  print(imp[, c("sector", "import_price_sr", "lag_imports", "import_price_lr", "income_lr")], row.names = FALSE)
  cat("\nEXPORT ADJUSTMENT DIAGNOSTIC (NOT A LIVE PARAMETER)\n")
  print(dynamic, row.names = FALSE)
  cat("\nA-D EXPERIMENTS\n")
  print(experiments, row.names = FALSE)
  cat("\nOutputs: ", out, "\n", sep = "")
  cat("No registry, Dynare or upstream modifications. Next: review mapping and accounting before integration.\n")
})
