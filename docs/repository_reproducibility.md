# Repository organization audit (pre-model revision)

Reference checkpoint: 57534b751aa3e2fbf0a4bc6753a74042256da769.

## Organization changes

- A01: redundant Conjuntura extraction removed from the proposed tree only after matching all 38 Git blob hashes to the canonical copies under data/raw/conjuntura_1977_04/. The original checkpoint remains in Git history.
- A02: legacy outputs/ files moved to matching output/ subpaths without modifying file contents. Scripts 04, 04i, 09, 10 and 11 updated to write the canonical output/ paths.
- A03: run_all.R expanded to all 26 stages (00 through 14a and 99). Script 013 precedes 013a. Existing validation checks retained. The full fresh-clone execution is pending; this is a code-level dependency ordering, not a successful end-to-end test.
- The current parameter registry, candidate estimates, raw canonical data and Dynare model are deliberately unchanged.

## Required non-versioned input (A04; open)

Script 03 expects data/raw/IGPC_ipeadata.csv. Retrieve the IGPC-Mtb index-level series, Ipeadata code GAMMA12_IGPCMTB12, from https://www.ipeadata.gov.br/ and save the original CSV at that path. The original export uses dates YYYY.MM and a column containing the series code or IGPC. See Script 03 for accepted column names and parsing. Verify the vintage and monthly coverage against the original local source before replacing any evidence. The validated 1968Q1–1972Q4 gross inflation anchor is 1.04899525109158; the existing quarterly panel contains 64 observations in the 68-quarter Paper I window. Do not fill the four missing quarters without verifying original observations. The ignored raw file remains ignored; public redistribution rights and an independently verified automated retrieval are outstanding. The pipeline preflight now reports this missing input before running any stages.

## Source distribution (A05; open)

The repository is public. Original publication screenshots, PDFs and workbooks are currently tracked. Public availability is not proof of permission to redistribute. Review each source license and record the publisher, locator, access instructions and permitted use. In particular review the FGV Conjuntura Economica screenshots, the historical PDFs and the input workbooks used by Scripts 06, 009 and 010. Where redistribution is not permitted, keep the research copy locally, document authorized retrieval and retain only permitted derived observations. Do not assume deleting files in a new commit removes them from historical commits. Repository visibility and any history remediation require a separate decision; this branch neither changes visibility nor rewrites history.

## Pending reproducibility tests

- Run the expanded pipeline from a clean checkout with the original IGPC input and required packages.
- Check output hashes and parameter values against the checkpoint, accounting for any intentional path and manifest changes.
- Verify package versions, external download/cache behavior and all data licensing.
- Resolve all script-specific methodological findings before promoting revised estimates.

No empirical or model revision is approved by this organization-only change.

## Local validation procedure

Run R/validate_repository_checkpoint.R in an isolated disposable Git worktree of this branch with PAPER1_DISPOSABLE_TEST=YES. Copy the existing local IGPC_ipeadata.csv into the canonical raw path of that worktree first. The test executes the full pipeline and compares all 49 registry rows (including missingness, original baseline, selected research values, standard errors and shock scales), the nine shock crosswalk rows and the complete committed quarterly IGPC panel against their pre-run snapshots. It verifies the original IGPC raw file and the frozen model are unchanged, and that outputs/ is not recreated. A successful run establishes checkpoint reproduction using committed caches and outputs; a fully clean raw-only reconstruction is a further test.

The committed IGPC series ends in 1979Q4: all four missing Paper I quarters are in 1980, not scattered across the sample. This is a vintage/coverage issue to audit, not a reason to insert new data during an organization-only change. Official API documentation: https://ipeadata.gov.br/api/. The exact series API response and official rights-of-use statement could not be independently retrieved in this review; do not replace the original export on that basis.

FGV Conjuntura Economica's archive has free public consultation (https://periodicos.fgv.br/rce/about); the April 1977 issue is https://periodicos.fgv.br/rce/issue/view/3973. Free access does not establish permission to republish scanned pages. Review item-specific rights before any public replication release. GitHub's visibility guidance is https://docs.github.com/en/repositories/managing-your-repositorys-settings-and-features/managing-repository-settings/setting-repository-visibility; changing visibility does not retract existing public copies or forks. No licensing conclusion is made for the other PDFs or workbooks.
