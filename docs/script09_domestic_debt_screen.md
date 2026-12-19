# Script 09.1 | Domestic debt stock, holders and real returns

Standalone replication with Python, pandas, numpy and openpyxl. Run `python3 R/09a_domestic_audit.py` from the repository root after the original 009/09 outputs exist. [Tables](../output/estimates/script09). No edits to baseline scripts, live parameters or registry. Script 99 remains the registry writer.

## What reproduces

The arithmetic 1968–72 mean of the [MAFHOLA](https://mafhola.uchicago.edu/wp-content/uploads/Brazil.pdf#page=52) domestic ratios is 4.5644106% of annual GDP. The pre-1981 measure combines federal funded debt, federal securities and state securities. Keep this as a broad reference pending valuation checks. Negative 1960–63 entries in the workbook also caution against interpreting this series as a simple gross face stock. Do not change missing external debt to zero.

The branch workbook MD5 c9360491b03ef4a059926c3295bf6e46 differs from a5e714029742b606a475d01aa959eaf1 in the source registry. All 21 annual observations of domestic debt ratio, GDP, monetary base and inflation agree with the processed extract. Preserve the conflict until file provenance is established.

[Syvrud Tables 3–4](https://periodicos.fgv.br/rbe/article/download/70/2890/9336#page=14) give ORTN real returns of 5.3% and 1.7% for 1968–69. Exclude partial 1970. [World Bank Annex 7](https://documents1.worldbank.org/curated/en/137531468214187418/pdf/multi-page.pdf#page=53) distinguishes two-year indexed bonds with a 5% coupon and reinvested three-month bills. Use ORTN only in 1970 because the LTN yield is missing. Weight nominal returns thereafter and apply the annual Fisher conversion with year-end inflation. The geometric annual return is 4.139309%, equivalent to 1.019141% quarterly. Lagging stock weights yields 1.0189% approximately, ORTN only about 1.015%. These are ex-post return proxies. The overnight policy rate, household discount factor and effective Treasury servicing cost require separate mappings.

## Federal cross-check

New snapshot script09_federal_crosscheck.csv records [IPEA Table I.14](https://repositorio.ipea.gov.br/server/api/core/bitstreams/8e7cdd5b-7180-4a04-946d-73b766315da0/content#page=43) based on BCB bulletins and [Treasury Portuguese A.4.3](https://cdn.tesouro.gov.br/sistemas-internos/apex/producao/sistemas/thot/arquivos/publicacoes/28684_893377/anexos/4704_211967/24-Anexo_Estatistico.pdf#page=7). Dashes within reported instrument rows are encoded as zero. Earlier Treasury years remain missing. Units are millions of contemporary cruzeiros or equivalents.

The Portuguese table reports 1977 LTN 108,179 and total 205,565. [English A.4.3](https://cdn.tesouro.gov.br/sistemas-internos/apex/producao/sistemas/thot/arquivos/publicacoes/28646_948655/Full%20version%20-%20%20Public%20debt%20Brazilian%20Experience%20Book.pdf#page=419) agrees with Script 009 at 106,179 and 203,565. IPEA reports 106,178 and 204,014 with a different instrument breakdown. Preserve all vintages. In 1974–76 IPEA ORTN plus Other equals the Portuguese indexed column. Later differences persist, so avoid mechanically equating all non-LTN debt to indexed exposure.

Conditional on the workbook GDP in millions of reais and conversion by 2.75 trillion, the federal stock averages 4.792979% of annual GDP over 1968–72. It exceeds the broad ratio every year in that window. This is a diagnostic. Check end-year versus average prices, denominator vintage, netting, coverage and instrument valuation before comparing nominal levels. Neither dataset identifies BCB holdings by subtraction.

## Model mapping for review

For a common instrument and valuation, Treasury debt equals the BCB portfolio plus holdings outside the BCB. A secondary BCB purchase changes the holder and creates base money if unsterilized, leaving Treasury issuance unchanged. A primary sale finances the Treasury, with base effects depending on where proceeds are held and when spent. Consolidation cancels the Treasury liability to the BCB. Keep money creation once. Household holdings can represent the aggregated outside sector under an explicit simplification. Historical public holdings include intermediaries. Do not attribute the entire broad stock to households or treat a valuation change as net issuance.

Next reconcile the original components and seek separate BCB portfolio and total issue balances. Align quarterly flow GDP with the annual denominator, distinguish face from market value Q times face and test indexed revaluation separately from new borrowing before promoting parameters.
