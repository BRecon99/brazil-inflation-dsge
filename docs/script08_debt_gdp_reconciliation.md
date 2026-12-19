# Script 08 stages 8.1 and 8.2 — debt numerator and independent GDP

19 December 2026. Diagnostic evidence only. No baseline parameter changes.

## Finding

Treat Bresser-Pereira (1983) Table 5 column 5 as probably net for interpretation. The heading is ambiguous. Preserve the published field and discontinue relying on it as known gross. Table 4 contains the stocks. Script 08 currently multiplies the reported ratio by Serra net/gross. If the reported ratio is net, this discounts reserves a second time. A separate denominator effect also changes the estimates.

Two arithmetic checks for 1970–80 favor net in each of 11 years. Mean absolute differences from column 5 in percentage points:

| Reconstructed series | Gross | Net |
|---|---:|---:|
| Serra stocks / WDI GDP | 5.100 | 0.497 |
| Bresser Table 4 stocks / import-implied GDP | 4.393 | 0.062 |

The internal check assumes the import coefficient h (percent) uses the same nominal imports M and GDP as the two tables. Implied GDP = 100 M / h. Hence the predicted ratios in percent are h D / M and h (D - R) / M. Rounded coefficients, valuation conventions and vintages limit precision. These checks are descriptive, not independent statistical trials. The 1970 HTML cell reads 54. Use the repository's 5.4 interpretation. Excluding 1970 leaves the ranking intact. Batista Jr. Table 11 independently labels the 1978 value of 15.2% net. Earlier ratios differ.

## Pre-shock means

Year-end debt and reserves divided by the same year's nominal GDP in current dollars. Arithmetic mean of annual ratios in percent. No seasonal or quarterly rescaling.

| Window | Gross | Reserves | Net |
|---|---:|---:|---:|
| 1970–72 | 14.11773 | 4.49613 | 9.62159 |
| 1968–72 | 13.06773 | 3.20100 | 9.86674 |
| 1967–72 | 12.69764 | 2.77419 | 9.92345 |

Legacy 1970–72 net = 6.20343%. Treating the published column directly as net gives 8.93333%. WDI reconstruction gives 9.62159%. The first step accounts for 2.72990 pp conditional on the net interpretation. The remaining 0.68826 pp is a denominator/source reconciliation difference. The direct measures avoid inferring a GDP series from debt ratios.

Use these as historical candidates. Reconcile public versus private debt, maturity coverage, monetary authority liabilities, reserve ownership, stock valuation, annual versus quarterly GDP and the model steady state before promotion. Gross debt less reserves is a restricted exposure measure. Preserve the 1970–72 calibration window and carry 1968–72 as a matched pre-oil sensitivity. Recompute affected historical innovations under both GDP conventions in subsequent work.

## Sources and replication

- [Bresser-Pereira (1983), Tables 4 and 5](https://www.scielo.br/j/rep/a/MPG8W88yGWnbpTrhtvhtGHb/?lang=pt). Retain the 1976 reserve discrepancy of 6,644 versus Serra 6,544 million USD in the separate Table 4 diagnostic.
- [Serra (1982), Table 7](https://doi.org/10.1590/0101-31571982-2005), 1967–80. Gross minus reserves reproduces all 14 reported net figures. BCB registered debt from the existing master is a separate comparator.
- [World Bank GDP via FRED](https://fred.stlouisfed.org/data/MKTGDPBRA646NWDB), July 7 2026 vintage, current USD divided by one million. Frozen numbers embedded in the standalone check.
- [FGV, Divida externa brasileira, Table I](https://periodicos.fgv.br/rce/article/download/69337/66911/144858), 1964–66 provisional matched debt and IMF reserve pairs. Do not splice into the steady-state sample. BCB registered debt differs. [CMN record](https://www.bcb.gov.br/conteudo/cmn/AtasCmn/Ata_0108_CMN.pdf#page=70) reports 190.8 million gross monetary authority reserves at end-1966 versus FGV 425 million, requiring definition reconciliation. No interpolation.
- [Batista Jr., Table 11](https://documents1.worldbank.org/curated/en/708191468744077018/pdf/multi-page.pdf#page=27), medium- and long-term debt minus gross reserves.

From repository root run `Rscript R/08b_debt_gdp_reconciliation.R`. It reads the existing master and checks the independently calculated CSV in output/estimates/script08, including all missing cells. The reference calculation was performed separately in JavaScript. The R script was not executed when this note was created. This standalone check is outside run_all.R. No changes to upstream data, Dynare or the registry.
