PLANO REAL PAPER I — CONJUNTURA ECONOMICA APRIL 1977 ARCHIVAL ADDENDUM
Extract into the repository root (the directory containing R/ and data/).
The archive creates new paths only. Run Script 013 first if its processed
quarterly file does not exist, then:
source("R/013a_archival_monetary_validation.R")

R script uses base R, validates rate transformations and the actual Script
013 file, creates new processed and estimates folders named script013a.
Existing Script 13 candidates are retained; the live registry is not altered.
The reference CSVs were computed independently in Python. The R script has not
been executed in R in the preparation environment. Inspect the source tables
and QA flags before publication. The direct overnight and provisional LTN
snapshots are from the prior research; original LTN table images are not yet verified.
The quarterly_reference.csv contains precomputed non-rate transformations
derived from the archival images; R independently reconstructs the six rate
series, and retains the other reference transformations and original sources.
Sources: supplied archival screenshots (issue identification inferred from
conversation); original issue https://periodicos.fgv.br/rce/issue/view/3973.
Blank cells = missing. No artificial observations. ORTN indexed return is not
a homogeneous policy rate, and annualization convention remains conditional.
