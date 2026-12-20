# Script 10.1 | Monetary financing, 1968–1972

Run `python R/10a_price_bridge.py` from the repository root with pandas. The independent check uses the existing Script 010 processed annual data, 1967 opening observation and Script 10 trend estimate. It does not revalidate raw sources or rerun R.

Both measures divide the same nominal base change by annual real GDP and a price index. With annual average prices the mean is 1.4428% of GDP. With December prices it is 1.3268%. The 0.1159 percentage point difference follows from the denominator each year. See `output/estimates/script10/price_bridge.csv` for shares in decimal units.

For m = M/(PY) at year end, gross real growth g and gross December inflation Pi, the end-price measure equals the change in m plus lagged m times (1 − 1/g) plus lagged m times (1 − 1/Pi)/g. Mean contributions in percentage points are −0.2579, +0.6175 and +0.9673. Only the last measures the pure inflation tax under this convention.

Quarterly mbar = 4 times the mean annual stock/output ratio = 0.24940743. The balanced-growth calculation mbar × [1 − 1/(Pi_ss GammaY_ss)] reproduces 1.5353% of quarterly GDP. This is a separate steady-state calculation.

Keep the end-price convention for the model identity and average prices to reproduce the historical accounts. Neither establishes the amount transferred to Treasury. Next check the uses of issuance against domestic credit, FX transactions and sterilization, keeping revaluations separate. No live parameters changed.
