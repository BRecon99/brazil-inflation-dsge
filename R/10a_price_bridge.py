"""Run from repository root with Python 3 and pandas. Script 10.1."""
from pathlib import Path
import pandas as pd

data = pd.read_csv("data/processed/mfhola_monetary_financing_1960_1980.csv").set_index("year")
ref = pd.read_csv("output/estimates/seigniorage_derived_measures.csv").set_index("measure").value
a = data.loc[1967:1972]
assert list(a.index) == list(range(1967, 1973))
M, P, Y = a.mfhola_monetary_base_r_million, a.price_index_eop, a.real_gdp
m = M / (P * Y)
g = Y / Y.shift()
out = pd.DataFrame({
    "change_base_ratio": m.diff(),
    "growth": m.shift() * (1 - 1/g),
    "inflation_tax": m.shift() / g * (1 - P.shift()/P),
    "end_price": M.diff() / (P * Y),
    "average_price": M.diff() / (a.price_index_average * Y)
}).iloc[1:].copy()
out["price_gap"] = out.average_price - out.end_price
assert out.notna().all().all()
assert (out.iloc[:, :3].sum(axis=1) - out.end_price).abs().max() < 1e-10
assert (out.average_price - a.mfhola_total_money_financing_gdp.iloc[1:]).abs().max() < 1e-10
assert abs(out.inflation_tax.mean() - ref.mean_model_pure_inflation_tax) < 1e-10
mbar = 4 * m.iloc[1:].mean()
trend = mbar * (1 - 1 / (1.048995251092 * ref.GammaY_ss_quarterly))
assert abs(trend - ref.seig_ss_baseline_trend_growth) < 1e-10
dest = Path("output/estimates/script10/price_bridge.csv")
dest.parent.mkdir(exist_ok=True, parents=True)
out.to_csv(dest, float_format="%.12f")
print(mbar, trend, out.mean())

