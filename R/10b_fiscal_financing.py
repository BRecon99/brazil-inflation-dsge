"""Script 10.2. Run from repository root with Python 3 and pandas."""
from pathlib import Path
import pandas as pd

a = pd.read_csv('data/processed/mfhola_monetary_financing_1960_1980.csv', index_col='year').loc[1967:1980]
cash = pd.read_csv('output/estimates/script09/federal_cash_effects.csv', index_col='year')
bb = pd.read_csv('data/raw/historical_domestic_debt/bcb_federal_assets.csv', parse_dates=['date'])
bb.index = bb.date.dt.year
r = pd.read_csv('output/estimates/script08/rp5_annual.csv', index_col='year')
q = pd.read_csv('data/processed/script013/monetary_policy_quarterly.csv')
fx = q.groupby('year').archive_fx_eoq.agg(['mean','count'])
assert list(a.index) == list(range(1967,1981))
assert list(cash.index) == list(range(1968,1979))
assert list(bb.loc[:1977].index) == list(range(1968,1978))
assert bb.loc[:1977].date.dt.month.eq(12).all()
gdp = a.price_index_average * a.real_gdp * 2.75e12  # Cr$ million, average-price output
d = pd.DataFrame(index=a.index[1:])
d['base'] = a.mfhola_monetary_base_r_million.diff() * 2.75e12 / gdp
assert (d.base - a.mfhola_total_money_financing_gdp.loc[1968:]).abs().max() < 1e-10
d['primary'] = a.primary_deficit_gdp
d['interest'] = a.interest_domestic_gdp + a.interest_external_gdp
d['debt'] = a.domestic_debt_financing_gdp + a.external_debt_financing_gdp
d['gap'] = d.primary + d.interest - d.debt
d['unallocated'] = d.base - d.gap
assert d.gap.dropna().index.tolist() == list(range(1973,1981))
assert (d.unallocated - a.transfers_residual_gdp).abs().max() < 1e-10
d['bb_change'] = bb.loc[:1977].conta_movimento_m.diff() / gdp
d['debt_cash'] = cash.debt_cash_effect / gdp
d['omo'] = cash.omo_cash_effect / gdp
d['net_cash'] = d.debt_cash + d.omo
assert (d.net_cash - cash.reported_net/gdp).abs().max() < 1e-10
d['fx_proxy'] = r.delta_res_usd_m * fx['mean'].where(fx['count']==4) / gdp
assert d.base.gt(0).all()
assert d[['bb_change','net_cash','fx_proxy']].count().tolist() == [9,11,9]
d['gap_over_base'] = d.gap / d.base
d['bb_over_base'] = d.bb_change / d.base
d['base_nominal_gdp'] = a.mfhola_monetary_base_r_million.diff() / a.nominal_gdp_r_million
d.index.name = 'year'
dest = Path('output/estimates/script10')
dest.mkdir(parents=True, exist_ok=True)
d.to_csv(dest/'fiscal_financing.csv', float_format='%.10f')
print((100*d).round(2).to_string())
