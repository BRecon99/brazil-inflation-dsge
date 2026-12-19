"""Run from repository root after 09a with pandas, openpyxl and numpy."""
from pathlib import Path
import numpy as np
import pandas as pd
raw=Path('data/raw/historical_domestic_debt')
out=Path('output/estimates/script09')
p=pd.read_csv(out/'domestic_perimeter.csv',index_col='year')
c=pd.read_excel(raw.parent/'BrazilBudgetAccouting.xlsx',sheet_name='Calculations',index_col='year').loc[1968:1980]
assert list(c.index)==list(p.index)==list(range(1968,1981))
# Prices in workbook units. Express nominal equivalent of annual real output in Cr$ million.
g=c['real GDP']*c['price index (end-of-period)']*2.75e12
assert (g>0).all()
d=p[['broad_pct','federal_pct','ipea_total','pt_total']].copy()
d=d.rename(columns={'federal_pct':'federal_nominal_gdp_pct','ipea_total':'outside_proxy_m'})
d['eop_gdp_equiv_m']=g
d['outside_eop_pct']=100*d.outside_proxy_m/g
d['pt_eop_pct']=100*d.pt_total/g
d['broad_minus_outside_pp']=d.broad_pct-d.outside_eop_pct
d['implied_residual_m']=g*d.broad_minus_outside_pp/100
assets=pd.read_csv(raw/'bcb_federal_assets.csv',parse_dates=['date'])
assets.index=assets.date.dt.year
assert list(assets.index)==list(p.index) and assets.source.notna().all()
assert (assets.loc[:1979].date.dt.month==12).all() and assets.loc[1980,'date'].month==9
assert np.isclose(assets.loc[1968,'security_asset_m'],957.87793609+116.13942738+594+28.84915084)
assert np.isclose(assets.loc[1969,'security_asset_m'],1110.87793609+96.71927647+474)
# 1978 onward has a different operations label. Do not join it as an equivalent stock.
d['bcb_reported_m']=assets.security_asset_m.where(assets.index<1978)
d['movement_m']=assets.conta_movimento_m.where(assets.index<1978)
d['bcb_pct']=100*d.bcb_reported_m/g
d['movement_pct']=100*d.movement_m/g
d['conditional_sum_pct']=d.outside_eop_pct+d.bcb_pct
d['conditional_bcb_share_pct']=100*d.bcb_pct/d.conditional_sum_pct
d.to_csv(out/'federal_holder_bridge.csv',float_format='%.10g')
avg=d.loc[:1972].mean()
assert abs(avg.outside_eop_pct-4.53369176583)<1e-8
assert d.loc[:1972].query('broad_minus_outside_pp < 0').index.tolist()==[1972]
print(avg)
f=pd.read_csv(raw/'silva1981_table7.csv',index_col='year')
assert list(f.index)==list(range(1968,1979))
f['debt_cash_effect']=f.debt_in-f.debt_out
f['omo_cash_effect']=f.omo_buys-f.omo_sales
f['computed_net']=f.debt_cash_effect+f.omo_cash_effect
f['net_gap']=f.reported_net-f.computed_net
f['contraction_gap']=f.contraction-f.debt_out-f.omo_sales
f['expansion_gap']=f.expansion-f.debt_in-f.omo_buys
assert f.index[(f[['net_gap','contraction_gap','expansion_gap']]!=0).any(axis=1)].tolist()==[1973]
assert (f.omo_cash_effect<0).all()
f.to_csv(out/'federal_cash_effects.csv')
print(f[['debt_cash_effect','omo_cash_effect','computed_net','net_gap']])
