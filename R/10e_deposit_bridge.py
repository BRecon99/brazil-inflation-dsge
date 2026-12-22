"""10.5. Annual USD proxy and B/C accounting tests, repository root, pandas + NumPy."""
from pathlib import Path
import numpy as np
import pandas as pd

out = Path('output/estimates/script10')
out.mkdir(parents=True,exist_ok=True)
a = pd.read_csv('data/raw/historical_monetary_financing/10e_registered_fx.csv',index_col='year')
q = pd.read_csv('data/processed/script013/monetary_policy_quarterly.csv')
assert a.index.tolist()==[1978,1979,1980] and (a>0).all().all()
q = q[q.year.isin([1979,1980])]
assert sorted(q.quarter)==[f'{y}Q{i}' for y in (1979,1980) for i in range(1,5)]
assert q.fx_log_depreciation_q.notna().all()
fx = a.cr_per_usd
growth = np.exp(q.groupby('year').fx_log_depreciation_q.sum())
assert np.allclose(growth, (fx/fx.shift()).iloc[1:],rtol=1e-5)
d = a.registered_cr_bn
u = a['usd_equiv_bn'] = d/fx
a['change_cr_bn'] = d.diff()
a['opening_revaluation_cr_bn'] = u.shift()*fx.diff()
a['residual_cr_bn'] = fx*u.diff()
a['usd_equiv_change_bn'] = u.diff()
a['opening_revaluation_pct'] = 100*a.opening_revaluation_cr_bn/a.change_cr_bn
a['closing_revaluation_pct'] = 100*u*fx.diff()/a.change_cr_bn
assert np.allclose(d.diff().iloc[1:],(a.opening_revaluation_cr_bn+a.residual_cr_bn).iloc[1:])
assert np.allclose(d.diff().iloc[1:],(u*fx.diff()+fx.shift()*u.diff()).iloc[1:])
a.to_csv(out/'deposit_bridge.csv',float_format='%.8f')
print(a.round(3).to_string())

# Zero interest, no offsets. USD amounts and domestic rate in illustrative units.
# B nets the same flows as C. Delta H excludes the net worth revaluation.
rows=[]
for name,F,D,e0,e1,inflow,placement,release,service in [
    ('placement',100,0,5,5,0,10,0,0),
    ('revaluation',100,10,5,8,0,0,0,0),
    ('domestic_release',100,10,8,8,0,0,10,0),
    ('direct_service',100,10,8,8,0,0,0,10),
    ('blocked_release',100,10,8,8,0,0,0,0)]:
    F1=F+inflow-service
    D1=D+placement-release-service
    nw=(F-D)*(e1-e0)
    hB=e1*(F1-D1)-e0*(F-D)-nw
    hC=e1*(inflow-placement+release)
    assert D1>=0 and F1>=0 and hB==hC
    rows.append([name,F,D,e0,e1,F1,D1,nw,hB,hC])
tests=pd.DataFrame(rows,columns='case F0 D0 E0 E1 F1 D1 change_NW change_H_B change_H_C'.split())
assert tests.change_H_C.tolist()==[-50,0,80,0,0]
tests.to_csv(out/'deposit_cases.csv',index=False)
print(tests.to_string(index=False))
