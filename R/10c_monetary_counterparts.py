"""10.3. Run with Python and pandas from the repository root."""
import pandas as pd
from pathlib import Path

raw = pd.read_csv('data/raw/historical_monetary_financing/10c_sources.csv')
assert not raw.duplicated(['year','source']).any()
def block(name, years):
    d = raw.loc[raw.source == name].set_index('year').drop(columns='source')
    assert list(d.index) == list(years)
    return d

early = block('I12', range(1968,1974))
t = block('T22', range(1973,1976))
cm = block('CMN',[1980])
r = block('RBE',[1980])*1000
def check(d):
    return d.asset_total - d.liability_total - d.base
assert check(early).tolist() == [0,0,-5,0,0,0]
assert (t.treasury+t.fx+t.bb+t.other_assets+t.other_drains-t.base).tolist()==[0,1003,0]
assert check(r).item()==0
assert (r.bb+r.securities+r.special+r.other_assets-r.asset_total).item()==0
assert (r.treasury+r.fx+r.other_drains+r.liability_total).item()==0
assert (cm.oil + cm.guaranteed - cm.special).item()==0
assert (cm.special - cm.adjusted).item()==27222
assert t.base.diff().iloc[1:].tolist()==[13426,19732]
parts = []
for name,d in [('I12',early),('T22',t.diff().iloc[1:]),('CMN',cm),('RBE',r)]:
    x=d[['base','fx','bb','treasury','securities','special','oil','guaranteed','adjusted','agricultural_cost']].copy()
    x.insert(0,'source',name)
    # Selected line items, never sum across vintages. Treasury includes securities in T22.
    for col in list(x.columns)[2:]:
        x[col+'_pct_base']=100*x[col]/x.base
    parts.append(x)
out=pd.concat(parts)
a=pd.read_csv('data/processed/mfhola_monetary_financing_1960_1980.csv',index_col='year')
out['separate_010_base_m']=a.mfhola_monetary_base_r_million.diff()*2.75e12
assert out.separate_010_base_m.notna().all() and out.base.gt(0).all()
dest=Path('output/estimates/script10')
dest.mkdir(parents=True,exist_ok=True)
out.to_csv(dest/'counterparts.csv',float_format='%.6f')
print(out[['source','base','fx','bb','treasury','special_pct_base','oil_pct_base','adjusted_pct_base','separate_010_base_m']].round(2))
