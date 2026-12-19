"""Standalone 09.1 audit. Run from repository root with Python, numpy, pandas, openpyxl."""
from pathlib import Path
import hashlib
import pandas as pd
import numpy as np
raw=Path('data/raw/historical_domestic_debt')
proc=Path('data/processed')
out=Path('output/estimates/script09')
out.mkdir(exist_ok=True)
def read(p):
    df=pd.read_csv(p,index_col='year')
    assert df.index.is_unique
    return df.sort_index()
m=read(proc/'mfhola_domestic_debt_1960_1980.csv')
c=read(proc/'domestic_debt_instrument_composition_1970_1980.csv')
v=read(raw/'script09_federal_crosscheck.csv')
s=read(raw/'syvrud_1972_ortn_returns_1965_1970.csv')
b=read(raw/'world_bank_1976_annex7_government_security_yields_1970_1974.csv')
bridge=read(proc/'domestic_debt_return_bridge_1965_1974.csv')
p=pd.read_csv(out.parent/'domestic_debt_parameters.csv',index_col='dynare_name')
book=raw.parent/'BrazilBudgetAccouting.xlsx'
w=pd.read_excel(book,sheet_name='Data',index_col='year').loc[1960:1980]
md5=hashlib.md5(book.read_bytes()).hexdigest()
expected=pd.read_csv(raw/'source_registry.csv').set_index('source_id').loc['MAFHOLA_BRAZIL_BUDGET_ACCOUNTING','md5_if_local']
print('Workbook',md5,'registry',expected,'match',expected==md5)
assert list(w.index)==list(m.index)==list(range(1960,1981))
for col,field in [('nominal gdp','nominal_gdp_source_units'),('domestic debt','domestic_debt_gdp_pct'),
                  ('monetary base','monetary_base_source_units'),('inflation rate','inflation_pct')]:
    np.testing.assert_allclose(w[col],m['mfhola_'+field],atol=0,rtol=1e-10)
assert list(v.index)==list(range(1968,1981)) and list(c.index)==list(range(1970,1981))
assert (v.ipea_ortn+v.ipea_ltn+v.ipea_other==v.ipea_total).all()
assert (v.pt_indexed+v.pt_ltn-v.pt_total).dropna().eq(0).all()
assert (c.indexed_security_stock_cr_million+c.ltn_stock_cr_million==c.federal_internal_debt_public_total_cr_million).all()
v['legacy_total']=c.federal_internal_debt_public_total_cr_million
v['pt_minus_legacy']=v.pt_total-v.legacy_total
assert v.index[v.pt_minus_legacy.fillna(0).ne(0)].tolist()==[1977]
# Conditional on GDP expressed in R$ millions. No inference of holders from gaps.
v['gdp_cr_m']=w['nominal gdp']*2.75e12
v['broad_pct']=w['domestic debt']
v['federal_pct']=100*v.ipea_total/v.gdp_cr_m
v['broad_minus_federal_pp']=v.broad_pct-v.federal_pct
v['indexed_pct']=100*v.ipea_ortn/v.ipea_total
v['ltn_pct']=100*v.ipea_ltn/v.ipea_total
v['other_pct']=100*v.ipea_other/v.ipea_total
v.to_csv(out/'domestic_perimeter.csv',float_format='%.10g')
a=s.loc[1965:1969,'ortn_real_return_pct']/100
def rebuild(weight):
    i=b.ortn_nominal_yield_pct+(b.ltn_nominal_yield_pct-b.ortn_nominal_yield_pct).fillna(0)*weight.reindex(b.index).fillna(0)
    return pd.concat([a,(100+i)/(100+b.price_inflation_pct)-1])
assert b.ltn_nominal_yield_pct.isna().sum()==1 and pd.isna(b.loc[1970,'ltn_nominal_yield_pct'])
assert s.loc[1970,'coverage']=='through_May'
wt=c.ltn_stock_cr_million/c.federal_internal_debt_public_total_cr_million
rates=pd.DataFrame({'legacy':rebuild(wt),'lag_weight':rebuild(wt.shift()),'ortn_only':rebuild(0*wt)})
np.testing.assert_allclose(rates.legacy,bridge.selected_real_return_annual,atol=1e-12)
rates.to_csv(out/'return_check.csv',float_format='%.12g')
rows=[]
for start,end in [(1968,1972),(1970,1972),(1968,1974),(1965,1972)]:
    z=rates.loc[start:end]
    for method in z:
        g=np.log1p(z[method]).mean()
        rows.append([start,end,method,w.loc[start:end,'domestic debt'].mean()/100,
                     v.loc[start:end,'federal_pct'].mean()/100 if start>=1968 else np.nan,np.expm1(g),np.expm1(g/4)])
results=pd.DataFrame(rows,columns=['start','end','method','broad','federal','annual_real','quarterly_real'])
np.testing.assert_allclose(results.loc[0,['broad','quarterly_real']].to_numpy(float),p.loc[['bbar','rdom_ss'],'estimate'],atol=0,rtol=1e-10)
results.to_csv(out/'candidate_check.csv',index=False,float_format='%.12g')
print(results.round(7).to_string(index=False))
print(v.loc[1968:1972,['broad_pct','federal_pct','broad_minus_federal_pp']])
