"""Run at repo root after 11g. Requires xlrd, pandas, numpy. No calibration writes."""
from pathlib import Path
import pandas as pd
import numpy as np

raw=Path('data/raw')
out=Path('output/estimates/script11')
years=pd.Index(range(1964,1981),name='year')
def sheet(file,tab,first=0):
    z=pd.read_excel(raw/file,sheet_name=tab,header=None)
    x=z[z[first].isin(years)].set_index(first)
    assert x.index.is_unique
    return x.mask(x=='-').astype(float)
w='4_setor_publico.xls'
n='1_2_scn_consolidado.xls'
f=pd.read_csv(raw/'fiscal_raw_1947_1980.csv',index_col='year').loc[years]
g=sheet(w,'IV.14')
e=sheet(w,'IV.15')
v=sheet(w,'IV.16')
y=sheet(n,'I.2.10')
eq=sheet(n,'I.2.11',1)
assert np.allclose(g[12],f.government_investment_nominal_r_thousand,atol=1e-16)
assert np.allclose(e.loc[:,1:10].sum(axis=1),e[11],atol=.001)
assert np.allclose(eq[2]+eq[3],eq[4],atol=1e-12)
a=pd.DataFrame(index=years)
a['admin']=f.government_investment_pct_gdp
a['enterprise']=e[11]
a['enterprise_rebuilt']=100*v[11]/f.nominal_gdp_reconstructed_r_thousand
a['gdp_gap_pct']=100*(y[1]/1000/f.nominal_gdp_reconstructed_r_thousand-1)
a['both']=a.admin+a.enterprise
a['total']=100*y[2]/y[1]
a['residual']=a.total-a.both
a['admin_equipment']=100*g[11]/g[12]
a['all_equipment_import_fraction_pct']=100*eq[3]/eq[4]
a['imported_equipment_y']=100*eq[3]/y[1]
for name,col in [('energy',3),('manufacturing',5),('telecom',2),('transport',8)]:
    a[name]=e[col]
assert a.gdp_gap_pct.abs().max()<1e-7
assert (a.enterprise-a.enterprise_rebuilt).abs().max()<1e-7
assert list(a.index[a.enterprise==0])==[1966,1967,1968]
a['enterprise_raw']=a.enterprise
a.loc[a.enterprise_raw==0,['enterprise','enterprise_rebuilt','both','residual','energy','manufacturing','telecom','transport']]=np.nan
a['bb_flow']=100*pd.read_csv(out/'bb_bridge.csv',index_col='year').bb/(f.nominal_gdp_reconstructed_r_thousand*2.75e6)
assert np.isclose(a.admin.loc[1968:1972].mean(),4.47028768569905)
assert a.residual.min()>0 and a.bb_flow.count()==8
print(a[['admin','enterprise','enterprise_rebuilt','gdp_gap_pct','both','total','bb_flow']].round(3).to_string())
means=[]
for start,end in [(1968,1972),(1969,1972),(1970,1972),(1973,1974),(1975,1979),(1979,1980)]:
    z=a.loc[start:end]
    means.append(dict(start=start,end=end,**z.drop(columns='enterprise_raw').mean().where(z.count()==len(z))))
assert np.allclose(a.loc[1969:,'total'],a.loc[1969:,'both']+a.loc[1969:,'residual'])
print(pd.DataFrame(means).round(3).to_string(index=False))
# Conditional diagnostics in GDP points. Known BB flow at t is a nowcast only.
rows=[]
for target in ['admin','enterprise','both','residual']:
    for lag in [0,1]:
        x=a.bb_flow.shift(lag)
        for year in range(1977,1981):
            hist=pd.concat([x,a[target]],axis=1).loc[:year-1].dropna()
            b=np.polyfit(hist.iloc[:,0],hist.iloc[:,1],1)
            dev=hist.iloc[:,1]-a[target].shift().loc[hist.index]
            adj=np.polyfit(hist.iloc[:,0],dev,1)
            for model,fit in [('lag_plus_credit',a.loc[year-1,target]+np.polyval(adj,x.loc[year])),('last',a.loc[year-1,target]),('mean',hist.iloc[:,1].mean()),('credit',np.polyval(b,x.loc[year]))]:
                rows.append([target,lag,year,len(hist),model,fit,a.loc[year,target],fit-a.loc[year,target]])
scores=pd.DataFrame(rows,columns='target lag year train_n model fitted observed error'.split())
assert len(scores)==128 and np.isfinite(scores.error).all()
print(scores.groupby(['target','lag','model']).error.apply(lambda e:np.mean(e**2)**.5).unstack().round(3))
for name,t in [('annual',a.reset_index()),('means',pd.DataFrame(means)),('credit_screen',scores)]:
    t.to_csv(out/('investment_'+name+'.csv'),index=False,float_format='%.12g')
# Transition accounting only. One extra unit of project spending at t=0.
# Each unit is one percent of initial quarterly GDP at fixed prices.
rows=[]
for imported in [0,.2,.4]:
    for delay in [1,8]:
        for delta in [.01,.025]:
            for h in range(41):
                k=(1-delta)**(h-delay) if h>=delay else 0.
                spend=float(h==0)
                domestic=(1-imported)*spend
                foreign=imported*spend
                assert np.isclose(domestic+foreign,spend)
                rows.append([imported,delay,delta,h,domestic,foreign,k])
paths=pd.DataFrame(rows,columns='import_share lag depreciation quarter home_purchases imports installed_increment'.split())
assert len(paths)==492
paths.to_csv(out/'investment_paths.csv',index=False,float_format='%.12g')
