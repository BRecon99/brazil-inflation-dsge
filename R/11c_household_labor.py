"""Script 11.3. Run from root after 09d and 11b with pandas, numpy and openpyxl."""
from pathlib import Path
from itertools import product
import numpy as np
import pandas as pd

out = Path('output/estimates/script11')
trends = pd.read_csv(out/'consumption_trends.csv').set_index('window').quarterly_gross
rates = pd.read_csv(out/'household_returns.csv')
ev = pd.read_csv('data/processed/household_literature_evidence.csv').set_index('evidence_id').value
gdp = pd.read_excel('data/raw/BrazilBudgetAccouting.xlsx',sheet_name='Data',index_col='year')['per-capita real gdp'].loc[1960:1980]
assert list(gdp.index)==list(range(1960,1981)) and (gdp>0).all()
G = np.exp(np.polyfit(np.arange(13),np.log(gdp.iloc[:13]),1)[0]/4)
old = pd.read_csv(out.parent/'script09/euler_check.csv')
assert np.allclose(old.loc[old.growth=='pc_output_proxy','gross_consumption_growth_assumed'],G)
windows = dict(trends[['stationary','OLS_1960_1972','matched_1968_1972']])
windows['common_pc_output'] = G
sigmas = [ev.H18,1.,ev.H28,1.5,ev.H16]
grid = []
for (w,g),b,s,(d,r) in product(windows.items(),[.98,.99],sigmas,rates.groupby('deflator')):
    q = g**s/b-1
    assert len(r)==8
    row = dict(window=w,G=g,beta=b,sigma=s,IES=1/s,deflator=d,required_q=q)
    for a in r.itertuples():
        row[a.source+'_'+a.asset+'_bp'] = (q-a.real_q)*1e4
    savings = r[(r.source=='FGV_12m') & r.asset.isin(['caixas','sci','ape'])].real_q
    assert len(savings)==3
    row.update(savings_median_abs_bp=np.median(abs(q-savings))*1e4,
               beta_at_median_savings=g**s/(1+savings.median()))
    grid.append(row)
grid = pd.DataFrame(grid)
assert len(grid)==80 and grid.notna().all().all()
labor = []
for s,p in product(sigmas,[ev.H19,ev.H17,ev.H29,ev.H51]):
    X = G**(4*12)
    hours = X**((1-s)/p)
    scaled = (X/(X**(1-s)*X**s))**(1/p)
    assert np.isclose(scaled,1) and np.isclose(hours**p*X**s,X)
    labor.append(dict(sigma=s,phi=p,Frisch=1/p,trend_12y=X,
                      unscaled_hours_pct=100*(hours-1),scaled_hours_pct=round(100*(scaled-1),9)))
c = pd.read_csv('data/raw/household_price_literature/11b_consumption_pc.csv',index_col='year').real_pc_usd2010
changes = np.log(pd.DataFrame(dict(C=c,Y=gdp))).diff().loc[1964:1980]
assert len(changes)==17 and np.isfinite(changes).all().all()
def slope(z):
    return np.polyfit(z.Y,z.C,1)[0]
checks = []
for start,end in [(1964,1980),(1964,1972),(1968,1972),(1973,1980)]:
    z = changes.loc[start:end]
    loo = [slope(z.drop(i)) for i in z.index]
    checks.append(dict(start=start,end=end,n=len(z),corr=z.C.corr(z.Y),slope=slope(z),
                       loo_min=min(loo),loo_max=max(loo)))
for name,df in [('joint_euler',grid),('labor_trend',pd.DataFrame(labor)),('consumption_output',pd.DataFrame(checks))]:
    assert np.isfinite(df.select_dtypes('number')).all().all()
    df.to_csv(out/(name+'.csv'),index=False,float_format='%.10f')
print(grid.query("beta==0.99 and sigma in [1,1.3,0.899]")[['window','sigma','deflator','required_q','savings_median_abs_bp','beta_at_median_savings']].to_string(index=False))
