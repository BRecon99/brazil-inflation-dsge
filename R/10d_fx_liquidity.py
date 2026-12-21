"""10.4 | Python 3, pandas and numpy. Run from repository root."""
from pathlib import Path
import itertools
import numpy as np
import pandas as pd

out = Path('output/estimates/script10')
out.mkdir(exist_ok=True, parents=True)
a = pd.read_csv('data/raw/historical_monetary_financing/10d_annual.csv',index_col='year')
m = pd.read_csv('data/processed/monetary_aggregates_monthly_1960_1980.csv')
m = m.loc[m.month==12].set_index('year').loc[1967:1980]
g = pd.read_csv('data/processed/mfhola_monetary_financing_1960_1980.csv',index_col='year').loc[1967:1980]
cash = pd.read_csv('output/estimates/script09/federal_cash_effects.csv',index_col='year')
assert a.index.tolist()==list(range(1973,1981))
assert m.index.tolist()==g.index.tolist()==list(range(1967,1981))
assert np.allclose(m.m0_r_million,g.mfhola_monetary_base_r_million,atol=1e-18,rtol=1e-8)
assert a.drop(columns='special').notna().all().all() and a.special.count()==1
assert a.loc[1980,'special']==132.4
a['credit']=a.bb+a.financial
a['sgs_base_change']=m.m0_r_million.diff()*2.75e9
a['m1_change']=m.m1_r_million.diff()*2.75e9
a['base_difference']=a.base-a.sgs_base_change
a['nominal_gdp']=g.nominal_gdp_r_million*2.75e9
a['selected_fx_net']=a.fx-a.fxdep
a['selected_residual']=a.base-(a.financial+a.bb+a.fx+a.special.fillna(0)
                               -a.paper-a.funds-a.own-a.deposits)
a['rural_pct_bb']=100*a.rural/a.bb
a['paper_pct_fx']=(100*a.paper/a.fx).where(a.fx>0)
a['cash_absorption']=-cash.reported_net/1000
a['omo_absorption']=-cash.omo_cash_effect/1000
a['gas_ratio']=a.gas_usd/a.crude_plus20
a['diesel_ratio']=a.diesel_usd/a.crude_plus20
a['law_and_63']=a.law_private+a.law_public+a.res63
assert (a.law_and_63<=100).all() and (a.diesel_ratio>1).all()
assert np.isclose(a.loc[1980,'sgs_base_change'],214.106)
assert a.cash_absorption.count()==6
a.to_csv(out/'fx_liquidity.csv',float_format='%.7f')

# One regressor with intercept. Permutations are a descriptive exchangeability benchmark.
def fit(x,y):
    xc=x-x.mean()
    return xc@(y-y.mean())/(xc@xc)

rows=[]
for years in [a,a.loc[:1978]]:
    for outcome in ['paper','cash_absorption','omo_absorption']:
        if years[outcome].isna().any():
            continue
        for scale in ['nominal_gdp','lag_base']:
            den=years.nominal_gdp if scale=='nominal_gdp' else (m.m0_r_million.shift()*2.75e9).loc[years.index]
            for driver in ['fx','credit']:
                x=(years[driver]/den).to_numpy()
                y=(years[outcome]/den).to_numpy()
                b=fit(x,y)
                loo=[fit(np.delete(x,i),np.delete(y,i)) for i in range(len(x))]
                perms=np.array(list(itertools.permutations(y)))
                z=x-x.mean()
                p=np.mean(abs((perms-y.mean())@z/(z@z))>=abs(b)-1e-12)
                rows.append([years.index[-1],outcome,driver,scale,len(x),b,min(loo),max(loo),p])
t=pd.DataFrame(rows,columns=['end','absorption','driver','scale','n','slope','loo_low','loo_high','permutation_p'])
assert len(t)==16 and np.isfinite(t.slope).all()
t.to_csv(out/'offset_tests.csv',index=False,float_format='%.7f')
print(t.round(3).to_string(index=False))
print(a[['selected_residual','selected_fx_net','sgs_base_change','paper_pct_fx','rural_pct_bb']].round(2))
for col in ['m0_r_million','m1_r_million']:
    print(col,(4*m[col]/(g.real_gdp*g.price_index_eop)).loc[1968:1972].mean())
