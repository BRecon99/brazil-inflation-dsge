"""Run from repository root with Python 3, pandas, numpy, xlrd after 11c."""
from pathlib import Path
import numpy as np
import pandas as pd
from itertools import product

out = Path('output/estimates/script11')
raw = Path('data/raw')
proc = Path('data/processed')
years = pd.Index(range(1964,1981),name='year')
ib = pd.read_excel(raw/'1_2_scn_consolidado.xls',sheet_name='I.2.1',header=None)
assert 'famílias' in ib.iloc[13,0]
cols = [i-1946 for i in years]
assert [int(str(x)[:4]) for x in ib.iloc[2,cols]] == list(years)
p = pd.DataFrame(index=years)
p['nominal_C_reais'] = ib.iloc[13,cols].astype(float).values
bridge = pd.read_csv(proc/'brazil_private_consumption_share_1967_1972.csv',index_col='year')
assert np.allclose(p.nominal_C_reais.loc[bridge.index],bridge.personal_consumption_current,rtol=1e-9,atol=0)
m = pd.read_csv(proc/'monetary_aggregates_monthly_1960_1980.csv').query('1964<=year<=1980')
assert len(m)==204 and not m.duplicated(['year','month']).any()
for name in ['m0','m1']:
    for timing,z in [('avg',m),('dec',m[m.month==12])]:
        p[name+'_'+timing] = 4e6*z.groupby('year')[name+'_r_million'].mean()/p.nominal_C_reais
p['mult_avg'] = p.m1_avg/p.m0_avg
G = pd.read_csv(out/'joint_euler.csv').query("window=='common_pc_output'").G.unique().item()
c = pd.read_csv(raw/'household_price_literature/11b_consumption_pc.csv',index_col='year').real_pc_usd2010
cy = c.loc[years]/G**(4*(years-1968))
p['c_relative'] = cy/np.exp(np.log(cy.loc[1968:1972]).mean())
assert (p>0).all().all()
q = pd.read_csv(proc/'script013/monetary_policy_quarterly.csv')
assert len(q)==68 and q.quarter.is_unique
rates = dict(savings='archive_savings_log_q',ortn='archive_ortn_log_q',lc='archive_lc_log_q',overnight='i_log_q_avg')
for r,k in rates.items():
    v = q.pivot(index='year',columns='quarter_number',values=k)
    p[r+'_avg'] = -np.expm1(-v.mean(axis=1,skipna=False))
    p[r+'_dec'] = -np.expm1(-v[4])
rows,detail,controls = [],[],[]
for r,a,t in product(rates,['m0','m1'],['avg','dec']):
    start,split,end = (1974,1978,1980) if r=='overnight' else (1968,1972,1976)
    z = p.loc[start:end]
    x,y,u = [np.log(z[k]) for k in [r+'_'+t,a+'_'+t,'c_relative']]
    assert np.isfinite([x,y,u]).all()
    train = z.index<=split
    for s,n in [(1,1),(1.3,1.3),(1,1.3),(1,2),(1,4),(2,2),(4,4),(1,0)]:
        # Zero codes the constant ratio comparator, outside the MIU grid.
        f = ((s/n-1)*u-x/n) if n else 0*x
        intercept = (y-f)[train].mean()
        pred = f+intercept
        err = 100*(pred-y)
        def rms(e):
            return np.sqrt(np.mean(e**2))
        rows.append([r,a,t,start,split,end,s,n,np.exp(n*intercept) if n else np.nan,
                     rms(err[train]),rms(err[~train]),np.polyfit(x,y,1)[0]])
        if s==1 and n in (2,4):
            for label,h in [('scale_only',(1/n-1)*u),('rate_only',-x/n)]:
                e = 100*(h+(y-h)[train].mean()-y)
                controls.append([r,a,t,n,label,rms(e[~train]),rms(err[~train])])
        for j in z.index[~train]:
            detail.append([r,a,t,s,n,j,np.exp(y[j]),np.exp(pred[j]),err[j]])
summary = pd.DataFrame(rows,columns='rate aggregate timing start train_end end sigma nu_code chi_normalized train_rmse test_rmse descriptive_slope_full'.split())
tests = pd.DataFrame(detail,columns='rate aggregate timing sigma nu_code year observed predicted log_error_pct'.split())
assert len(summary)==128 and len(tests)==448 and np.isfinite(tests.log_error_pct).all()
controls = pd.DataFrame(controls,columns='rate aggregate timing nu control control_rmse joint_rmse'.split())
assert len(controls)==64
for name,d in [('miu_controls',controls),('miu_annual',p.reset_index()),('miu_grid',summary),('miu_holdout',tests)]:
    d.to_csv(out/(name+'.csv'),index=False,float_format='%.12g')
print(summary.query("timing=='avg'").pivot(index=['rate','aggregate'],columns=['sigma','nu_code'],values='test_rmse').round(2))
print(summary.query("rate=='savings' and nu_code==1").to_string(index=False))
print(p.loc[1968:1976,['m0_avg','m1_avg','mult_avg','savings_avg']])
