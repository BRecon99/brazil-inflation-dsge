"""Run at root after Script 11d. Python, pandas and numpy only."""
from pathlib import Path
import numpy as np
import pandas as pd

out = Path('output/estimates/script11')
src = Path('data/processed')
w = pd.read_csv('data/raw/historical_monetary_financing/11e_multiplier.csv',index_col='year')
m = pd.read_csv(src/'monetary_aggregates_monthly_1960_1980.csv').query('year>=1964').copy()
m['quarter'] = m.year.astype(str)+'Q'+((m.month+2)//3).astype(str)
q = pd.read_csv(src/'script013/monetary_policy_quarterly.csv').set_index('quarter')
assert list(q.index)==[str(t) for t in pd.period_range('1964Q1','1980Q4',freq='Q')]
assert (m.groupby('quarter').size()==3).all() and m.date.is_unique
d = m.groupby('quarter').last()
avg = m.groupby('quarter')[['m0_r_million','m1_r_million']].mean()
q['end'] = d.m1_r_million/d.m0_r_million
q['avg'] = avg.m1_r_million/avg.m0_r_million
# Mixed vintage sensitivity only. Archive base in millions of contemporary new cruzeiros.
q['archive'] = (d.m1_raw_thousand_lcu/1000/q.archive_base_eoq_mn).where(q.year>=1968)
assert q.archive.count()==36
a = pd.read_csv(out/'miu_annual.csv',index_col='year')[['mult_avg']].join(w)
e = q.query('quarter_number==4').set_index('year')
a['end'] = e.end
a['archive'] = e.archive
a['archive_base_bn'] = e.archive_base_eoq_mn.where(e.index>=1968)/1000
a['project_base_bn'] = d.set_index(['year','month']).xs(12,level='month').m0_raw_thousand_lcu.loc[1968:]/1e6
assert np.allclose(a.end,q.end.iloc[3::4])
assert (a.archive_base_bn-a.wb_base_bn).dropna().abs().max()<.5
assert np.allclose(a.mult_avg,m.groupby('year').m1_r_million.sum()/m.groupby('year').m0_r_million.sum())
a['cash_ratio_early']=(a.compulsory_cash_pct+a.voluntary_cash_pct)/100
a['cash_compulsory_late']=a.late_gross_compulsory_pct/100*a.late_compulsory_cash_bn/a.late_compulsory_total_bn
a['account_growth']=np.log(a.accounts_thousands).diff()
# Conditional reserve screen holding currency/deposits fixed at the initial implied value.
for col,first,last in [('cash_ratio_early',1968,1971),('cash_compulsory_late',1978,1980)]:
    k=a.loc[first,'end']
    r=a.loc[first,col]
    c=(1-k*r)/(k-1)
    assert c>=0
    a.loc[first:last,'fixed_currency_'+col]=(1+c)/(c+a.loc[first:last,col])
rates={'savings':'archive_savings_log_q','ortn':'archive_ortn_log_q','lc':'archive_lc_log_q','overnight':'i_log_q_avg'}
for name,key in rates.items():
    q[name]=np.log(-np.expm1(-q[key]))
q['accounts']=q.year.map(a.account_growth.shift())
q['post382']=(q.index>='1976Q3').astype(float)
rows=[]
for series in ['end','avg','archive']:
    y=np.log(q[series])
    season=pd.get_dummies(q.quarter_number,dtype=float,drop_first=True)
    X=pd.DataFrame(dict(one=1.,lag=y.shift(),trend=np.arange(len(y)),accounts=q.accounts,
                        policy=q.post382),index=q.index).join(season)
    for block,first,cut,last,keys in [
        ('early',1968,1972,1976,['savings','ortn','lc']),
        ('late',1974,1978,1980,['overnight'])]:
        if block=='late' and series=='archive': continue
        for key in keys:
            X[key]=q[key].shift()
        base=['one',2,3,4]
        models={'fixed':['one'],'AR_plain':['one','lag'],'season':base,'trend':base+['trend'],'AR':base+['lag']}
        for key in keys:
            models[key]=base+[key]
            models['AR_'+key]=base+['lag',key]
        if block=='late':
            for label,extra in [('development',['accounts']),('policy',['policy']),
                                ('both',['accounts','policy']),('full',['accounts','policy','overnight'])]:
                models[label]=base+['lag']+extra
            for date in q.index[(q.index>='1975Q3')&(q.index<='1977Q3')]:
                if date=='1976Q3': continue
                X[date]=(q.index>=date).astype(float)
                models['placebo_'+date]=base+['lag',date]
        for i in np.where((q.year>cut)&(q.year<=last))[0]:
            train=(q.index>str(first)+'Q1')&(q.index<q.index[i])
            for name in ['last','year_ago']+list(models):
                coef=np.nan
                if name in ('last','year_ago'):
                    pred=y.iloc[i-(1 if name=='last' else 4)]
                else:
                    cols=models[name]
                    x=X.loc[train,cols].values
                    b,_,rank,_=np.linalg.lstsq(x,y[train],rcond=None)
                    assert rank==len(cols)
                    pred=X.loc[q.index[i],cols].values@b
                    if cols[-1] in rates: coef=b[-1]
                rows.append([series,block,q.index[i],name,np.exp(y.iloc[i]),np.exp(pred),
                             100*(pred-y.iloc[i]),coef])
f=pd.DataFrame(rows,columns='series block quarter model actual predicted error rate_coef'.split())
assert np.isfinite(f.error).all() and len(f)==960
g=f.groupby(['series','block','model'])
scores=g.error.agg(n='size',rmse=lambda v:np.mean(v**2)**.5,mae=lambda v:v.abs().mean())
scores['rate_min']=g.rate_coef.min()
scores['rate_max']=g.rate_coef.max()
for (series,block),part in f.groupby(['series','block']):
    z=part.pivot(index='quarter',columns='model',values='error')
    assert z.notna().all().all()
    for name in z:
        scores.loc[(series,block,name),'wins_vs_last']=(z[name].abs()<z['last'].abs()).sum()
        scores.loc[(series,block,name),'year_omissions_beating_AR']=sum(
            (v[name]**2).mean()<(v.AR**2).mean() for yr in z.index.str[:4].unique()
            for v in [z[z.index.str[:4]!=yr]])
print(scores.rmse.unstack([1,0]).round(2).to_string())
print(a[['end','wb_k','cash_compulsory_late','fixed_currency_cash_ratio_early','fixed_currency_cash_compulsory_late']].round(3).to_string())
for file,frame in [('annual',a.reset_index()),('scores',scores.reset_index()),('forecasts',f)]:
    frame.to_csv(out/('multiplier_'+file+'.csv'),index=False,float_format='%.10g')
