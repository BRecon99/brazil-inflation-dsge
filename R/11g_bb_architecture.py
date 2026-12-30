"""Paper I BB screen. Run at repository root after 11f. No live writes."""
from pathlib import Path
import numpy as np
import pandas as pd

raw=Path('data/raw/historical_monetary_financing')
out=Path('output/estimates/script11')
b=pd.read_csv(out/'base_bridge.csv',index_col='year')
m=pd.read_csv(raw/'11g_bb.csv')
assert (m.capped+m.other_private==m.private).all() and (m.private+m.public==m.total).all()
assert m.legacy_base.iloc[0]==b.loc[1975,'legacy']
p=m.drop(columns=['vintage','year','kind']).iloc[:3].T
p.columns=['observed75','plan76','observed76']
p.loc['legacy_base','observed76']=b.loc[1976,'legacy']
p['error_m']=p.observed76-p.plan76
p['pct_above_plan']=100*p.error_m/p.plan76
p['planned_growth_pct']=100*(p.plan76/p.observed75-1)
p['actual_growth_pct']=100*(p.observed76/p.observed75-1)
assert p.loc['total','error_m']==28324
print(p.round(2))
# Funding proxies in contemporary Cr$ billions. Only like-labeled CM endpoints.
f=pd.read_csv('data/raw/historical_domestic_debt/bcb_federal_assets.csv',parse_dates=['date'])
f.index=f.date.dt.year
f=f.loc[1970:1977]
assert f.scope.eq('federal_securities').all() and f.date.dt.month.eq(12).all()
flows=pd.read_csv(raw/'10d_annual.csv',index_col='year')
t=flows[['bb','rural']].copy()
t['rural_share']=t.rural/t.bb
t['dD']=b.bb_change/1000
t['dH']=b.narrow.diff()/1000
t['dA']=b.legacy.diff()/1000
t['dF']=f.conta_movimento_m.diff()/1000
t['dS']=f.security_asset_m.diff()/1000
t['other_BCB_net']=t.dH-t.dF-t.dS
t['partial_gap']=t.bb-t.dD
t['unmatched_BB']=t.partial_gap-t.dF
assert t.dF.count()==5
# Conditional comparisons of the CM flow. Other items and valuation unobserved.
rows=[]
for y in range(1975,1978):
    tr=t.loc[:y-1]
    a=t.loc[y]
    x=tr.partial_gap
    frac=np.clip((tr.dF@x)/(x@x),0,1)
    for name,val in dict(no_draw=0,lag=tr.dF.iloc[-1],gross_loans=a.bb,
                         net_sight=a.partial_gap,fitted_share=frac*a.partial_gap).items():
        rows.append([y,name,a.dF,val,val-a.dF,frac if name=='fitted_share' else np.nan])
pred=pd.DataFrame(rows,columns='year rule observed predicted error fitted_share'.split())
assert len(pred)==15 and np.isfinite(pred.error).all()
print(pred.groupby('rule').error.agg(rmse=lambda x:np.mean(x**2)**.5,mae=lambda x:x.abs().mean()))
print(t.round(3).to_string())
# One additional unit of real credit above baseline. Constant prices and rates
# for this accounting experiment. External bank funding is a non-base liability.
paths=[]
for rho in [0,.5,.8]:
    for share in [0,.5,1]:
        for sterile in [0,.5,1]:
            for j in range(13):
                L=rho**j
                F=share*L
                market=L-F
                sale=sterile*F
                H=F-sale
                assert np.isclose(L,H+sale+market)
                paths.append([rho,share,sterile,j,L,F,market,sale,H])
paths=pd.DataFrame(paths,columns='rho funding_share offset quarter loans CM BB_market BCB_sale H'.split())
assert len(paths)==351
for name,frame in [('budget',p.rename_axis('item').reset_index()),('bridge',t.reset_index()),
                   ('screen',pred),('unit_paths',paths)]:
    frame.to_csv(out/('bb_'+name+'.csv'),index=False,float_format='%.12g')
