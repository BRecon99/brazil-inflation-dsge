"""11.2. Run from repo root with Python, pandas and NumPy. No parameter writes."""
from pathlib import Path
import numpy as np
import pandas as pd

raw=Path('data/raw/household_price_literature')
out=Path('output/estimates/script11')
out.mkdir(exist_ok=True,parents=True)
c=pd.read_csv(raw/'11b_consumption_pc.csv',index_col='year')
r=pd.read_csv(raw/'11b_december_returns.csv',index_col='year')
assert c.index.tolist()==list(range(1960,1981)) and r.index.tolist()==list(range(1968,1973))
assert c.growth_pct.iloc[1:].notna().all() and r.notna().all().all()
# Both WDI mirror tables are rounded. Check that the rounding intervals overlap.
p=c.real_pc_usd2010
growth=1+c.growth_pct/100
assert (((p-.5)/(p.shift()+.5)<=growth+.00005)&
        ((p+.5)/(p.shift()-.5)>=growth-.00005)).iloc[1:].all()
q=pd.read_csv('data/processed/script013/monetary_policy_quarterly.csv',index_col='quarter').loc['1968Q1':'1972Q4']
assert q.index.tolist()==[f'{y}Q{i}' for y in r.index for i in range(1,5)]
ref=pd.read_csv('output/estimates/script09/matched_returns.csv')
v=pd.read_csv('docs/parameter_registry.csv',index_col='dynare_name').research_value
sig=v.sigma
assert np.isclose(sig,1.3) and np.isclose(v.beta,.98)
def save(d,name):
    d.to_csv(out/(name+'.csv'),index=False,float_format='%.10f')
tr=[]
for start,end in [(1960,1972),(1964,1972),(1967,1972),(1968,1972),(1960,1980)]:
    z=p.loc[start:end]
    slope=np.polyfit(z.index-start,np.log(z),1)[0]
    tr.append([f'OLS_{start}_{end}',len(z),np.exp(slope),np.exp(slope/4)])
g=growth.loc[1968:1972]
for name,series in [('matched_1968_1972',g),('omit_1969',g.drop(1969)),('omit_1969_1970',g.drop([1969,1970]))]:
    trend=np.exp(np.log(series).mean())
    tr.append([name,len(series),trend,trend**.25])
tr.append(['stationary',0,1,1])
t=pd.DataFrame(tr,columns=['window','n','annual_gross','quarterly_gross'])
t['required_real_q']=t.quarterly_gross**sig/v.beta-1
save(t,'consumption_trends')
print(t.round(6).to_string(index=False))
rows=[]
diag=[]
for price in ['cpi_log_q','igp_log_q']:
    assert q[price].notna().all()
    inflation=np.exp(q.groupby('year')[price].sum())
    for key in ['ortn','lc','savings']:
        x=q['archive_'+key+'_log_q']
        assert x.notna().all()
        ret=np.exp((x-q[price]).mean())-1
        check=ref[(ref.instrument==key)&(ref.deflator==price)].realized_real_q.item()
        assert np.isclose(ret,check,atol=1e-10,rtol=1e-9)
        rows.append([price,'09_quarterly',key,ret])
    for key in r:
        real=(1+r[key]/100)/inflation
        ret=np.exp(np.log(real).mean()/4)-1
        rows.append([price,'FGV_12m',key,ret])
        for sigma in [1.,sig,1.5]:
            # Unconditional illustrative annual moment. Annual mean C vs December wealth timing is imperfect.
            m=real/g**sigma
            beta=m.mean()**(-.25)
            loo=[m.drop(y).mean()**(-.25) for y in r.index]
            diag.append([price,key,sigma,beta,min(loo),max(loo),
                         (g.prod()**(sigma/20))/(1+ret),v.beta**4*m.mean()-1])
a=pd.DataFrame(rows,columns=['deflator','source','asset','real_q'])
for w in ['OLS_1960_1972','matched_1968_1972','stationary']:
    G=t.set_index('window').loc[w,'quarterly_gross']
    a['beta_'+w]=G**sig/(1+a.real_q)
    a['gap_bp_'+w]=1e4*(G**sig/v.beta-1-a.real_q)
save(a,'household_returns')
d=pd.DataFrame(diag,columns=['deflator','asset','sigma','moment_beta_q','loo_min','loo_max','matched_geometric_beta_q','moment_error_at_research_beta'])
save(d,'beta_diagnostics')
print(a.query("deflator=='cpi_log_q'").round(6).to_string(index=False))
print(d.query("deflator=='cpi_log_q' and sigma==1.3").round(6).to_string(index=False))
# Literature frequency bridge and paired sensitivity. No averaging across asset classes.
ev=pd.read_csv('data/processed/household_literature_evidence.csv',index_col='evidence_id')
grid=[]
for label,b in [('research',v.beta),('original_beta_only',.99)]+[(i,ev.at[i,'conditional_quarterly_beta']) for i in ['H41','H34','H45','H46']]:
    if label in ('H41','H34'):
        assert np.isclose(b**4,ev.at[label,'value'])
    for window in ['OLS_1960_1972','OLS_1964_1972','matched_1968_1972','stationary']:
        G=t.set_index('window').loc[window,'quarterly_gross']
        for sigma in [1.,sig,1.5]:
            real=G**sigma/b-1
            for row in a.itertuples():
                grid.append([label,b,window,sigma,row.deflator,row.source,row.asset,real,1e4*(real-row.real_q)])
grid=pd.DataFrame(grid,columns=['candidate','beta','window','sigma','deflator','source','asset','real_q','gap_bp'])
assert len(grid)==1152 and np.isfinite(grid.gap_bp).all()
wide=grid.pivot(index=['candidate','beta','window','sigma','deflator','real_q'],columns=['source','asset'],values='gap_bp')
wide.columns=['gap_bp_'+source+'_'+asset for source,asset in wide.columns]
assert wide.shape==(144,8) and wide.notna().all().all()
save(wide.reset_index(),'beta_sensitivity')
print(grid.query("candidate=='original_beta_only' and window=='OLS_1960_1972' and sigma==1.3 and deflator=='cpi_log_q'")[['source','asset','real_q','gap_bp']].round(5))
