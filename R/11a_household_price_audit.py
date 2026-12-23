"""From repository root with pandas and NumPy. Read existing 011/11 and 09/10 outputs."""
from pathlib import Path
import pandas as pd
import numpy as np

root=Path('output/estimates')
out=root/'script11'
out.mkdir(exist_ok=True)
def read(name):
    return pd.read_csv(root/(name+'.csv'))
def check(x,y):
    np.testing.assert_allclose(x,y,rtol=1e-9,atol=1e-11,equal_nan=True)

sources=pd.read_csv('data/raw/household_price_literature/source_registry.csv')
tables=[pd.read_csv('data/processed/'+k+'_literature_evidence.csv') for k in ('household','money_demand','price_setting')]
ev=pd.concat(tables,ignore_index=True).set_index('evidence_id')
assert ev.index.is_unique and sources.source_id.is_unique
assert set(ev.source_id)<=set(sources.source_id)
sel=read('household_price_calibration_evidence')
pars=read('household_price_parameters').set_index('dynare_name')
assert pars.index.is_unique and len(pars)==7
links={(n,i) for n,r in pars.iterrows() for i in r.evidence_ids.split(';')}
assert links==set(zip(sel.dynare_name,sel.evidence_id)) and len(links)==len(sel)
for row in sel.itertuples():
    original=ev.loc[row.evidence_id]
    assert original.source_id==row.source_id and original.object==row.object
    check(original.value,row.source_native_value)
v=ev.value
reg=pd.read_csv('docs/parameter_registry.csv',index_col='dynare_name').research_value
assert reg.index.is_unique
params=dict(beta=.98,sigma=v.H28,varphi=v.H29,nu=v.H28*ev.loc['M01','conditional_nu_over_sigma'],
            theta=v.P03**3,epsilon=v.P21,gammaI=v.P15)
for n,x in params.items():
    check(x,pars.loc[n,'estimate'])
    check(x,reg[n])
print('evidence, sources, links',len(ev),len(sources),len(sel))
pi=read('Pi_ss_calibration').query("recommended_baseline=='YES'").Pi_ss.item()
g=read('money_parameters').set_index('dynare_name').loc['GammaY_ss','estimate']
rd=read('domestic_debt_parameters').set_index('dynare_name').loc['rdom_ss','estimate']
h=read('household_preference_robustness')
assert len(h)==16
G=h.consumption_growth_assumed
R=G**h.sigma/h.beta
I=R*pi
for k,x in dict(IES=1/h.sigma,Frisch=1/h['varphi'],eta_mc=h.sigma/h.nu,
    gross_real_household_return=R,gross_nominal_household_return=I,
    money_opportunity_cost=1-1/I,eta_mi_log_rate=1/(h.nu*(I-1)),
    eta_mi_effective_rate=1/(h.nu*I*(I-1)),real_return_gap_decimal=R-1-rd,
    implied_beta_if_debt_is_Euler_return=G**h.sigma/(1+rd)).items():
    check(x,h[k])
check(G.iloc[0],g)
e=read('script09/euler_check')
check(R.iloc[0]-1,e.query("growth=='aggregate_output_proxy' and pair=='research_value'").real_q.item())
rows=[]
for gap in [0,.005,.01,.02,.03]:
    b=reg.beta
    max_growth=(b*(1+rd+gap))**(1/reg.sigma)
    rows.append([gap,max_growth,(max_growth**4-1)*100])
pd.DataFrame(rows,columns=['illustrative_quarterly_return_gap','implied_gross_consumption_growth_q','annual_pct']).to_csv(out/'euler_growth.csv',index=False)
def dispersion(t,eps,ratio):
    if t*ratio**eps>=1 or t*ratio**(eps-1)>=1:
        return np.nan,np.nan
    reset=((1-t)/(1-t*ratio**(eps-1)))**(1/(eps-1))
    return reset,(1-t)*reset**(-eps)/(1-t*ratio**eps)
p=read('price_setting_robustness')
assert len(p)==120 and not p.duplicated(['theta','epsilon','regime']).any()
for row in p.itertuples():
    ratio=pi if row.regime=='unindexed' else 1
    check(row.net_trend_factor,ratio)
    reset,d=dispersion(row.theta,row.epsilon,ratio)
    assert row.finite_dispersion==np.isfinite(d)
    check([row.reset_relative_price,row.price_dispersion],[reset,d])
idx=read('price_indexation_sensitivity')
assert len(idx)==7
for row in idx.itertuples():
    check(row.indexation_gross_ss,pi**(row.gammaI+row.trend_anchor_weight))
    check(row.price_dispersion_ss,dispersion(reg.theta,reg.epsilon,pi/row.indexation_gross_ss)[1])
print(p.groupby('regime').finite_dispersion.sum())
rows=[]
for t in sorted(p.theta.unique()):
    for name,r in [('trend_only',1),('no_adjustment',pi)]:
        reset,d=dispersion(t,reg.epsilon,r)
        rows.append([name,t,reg.epsilon,pi**(-reg.epsilon),t*r**reg.epsilon,reset,d])
a=pd.DataFrame(rows,columns=['regime','theta','epsilon','unindexed_theta_limit','dispersion_factor','reset_price','dispersion'])
a.to_csv(out/'dispersion_limits.csv',index=False,float_format='%.10f')
print(a.query("regime=='no_adjustment'").to_string(index=False))
# Historical window sensitivity. Use CPI as a conditional domestic trend proxy.
rows=[]
for w in read('Pi_ss_calibration').itertuples():
    for t in [reg.theta,v.P14,.75]:
        reset,d=dispersion(t,reg.epsilon,w.Pi_ss)
        rows.append([w.sample,w.Pi_ss,t,w.Pi_ss**(-reg.epsilon),np.isfinite(d),d])
w=pd.DataFrame(rows,columns=['sample','Pi_ss','theta','strict_limit','finite','dispersion'])
assert len(w)==12
w.to_csv(out/'inflation_windows.csv',index=False,float_format='%.10f')
print(w.to_string(index=False))
