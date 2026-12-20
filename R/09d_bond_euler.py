"""Script 09.5, standalone from repository root. No parameter writes."""
from pathlib import Path
import pandas as pd
import numpy as np
out=Path('output/estimates/script09')
p=pd.read_csv('docs/parameter_registry.csv',index_col='dynare_name')
assert p.index.is_unique
v=p.research_value
r=pd.read_csv(out.parent/'domestic_debt_parameters.csv',index_col='dynare_name').loc['rdom_ss','estimate']
assert np.isclose(r,v.rdom_ss)
pi=v.Pi_ss
q=pd.read_csv('data/processed/script013/monetary_policy_quarterly.csv',index_col='quarter')
q=q.loc['1968Q1':'1972Q4']
assert len(q)==20 and np.isclose(np.exp(q.cpi_log_q.mean()),pi)
a=pd.read_excel('data/raw/BrazilBudgetAccouting.xlsx',sheet_name='Data',index_col='year')
pc=a.loc[1960:1972,'per-capita real gdp']
assert pc.count()==13
trend=np.exp(np.polyfit(np.arange(len(pc)),np.log(pc),1)[0]/4)
shares=pd.read_csv(out/'domestic_perimeter.csv',index_col='year').loc[1968:1972,'indexed_pct']/100
assert len(shares)==5 and shares.between(0,1).all()
# Deterministic balanced growth under separable CRRA, real balances in utility.
rows=[]
for label,g in [('stationary',1.),('pc_output_proxy',trend),('aggregate_output_proxy',v.GammaY_ss)]:
    for source in ['baseline_value','research_value']:
        b=p.loc['beta',source]
        sig=p.loc['sigma',source]
        real=g**sig/b
        rows.append([label,source,b,sig,g,real-1,pi*real-1,1e4*(real-1-r),g**sig/(1+r),
                     (b*(1+r))**(1/sig)])
res=pd.DataFrame(rows,columns=['growth','pair','beta','sigma','gross_consumption_growth_assumed','real_q','nominal_q','gap_vs_09_bp','beta_matching_09','growth_matching_09'])
res.to_csv(out/'euler_check.csv',index=False,float_format='%.12g')
rates=[]
for key in ['ortn','lc','savings','ltn91_provisional']:
    col='archive_'+key+'_log_q' if key!='ltn91_provisional' else 'archive_ltn91_log_q_provisional'
    for price in ['cpi_log_q','igp_log_q']:
        z=q[[col,price]].dropna()
        assert len(z)==(8 if key=='ltn91_provisional' else 20)
        rates.append([key,price,z.index[0],z.index[-1],len(z),np.expm1(z[col].mean()),np.expm1((z[col]-z[price]).mean())])
assert q.i_log_q_eoq.notna().sum()==0
pd.DataFrame(rates,columns=['instrument','deflator','start','end','n','nominal_q','realized_real_q']).to_csv(out/'matched_returns.csv',index=False,float_format='%.12g')
prices=[]
for label,omega,j in [('B0',0.,1.),('B1',shares.mean(),pi),('B2_steady_full_trend',shares.mean(),pi),('all_indexed',1.,pi)]:
    gamma=1+omega*(j-1)
    gross=pi*(1+r)
    Q=gamma/gross
    assert np.isclose(gamma/Q/pi,1+r)
    prices.append([label,omega,gamma,Q,gamma/Q-1,gamma*gross-1,1-1/gross])
pd.DataFrame(prices,columns=['case','omega','gross_redemption','issue_price','net_nominal_return','erroneous_double_count_rate','miu_opportunity_cost']).to_csv(out/'bond_price_check.csv',index=False,float_format='%.12g')
print(res.round(6).to_string(index=False))
print(prices[:2])
