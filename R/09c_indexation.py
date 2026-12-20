"""09.4 standalone principal exposure diagnostics. Run from root with numpy/pandas."""
from pathlib import Path
import pandas as pd
import numpy as np
out=Path('output/estimates/script09')
q=pd.read_csv('data/processed/script013/monetary_policy_quarterly.csv',index_col='quarter')
v=pd.read_csv(out/'domestic_perimeter.csv',index_col='year')
f=pd.read_csv(out/'federal_cash_effects.csv',index_col='year')
u=pd.read_csv('data/raw/historical_domestic_debt/ortn_quarter_1975_1980.csv',index_col='quarter').ortn_face_cr
assert list(u.index)==list(pd.period_range('1975Q1','1980Q4',freq='Q').astype(str))
assert list(q.index)==list(pd.period_range('1964Q1','1980Q4',freq='Q').astype(str))
np.testing.assert_allclose(q.loc[u.index[:8],'archive_ortn_face_eoq'],u.iloc[:8],atol=1e-7)
a=q[['year','igp_log_q']].copy()
a['face']=q.archive_ortn_face_eoq.fillna(u)
a['corr_log']=np.log(a.face).diff()
assert a.loc['1966Q1':].notna().all().all()
a['pi_error4']=a.igp_log_q-a.igp_log_q.shift().rolling(4).mean()
a['corr_error4']=a.corr_log-a.corr_log.shift().rolling(4).mean()
a['pi_error1']=a.igp_log_q.diff()
a['corr_error1']=a.corr_log.diff()
a['opening_share']=(a.year-1).map(v.indexed_pct/100)
a['ortn_real_principal_pct']=100*np.expm1(a.corr_log-a.igp_log_q)
a.to_csv(out/'indexation_quarters.csv',float_format='%.10g',index_label='quarter')
ann=a.loc['1968Q1':].groupby('year')[['igp_log_q','corr_log']].sum()
g=np.exp(ann.igp_log_q)
h=np.exp(ann.corr_log)
r=pd.DataFrame(dict(igp_pct=100*(g-1),ortn_pct=100*(h-1),nominal_real_pct=100*(1/g-1),
                    ortn_real_pct=100*(h/g-1),opening_share=v.indexed_pct.shift()/100))
r['mixed_real_pct']=r.nominal_real_pct+r.opening_share*(r.ortn_real_pct-r.nominal_real_pct)
r['protection_pp']=r.mixed_real_pct-r.nominal_real_pct
r['next_debt_cash_pct_prior_stock']=100*f.debt_cash_effect.shift(-1)/v.ipea_total
r.to_csv(out/'indexation_annual.csv',float_format='%.10g')
# Local projections of one-quarter correction forecast errors on current inflation forecast error.
# Same date pairs per horizon within each sample. Neither error is a survey expectation.
rows=[]
for horizon in range(5):
    for k in (1,4):
        for start,end in [('1968Q1','1980Q4'),('1968Q1','1978Q4'),('1968Q1','1976Q4')]:
            z=a.loc[start:end]
            x=z['pi_error'+str(k)]
            y=z['corr_error'+str(k)].shift(-horizon)
            m=pd.concat([x,y],axis=1).dropna().to_numpy()
            X=np.column_stack([np.ones(len(m)),m[:,0]])
            J=np.linalg.pinv(X)
            beta=J@m[:,1]
            residual=m[:,1]-X@beta
            W=J*residual
            V=W@W.T
            for j in range(1,5):
                H=W[:,j:]@W[:,:-j].T
                V+=(1-j/5)*(H+H.T)
            se=np.sqrt(V[1,1]*len(m)/(len(m)-2))
            rows.append([end,k,horizon,len(m),beta[1],se,beta[1]-1.96*se,beta[1]+1.96*se])
pd.DataFrame(rows,columns=['sample_end','forecast_window','lead_q','n','slope','hac4_se','low95','high95']).to_csv(out/'indexation_timing.csv',index=False,float_format='%.10g')
# Holding the expected real principal at one, shock the gross price level by 10%.
# Indexed face picks up a fraction of the log shock by payment. No coupons or rollover.
rows=[]
for label,share in [('nominal',0),('1977_end',v.loc[1977,'indexed_pct']/100),
                    ('1979_end',v.loc[1979,'indexed_pct']/100),('indexed',1)]:
    for response in [0,.5,1]:
        loss=100*(1-((1-share)+share*1.1**response)/1.1)
        rows.append([label,share,response,loss])
assert abs(rows[-1][-1])<1e-10 and abs(rows[0][-1]-100/11)<1e-10
pd.DataFrame(rows,columns=['mix','indexed_share','correction_fraction','real_principal_loss_pct']).to_csv(out/'indexation_shock.csv',index=False,float_format='%.10g')
print(r.tail(7).round(3).to_string())
print(rows[5],rows[8])
