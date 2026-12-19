"""08.6. From repository root run python3 R/08f_rp5_finalists.py."""
from pathlib import Path
import numpy as np
import pandas as pd
from scipy.stats import t
root=Path("output/estimates/script08")
out=root/"rp5_finalists"
out.mkdir(exist_ok=True)
r=pd.read_csv("data/raw/historical_external_debt/rp5_annual_inputs.csv",index_col="year")
a=pd.read_csv(root/"rp5_annual.csv",index_col="year")
b=pd.read_csv(root/"rp5_benchmark_bridge.csv",index_col="year")
assert list(r.index)==list(range(1967,1981)) and (r[['gross','service','res']]>0).all().all()
assert np.allclose(a.reserves_service,(r.res/r.service).loc[a.index])
assert np.allclose(a.bacha,b.br_pp,equal_nan=True)
x=pd.DataFrame(dict(d=np.log(r.gross/r.res),ca=-100*r.cad/r.gdp_wdi,
    cover=r.res/r.service,stock=r.res/r.gross,burden=np.log(r.service/r.res),
    intensity=np.log(r.service/r.gross)))
assert np.allclose(x.d+x.intensity,x.burden)
x.to_csv(out/'inputs.csv',float_format='%.10g')
models={'Mean':[],'D':['d'],'E':['d','ca'],'F':['cover'],'Stock':['stock'],
        'LogF':['burden'],'Split':['d','intensity'],'F_CA':['cover','ca']}
targets={'direct':a.bacha,'relative':a.bacha-b.ldc_pp,'sachs':a.sachs,
         'sachs_gap':a.sachs-b.ldc_pp,'splice':a.splice,'splice_sachs':a.splice_sachs,
         'AF':a.af,'FGV':a.fgv_nonfinancial}
summ=[]; preds=[]; slopes=[]
def fit(X,y):
    beta,_,rank,_=np.linalg.lstsq(X,y,rcond=None)
    if rank<X.shape[1] or len(y)<=rank: return None
    return beta
for target,series in targets.items():
    for variant in ['lag','shift79','no74','current','lag2','free_market']:
        if variant=='free_market' and target not in ['direct','sachs']: continue
        if variant=='lag2' and series.first_valid_index()<1969: continue
        y0=series.dropna()
        if variant=='no74': y0=y0.drop(1974)
        years=y0.index.to_numpy()
        if variant=='shift79' and sum(years>=1979)<2: continue
        y=y0.to_numpy()
        w=x.shift({'current':0,'lag2':2}.get(variant,1)).loc[years].copy()
        extra=[]
        if variant=='shift79':
            w['post79']=(years>=1979)*1.
            extra=['post79']
        if variant=='free_market':
            w['market']=b.ldc_pp
            extra=['market']
        assert not w.isna().any().any()
        for name,cols in models.items():
            key=dict(target=target,variant=variant,model=name)
            terms=['intercept']+cols+extra
            X=np.column_stack([np.ones(len(y)),w[cols+extra].to_numpy()])
            df=len(y)-X.shape[1]
            beta=fit(X,y)
            if beta is None or df<2: continue
            e=y-X@beta
            J=np.linalg.pinv(X)
            H=X@J
            cov=J@J.T*(e@e)/df
            loo=np.array([fit(np.delete(X,i,0),np.delete(y,i)) for i in range(len(y))])
            for j,term in enumerate(terms):
                se=np.sqrt(cov[j,j])
                half=t.ppf(.975,df)*se
                slopes.append(dict(**key,term=term,estimate=beta[j],low=beta[j]-half,high=beta[j]+half,
                    p_two=2*t.sf(abs(beta[j]/se),df),omit_min=min(loo[:,j]),omit_max=max(loo[:,j])))
            row=dict(**key,n=len(y),df=df,adj_r2=1-(e@e)/df/np.var(y,ddof=1))
            for test in ['loo','rolling','frozen']:
                # The shift cannot be fitted before 1979. No implied zero shift.
                if variant=='shift79' and test!='loo': continue
                errors=[]
                for i,yr in enumerate(years):
                    if test=='loo': train=years!=yr
                    elif test=='rolling':
                        if yr<1978: continue
                        train=years<yr
                    else:
                        if yr<1979: continue
                        train=years<1979
                    bh=fit(X[train],y[train])
                    if bh is None: continue
                    pred=X[i]@bh
                    err=100*(y[i]-pred)
                    errors.append(err)
                    preds.append(dict(**key,test=test,year=yr,actual_pp=y[i],fitted_pp=pred,error_bp=err))
                if test=='loo': assert np.allclose(errors,100*e/(1-H.diagonal()))
                if errors:
                    row[test+'_n']=len(errors)
                    row[test+'_rmse_bp']=np.mean(np.square(errors))**.5
                    row[test+'_mae_bp']=np.mean(np.abs(errors))
            summ.append(row)
scores=pd.DataFrame(summ)
prior=pd.read_csv(root/'rp5_tests/scores.csv')
for target,old in [('direct','bacha'),('relative','br_minus_ldc_pp')]:
    for name,legacy in [('D','D'),('E','E'),('F','Cover')]:
        row=scores.query("target==@target and variant=='lag' and model==@name").iloc[0]
        ref=prior.query("target==@old and variant=='lag' and model==@legacy").iloc[0]
        assert row.rolling_n==3 and row.frozen_n==2
        assert abs(row.frozen_rmse_bp-ref.hold79_rmse_bp)<1e-4 and abs(row.loo_rmse_bp-ref.loo_rmse_bp)<1e-4
for name,items in [('scores',summ),('slopes',slopes),('predictions',preds)]:
    pd.DataFrame(items).to_csv(out/(name+'.csv'),index=False,float_format='%.10g')
    print(name,len(items))

# Feasible mechanical benchmark for the common component. No realized LDC in predictors.
pred=pd.DataFrame(preds)
paths=[]
for target,gap in [('direct','relative'),('sachs','sachs_gap')]:
    for test in ['rolling','frozen']:
        for yr in ([1978,1979,1980] if test=='rolling' else [1979,1980]):
            start=yr-1 if test=='rolling' else 1978
            actual=targets[target].loc[yr]
            for m in ['Mean','D','E','F','Stock','LogF','Split','F_CA','NoChange']:
                if m=='NoChange': fc=targets[target].loc[start]
                else:
                    hit=pred.query("target==@gap and variant=='lag' and model==@m and test==@test and year==@yr")
                    assert len(hit)==1
                    fc=b.loc[start,'ldc_pp']+hit.fitted_pp.iloc[0]
                paths.append(dict(target=target,test=test,year=yr,model=m,forecast_pp=fc,
                                  actual_pp=actual,error_bp=100*(actual-fc)))
pd.DataFrame(paths).to_csv(out/'market_carry.csv',index=False,float_format='%.10g')

