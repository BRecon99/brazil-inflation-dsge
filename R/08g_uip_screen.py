"""08.7. Run from repo root using Python, pandas and numpy. Predictive diagnostics only."""
import numpy as np
import pandas as pd
from pathlib import Path
raw=Path('data/raw/historical_external_debt')
base=Path('output/estimates/script08')
out=base/'uip_screen'
out.mkdir(exist_ok=True)
r=pd.read_csv(raw/'sgs3546_1970_1980.csv')
assert list(r.month)==list(pd.period_range('1970-12','1980-12',freq='M').astype(str))
annual=pd.read_csv(raw/'rp5_annual_inputs.csv').set_index('year')
assert np.array_equal(r.reserves_usd_m[::12],annual.loc[1970:1980,'res'])
m=pd.read_csv('data/processed/script013/monetary_policy_quarterly.csv',index_col='quarter')
l=pd.read_csv('data/processed/script013a/archival_quarterly.csv',index_col='quarter')
q=pd.read_csv(base/'rp5_quarterly.csv')
q.index=q.year.astype(str)+'Q'+q.quarter.astype(str)
q=q.loc['1970Q4':].copy()
assert list(q.index)==list(pd.period_range('1970Q4','1980Q4',freq='Q').astype(str))
q['res']=r.reserves_usd_m.to_numpy()[::3]
q['d']=np.log(q.gross_registered_usd_m/q.res)
q['ca']=q.ca_4q_prior_gdp_pct
ed=pd.read_csv(raw/'IR3TED01USM156N_1968_1980.csv')
ed.index=pd.to_datetime(ed.observation_date).dt.to_period('Q').astype(str)
assert ed.groupby(level=0).size().eq(3).all()
q['usd']=ed.groupby(level=0).IR3TED01USM156N.last()
q['fx']=m.fx_log_depreciation_q
q['overnight']=m.i_log_q_eoq
q['average']=m.i_log_q_avg
q['ltn']=l.ltn91_log_q_provisional
q['next_fx']=q.fx.shift(-1)
q['crawl4']=q.fx.rolling(4).mean()
q.to_csv(out/'panel.csv',float_format='%.11g',index_label='date')
def ols(X,y):
    b,_,rank,_=np.linalg.lstsq(X,y,rcond=None)
    assert rank==X.shape[1]
    return b
sp=[]; fc=[]
for src,delay in [('spread_all',1),('alt_pp',1),('spread_all',2)]:
    panel=q.loc['1974Q2':'1980Q3'].copy()
    x=q[['d','ca']].shift(delay).loc[panel.index].to_numpy()
    y=panel[src].to_numpy()
    assert np.isfinite(x).all() and np.isfinite(y[:21]).all() and np.isnan(y[21:]).all()
    for i in range(8,len(y)):
        n=min(i,21)
        estimates={'Plain':0.,'Mean':y[:n].mean(),'Last':y[n-1]}
        for name,j in [('D',1),('E',2)]:
            X=np.column_stack((np.ones(len(y)),x[:,:j]))
            bh=ols(X[:n],y[:n])
            estimates[name]=X[i]@bh
            sp.append(dict(source=src,delay=delay,origin=panel.index[i],train_end=panel.index[n-1],
                   model=name,d_slope=bh[1],ca_slope=bh[2] if j==2 else np.nan,
                   estimate=estimates[name],actual=y[i],mean=estimates['Mean'],last=estimates['Last']))
        # Forecast the margin recursively once FGV ends. No later realized quotes.
        for name,cols in [('AR',[]),('AR_CA',[1]),('AR_D',[0]),('AR_E',[0,1])]:
            mat=np.column_stack((np.ones(n-1),y[:n-1],x[1:n,cols]))
            coeff=ols(mat,y[1:n])
            val=y[n-1]
            for k in range(n,i+1):
                val=np.r_[1.,val,x[k,cols]]@coeff
            estimates[name]=val
        for name,premium in estimates.items():
            panel.loc[panel.index[i],name]=premium
    panel=panel.iloc[8:].copy()
    for instrument in ['overnight','average','ltn']:
        for name in ['Plain','Mean','Last','D','E','AR','AR_CA','AR_D','AR_E']:
            # Current domestic return minus indicative foreign borrowing return.
            gap=(panel[instrument]-np.log1p((panel.usd+panel[name])/100)/4).to_numpy()
            actual=panel.next_fx.to_numpy()
            crawl=panel.crawl4.to_numpy()
            assert np.isfinite(gap+actual+crawl).all()
            for i in range(4,len(panel)):
                # Only earlier outcomes observable by this origin enter estimation.
                z=gap[:i]-crawl[:i]
                w=actual[:i]-crawl[:i]
                weight=np.clip(z@w/(z@z),0,1)
                preds={'parity':gap[i],'bias':gap[i]+np.mean(actual[:i]-gap[:i]),
                       'blend':crawl[i]+weight*(gap[i]-crawl[i])}
                if name=='Plain': preds.update(crawl4=crawl[i],last_fx=panel.fx.iloc[i])
                for rule,pred in preds.items():
                    origin=panel.index[i]
                    fc.append(dict(source=src,delay=delay,instrument=instrument,model=name,rule=rule,
                         origin=origin,target=str(pd.Period(origin,freq='Q')+1),actual=actual[i],
                         forecast=pred,error_bp=1e4*(actual[i]-pred),weight=weight if rule=='blend' else np.nan))
s=pd.DataFrame(sp)
f=pd.DataFrame(fc)
assert (s.train_end<s.origin).all() and (f.origin<f.target).all()
rows=[]
for window,mask in [('all',f.target!=''),('pre79',f.target<'1979Q1'),('post79',f.target>='1979Q1'),
                    ('omit79Q4',f.target!='1979Q4'),('spread_window',f.origin<='1979Q2')]:
    for k,g in f[mask].groupby(['source','delay','instrument','model','rule']):
        errors=g.error_bp
        rows.append([window,*k,len(g),np.sqrt(np.mean(errors**2)),errors.abs().mean(),errors.mean(),g.weight.mean()])
scores=pd.DataFrame(rows,columns=['window','source','delay','instrument','model','rule','n','rmse','mae','bias','mean_weight'])
for data,name in [(scores,'scores'),(s,'spreads'),(f,'forecasts')]:
    data.to_csv(out/(name+'.csv'),index=False,float_format='%.10g')
print(scores.query("window=='all' and delay==1 and source=='spread_all' and instrument=='overnight'").round(2).to_string(index=False))
# Incremental value beyond spread persistence on identical observed quarters.
from scipy.stats import t
tests=[]
for source in ['spread_all','alt_pp','spread63','spread4131']:
    z=q[['d','ca']].shift(1)
    z['prev']=q[source].shift()
    z['s']=q[source]
    z=z.dropna()
    assert len(z)==20
    for stop in ['1978Q4','1979Q2']:
        data=z.loc[:stop]
        for label,terms in [('D',['d']),('E',['d','ca']),('AR',['prev']),('AR_D',['prev','d']),
                           ('AR_CA',['prev','ca']),('AR_E',['prev','d','ca'])]:
            X=np.column_stack([np.ones(len(data)),data[terms].values])
            y=data.s.values
            beta=ols(X,y)
            J=np.linalg.pinv(X)
            e=y-X@beta
            df=len(y)-len(beta)
            u=J*e
            V=u@u.T
            for j in range(1,4):
                cross=u[:,j:]@u[:,:-j].T
                V+=(1-j/4)*(cross+cross.T)
            err=[]
            for i in range(10,len(y)):
                err.append(100*(y[i]-X[i]@ols(X[:i],y[:i])))
            deleted=np.array([ols(np.delete(X,i,0),np.delete(y,i)) for i in range(len(y))])
            for j,term in enumerate(['constant']+terms):
                half=t.ppf(.975,df)*np.sqrt((J@J.T)[j,j]*(e@e)/df)
                tests.append(dict(source=source,end=stop,model=label,term=term,n=len(y),coef=beta[j],
                    low=beta[j]-half,high=beta[j]+half,hac_se=np.sqrt(V[j,j]*len(y)/df),
                    omit_min=min(deleted[:,j]),omit_max=max(deleted[:,j]),forward_n=len(err),
                    rmse_bp=np.mean(np.square(err))**.5))
pd.DataFrame(tests).to_csv(out/'incremental.csv',index=False,float_format='%.10g')
