"""Standalone 08.5 screen. Run from repository root with Python 3, numpy, pandas, scipy."""
from pathlib import Path
import numpy as np
import pandas as pd
from scipy.stats import t

base=Path('output/estimates/script08')
out=base/'rp5_tests'
out.mkdir(exist_ok=True)
def read(name):
    return pd.read_csv(base/f'rp5_{name}.csv')
a=read('annual').merge(read('benchmark_bridge')[['year','br_pp','ldc_pp','br_minus_ldc_pp']],on='year',validate='1:1')
r=pd.read_csv('data/raw/historical_external_debt/rp5_annual_inputs.csv').set_index('year')
q=read('quarterly')
assert list(a.year)==list(range(1968,1981)) and a.bacha.equals(a.br_pp)
assert list(q.year*4+q.quarter)==list(range(1969*4+1,1981*4+1))
assert (r.res>0).all() and (r.gross-r.res==r.net).all()
assert np.allclose(a.gross_pct-a.reserves_pct,a.net_pct,atol=2e-8)
assert a.bacha.count()==7 and q.spread_all.count()==21
assert np.allclose(a.br_pp-a.ldc_pp,a.br_minus_ldc_pp,equal_nan=True)
spec={'Mean':[], 'A':['net'],'B':['net','ca'],'C':['gross','res','ca'],
      'D':['logDR'],'E':['logDR','ca'],'Gross':['gross'],'Reserves':['res'],
      'CA':['ca'],'GrossRes':['gross','res'],'ServiceX':['serviceX'],
      'Cover':['cover'],'CoverCA':['cover','ca'],'ServiceRes':['serviceX','res']}
fits=[]; coefs=[]; predictions=[]; influence=[]
def ols(X,y):
    b,_,rank,_=np.linalg.lstsq(X,y,rcond=None)
    if rank!=X.shape[1] or len(y)<=rank: return None
    return b
def run(panel,target,variant,frame,models,cut,first):
    assert not frame.isna().any().any(), (panel,target,variant)
    y=frame.y.to_numpy(float); dates=frame.index.to_numpy()
    n=len(y)
    for model,names in models.items():
        key=dict(panel=panel,target=target,variant=variant,model=model)
        X=np.column_stack([np.ones(n),frame[names].to_numpy(float)])
        p=X.shape[1]; df=n-p
        b=ols(X,y)
        if b is None or df<2: continue
        e=y-X@b; s=e@e
        J=np.linalg.pinv(X); leverage=np.diag(X@J)
        cov=(s/df)*(J@J.T)
        hc=J*(e/np.maximum(1-leverage,1e-12))
        hc=hc@hc.T
        # Bartlett HAC with up to 3 quarterly lags for overlapping CA flows
        W=J*e
        hac=W@W.T
        L=3 if panel=='quarterly' else 1
        for k in range(1,L+1):
            H=W[:,k:]@W[:,:-k].T
            hac+=(1-k/(L+1))*(H+H.T)
        hac*=n/df
        loo=[]
        for i,date in enumerate(dates):
            keep=dates!=date
            bi=ols(X[keep],y[keep])
            if bi is None: continue
            loo.append(bi)
            if panel=='annual' and target in ('bacha','br_minus_ldc_pp','sachs') and variant=='lag':
                influence.append(dict(**key,omit=date,error_bp=100*(y[i]-X[i]@bi),
                                      **dict(zip(['constant']+names,bi))))
        def contrast(label,v):
            effect=v@b; se=np.sqrt(max(0,v@cov@v)); half=t.ppf(.975,df)*se
            changes=np.array(loo)@v if loo else np.array([np.nan])
            coefs.append(dict(**key,term=label,estimate=effect,lo95=effect-half,hi95=effect+half,
                    p_two=2*t.sf(abs(effect/se),df) if se else np.nan,
                    hac_se=np.sqrt(max(0,v@hac@v)),hc3_se=np.sqrt(max(0,v@hc@v)) if max(leverage)<1-1e-10 else np.nan,
                    omit_min=changes.min(),omit_max=changes.max()))
        I=np.eye(p)
        for j,label in enumerate(['constant']+names): contrast(label,I[j])
        if model=='C': contrast('gross_plus_res',I[names.index('gross')+1]+I[names.index('res')+1])
        scores={}
        for test in ['loo','forward','hold79']:
            errors=[]
            for i,date in enumerate(dates):
                if test=='loo': train=dates!=date
                elif test=='forward':
                    if date<first: continue
                    train=dates<date
                else:
                    if date<cut: continue
                    train=dates<cut
                bh=ols(X[train],y[train])
                if bh is None: continue
                pred=X[i]@bh
                errors.append(100*(y[i]-pred))
                predictions.append(dict(**key,test=test,date=date,actual_pp=y[i],pred_pp=pred,error_bp=errors[-1]))
            scores[test+'_n']=len(errors)
            scores[test+'_rmse_bp']=np.sqrt(np.mean(np.square(errors))) if errors else np.nan
            scores[test+'_mae_bp']=np.mean(np.abs(errors)) if errors else np.nan
        z=X[:,1:]
        cond=np.linalg.cond((z-z.mean(0))/z.std(0)) if p>1 else 1
        fits.append(dict(**key,n=n,df=df,start=dates[0],end=dates[-1],
                    adj_r2=1-(s/df)/np.var(y,ddof=1),max_leverage=max(leverage),
                    std_condition=cond,**scores))

for target in ['bacha','br_minus_ldc_pp','sachs','af','splice','splice_sachs','fgv_nonfinancial','effective']:
    for v in ['lag','current','lag_break','lag_exports','lag_bresser','lag_oecd','lag_no74']:
        if v not in ['lag','current','lag_break'] and target not in ['bacha','br_minus_ldc_pp','sachs']: continue
        den=r.exports if v=='lag_exports' else r.gdp_wdi
        ca=-r.cad
        if v=='lag_bresser': ca=-r.cad_bresser
        if v=='lag_oecd': ca=a.set_index('year').ca_oecd_usd_m
        x=pd.DataFrame(dict(net=100*r.net/den,gross=100*r.gross/den,res=100*r.res/den,
                 ca=100*ca/den,logDR=np.log(r.gross/r.res),serviceX=100*r.service/r.exports,cover=r.res/r.service))
        if v!='current': x=x.shift()
        x['y']=a.set_index('year')[target]
        x=x.dropna(subset=['y'])
        if v=='lag_no74': x=x[x.index!=1974]
        models=spec
        if v=='lag_break':
            x['post79']=(x.index>=1979).astype(int)
            models={m:cols+['post79'] for m,cols in spec.items()}
        run('annual',target,v,x,models,1979,1978)

        if target=='bacha' and v=='lag':
            x['ldc']=a.set_index('year').ldc_pp
            run('annual',target,'free_LDC',x,{m:c+['ldc'] for m,c in spec.items()},1979,1978)

for target in ['spread_all','alt_pp','spread63','spread4131']:
    for v in ['lag','current','lag_break']:
        x=q[['gross_prior_gdp_pct','ca_4q_prior_gdp_pct']].copy()
        x.columns=['gross','ca']
        if v!='current': x=x.shift()
        x['y']=q[target]; x['prev']=x.y.shift()
        x.index=q.year*10+q.quarter
        models={'Mean':[],'Gross':['gross'],'CA':['ca'],'GrossCA':['gross','ca']}
        if v=='lag_break':
            x['post79']=(x.index>=19791).astype(int)
            models={m:c+['post79'] for m,c in models.items()}
        run('quarterly',target,v,x.dropna(subset=['y']).drop(columns='prev'),models,19791,19771)
        if v=='lag':
            run('quarterly',target,'lag_AR',x.dropna(),{m:c+['prev'] for m,c in models.items()},19791,19771)
            for extra in ['diff','AR2','trend','AR_delay','AR_flow','AR_pre79','AR_break','AR_pre78']:
                w=x.copy()
                controls=['prev']
                if extra=='diff':
                    w['y']=w.y-w.prev
                    controls=[]
                if extra=='AR2':
                    w['prev2']=w.prev.shift()
                    controls.append('prev2')
                if extra=='trend':
                    w['time']=np.arange(len(w))
                    controls.append('time')
                if extra=='AR_delay': w['ca']=w.ca.shift()
                if extra=='AR_flow':
                    g=q.year.map(r.gdp_wdi.shift())
                    w['ca']=(400*q.ca_usd_m/g).shift().to_numpy()
                if extra=='AR_pre79': w=w[w.index<19791]
                if extra=='AR_pre78': w=w[w.index<19781]
                if extra=='AR_break':
                    w['break79']=(w.index>=19791).astype(int)
                    controls.append('break79')
                run('quarterly',target,extra,w.dropna(),{'Mean':controls,'CA':controls+['ca']},19791,19771)
# No-change quarterly benchmark on same rolling dates, no estimated coefficients.
            for test,start in [('forward',19771),('hold79',19791)]:
                rw=x.dropna()
                for date,row in rw[rw.index>=start].iterrows():
                    predictions.append(dict(panel='quarterly',target=target,variant='lag_AR',
                        model='NoChange',test=test,date=date,actual_pp=row.y,pred_pp=row.prev,
                        error_bp=100*(row.y-row.prev)))
for name,rows in [('scores',fits),('coefficients',coefs),('predictions',predictions),('influence',influence)]:
    table=pd.DataFrame(rows)
    assert not table.duplicated(list(table.columns[:4])+{'scores':[],'coefficients':['term'],'predictions':['test','date'],'influence':['omit']}[name]).any()
    table.to_csv(out/(name+'.csv'),index=False,float_format='%.9g')
    print(name,len(table))
