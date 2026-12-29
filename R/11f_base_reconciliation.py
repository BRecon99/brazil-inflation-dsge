"""11.4C. Run from repo root after 10 and 11e. Python 3, pandas and numpy."""
from pathlib import Path
from itertools import permutations
import numpy as np
import pandas as pd

raw=Path('data/raw/historical_monetary_financing')
proc=Path('data/processed')
est=Path('output/estimates')
out=est/'script11'
def read(p):
    return pd.read_csv(p,index_col=0)

sen=read(raw/'11f_senate.csv')
wb=read(raw/'11e_multiplier.csv')
r=read(raw/'11f_rbe.csv')
q=read(proc/'script013/monetary_policy_quarterly.csv')
r['archive_h']=q.archive_base_eoq_mn
r['delta_h']=r.h-r.archive_h
r['ratio_error']=r.m1/r.h-r.k
r['ratio_flag']=r.ratio_error.abs()>.001
assert len(r)==37 and r.notna().all().all()
a=read(proc/'mfhola_monetary_financing_1960_1980.csv').loc[1967:1980]
m=pd.read_csv(proc/'monetary_aggregates_monthly_1960_1980.csv').query('month==12').set_index('year')
b=pd.DataFrame(index=a.index)
b['narrow']=a.mfhola_monetary_base_r_million*2.75e12
assert np.allclose(b.narrow,m.loc[b.index].m0_raw_thousand_lcu/1000)
b['narrow_vintage_m1']=m.m1_raw_thousand_lcu/1000
dec=r[r.index.str.endswith('Q4')].copy()
dec.index=dec.index.str[:4].astype(int)
b['legacy']=sen.h.combine_first(dec.archive_h)
b['archive']=dec.archive_h
b['senate']=sen.h
assert b.legacy.notna().all() and (b.archive-b.senate).dropna().eq(0).sum()==7
b['wb_rounding_error_bn']=b.legacy/1000-wb.wb_base_bn
assert b.wb_rounding_error_bn.dropna().abs().max()<=.5
b['gap']=b.legacy-b.narrow
b['bb_demand']=sen.bb
b['residual']=b.gap-b.bb_demand
b['ex_bb']=b.legacy-b.bb_demand
b['m1_components_error']=sen.cu+sen.bb+sen.other-sen.m1
b['k_print_error']=sen.m1/sen.h-sen.k
b['m1_wb_error_bn']=sen.m1/1000-wb.wb_m1_bn
b['check_components']=(b.m1_components_error.abs()>0)|(b.m1_wb_error_bn.abs()>.5)
b['k_narrow']=b.narrow_vintage_m1/b.narrow
b['k_legacy_wb']=wb.wb_k
b['k_legacy_components']=(sen.cu+sen.total_d)/sen.h
b['legacy_other_cash_implied']=sen.h-sen.cu-sen.bb
cash=read(raw/'11f_cash.csv')
b['wb_bank_cash_m']=1000*cash.sum(axis=1)
b['unmatched_bank_cash_m']=b.legacy_other_cash_implied-b.wb_bank_cash_m
b['bb_change']=b.bb_demand.diff()
b['gap_change']=b.gap.diff()
b['residual_change']=b.residual.diff()
assert np.allclose((b.bb_change+b.residual_change).dropna(),b.gap_change.loc[1971:])
# Aggregate decomposition uses only verified endpoints. All three ratios divide by commercial deposits.
def K(v):
    c,d,z=v
    return (1+c+d)/(c+d+z)
def ratios(t):
    s=sen.loc[t]
    assert not b.loc[t,'check_components']
    return np.array([s.cu,s.bb,b.loc[t,'legacy_other_cash_implied']])/s.other
v0,v1=ratios(1975),ratios(1979)
effects=np.zeros(3)
for order in permutations(range(3)):
    v=v0.copy()
    for i in order:
        before=K(v)
        v[i]=v1[i]
        effects[i]+=(K(v)-before)/6
assert np.isclose(effects.sum(),K(v1)-K(v0))
parts=pd.DataFrame(dict(component=['currency','bb_demand','other_cash_implied'],ratio75=v0,ratio79=v1,k_change=effects))
# Same GDP and price series as Script 10. Compare gross issuance, never fiscal attribution.
ref=read(est/'seigniorage_derived_measures.csv').value
pi=1.048995251092
g=ref.GammaY_ss_quarterly
P,Y=a.price_index_eop,a.real_gdp
rows=[]
for name in ['narrow','legacy','rbe_sensitivity']:
    h=b.legacy.copy() if name!='narrow' else b.narrow.copy()
    if name=='rbe_sensitivity':
        h.loc[1969]=dec.loc[1969,'h']
    h=h/2.75e12
    z=h/(P*Y)
    p=pd.DataFrame(dict(stock_ratio=z,real_change=z.diff(),growth=z.shift()*(1-Y.shift()/Y),
        inflation_tax=z.shift()*Y.shift()/Y*(1-P.shift()/P),end_price=h.diff()/(P*Y),
        avg_price=h.diff()/(a.price_index_average*Y)))
    assert np.allclose(p.iloc[1:,1:4].sum(axis=1),p.end_price.iloc[1:])
    if name=='narrow':
        assert np.allclose(p.loc[1968:1972,'end_price'],read(est/'script10/price_bridge.csv').end_price)
        assert np.allclose(p.loc[1968:,'avg_price'],read(est/'script10/fiscal_financing.csv').base)
    if name!='rbe_sensitivity':
        b=b.join(p.add_prefix(name+'_'))
    for lo,hi in [(1968,1972),(1973,1976),(1977,1980)]:
        if name=='rbe_sensitivity' and lo!=1968: continue
        v=p.loc[lo:hi].mean()
        mb=4*v.stock_ratio
        rows.append([name,lo,hi,mb,mb*(1-1/(pi*g)) if lo==1968 else np.nan,*v.iloc[1:]])
summ=pd.DataFrame(rows,columns='concept start end quarterly_stock_ratio ss_issuance real_change growth inflation_tax end_price avg_price'.split())
assert np.isclose(summ.ss_issuance.iloc[0],ref.seig_ss_baseline_trend_growth)
# Re-run early 11e contests with a same-publication historical multiplier.
scores=[]
s=read(out/'multiplier_scores.csv').reset_index()
for name,y in [('reported',np.log(r.k)),('ratio',np.log(r.m1/r.archive_h))]:
    X=pd.DataFrame({'one':1.,'lag':y.shift()},index=y.index)
    X=X.join(pd.get_dummies(q.quarter_number,dtype=float,drop_first=True))
    for key in ['lc','savings','ortn']:
        X[key]=np.log(-np.expm1(-q['archive_'+key+'_log_q'])).shift()
    for spec in ['fixed','last','AR','AR_lc','AR_savings','AR_ortn']:
        err=[]
        for t in y.index[y.index>='1973Q1']:
            train=(X.index>='1968Q2')&(X.index<t)
            cols=['one'] if spec=='fixed' else ['one',2,3,4,'lag']
            if spec.startswith('AR_'): cols.append(spec[3:])
            coef=np.linalg.lstsq(X.loc[train,cols],y[train],rcond=None)[0]
            pred=X.loc[t,'lag'] if spec=='last' else X.loc[t,cols].values@coef
            err.append(100*(pred-y[t]))
        assert len(err)==16 and np.isfinite(err).all()
        scores.append([name,spec,len(err),np.mean(np.square(err))**.5,np.mean(np.abs(err))])
scores=pd.DataFrame(scores,columns='series model n rmse mae'.split())
scores=pd.concat([scores,s.query("block=='early' and series in ['end','archive'] and model in @scores.model.tolist()")[scores.columns]],ignore_index=True)
# Reconsider the purported placebo dates in 11e. Conditional timing tests only.
timing=[]
monthly=pd.read_csv(proc/'monetary_aggregates_monthly_1960_1980.csv')
monthly['quarter']=monthly.year.astype(str)+'Q'+((monthly.month+2)//3).astype(str)
for how in ['end','avg']:
    by=monthly.groupby('quarter')[['m1_r_million','m0_r_million']]
    z=(by.last() if how=='end' else by.mean()).loc[q.index]
    y=np.log(z.m1_r_million/z.m0_r_million)
    X=pd.DataFrame({'one':1.,'lag':y.shift()},index=q.index).join(pd.get_dummies(q.quarter_number,dtype=float,drop_first=True))
    for tag,dates,weights in [('AR',[],[]),('April',['1976Q2'],[1]),('July',['1976Q3'],[1]),
                              ('April_July',['1976Q2','1976Q3'],[6,2]),
                              ('four_events',['1975Q4','1976Q2','1976Q3','1976Q3'],[1,1,1,1])]:
        x=X.copy()
        if dates: x['index']=sum(w*(x.index>=date) for date,w in zip(dates,weights))
        errors=[]
        for t in x.index[x.index>='1979Q1']:
            train=(x.index>='1974Q2')&(x.index<t)
            coef=np.linalg.lstsq(x.loc[train],y[train],rcond=None)[0]
            errors.append(100*(x.loc[t].values@coef-y[t]))
        rmse=np.mean(np.square(errors))**.5
        if tag in ['AR','July','April']:
            model={'AR':'AR','July':'policy','April':'placebo_1976Q2'}[tag]
            assert np.isclose(rmse,s.loc[(s.series==how)&(s.block=='late')&(s.model==model),'rmse'].item())
        timing.append([how,tag,rmse,np.mean(np.abs(errors))])
timing=pd.DataFrame(timing,columns='series control rmse mae'.split())
print(timing)
print(b.loc[1978:,['legacy_other_cash_implied','wb_bank_cash_m','unmatched_bank_cash_m']])
for file,frame in [('timing',timing),('bridge',b.reset_index()),('calibration',summ),('decomposition',parts),('source_checks',r.reset_index()),('forecast_check',scores)]:
    frame.to_csv(out/('base_'+file+'.csv'),index=False,float_format='%.12g')
print(summ.round(6).to_string(index=False))
print(parts.round(5),K(v0),K(v1))
print(scores.pivot(index='model',columns='series',values='rmse').round(3))
print(r.loc[r.ratio_flag|r.delta_h.ne(0)].to_string())
print(b.loc[1970:,['gap','bb_demand','residual','check_components']].round(1))
