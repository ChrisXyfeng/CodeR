import itertools as it
import numpy as np
import pandas as pd
from scipy.optimize import minimize, linprog
from scipy.stats import beta, binom
from functools import lru_cache
A=.05; C=.15
P=[(0,0,0,0,0),(-.05,-.05,.04,.04,.02),(-.02,.01,.03,0,0),(-.06,0,-.06,0,-.04),(-.10,0,-.10,0,-.10),(-.06,0,-.06,0,.04),(0,.03,0,-.03,0)]
N=[(100,200,200,200,200,200),(50,400,400,400,400,400),(200,50,200,50,200,400)]
DS=[(.01,.01),(.06,.06),(.10,.10),(.20,.20),(.03,.20),(.20,.03),(.30,.30)]
# Primitive layout always T,E11,E10,E21,E20,E30; omit unavailable indices.
def layout(k):
    return {1:([2],[1]),2:([2,5],[1]),3:([2,4,5],[1,3])}[k]
def params(k,D):
    cs,ts=layout(k); B=np.array([.04 if j==5 else .06 for j in cs]); return cs,ts,B,np.array(D[:len(ts)]),np.ones(k)/k

def coef(x,cs,ts,p):
    h=np.zeros(6);h[0]=1-sum(x);h[ts]=x;h[cs]=-p;return h

def weights(n,cs,ts,B,D,p,mode):
    cap=p[:len(ts)]; d=D-B[:len(ts)]
    def fn(x):
        h=coef(x,cs,ts,p); s=np.sum(h*h/n); b=p@B+x@d; ds=2*(-h[0]/n[0]+x/n[ts])
        if mode=='var':return s,ds
        if mode=='mse':return s/4+b*b,ds/4+2*b*d
        return np.sqrt(np.log(40)*s/2)+b,np.sqrt(np.log(40)/2)*ds/(2*np.sqrt(s))+d
    r=minimize(fn,cap/2,jac=True,bounds=list(zip(np.zeros(len(cap)),cap)),method='L-BFGS-B',options={'gtol':1e-11,'ftol':1e-15})
    g=fn(r.x)[1]; assert r.success and np.all(np.where(r.x<1e-7,g>=-1e-6,np.where(r.x>cap-1e-7,g<=1e-6,abs(g)<1e-6)))
    return r.x

def project(l,u,cs,ts,B,D):
    zl=np.maximum(0,np.max(l[:,cs]-B,axis=1)); zu=np.minimum(1,np.min(u[:,cs]+B,axis=1)); tl=l[:,0].copy();tu=u[:,0].copy()
    if len(ts):
        tl=np.maximum(tl,np.max(l[:,ts]-B[:len(ts)]-D,axis=1));tu=np.minimum(tu,np.min(u[:,ts]+B[:len(ts)]+D,axis=1))
    lo=tl-zu;hi=tu-zl
    if len(ts):
        lo=np.maximum(lo,np.max(l[:,ts]-u[:,cs[:len(ts)]]-D,axis=1));hi=np.minimum(hi,np.min(u[:,ts]-l[:,cs[:len(ts)]]+D,axis=1))
    ok=(tl<=tu+1e-12)&(zl<=zu+1e-12)&(lo<=hi+1e-12)
    return np.where(ok,lo,np.nan),np.where(ok,np.maximum(lo,hi),np.nan)

@lru_cache(None)
def cp(n,m):
    x=np.arange(n+1);a=A/(2*m); l=np.zeros(n+1);u=np.ones(n+1);l[1:]=beta.ppf(a,x[1:],n-x[1:]+1);u[:-1]=beta.ppf(1-a,x[:-1]+1,n-x[:-1]);return l,u

def ci_project(count,n,cs,ts,B,D):
    ids=[0]+cs+ts;m=len(ids);l=np.zeros_like(count,dtype=float);u=np.ones_like(l)
    for j in ids:
        L,U=cp(int(n[j]),m);l[:,j]=L[count[:,j]];u[:,j]=U[count[:,j]]
    return project(l,u,cs,ts,B,D)

def fit(count,n,k,D,truth):
    cs,ts,B,D,p=params(k,D); y=count/n; cap=p[:len(ts)]; out={}
    def weighted(name,x,robust,M=1):
        x=np.broadcast_to(x,(len(y),len(ts)));h=np.zeros_like(y);h[:,0]=1-x.sum(axis=1);h[:,ts]=x;h[:,cs]=-p
        q=np.sum(y*h,axis=1);s=np.sum(h*h/n,axis=1);b=p@B+x@(D-B[:len(ts)])
        if robust: H=np.sqrt(s*np.log(2*M/A)/2)+b; H1=np.sqrt(s*np.log(M/A)/2)+b
        else:
            se=np.sqrt(np.sum(h*h*y*(1-y)/n,axis=1));H=1.95996398454*se;H1=1.64485362695*se
        out[name]=(q-H,q+H,q-H1,q,x.sum(axis=1))
    for label,x in [('M0',np.zeros(len(ts))),('M1',cap),('M2',weights(n,cs,ts,B,D,p,'var')),('M3',(abs(y[:,ts]-y[:,[0]])<=.05)*cap)]:
        weighted(label+'a',x,False);weighted(label+'b',x,True,2**len(ts) if label=='M3' else 1)
    weighted('M4',weights(n,cs,ts,B,D,p,'robust'),True);weighted('M7',weights(n,cs,ts,B,D,p,'mse'),True)
    for name,tt,dd in [('M5',[],np.array([])),('M6',ts,D)]:
        lo,hi=ci_project(count,n,cs,tt,B,dd);out[name]=(lo,hi,lo,np.full(len(y),np.nan),np.full(len(y),np.nan))
    return out

def run():
    rng=np.random.default_rng(2026121501);rows=[];pairs=[];scenarios=[]; R=500
    configs=[(k,i,j,t,(.03,.03),'main') for k in [1,2,3] for i in range(7) for j in (range(3) if k==3 else [0]) for t in [.13,.15,.25]]
    configs += [(3,i,j,t,d,'sensitivity') for d in DS for i in [0,2,3] for j in range(3) for t in [.15,.25]]
    for k,i,j,t,d,phase in configs:
        n=np.array(N[j]);b0,b1,b20,b21,b30=P[i];theta=np.array([.6,.6+b1,.6-t+b0,.6+b21,.6-t+b20,.6-t+b30]);cs,ts,B,D,p=params(k,d)
        valid0=bool(np.all(abs(theta[cs]-(.6-t))<=B+1e-12));valid1=valid0 and bool(np.all(abs((theta[cs[:len(ts)]]-(.6-t))-(theta[ts]-.6))<=D+1e-12))
        sid=f'K{k}_P{i+1}_N{j+1}_T{round(100*t)}_D{round(100*d[0])}-{round(100*d[1])}'
        pop0=project(theta[None,:],theta[None,:],cs,[],B,np.array([]));pop1=project(theta[None,:],theta[None,:],cs,ts,B,D)
        scenarios.append(dict(id=sid,phase=phase,k=k,profile=i+1,size=j+1,tau=t,D1=d[0],D2=d[1],valid0=valid0,valid1=valid1,pop0lo=pop0[0][0],pop0hi=pop0[1][0],pop1lo=pop1[0][0],pop1hi=pop1[1][0],pilot_R=R,confirm_R=(10000 if phase=='main' and k==3 and j==0 and t<=.15 else 4000)))
        result=fit(rng.binomial(n,theta,size=(R,6)),n,k,d,t); metrics={}
        for name,(lo,hi,L,q,w) in result.items():
            ok=np.isfinite(lo)&np.isfinite(hi);cover=ok&(lo<=t+1e-12)&(hi>=t-1e-12);dec=np.isfinite(L)&(L>C);width=np.where(ok,hi-lo,np.nan); metrics[name]=(cover,dec,width)
            rows.append(dict(id=sid,phase=phase,method=name,valid0=valid0,valid1=valid1,tau=t,coverage=cover.mean(),declare=dec.mean(),width=np.nanmean(width) if ok.any() else np.nan,empty=(~ok).mean(),W=np.mean(w) if np.isfinite(w).all() else np.nan))
        for a,b in [('M4','M0b'),('M6','M5'),('M4','M6')]:
            ca,da,wa=metrics[a];cb,db,wb=metrics[b];dif=da.astype(float)-db;both=np.isfinite(wa)&np.isfinite(wb);pairs.append(dict(id=sid,phase=phase,comparison=a+'-'+b,declare_diff=dif.mean(),declare_mcse=dif.std(ddof=1)/np.sqrt(R),width_diff=np.mean((wa-wb)[both]) if both.any() else np.nan,both_nonempty=both.mean()))
    pd.DataFrame(scenarios).to_csv('scenarios.csv',index=False);pd.DataFrame(rows).to_csv('pilot_summary.csv',index=False);pd.DataFrame(pairs).to_csv('pilot_pairs.csv',index=False)
    print('scenario counts',pd.DataFrame(scenarios).groupby('phase')[['pilot_R','confirm_R']].agg(['count','sum']).to_string());z=pd.DataFrame(rows);print('valid revealed main pilot robust methods',z[(z.phase=='main')&z.valid1&z.method.isin(['M0b','M4','M5','M6','M7'])].groupby('method').coverage.min().to_string());print('max null declaration',z[(z.phase=='main')&z.valid1&(z.tau<=.15)&z.method.isin(['M0b','M4','M5','M6','M7'])].groupby('method').declare.max().to_string());print('P4 K3 N2 tau=.15',z[z.id=='K3_P4_N2_T15_D3-3'][['method','coverage','declare','width','W']].to_string(index=False))
if __name__=='__main__':run()
