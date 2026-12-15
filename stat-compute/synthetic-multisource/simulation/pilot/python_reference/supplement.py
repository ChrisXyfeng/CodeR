"""Independent Python replication of main scenarios and post-lock secondary benchmarks.
Run beside pilot.py and scenarios.csv. Seed 2026121503. No tuning of primary methods.
"""
import numpy as np
import pandas as pd
from scipy.stats import norm, beta
from scipy.special import ndtr
from pilot import P,N,params,coef,weights,project,fit
from pathlib import Path
A=.05; C=.15

def cp_box(count,n,cs,ts,B,D):
    # Sidak allocation is exact/conservative for independent primitive binomial groups.
    ids=[0]+cs+ts; err=1-(1-A)**(1/len(ids)); l=np.zeros_like(count,float); u=np.ones_like(l)
    for j in ids:
        x=count[:,j]; a=x>0;b=x<n[j]
        l[a,j]=beta.ppf(err/2,x[a],n[j]-x[a]+1)
        u[b,j]=beta.ppf(1-err/2,x[b]+1,n[j]-x[b])
    lo,hi=project(l,u,cs,ts,B,D)
    return lo,hi,lo

def honest(y,n,h,B):
    # Normal plug-in calibration: fixed weights, bounded bias; NOT a finite-sample guarantee.
    q=y@h; se=np.sqrt((y*(1-y)/n)@(h*h)); lo=np.zeros_like(se);hi=B+norm.ppf(1-A/2)*se
    # Solve P(|Z+B/se|<=H/se)=.95, with zero-SE rows handled by H=B.
    pos=se>0
    for _ in range(36):
        mid=(lo+hi)/2; prob=np.ones_like(se)
        prob[pos]=ndtr((mid[pos]-B)/se[pos])+ndtr((mid[pos]+B)/se[pos])-1
        prob[~pos]=(mid[~pos]>=B)
        lo=np.where(prob<1-A,mid,lo);hi=np.where(prob<1-A,hi,mid)
    H=np.where(pos,hi,B)
    return q-H,q+H,q-norm.ppf(1-A)*se-B

def contrast_intersection(y,n,cs,ts,B,D,normal):
    # Simultaneous intervals for q_j0 and q_j1, each enlarged by its own bias bound.
    # Separate one-sided family calibration; abstain if 2-sided set is empty.
    hs=[];bs=[]
    for j,c in enumerate(cs):
        h=np.zeros(6);h[0]=1;h[c]=-1;hs.append(h);bs.append(B[j])
        if j<len(ts):
            h=np.zeros(6);h[ts[j]]=1;h[c]=-1;hs.append(h);bs.append(D[j])
    hs=np.array(hs);bs=np.array(bs);m=len(bs);q=y@hs.T
    if normal:
        sd=np.sqrt((y*(1-y)/n)@(hs*hs).T)
        h2=norm.ppf(1-A/(2*m))*sd+bs;h1=norm.ppf(1-A/m)*sd+bs
    else:
        S=(hs*hs)@(1/n);h2=np.sqrt(S*np.log(2*m/A)/2)+bs;h1=np.sqrt(S*np.log(m/A)/2)+bs
    lo=(q-h2).max(axis=1);hi=(q+h2).min(axis=1);L=(q-h1).max(axis=1);ok=lo<=hi+1e-12
    return np.where(ok,lo,np.nan),np.where(ok,np.maximum(lo,hi),np.nan),np.where(ok,L,np.nan)

def run():
    rng=np.random.default_rng(2026121503);cfg=pd.read_csv('scenarios.csv');rows=[]
    for s in cfg[cfg.phase=='main'].itertuples():
        n=np.array(N[s.size-1]);b0,b1,b20,b21,b30=P[s.profile-1];t=s.tau;theta=np.array([.6,.6+b1,.6-t+b0,.6+b21,.6-t+b20,.6-t+b30]);cs,ts,B,D,p=params(s.k,[s.D1,s.D2]);R=s.confirm_R
        count=rng.binomial(n,theta,size=(R,6));y=count/n
        ans={m:v[:3] for m,v in fit(count,n,s.k,[s.D1,s.D2],t).items()}
        # Primary reference uses its original historical threshold logic; exact equality correction in R applies to M3 only.
        ans['S1_Sidak_mask']=cp_box(count,n,cs,[],B,np.array([]));ans['S2_Sidak_reveal']=cp_box(count,n,cs,ts,B,D)
        for label,x in [('S3_Normal_mask',np.zeros(len(ts))),('S4_Normal_full',p[:len(ts)]),('S5_Normal_M4',weights(n,cs,ts,B,D,p,'robust'))]:
            h=coef(x,cs,ts,p);bb=p@B+x@(D-B[:len(ts)]);ans[label]=honest(y,n,h,bb)
        ans['S6_Hoeffding_intersection']=contrast_intersection(y,n,cs,ts,B,D,False)
        ans['S7_Normal_intersection']=contrast_intersection(y,n,cs,ts,B,D,True)
        for m,(lo,hi,L) in ans.items():
            ok=np.isfinite(lo)&np.isfinite(hi);cov=ok&(lo<=t+1e-12)&(hi>=t-1e-12);decl=np.isfinite(L)&(L>C)
            rows.append(dict(id=s.id,k=s.k,tau=t,valid0=s.valid0,valid1=s.valid1,R=R,method=m,coverage=cov.mean(),declare=decl.mean(),width=np.mean((hi-lo)[ok]) if ok.any() else np.nan,empty=(~ok).mean()))
    z=pd.DataFrame(rows);z.to_csv('secondary_summary.csv',index=False)
    v=z[z.valid1];over=v.groupby('method').agg(min_coverage=('coverage','min'),width=('width','mean'),max_empty=('empty','max'));over['max_null_declaration']=v[v.tau<=.15].groupby('method').declare.max();over['mean_power']=v[v.tau==.25].groupby('method').declare.mean();over.to_csv('secondary_overview.csv');print(over.to_string());print('rows',len(z),'replicates',z[z.method=='M4'].R.sum())
if __name__=='__main__':run()
