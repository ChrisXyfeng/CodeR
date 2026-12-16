"""Synthetic aggregate arithmetic only. No clinical data or qualified estimators."""
from math import sqrt,isclose
from fractions import Fraction as Q
def eq(a,b):assert isclose(a,b,rel_tol=1e-12,abs_tol=1e-12),(a,b)
def meta(y,v):
    if len(y)!=len(v) or len(y)<2 or any(x<=0 for x in v):raise ValueError("invalid inputs")
    w=[1/x for x in v];sw=sum(w)
    m=sum(a*b for a,b in zip(y,w))/sw
    q=sum(b*(a-m)**2 for a,b in zip(y,w))
    c=sw-sum(x*x for x in w)/sw
    tau=max(0,(q-len(y)+1)/c)
    r=[1/(x+tau) for x in v];s=sum(r)
    mu=sum(a*b for a,b in zip(y,r))/s
    return m,q,tau,mu,1/s
m,q,tau,mu,vm=meta([-.6]*5+[0]*5,[.01]*10)
for x,z in zip((m,q,tau,mu,vm),(-.3,90,.09,-.3,.01)):eq(x,z)
ci=(mu-1.96*sqrt(vm),mu+1.96*sqrt(vm))
pi=(mu-1.96*sqrt(tau+vm),mu+1.96*sqrt(tau+vm))
assert ci[1]<0<pi[1]
# Known covariance, equally weighted two correlated estimates.
eq((.01+.01+2*.006)/4,.008)
eq((.01+.01)/4,.005)
# Log relative effects B/A and C/A; distinct independent trials.
ind=-.3-(-.1); var=.01+.04
eq(ind,-.2);eq(var,.05)
# Shared anchor example: same two contrasts, sampling covariance .006.
eq(.01+.04-2*.006,.038)
eq(.30-ind,.5)
def auc(p,y):
    if len(p)!=len(y) or any(x not in (0,1) for x in y):raise ValueError("binary")
    a=[z for z,t in zip(p,y) if t==1];b=[z for z,t in zip(p,y) if t==0]
    if not a or not b:raise ValueError("empty class")
    return sum(Q(1) if x>z else Q(1,2) if x==z else Q(0) for x in a for z in b)/(len(a)*len(b))
def score(p,y,t):
    if len(p)!=len(y) or not p or not 0<t<1 or any(not 0<=x<=1 for x in p):raise ValueError("invalid risk")
    n=len(y);brier=sum((x-z)**2 for x,z in zip(p,y))/n
    tp=sum(x>=t and z==1 for x,z in zip(p,y));fp=sum(x>=t and z==0 for x,z in zip(p,y))
    return sum(p)/n,brier,Q(tp,n)-Q(fp,n)*t/(1-t)
p=list(map(Q,[".1",".2",".4",".8"]));r=[x/2 for x in p];y=[0,0,1,1];t=Q(3,10)
assert auc(p,y)==auc(r,y)==1
assert auc([Q(1,2)]*4,y)==Q(1,2)
assert score(p,y,t)==(Q(3,8),Q(9,80),Q(1,2))
assert score(r,y,t)==(Q(3,16),Q(81,320),Q(1,4))
assert Q(1,2)-Q(1,2)*t/(1-t)==Q(2,7)
for f in (lambda:meta([1,2],[0,1]),lambda:auc([.1,.2],[1,1]),lambda:score(p,y,0)):
    try:f()
    except ValueError:pass
    else:raise AssertionError("invalid accepted")
print("PASS synthetic DL arithmetic, mean CI vs plug-in PI, covariance, indirect contrasts, AUC/Brier/net benefit")
print("CI:",ci,"PI:",pi)
