"""R3.1 CQ065 bounded fixed-binomial benchmark reference, synthetic only."""
from math import comb,isfinite
from functools import lru_cache
@lru_cache(maxsize=None)
def upper(n,k,p):
    if k>n:return 0.0
    return sum(comb(n,x)*p**x*(1-p)**(n-x) for x in range(max(0,k),n+1))
def design(p0,p1,alpha=.025,power=.8,limit=500,direction="higher"):
    if not all(isfinite(x) and 0<x<1 for x in (p0,p1,alpha,power)) or type(limit) is not int or not 1<=limit<=500 or direction not in ("higher","lower"):
        raise ValueError("invalid bounded design inputs")
    if direction=="lower":
        if p1>=p0:raise ValueError("wrong direction")
        x=design(1-p0,1-p1,alpha,power,limit,"higher")
        return dict(x,k=x["n"]-x["k"],direction=direction)
    if p1<=p0:raise ValueError("wrong direction")
    for n in range(1,limit+1):
        lo,hi=0,n+1
        while lo<hi:
            mid=(lo+hi)//2
            if upper(n,mid,p0)<=alpha:hi=mid
            else:lo=mid+1
        k=lo;a=upper(n,k,p0);b=upper(n,k,p1)
        if b>=power:return dict(n=n,k=k,alpha=a,power=b,direction=direction,release=False)
    raise ValueError("no feasible design within search bound")
def main():
    h=design(.8,.9);l=design(.2,.1,direction="lower")
    assert (h["n"],h["k"])==(107,94) and (l["n"],l["k"])==(107,13)
    assert abs(h["alpha"]-.023319145528521865)<1e-12
    assert abs(h["power"]-.8191082360429728)<1e-12
    drift=upper(107,94,.83)
    assert abs(drift-.110620963000986)<1e-12
    # Lower-is-better adverse rate benchmark .17 with old .20 rule mirrors drift.
    assert abs(upper(107,94,1-.17)-drift)<1e-12
    for fn in (lambda:design(.9,.8),lambda:design(.2,.3,direction="lower"),lambda:design(.8,.9,limit=106),lambda:design(.8,.9,alpha=0)):
        try:fn()
        except ValueError:pass
        else:raise AssertionError("invalid design accepted")
    # Joint co-primary power bounds with unspecified dependence.
    a,b=.82,.90
    assert abs(max(0,a+b-1)-.72)<1e-12 and min(a,b)==.82
    print("PASS fixed-binomial higher/lower, drift, bounded search and co-primary power bounds",h,l,drift)
if __name__=="__main__":main()
