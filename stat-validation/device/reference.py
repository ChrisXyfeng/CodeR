"""Generic synthetic arithmetic; no patient observations."""
from fractions import Fraction as Q
def bounds(n,observed,events):
    if not all(type(v) is int for v in (n,observed,events)) or not 0<=events<=observed<=n or n<=0:raise ValueError("invalid counts")
    return Q(events,n),Q(events+n-observed,n)
def risk(rows):
    return sum(Q(e,n)*w for e,n,w in rows)
def cif(rows):
    s=Q(1); f=Q(0); km=Q(1)
    for n,a,b in rows:
        if not 0<=a+b<=n or n<=0:raise ValueError("risk set")
        f+=s*Q(a,n);s*=1-Q(a+b,n);km*=1-Q(a,n)
    return f,1-km
assert bounds(100,80,8)==(Q(8,100),Q(28,100))
assert risk([(16,80,Q(4,5)),(1,20,Q(1,5))])==Q(17,100)
assert risk([(6,20,Q(1,5)),(8,80,Q(4,5))])==Q(14,100)
assert risk([(16,80,Q(1,2)),(1,20,Q(1,2))])==Q(1,8)
assert risk([(6,20,Q(1,2)),(8,80,Q(1,2))])==Q(1,5)
assert cif([(100,10,30),(60,12,6)])==(Q(22,100),Q(28,100))
assert cif([(100,10,0),(90,18,0)])==(Q(28,100),Q(28,100))
try:bounds(100,80,81)
except ValueError:pass
else:raise AssertionError("invalid counts accepted")
print("PASS synthetic bounds, standardization reversal, competing-risk CIF and net risk")
