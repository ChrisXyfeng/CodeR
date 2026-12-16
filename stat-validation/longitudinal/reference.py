"""Generic two-time binary population arithmetic, not a fitted clinical model."""
from fractions import Fraction as Q
from itertools import product

def p_l(a):return Q(3,4) if a==0 else Q(1,4)
def p_a(l):return Q(4,5) if l else Q(1,5)
def p_y(a,l,b):return Q(1,10)+Q(3,10)*l-Q(1,20)*(a+b)
def bern(x,p):return p if x else 1-p
rows=[(a,l,b,Q(1,2)*bern(l,p_l(a))*bern(b,p_a(l)),p_y(a,l,b)) for a,l,b in product(range(2),repeat=3)]
assert sum(r[3] for r in rows)==1
def g(a,b):return sum(bern(l,p_l(a))*p_y(a,l,b) for l in range(2))
def ipw(a,b):
    r=[(p/(Q(1,2)*bern(b,p_a(l))),y) for x,l,z,p,y in rows if (x,z)==(a,b)]
    assert sum(w for w,y in r)==1
    return sum(w*y for w,y in r)
def naive(a,b):
    r=[(p,y) for x,l,z,p,y in rows if (x,z)==(a,b)]
    return sum(p*y for p,y in r)/sum(p for p,y in r)
for a,b in product(range(2),repeat=2):assert ipw(a,b)==g(a,b)
assert (g(0,0),g(1,1))==(Q(13,40),Q(3,40))
assert (naive(0,0),naive(1,1))==(Q(8,35),Q(6,35))
# Two strategy clones share 10 early deaths, 90 survivors, half adhere at decision.
assert (Q(10,100)+Q(90,100)*Q(9,45),Q(10,100)+Q(90,100)*Q(18,45))==(Q(28,100),Q(46,100))
# Supported 80% of target, RD=-.15, unknown stratum RD in [-1,1].
assert (Q(4,5)*Q(-15,100)-Q(1,5),Q(4,5)*Q(-15,100)+Q(1,5))==(Q(-32,100),Q(8,100))
# Constant RR, different baseline risks and absolute effects.
assert tuple(p*Q(3,4)-p for p in (Q(1,10),Q(4,10)))==(Q(-25,1000),Q(-1,10))
print("PASS exact two-time g-formula/IPW, delayed-decision survival, support bounds, and scale dependence")
