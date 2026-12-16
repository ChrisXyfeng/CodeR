"""Generic fixed-count and exact two-look examples. No clinical data."""
from fractions import Fraction as Q
from math import comb
def tail(n,k):
    return Q(sum(comb(n,x) for x in range(max(k,0),n+1)),2**n)
def two_look(n1,k1,n2,k2):
    if not 0<n1<n2 or not 0<=k1<=n1+1 or not 0<=k2<=n2+1:raise ValueError("invalid boundaries")
    return tail(n1,k1)+sum(Q(comb(n1,x),2**n1)*tail(n2-n1,k2-x) for x in range(min(k1,n1+1)))
def boundary(n,alpha):
    return next(k for k in range(n+2) if tail(n,k)<=alpha)
# Incident user vs selected event-free survivors: different target/risk period.
assert Q(10+9,100)==Q(19,100) and Q(9,90)==Q(1,10)
# SCCS simplified equal risk-time fractions per case and one event per person.
# 40 events in risk time (1/4), 60 in reference time (3/4).
assert Q(40,60)*Q(3,1)==2
# One-to-one matched case-crossover, discordant pairs only.
assert Q(30,10)==3
# Repeated fixed nominal alpha on cumulative Bernoulli counts under p=.5.
k1=boundary(20,Q(1,20));k2=boundary(40,Q(1,20))
assert (k1,k2)==(15,26)
a=two_look(20,k1,40,k2)
assert a>Q(1,20)
b1=boundary(20,Q(1,40));b2=boundary(40,Q(1,40))
b=two_look(20,b1,40,b2)
assert (b1,b2)==(15,27) and b<=Q(1,20)
assert abs(float(a)-.05124256630188029)<1e-12
assert abs(float(b)-.033515843975692405)<1e-12
# Independent exact path count across both disjoint 20-unit blocks.
def oracle(k1,k2):
    return Q(sum(comb(20,x)*comb(20,y) for x in range(21) for y in range(21) if x>=k1 or x+y>=k2),2**40)
assert oracle(k1,k2)==a and oracle(b1,b2)==b
print("PASS synthetic safety design arithmetic; two-look null rejection:",float(a),float(b))
