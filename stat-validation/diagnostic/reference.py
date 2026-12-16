"""Synthetic arithmetic only; no real diagnostic data or clinical thresholds."""
from fractions import Fraction as Q
def div(a,b):
    if b<=0:raise ValueError("empty denominator")
    return Q(a,b)
def accuracy(tp,fn,fp,tn):
    if any(type(x) is not int or x<0 for x in (tp,fn,fp,tn)):raise ValueError("counts")
    return div(tp,tp+fn),div(tn,tn+fp)
def ppv(se,sp,prev):
    return se*prev/(se*prev+(1-sp)*(1-prev))
def weighted(rows):
    # counts (positive disease, negative disease) by index-test result and known verification probability
    tp,fp,fn,tn=[Q(0)]*4
    for positive,d,n,p in rows:
        if not 0<p<=1:raise ValueError("verification positivity")
        if positive:tp+=d/p;fp+=n/p
        else:fn+=d/p;tn+=n/p
    return tp/(tp+fn),tn/(tn+fp)
assert accuracy(90,10,90,810)==(Q(9,10),Q(9,10))
assert ppv(Q(9,10),Q(9,10),Q(1,10))==Q(1,2)
assert ppv(Q(9,10),Q(9,10),Q(1,100))==Q(1,12)
# Verify all positives, randomly verify 1/10 of negatives (exact synthetic cell counts).
assert accuracy(90,1,90,81)==(Q(90,91),Q(9,19))
assert weighted([(True,90,90,Q(1)),(False,1,81,Q(1,10))])==(Q(9,10),Q(9,10))
# Same stratum performance, changed population mix masks subgroup degradation.
old=(Q(95,100),Q(75,100));new=(Q(95,100),Q(60,100))
assert (old[0]+old[1])/2==Q(85,100)
assert Q(9,10)*new[0]+Q(1,10)*new[1]==Q(915,1000)
assert (new[0]+new[1])/2==Q(775,1000)
# Conditional on determinate output vs all diseased with no-result treated as failure.
assert div(90,100)==Q(9,10) and div(90,120)==Q(3,4)
for f in (lambda:accuracy(0,0,1,2),lambda:weighted([(True,1,1,Q(0))])):
    try:f()
    except ValueError:pass
    else:raise AssertionError("invalid input accepted")
print("PASS synthetic diagnostic denominators, verification weighting, prevalence and subgroup composition")
