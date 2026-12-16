"""Independent SciPy replay of the bounded CQ066 reference."""
from scipy import __version__ as scipy_version
from scipy.stats import beta, binom
import bayes_reference as r

for w in (0,.25,.5,1):
    a=1+int(w*72);b=1+int(w*8)
    for n in (50,100):
        for x in range(n+1):
            assert abs(r.posterior(n,x,a,b,.8)-beta.sf(.8,a+x,b+n-x))<1e-12
    k1=r.boundary(50,a,b);k2=r.boundary(100,a,b)
    for p in (.7,.8,.9):
        assert abs(r.fixed(100,a,b,p)-binom.sf(k2-1,100,p))<1e-12
        v=binom.sf(k1-1,50,p)+sum(binom.pmf(x,50,p)*binom.sf(k2-x-1,50,p) for x in range(min(k1,51)))
        assert abs(r.two_look(50,100,a,b,p)[0]-v)<1e-12
print(f'PASS independent SciPy {scipy_version} posterior and OC replay')
