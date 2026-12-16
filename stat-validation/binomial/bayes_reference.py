"""CQ066 bounded integer-shape beta-binomial OC; synthetic, not a clinical design."""
from math import comb
from functools import lru_cache

@lru_cache(maxsize=None)
def upper(n,k,p):
    return sum(comb(n,j)*p**j*(1-p)**(n-j) for j in range(max(k,0),n+1))

@lru_cache(maxsize=None)
def posterior(n,x,a,b,p0):
    # P(Beta(A,B)>p0) = P(Bin(A+B-1,p0)<=A-1).
    A=a+x; B=b+n-x
    return sum(comb(A+B-1,j)*p0**j*(1-p0)**(A+B-1-j) for j in range(A))

def boundary(n,a,b,p0=.8,gamma=.975):
    if not (type(n) is int and 1<=n<=200 and all(type(z) is int and 1<=z<=100 for z in (a,b)) and 0<p0<1 and 0<gamma<1):
        raise ValueError('outside validated bounds')
    return next((x for x in range(n+1) if posterior(n,x,a,b,p0)>gamma),n+1)

def fixed(n,a,b,p,p0=.8,gamma=.975):
    return upper(n,boundary(n,a,b,p0,gamma),p)

def two_look(n1,n2,a,b,p,p0=.8,gamma=.975):
    if not (type(n1) is int and type(n2) is int and 1<=n1<n2<=200):raise ValueError('invalid looks')
    k1=boundary(n1,a,b,p0,gamma);k2=boundary(n2,a,b,p0,gamma)
    early=upper(n1,k1,p)
    late=sum(comb(n1,x)*p**x*(1-p)**(n1-x)*upper(n2-n1,k2-x,p) for x in range(min(k1,n1+1)))
    return early+late,n1*early+n2*(1-early)

def main():
    for w in (0,0.25,0.5,1):
        a=1+int(w*72);b=1+int(w*8)
        k=boundary(100,a,b)
        alpha=fixed(100,a,b,.8);power=fixed(100,a,b,.9)
        repeated,expected_n=two_look(50,100,a,b,.8)
        print(f'w={w:g},a={a},b={b},k={k},alpha={alpha:.9f},power={power:.9f},two_look_alpha={repeated:.9f},expected_n_null={expected_n:.6f}')
        assert repeated>=alpha-1e-12
    assert boundary(100,1,1)>boundary(100,73,9)
    assert fixed(100,73,9,.8)>fixed(100,1,1,.8)
    for f in (lambda:boundary(0,1,1),lambda:boundary(100,1,0),lambda:two_look(100,50,1,1,.8)):
        try:f()
        except ValueError:pass
        else:raise AssertionError('invalid input accepted')
    print('PASS CQ066 fixed and two-look exact integer beta-binomial synthetic reference')

if __name__=='__main__':main()
