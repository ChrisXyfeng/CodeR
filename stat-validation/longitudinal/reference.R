# Independent base R replay on generic synthetic probabilities.
eq <- function(a,b) stopifnot(isTRUE(all.equal(a,b,tolerance=1e-12)))
d <- expand.grid(a=0:1,l=0:1,b=0:1)
d$pl <- ifelse(d$a==0,.75,.25)
d$pb <- ifelse(d$l==1,.8,.2)
d$p <- .5*dbinom(d$l,1,d$pl)*dbinom(d$b,1,d$pb)
d$y <- .1+.3*d$l-.05*(d$a+d$b)
eq(sum(d$p),1)
for(aa in 0:1) for(bb in 0:1) {
  z <- d[d$a==aa & d$b==bb, , drop=FALSE]
  w <- z$p/(.5*dbinom(z$b,1,z$pb))
  eq(sum(w),1);eq(sum(w*z$y),sum(dbinom(z$l,1,z$pl)*z$y))
}
g <- function(a,b) sum(dbinom(0:1,1,ifelse(a==0,.75,.25))*(.1+.3*(0:1)-.05*(a+b)))
eq(c(g(0,0),g(1,1)),c(.325,.075))
naive <- function(aa,bb) {z <- d[d$a==aa & d$b==bb, , drop=FALSE];sum(z$p*z$y)/sum(z$p)}
eq(c(naive(0,0),naive(1,1)),c(8/35,6/35))
eq(.1+.9*c(9,18)/45,c(.28,.46))
eq(.8*(-.15)+.2*c(-1,1),c(-.32,.08))
eq(c(.1,.4)*(.75-1),c(-.025,-.1))
cat("PASS independent base R longitudinal synthetic replay\n")
