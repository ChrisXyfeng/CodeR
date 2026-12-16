# Independent base R replay; generic fixed inputs only.
eq <- function(a,b) stopifnot(isTRUE(all.equal(a,b,tolerance=1e-12)))
y <- rep(c(-.6,0),each=5); v <- rep(.01,10); w <- 1/v
m <- weighted.mean(y,w); q <- sum(w*(y-m)^2)
tau <- max(0,(q-length(y)+1)/(sum(w)-sum(w^2)/sum(w)))
r <- 1/(v+tau); mu <- weighted.mean(y,r); vm <- 1/sum(r)
eq(c(m,q,tau,mu,vm),c(-.3,90,.09,-.3,.01))
ci <- mu+c(-1,1)*1.96*sqrt(vm); pi <- mu+c(-1,1)*1.96*sqrt(vm+tau)
stopifnot(ci[2]<0,pi[2]>0)
eq(sum(matrix(c(.01,.006,.006,.01),2))/4,.008)
eq(sum(diag(c(.01,.01)))/4,.005)
eq(c(-.3+.1,.01+.04,.01+.04-2*.006,.30-(-.2)),c(-.2,.05,.038,.5))
p <- c(.1,.2,.4,.8); y <- c(0,0,1,1); t <- .3
auc <- function(p) {
  a <- outer(p[y==1],p[y==0],'-')
  mean((a>0)+.5*(a==0))
}
score <- function(p) c(mean(p),mean((p-y)^2),mean(p>=t & y==1)-mean(p>=t & y==0)*t/(1-t))
eq(c(auc(p),auc(p/2),auc(rep(.5,4))),c(1,1,.5))
eq(score(p),c(.375,.1125,.5));eq(score(p/2),c(.1875,.253125,.25))
eq(.5-.5*t/(1-t),2/7)
cat("PASS independent base R synthesis and prediction arithmetic\n")
