# CQ066 independent base R replay; submitted, not yet executed.
boundary <- function(n,a,b,p0=.8,gamma=.975) {
  x <- 0:n
  z <- x[pbeta(p0,a+x,b+n-x,lower.tail=FALSE)>gamma]
  if(length(z)) min(z) else n+1
}
upper <- function(n,k,p) pbinom(k-1,n,p,lower.tail=FALSE)
two_look <- function(n1,n2,a,b,p) {
  k1 <- boundary(n1,a,b); k2 <- boundary(n2,a,b)
  x <- if(k1>0) 0:min(k1-1,n1) else integer(0)
  e <- upper(n1,k1,p)
  c(oc=e+sum(dbinom(x,n1,p)*upper(n2-n1,k2-x,p)),expected_n=n1*e+n2*(1-e))
}
expected <- rbind(c(88,.025328753,.801821113,.037163090),c(87,.046912237,.876123207,.076680924),c(86,.080443721,.927427035,.142059999),c(83,.271188965,.989992721,.490185797))
got <- t(sapply(c(0,.25,.5,1),function(w){
  a <- 1+72*w; b <- 1+8*w; k <- boundary(100,a,b)
  c(k,upper(100,k,.8),upper(100,k,.9),unname(two_look(50,100,a,b,.8)[1]))
}))
stopifnot(max(abs(got-expected))<1e-8)
print(got)
cat("PASS CQ066 independent base R replay\n")
