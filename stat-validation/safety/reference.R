# Independent base R replay, fixed synthetic arithmetic only.
eq <- function(a,b) stopifnot(isTRUE(all.equal(a,b,tolerance=1e-12)))
eq(c((10+9)/100,9/90),c(.19,.10))
eq((40/.25)/(60/.75),2)
eq(30/10,3)
boundary <- function(n,alpha) {
  k <- 0:(n+1)
  min(k[pbinom(k-1,n,.5,lower.tail=FALSE)<=alpha])
}
oracle <- function(k1,k2) {
  z <- expand.grid(x=0:20,y=0:20)
  sum(dbinom(z$x,20,.5)*dbinom(z$y,20,.5)*(z$x>=k1 | z$x+z$y>=k2))
}
eq(c(boundary(20,.05),boundary(40,.05)),c(15,26))
eq(c(boundary(20,.025),boundary(40,.025)),c(15,27))
eq(c(oracle(15,26),oracle(15,27)),c(.05124256630188029,.033515843975692405))
stopifnot(oracle(15,26)>.05,oracle(15,27)<=.05)
cat("PASS independent base R safety arithmetic and two-look path enumeration\n")
