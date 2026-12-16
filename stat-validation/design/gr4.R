# GR4 bounded exact operating characteristics, known-variance normal means.
# Not Bayesian borrowing, an adaptive method, a sample-size recommendation or project execution.
normal_oc <- function(w, drift, effect) {
  stopifnot(is.numeric(w),length(w)==1,is.finite(w),0<=w,w<=1,
    is.numeric(drift),length(drift)==1,is.finite(drift),is.numeric(effect),length(effect)==1,is.finite(effect))
  v<-1/60+(1-w)^2/30+w^2/120
  c(se=sqrt(v), bias=-w*drift, success=pnorm(qnorm(.975)-(effect-w*drift)/sqrt(v),lower.tail=FALSE))
}
self_test <- function() {
 near<-function(x,y)stopifnot(isTRUE(all.equal(unname(x),unname(y),tolerance=1e-10)))
 out<-expand.grid(effect=c(0,.4),drift=c(-.3,0,.3),w=c(0,.5))
 out$success<-mapply(function(w,drift,effect)normal_oc(w,drift,effect)["success"],out$w,out$drift,out$effect)
 near(out$success,c(rep(c(.025,.43206879274614873),3),.1472044840438358,.9165258054018683,.025,.6810405447157326,.0020431001333107712,.3296590105299001))
 near(normal_oc(.5,-.3,0)["se"],.16457014715109583)
 near(1-.95^2,.0975)
 near(.9*.2+.05*.8-(.6*.2+.05*.8),.06)
 near(.2-.1,.1)
 print(out)
 cat("PASS GR4 known-variance normal OC and synthetic multiplicity, measurement and drift examples\n")
}
if(sys.nframe()==0L)self_test()
