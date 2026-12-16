# Standalone generic synthetic numerical reference; not a clinical estimator qualification.
set.seed(26117)
w <- c(.45,.55)
e <- c(.35,.65)
q0 <- c(.12,.48); q1 <- c(.32,.68)
r0 <- c(.85,.55); r1 <- c(.62,.91)
truth <- sum(w*(q1-q0))
exact <- function(m0,m1,e1,pi0,pi1){
  psi <- function(a,m,ep,rp,q,r) sum(w*(m+ep*r/(if(a==1)e1 else 1-e1)/rp*(q-m)))
  psi(1,m1,e,r1*0+pi1,q1,r1)-psi(0,m0,1-e,r0*0+pi0,q0,r0)
}
stopifnot(abs(exact(q0,q1,c(.5,.5),c(.7,.7),c(.7,.7))-truth)<1e-12)
stopifnot(abs(exact(c(.2,.2),c(.4,.4),e,r0,r1)-truth)<1e-12)
stopifnot(abs(exact(c(.2,.2),c(.4,.4),c(.5,.5),c(.7,.7),c(.7,.7))-truth)>1e-4)
score <- function(a,x,A,R,Y,m,ep,rp) {
  stopifnot(all(is.finite(ep)),all(is.finite(rp)),all(ep>0),all(rp>0))
  v<-m[x]; use<-which(A==a & R==1L)
  stopifnot(all(is.finite(Y[use])))
  v[use]<-v[use]+(Y[use]-m[x[use]])/(ep[x[use]]*rp[x[use]])
  v
}
stopifnot(inherits(try(score(1,1,1,1,1,c(.2,.2),c(0,.5),r1),silent=TRUE),"try-error"))
B <- 1200L; n <- 1800L
out <- replicate(B,{
 x<-sample.int(2,n,TRUE,w); A<-rbinom(n,1,e[x]); Y<-rbinom(n,1,ifelse(A==1,q1[x],q0[x]))
 R<-rbinom(n,1,ifelse(A==1,r1[x],r0[x])); Y[R==0]<-NA
 s1<-score(1,x,A,R,Y,q1,e,r1); s0<-score(0,x,A,R,Y,q0,1-e,r0)
 d<-s1-s0; est<-mean(d); se<-sd(d)/sqrt(n)
 c(est=est,se=se,covered=as.numeric(abs(est-truth)<=qnorm(.975)*se))
})
stopifnot(abs(mean(out[1,])-truth)<.01,mean(out[3,])>.90,mean(out[3,])<.98)
cat(sprintf("known-nuisance MAR truth %.6f mean %.6f coverage %.4f; %d synthetic replicates\n",truth,mean(out[1,]),mean(out[3,]),B))
# Generic conjunction test: marginal intervals must all fit, not just difference.
decision <- function(d, s, margin) all(abs(d)+qnorm(.975)*s < margin)
stopifnot(decision(c(.01,.01,0),c(.01,.01,.015),rep(.08,3)))
stopifnot(!decision(c(.15,.15,0),c(.01,.01,.015),rep(.08,3)))
stopifnot(!decision(c(0,0,0),c(.01,.01,.08),rep(.08,3)))
cat("exact DR branches, zero support failure, unknown outcomes and conjunction checks PASS\n")
cat(R.version.string,"\n")
