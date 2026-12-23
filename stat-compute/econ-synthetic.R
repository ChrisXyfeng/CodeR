# Public synthetic-only economic evaluation checks, original base-R arithmetic.
# Arbitrary units; no project facts, clinical records, credentials, or estimands.
options(warn=2)
near <- function(x,y,tol=1e-8) stopifnot(length(x)==length(y),all(is.finite(x)),max(abs(x-y))<=tol)
results <- list()
# Incremental frontier: strict D and extended A/B; opposite signs with same negative ratio.
cst <- c(100,180,200,260,280); q <- c(1,1.5,1.8,2.5,2.1)
n0 <- cst[1]; q0 <- q[1]
stopifnot(cst[5]>cst[4],q[5]<q[4])
stopifnot((cst[2]-cst[1])/(q[2]-q[1])>(cst[3]-cst[2])/(q[3]-q[2]))
stopifnot((cst[3]-cst[1])/(q[3]-q[1])>(cst[4]-cst[3])/(q[4]-q[3]))
near((cst[4]-n0)/(q[4]-q0),160/1.5)
near(150*(q[4]-q0)-(cst[4]-n0),65)
stopifnot(which.max(100*q-cst)==1,which.max(150*q-cst)==4)
results$frontier <- c(icer=160/1.5,inmb=65)
# Time-dependent Markov row distribution and cycle rewards.
P1<-matrix(c(.8,.15,.05,0,.75,.25,0,0,1),3,byrow=TRUE)
P2<-matrix(c(.78,.13,.09,0,.7,.3,0,0,1),3,byrow=TRUE)
x<-c(1,0,0); tr<-rbind(x); cu<-0; qu<-0
for(k in 1:3){
 P<-if(k==1)P1 else P2; stopifnot(all(P>=0));near(rowSums(P),rep(1,3))
 y<-as.vector(x%*%P);near(sum(y),1);stopifnot(y[3]>=x[3])
 mid<-(x+y)/2; cu<-cu+sum(mid*c(1000,3500,0))/1.035^(k-.5);qu<-qu+sum(mid*c(.85,.45,0))/1.035^(k-.5)
 x<-y;tr<-rbind(tr,x)
}
near(tr[3,],c(.624,.209,.167));results$markov<-list(trace=tr,cost=cu,qaly=qu)
# Generator exp via uniformization. Multiple competing rates, absorbing.
Q<-matrix(c(-1.3,.8,.5,0,0,0,0,0,0),3,byrow=TRUE)
rate<-1.3; B<-diag(3)+Q/rate; P<-matrix(0,3,3);term<-diag(3)
for(k in 0:60){ if(k>0)term<-term%*%B; P<-P+dpois(k,rate)*term }
near(P[1,],c(exp(-1.3),.8/1.3*(1-exp(-1.3)),.5/1.3*(1-exp(-1.3))))
stopifnot(exp(-1.3)+1-exp(-.8)+1-exp(-.5)>1)
results$competing<-P[1,]
# PSM integral (same independent exponential toy).
os<-function(t)exp(-.12*t);pfs<-function(t)exp(-.35*t)
tt<-seq(0,5,length.out=101);stopifnot(all(os(tt)>=pfs(tt)))
cost<-integrate(function(t)(1000*pfs(t)+3000*(os(t)-pfs(t)))/1.035^t,0,5)$value
qaly<-integrate(function(t)(.85*pfs(t)+.45*(os(t)-pfs(t)))/1.035^t,0,5)$value
results$psm<-c(cost=cost,qaly=qaly)
# Finite-state value of information. No posterior simulation required.
nb<-cbind(0,c(-100,-50,60,170),c(-30,90,-60,80)); p<-rep(.25,4)
v0<-max(colSums(nb*p));vp<-sum(apply(nb,1,max)*p)
vpart<-max(colSums(nb[1:2,]*.25))+max(colSums(nb[3:4,]*.25))
L<-cbind(c(.8,.8,.2,.2),c(.2,.2,.8,.8))
vs<-sum(sapply(1:2,function(i)max(colSums(nb*(p*L[,i])))))
stopifnot(vp>=vpart,vpart>=vs,vs>=v0)
results$voi<-c(EVPI=vp-v0,EVPPI=vpart-v0,EVSI=vs-v0,ENBS=(vs-v0)*2000-10000-500)
# Annual dynamic population, one-time eligibility and payment obligations.
f<-function(up){
 n<-1000; alive<-0; cash<-rep(0,6); treated<-0
 for(k in 1:4){
  if(k>1)n<-n*.9+100
  m<-n*c(.1,.2,.3,.3)[k];n<-n-m;treated<-treated+m;alive<-alive*.9+m
  if(up) cash[k]<-cash[k]+m*10000 else cash[k:(k+2)]<-cash[k:(k+2)]+m*10000/3
 }
 near(sum(cash),treated*10000,1e-7);cash
}
up<-f(TRUE);inst<-f(FALSE);near(sum(up),sum(inst),1e-7);stopifnot(sum(inst[5:6])>0)
results$budget<-list(upfront=up,instalment=inst)
# Calibrated survival curves at one point not necessarily predictive.
a<-function(t).8^t;b<-function(t)(.9^t+.7^t)/2
near(c(a(1),b(1)),c(.8,.8));stopifnot(abs(a(5)-.36)>.025,abs(b(5)-.36)<.025)
results$calibration<-c(a5=a(5),b5=b(5))
dir.create("stat-compute/out",recursive=TRUE,showWarnings=FALSE)
dput(results,file="stat-compute/out/econ-synthetic-results.R")
print(results)
cat("ECON_SYNTHETIC 7 groups PASS; predictive failure negative example expected\n")
print(sessionInfo())
