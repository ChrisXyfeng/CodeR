# GR7 synthetic population arithmetic and oracle calibration stress test.
# No clinical data, fitted MAIC/STC, IV/RD/DiD estimator or learned calibration.
transport_example <- function() {
 p<-rep(.25,4);q<-c(.45,.05,.05,.45);x1<-c(0,0,1,1);x2<-c(0,1,0,1)
 m0<-c(.1,.2,.2,.3);delta<-c(.05,.05,.05,.25);w<-q/p
 c(source_rd=sum(p*delta),target_rd=sum(q*delta),
   marginal_only_rd=sum(p*delta),joint_weight_rd=sum(p*w*delta),
   source_x1=sum(p*x1),target_x1=sum(q*x1),source_x2=sum(p*x2),target_x2=sum(q*x2),
   source_control=sum(p*m0),target_control=sum(q*m0),
   target_control_shifted=sum(q*(m0+.1)),
   relative_ess=1/sum(p*w^2))
}
evalue_rr <- function(rr) {
 stopifnot(is.numeric(rr),length(rr)==1,is.finite(rr),rr>0)
 r<-max(rr,1/rr);r+sqrt(r*(r-1))
}
risk_bounds <- function(N,n,y,l=0,u=1) {
 stopifnot(all(is.finite(c(N,n,y,l,u))),N>0,0<=y,y<=n,n<=N,
   all(c(N,n,y)==floor(c(N,n,y))),0<=l,l<=u,u<=1)
 c((y+(N-n)*l)/N,(y+(N-n)*u)/N)
}
rd_bounds <- function(t,c) c(t[1]-c[2],t[2]-c[1])
oracle_reject <- function(b,center,nominal_se) {
 sd<-sqrt(.1^2+.05^2);z<-qnorm(.975)
 pnorm(center-z*nominal_se,mean=b,sd=sd)+pnorm(center+z*nominal_se,mean=b,sd=sd,lower.tail=FALSE)
}
self_test <- function() {
 near<-function(x,y)stopifnot(isTRUE(all.equal(unname(x),unname(y),tolerance=1e-10)))
 a<-transport_example()
 near(a,c(.1,.14,.1,.14,.5,.5,.5,.5,.2,.2,.3,1/1.64))
 near(.08/(.7-.3),.2);near((.08+.04)/(.7-.3),.3)
 near(.15-.10,.05)
 near((.35-.20)-(.15-.10),.10);near((.35-.20)-.10,.05)
 near(evalue_rr(2),2+sqrt(2));near(evalue_rr(.5),2+sqrt(2))
 near(evalue_rr(1.2),1.2+sqrt(.24))
 near(rd_bounds(risk_bounds(100,80,16),risk_bounds(100,90,27)),c(-.21,.09))
 near(rd_bounds(risk_bounds(100,80,16,.1,.4),risk_bounds(100,90,27,.1,.4)),c(-.13,-.04))
 expect<-c(.19933048280034416,.05,.8238802495084763,.432157627594563)
 se<-sqrt(.0125)
 obs<-c(oracle_reject(.1,0,.1),oracle_reject(.1,.1,se),oracle_reject(.3,0,.1),oracle_reject(.3,.1,se))
 near(obs,expect)
 set.seed(7040)
 n<-100000L;z<-qnorm(.975)
 sim<-unlist(lapply(c(.1,.3),function(b){
   y<-rnorm(n,b,se);c(mean(abs(y)>.1*z),mean(abs(y-.1)>se*z))
 }))
 stopifnot(all(abs(sim-expect)<.006))
 print(a);print(data.frame(cell=c("matched_uncalibrated","matched_oracle","mismatched_uncalibrated","mismatched_oracle"),exact=expect,simulated=sim,n=n))
 cat("PASS GR7 population examples and 200000 synthetic null estimates, oracle parameters only; no project execution or estimator qualification\n")
}
if(sys.nframe()==0L)self_test()
