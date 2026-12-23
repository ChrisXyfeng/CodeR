# Synthetic deterministic software contract tests. No project data, no method ranking.
local({
  stopifnot(requireNamespace("survival",quietly=TRUE))
  library(survival)
  eq<-function(a,b,t=1e-7)stopifnot(length(a)==length(b),all(abs(a-b)<=t))
  # Binomial GLM vs exact table odds ratio, not a marginal-vs-conditional comparison.
  a<-data.frame(arm=c(0,1),events=c(20,40),n=c(100,100))
  f<-glm(cbind(events,n-events)~arm,family=binomial(),data=a)
  o<-exp(coef(f)[2]);eq(unname(o),8/3)
  # 4 persons with competing event before event of interest; AJ is probability of transition.
  d<-data.frame(t=1:4,status=c(2,1,0,1))
  ms<-survfit(Surv(t,factor(status,levels=0:2,labels=c("censor","event","competing")))~1,data=d)
  i<-match(2,ms$time); col<-match("event",ms$states)
  aj<-ms$pstate[i,col];eq(aj,.25)
  kmwrong<-survfit(Surv(t,status==1)~1,data=d);naive<-1-kmwrong$surv[match(2,kmwrong$time)];eq(naive,1/3)
  kmall<-survfit(Surv(t,status!=0)~1,data=d);eq(kmall$surv[match(2,kmall$time)],.5)
  rmst<-1+kmall$surv[match(1,kmall$time)]+kmall$surv[match(2,kmall$time)];eq(rmst,2.25)
  # No ties and simple risk sets: independently solve partial likelihood by score.
  z<-data.frame(t=1:6,e=c(1,1,1,0,1,0),arm=c(0,1,1,0,0,1))
  fit<-coxph(Surv(t,e)~arm,data=z,ties="efron")
  U<-function(b)sum(sapply(which(z$e==1),function(i){risk<-z$arm[z$t>=z$t[i]];z$arm[i]-sum(risk*exp(b*risk))/sum(exp(b*risk))}))
  root<-uniroot(U,c(-10,10),tol=1e-12)$root;eq(unname(coef(fit)),root)
  # One separation table has no finite MLE: likelihood increases toward coefficient infinity.
  ll<-function(b)20*plogis(b,log.p=TRUE);stopifnot(ll(5)>ll(1),ll(10)>ll(5))
  cat(sprintf("SMS_PKG|glm_OR|%.15g\n",o))
  cat(sprintf("SMS_PKG|AJ_CIF2|%.15g\n",aj))
  cat(sprintf("SMS_PKG|naive_1KM2|%.15g\n",naive))
  cat(sprintf("SMS_PKG|RMST_all3|%.15g\n",rmst))
  cat(sprintf("SMS_PKG|Cox_beta|%.15g\n",coef(fit)))
  cat("SMS_PKG_VERSION|survival|",as.character(packageVersion("survival")),"\n",sep="")
  cat("SMS_PKG_PASS 5 numeric assertions + separation monotonicity; deterministic fixtures only.\n")
  print(sessionInfo())
})
