# WeightIt synthetic point-treatment logistic comparison, no clinical effect estimation.
stopifnot(as.character(packageVersion("WeightIt"))=="2.2.0")
d<-data.frame(x=rep(c(-2,-1,0,1,2),each=12),
              a=unlist(lapply(c(2,4,6,8,10),function(n)c(rep(1,n),rep(0,12-n)))))
fit<-glm(a~x,data=d,family=binomial())
p<-fitted(fit)
stopifnot(fit$converged,all(p>0 & p<1))
eq<-function(x,y)stopifnot(isTRUE(all.equal(as.numeric(x),as.numeric(y),tolerance=1e-8)))
for(estimand in c("ATE","ATT","ATC","ATO")) {
 result<-WeightIt::weightit(a~x,data=d,method="glm",estimand=estimand,stabilize=FALSE)
 ref<-switch(estimand,ATE=ifelse(d$a==1,1/p,1/(1-p)),ATT=ifelse(d$a==1,1,p/(1-p)),ATC=ifelse(d$a==1,(1-p)/p,1),ATO=ifelse(d$a==1,1-p,p))
 eq(result$ps,p);eq(result$weights,ref)
 print(data.frame(estimand=estimand,max_abs_diff=max(abs(result$weights-ref))))
}
cat("PASS WeightIt GLM ATE/ATT/ATC/ATO same propensity/weight formula; no inference qualification\n")
print(sessionInfo())
