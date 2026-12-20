# TEST_ONLY: Normal known-variance contrast, fixed external control weight.
# No clinical inputs; no regulatory inference or sample-saving claim.
set.seed(20261221)
alpha <- .025; effect <- .4; power_target <- .8; z <- qnorm(1-alpha)
n <- ceiling(2*(z+qnorm(power_target))^2/effect^2)
power_n <- function(n) pnorm(effect/sqrt(2/n)-z)
stopifnot(power_n(n)>=power_target,power_n(n-1)<power_target)
cat("ZERO_WEIGHT_BASELINE\n"); print(data.frame(n_per_arm=n,power=power_n(n),prior_n_power=power_n(n-1)))
B <- 20000L
g <- expand.grid(effect=c(0,.4),drift=c(-.3,0,.3),weight=c(0,.5))
g$estimate <- g$truth <- g$mcse <- g$bias <- g$coverage <- NA_real_
for(i in seq_len(nrow(g))) {
 d <- g$effect[i]; delta <- g$drift[i]; w <- g$weight[i]
 mt<-rnorm(B,d,1/sqrt(60)); mc<-rnorm(B,0,1/sqrt(30)); mh<-rnorm(B,delta,1/sqrt(120))
 theta<-mt-(1-w)*mc-w*mh; se<-sqrt(1/60+(1-w)^2/30+w^2/120)
 g$estimate[i]<-mean(theta/se>z); g$truth[i]<-pnorm((d-w*delta)/se-z)
 g$mcse[i]<-sqrt(g$truth[i]*(1-g$truth[i])/B)
 g$bias[i]<-mean(theta-d); g$coverage[i]<-mean(abs(theta-d)<=qnorm(.975)*se)
 stopifnot(abs(g$estimate[i]-g$truth[i])<=5*g$mcse[i]+1/B)
}
cat("OC_GRID\n"); print(g,digits=6,row.names=FALSE)
cat("NO_REDUCTION: fixed weight null rejection under adverse drift exceeds .025; comparison with full design required.\n")
stopifnot(any(g$truth[g$effect==0 & g$weight==.5]>.025+1e-6))
# Independent synthetic study draw, with one row per participant.
set.seed(20261222)
a <- data.frame(id=seq_len(210),arm=rep(c("T","C","H"),c(60,30,120)),y=c(rnorm(60,.4),rnorm(30),rnorm(120,-.3)))
stopifnot(!anyDuplicated(a$id),all(is.finite(a$y)))
m <- tapply(a$y,a$arm,mean); nt <- table(a$arm)
w<-0; est<-unname(m["T"]-m["C"]); se<-sqrt(1/60+1/30)
cat("TFL: SYNTHETIC STUDY, PRIMARY ZERO WEIGHT\n")
print(data.frame(arm=names(m),N=as.integer(nt[names(m)]),mean=as.numeric(m)))
print(data.frame(estimate=est,se=se,ci_lo=est-z*se,ci_hi=est+z*se,p_one_sided=pnorm(est/se,lower.tail=FALSE)))
cat("Historical arm descriptive only; fixed-weight OC is design stress test, not primary inference.\n")
print(sessionInfo())

dir.create("stat-validation/pdc-normal/out", showWarnings=FALSE)
out <- "stat-validation/pdc-normal/out"
write.csv(a,file.path(out,"analysis.csv"),row.names=FALSE)
write.csv(g,file.path(out,"oc.csv"),row.names=FALSE)
write.csv(data.frame(n_per_arm=n,power=power_n(n),prior_n_power=power_n(n-1)),file.path(out,"sample_size.csv"),row.names=FALSE)
write.csv(data.frame(arm=names(m),N=as.integer(nt[names(m)]),mean=as.numeric(m)),file.path(out,"TFL1.csv"),row.names=FALSE)
write.csv(data.frame(estimate=est,se=se,ci_lo=est-z*se,ci_hi=est+z*se,p_one_sided=pnorm(est/se,lower.tail=FALSE)),file.path(out,"TFL2.csv"),row.names=FALSE)
capture.output(sessionInfo(),file=file.path(out,"sessionInfo.txt"))
print(tools::md5sum(list.files(out,full.names=TRUE)))
