# Generic synthetic binary point treatment, saturated two-stratum propensity.
# Compare package point estimate and M-estimation SE with empirical cell EIF.
stopifnot(as.character(packageVersion("WeightIt"))=="2.2.0")
C <- matrix(c(360,40,70,30,50,50,160,240),2,byrow=TRUE)
d <- do.call(rbind,lapply(1:2,function(k)do.call(rbind,lapply(1:4,function(j)
  data.frame(W=rep(k-1,C[k,j]),A=rep(as.integer(j>2),C[k,j]),Y=rep(as.integer(j%%2==0),C[k,j]))))))
w <- WeightIt::weightit(A~W,data=d,method="glm",estimand="ATE",stabilize=FALSE)
fit <- WeightIt::glm_weightit(Y~A,data=d,weightit=w,family=gaussian(),vcov="asympt")
est <- unname(coef(fit)["A"]); se <- sqrt(unname(vcov(fit)["A","A"]))
g <- c(.2,.8)[d$W+1]; m0 <- c(.1,.5)[d$W+1];m1 <- c(.3,.6)[d$W+1]
ic <- m1-m0+d$A/g*(d$Y-m1)-(1-d$A)/(1-g)*(d$Y-m0)-.15
se_ref <- sqrt(mean(ic^2)/nrow(d))
stopifnot(abs(est-.15)<1e-8,is.finite(se),abs(se/se_ref-1)<.02)
print(list(estimate=est,package_se=se,cell_eif_se=se_ref,relative_difference=se/se_ref-1,vcov_type=fit$vcov_type))
cat("PASS scoped WeightIt estimated-weight M-estimation vs saturated cell EIF; no general inference qualification\n")
sessionInfo()
