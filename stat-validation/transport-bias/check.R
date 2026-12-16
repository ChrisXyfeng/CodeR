# Generic synthetic checks, no patient data.
eq<-function(a,b)stopifnot(isTRUE(all.equal(a,b,tolerance=1e-10)))
# Benchmark difference: same estimand and scale, hypothetical covariance.
se<-sqrt(.04^2+.03^2)
ci<-.03+c(-1,1)*qnorm(.95)*se
stopifnot(ci[2]>.1)
se2<-sqrt(.04^2+.03^2-2*.0006)
ci2<-.03+c(-1,1)*qnorm(.95)*se2
stopifnot(all(abs(ci2)<.1))
# Two equally compatible target controls, same observed arms.
eq(.5-c(.2,.4),c(.3,.1))
eq(.5-(.2+c(.1,-.1)),c(.2,.4))
# Shared history reused as prior + likelihood creates double counting.
eq(c(1+24,1+36),c(25,37))
eq(c(25+24,37+36),c(49,73))
# Shared reference induces positive covariance of two risk differences.
vT<-.002;vC<-c(.003,.005);w<-c(.5,.5)
V<-diag(vC)+matrix(vT,2,2)
eq(drop(t(w)%*%V%*%w),.004)
eq(sum(w^2*diag(V)),.003)
cat("PASS benchmark covariance, arm-specific identification bounds, duplicate evidence and shared-arm variance\n")
print(list(benchmark_independent=ci,benchmark_correlated=ci2,shared_variance=.004,naive=.003))
