# Generic synthetic-only infrastructure test.
dir.create("stat-compute/out", recursive=TRUE, showWarnings=FALSE)
RNGkind("L'Ecuyer-CMRG")
set.seed(12345)
a <- rbinom(1000, 20, .4)
set.seed(12345)
stopifnot(identical(a, rbinom(1000, 20, .4)))
x <- c(2, 4, 6, 8)
ci <- binom.test(5, 10, conf.level=.95)$conf.int
fit <- optimize(function(z) (z-.375)^2, c(0,1), tol=1e-12)
stopifnot(abs(fit$minimum-.375)<1e-7, abs(mean(x)-5)<1e-12, ci[1]<.5, ci[2]>.5)
write.csv(data.frame(mean=mean(x), variance=var(x), exact_ci_lo=ci[1], exact_ci_hi=ci[2], optimum=fit$minimum), "stat-compute/out/fixture.csv", row.names=FALSE)
writeLines(capture.output(sessionInfo()), "stat-compute/out/sessionInfo.txt")
cat("R smoke test passed\n")
