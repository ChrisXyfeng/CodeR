# Independently written example. All values are synthetic.
estimate <- function(x) {
  stopifnot(all(x$time > 0), all(x$arm %in% c("A", "B")))
  if (anyNA(x$events)) return(list(status = "WITHHOLD_SUPPRESSED"))
  if (sum(x$events) == 0L) return(list(status = "NOT_ESTIMABLE_ZERO_EVENTS"))
  stopifnot(all(x$events >= 0), all(x$events == floor(x$events)))
  if (any(tapply(x$events, x$arm, sum) == 0L))
    return(list(status = "WITHHOLD_SIMPLE_WALD_BOUNDARY"))
  fit <- glm(events ~ source + arm, offset = log(time), family = poisson(), data = x)
  stopifnot(fit$converged, is.finite(coef(fit)[["armB"]]))
  y <- aggregate(cbind(events, time) ~ arm, data = x, FUN = sum)
  list(status = "RATE_ONLY", irr = unname(exp(coef(fit)[["armB"]])),
       crude = with(y, (events[2]/time[2])/(events[1]/time[1])),
       hr = NA_real_)
}
near <- function(x,y) isTRUE(all.equal(x,y,tolerance=1e-7))
equal_time <- data.frame(source=rep(c("X","Y"), each=2), arm=rep(c("A","B"),2),
                         events=c(2,4,2,4), time=c(100,100,40,40))
composition <- transform(equal_time, events=c(1,9,81,9), time=c(100,900,900,100))
some_zero <- transform(equal_time, events=c(0,2,5,10))
checks <- c(equal_person_time=near(estimate(equal_time)$irr,2),
            source_mix=near(estimate(composition)$irr,1) && near(estimate(composition)$crude,18/82),
            sparse_one_cell=is.finite(estimate(some_zero)$irr),
            all_zero=estimate(transform(equal_time,events=0L))$status=="NOT_ESTIMABLE_ZERO_EVENTS",
            boundary=estimate(transform(equal_time,events=c(2,0,2,0)))$status=="WITHHOLD_SIMPLE_WALD_BOUNDARY",
            missing=estimate(transform(equal_time,events=c(2,NA,2,4)))$status=="WITHHOLD_SUPPRESSED",
            no_hr=is.na(estimate(equal_time)$hr))
print(checks)
stopifnot(all(checks))
cat("SYNTHETIC_ONLY", length(checks), "\n")
print(sessionInfo())
