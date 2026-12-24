# R-base only; synthetic analytic exercises. Rscript checks.R
n <- m <- 25; h <- .25; z <- qnorm(.975); x.ump <- z/sqrt(n); x.borrow <- (z*sqrt(n+m)-m*h)/n
q.cal <- pnorm((n*x.ump+m*h)/sqrt(n+m))
x.cal <- (qnorm(q.cal)*sqrt(n+m)-m*h)/n
p0 <- pnorm(x.borrow*sqrt(n),lower.tail=FALSE); pow <- pnorm((x.cal-.4)*sqrt(n),lower.tail=FALSE)
ses <- c(.1,.2,.3); w <- 1/ses^2; eff <- rep(.2,3); mu <- weighted.mean(eff,w); q <- sum(w*(eff-mu)^2)/2
hw <- qt(.975,2)*sqrt(max(1,q)/sum(w))
v <- c(ump=x.ump, uncalibrated_size=p0, posterior_cutoff=q.cal, calibrated_power=pow, hk_q=q, modified_lo=mu-hw, modified_hi=mu+hw)
stopifnot(max(abs(v-c(.3919927969,.0640286422,.9883897543,.5159677934,0,-.1687988054,.5687988054)))<1e-8, abs(x.ump-x.cal)<1e-12)
print(v,digits=12); print(sessionInfo())
