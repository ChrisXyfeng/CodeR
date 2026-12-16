# Generic synthetic design and endpoint checks; no clinical data.
eq<-function(a,b) stopifnot(isTRUE(all.equal(a,b,tolerance=1e-10)))
# Equal-size cluster design effect, not complete power calculation.
eq(1+19*.05,1.95);eq(2*ceiling(200*1.95/40),20)
# Survivor-only registry, time zero mismatch: onset mortality vs enrollment.
eq(40/100,.4);eq(0/60,0)
# Explicit delayed entry: risk sets include entry < t <= exit.
d<-data.frame(entry=c(0,0,2,3),exit=c(1,4,4,5),event=c(1,1,0,0))
times<-sort(unique(d$exit[d$event==1]))
risk<-sapply(times,function(t)sum(d$entry<t & d$exit>=t))
events<-sapply(times,function(t)sum(d$exit==t & d$event==1))
eq(risk,c(2L,3L));eq(prod(1-events/risk),1/3)
# Composite endpoint with disjoint first-event categories (not marginal event addition).
p0<-c(death=.10,hospital=.20);p1<-c(death=.12,hospital=.10)
eq(sum(p1)-sum(p0),-.08);eq(p1[1]-p0[1],c(death=.02))
# Equal true risks but different ascertainment.
eq((.9*.2+.05*.8)-(.6*.2+.05*.8),.06)
# Shared-control two-sided null correlations: exact known normal one-sided FWER.
alpha<-.025;rho<-.5;z<-qnorm(1-alpha)
fwer<-1-integrate(function(x)dnorm(x)*pnorm((z-sqrt(rho)*x)/sqrt(1-rho))^2,-Inf,Inf,rel.tol=1e-10)$value
stopifnot(fwer>alpha,fwer<1-(1-alpha)^2,fwer<2*alpha)
# Independent repeat looks are an illustrative upper contrast, not actual group sequential OC.
eq(1-.95^2,.0975)
cat("PASS design effect, delayed-entry risk sets, composite components, measurement error and shared-control FWER\n")
print(list(cluster_de=1.95,clusters=20,risk=risk,delayed_entry_survival=prod(1-events/risk),composite_rd=-.08,death_rd=.02,measurement_rd=.06,fwer_shared_rho_05=fwer,fwer_independent=1-(1-alpha)^2))
sessionInfo()
