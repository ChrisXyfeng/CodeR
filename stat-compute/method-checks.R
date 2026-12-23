# Exact (non-Monte-Carlo) teaching checks. Only invented aggregate parameters.
# Rscript method-checks.R > r-results.txt ; compare named metrics with independent-checks.py.
options(digits=16); n_checks <- 0L
emit <- function(id,metric,x) {stopifnot(length(x)==1L,is.finite(x));cat(sprintf("SMS_NUM|%s|%s|%.15g\n",id,metric,x))}
check <- function(v){stopifnot(isTRUE(v));n_checks <<- n_checks + 1L}
eq <- function(a,b) isTRUE(all.equal(as.numeric(a),as.numeric(b),tolerance=1e-11))
# Balanced randomization, common stratum-specific odds ratio but noncollapsible.
m0 <- c(.10,.60);m1 <- 2*m0/(1+m0);odds<-function(p)p/(1-p)
emit("T01","marginal_or",odds(mean(m1))/odds(mean(m0)));check(eq(odds(m1)/odds(m0),c(2,2)));check(odds(mean(m1))/odds(mean(m0))<2)
# X=1 has positive target mass but no exposed subjects. Complete the same
# observed law with risk 0 vs 1 in the unobserved counterfactual cell.
px <- c(.4,.6);lo<-sum(px*(c(.3,0)-c(.1,.2)));hi<-sum(px*(c(.3,1)-c(.1,.2)))
emit("T02","lower_ate",lo);emit("T02","upper_ate",hi);check(eq(hi-lo,.6))
# Population overlap target vs ATE: heterogeneous effects; both are valid, different populations.
g<-c(.1,.7);tau<-c(.2,-.05); h<-g*(1-g)
emit("T03","ate",sum(px*tau));emit("T03","ato",sum(px*h*tau)/sum(px*h));check(abs(sum(px*tau)-sum(px*h*tau)/sum(px*h))>.02)
# HT vs normalized (Hajek): finite observed data, specified randomization probabilities.
a<-c(1,0,1,0,0);y<-c(1,0,0,1,0);e<-c(.25,.25,.75,.75,.75)
ht<-mean(a*y/e-(1-a)*y/(1-e));ha<-sum(a*y/e)/sum(a/e)-sum((1-a)*y/(1-e))/sum((1-a)/(1-e))
emit("T03","ht",ht);emit("T03","hajek",ha);check(abs(ha-ht)>.01)
# Exact population mean of the AIPW pseudo-outcome. Identification (consistency,
# exchangeability and positivity) assumed, not tested; no inference claim.
true.g<-c(.25,.75);true.y0<-c(.1,.4);true.y1<-c(.4,.5)
dr<-function(fit.g,f0,f1)sum(px*(f1-f0+true.g/fit.g*(true.y1-f1)-(1-true.g)/(1-fit.g)*(true.y0-f0)))
truth<-sum(px*(true.y1-true.y0));vals<-c(dr(true.g,c(.3,.25),c(.6,.55)),dr(c(.45,.55),true.y0,true.y1),dr(c(.45,.55),c(.3,.25),c(.6,.55)))
for(i in seq_along(vals))emit("T04",c("g_correct","mu_correct","both_wrong")[i], vals[i])
check(eq(vals[1],truth)&&eq(vals[2],truth)&&abs(vals[3]-truth)>.01)
# Longitudinal g-formula for deterministic intervention: L|A0=a Bernoulli(.2+.4a),
# P(Y=1|a,L,b)=.1+.1a+.2L+.3b; compare regimes (1,1) vs (0,0).
risk<-function(a,b){p<-.2+.4*a;(1-p)*(.1+.1*a+.3*b)+p*(.1+.1*a+.2+.3*b)}
emit("T05","regime_rd",risk(1,1)-risk(0,0));check(eq(risk(1,1)-risk(0,0),.48))
# Constant cause-specific hazards; net single-cause risk is not the crude CIF.
l1<-.2;l2<-.3;t<-2;cif<-l1/(l1+l2)*(-expm1(-(l1+l2)*t));net<--expm1(-l1*t)
emit("T06","cif",cif);emit("T06","net_risk",net);check(cif<net)
# Two interval hazards (.1, .4) vs (.2,.2); integrate survival from 0 through 2.
intS<-function(l)-expm1(-l)/l
r1<-intS(.1)+exp(-.1)*intS(.4);r0<-intS(.2)*(1+exp(-.2))
emit("T06","rmst_difference",r1-r0);check(.1/.2<1&&.4/.2>1)
# MAR: concentration of missing outcomes in high-risk stratum.
rr<-c(.9,.4);mu<-c(.2,.8);obs<-sum(px*rr);joint<-sum(px*rr*mu)
emit("T07","complete_case",joint/obs);emit("T07","mar_full",sum(px*mu))
emit("T07","mnar_low",joint);emit("T07","mnar_high",joint+1-obs);check(joint<sum(px*mu)&&sum(px*mu)<joint+1-obs);check(abs(joint/obs-sum(px*mu))>.1)
# DID: untreated temporal trends differ by an unobserved .08. Same observed 
# table, either a .15 effect under parallel trends or .07 under .08 differential trend.
did<-(.45-.20)-(.25-.15);emit("T08","naive_did",did);emit("T08","alt_att",did-.08);check(eq(did,.15))
# IV risk-difference decomposition with first stage .4: if exclusion broken by
# direct risk difference .04, naive ratio exceeds complier effect by .10.
fs<-.4;beta<-.2;direct<-.04;wald<-(fs*beta+direct)/fs
emit("T08","wald",wald);emit("T08","true_complier_effect",beta);check(eq(wald-beta,.1))
# Inference conditional on fixed historical observation h vs random, calibrated
# weighted joint Z=(X+wH)/sqrt(1+w^2), X,H independent standard normal under joint null.
w<-.6;z<-qnorm(.975);tailh<-function(h)pnorm(z*sqrt(1+w*w)-w*h,lower.tail=FALSE)
emit("T09","conditional_h2",tailh(2));emit("T09","unconditional_null",integrate(function(h)tailh(h)*dnorm(h),-Inf,Inf,rel.tol=1e-12)$value)
emit("T09","unconditional_historical_shift",pnorm(z-w/sqrt(1+w*w),lower.tail=FALSE));check(tailh(2)>.025&&eq(integrate(function(h)tailh(h)*dnorm(h),-Inf,Inf,rel.tol=1e-12)$value,.025))
# Cluster target and uncertainty; pre-specified equal-center vs person weights.
nc<-c(10,30,60);effects<-c(.3,.1,-.2);emit("T10","person_weighted",weighted.mean(effects,nc));emit("T10","center_weighted",mean(effects));check(weighted.mean(effects,nc)<0&&mean(effects)>0)
# Sampling variance of grand mean under balanced exchangeable clusters:
# independent centers with individual unit variance, size m, ICC rho. Independent-row formula is wrong if rho>0.
m<-8;k<-5;rho<-.15;emit("T10","variance_ratio",1+(m-1)*rho);check(1+(m-1)*rho>1)
# Unobserved differential measurement, same latent prevalence, observed RD.
p<-.2;obsrisk<-function(se,sp)se*p+(1-sp)*(1-p)
emit("T11","observed_rd",obsrisk(.9,.9)-obsrisk(.7,.97));emit("T11","latent_rd",0);check(abs(obsrisk(.9,.9)-obsrisk(.7,.97))>.05)
# RMST extrapolation beyond last observed horizon: identical hazards until t=1,
# different hazards afterwards => untestable long-term differences within observed follow-up.
ext<-function(l)intS(.2)+exp(-.2)*intS(l)
emit("T12","ext_rmst_lowhaz",ext(.05));emit("T12","ext_rmst_highhaz",ext(.7));check(ext(.05)>ext(.7))
cat(sprintf("SMS_CHECKS|%d|PASS\n",n_checks));print(sessionInfo())
