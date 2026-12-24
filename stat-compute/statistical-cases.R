# Independent deterministic synthetic exercises; no project material.
local({
f<-function(event,death){h<-event+death;S<-exp(-c(0,cumsum(h)))[1:2];c(cif=sum(S*event*(-expm1(-h))/h),rmst=sum(S*(-expm1(-h))/h))}
a<-f(c(.05,.25),c(.15,.05));b<-f(c(.12,.12),c(.08,.08))
p<-c(18,12,13,11)/30;rd<-.5*(p[1]-p[2]+p[3]-p[4]);se<-sqrt(sum(.25*p*(1-p)/29))
vals<-c(cif_t=a[1],cif_c=b[1],rmst_t=a[2],rmst_c=b[2],missing_rd_low=.6-.55,missing_rd_high=.8-.45,center_rd=7/75,positivity_lower=.6*.15-.4*.30,positivity_upper=.6*.15+.4*.70,rate_A=2.5,rate_B=1.5,sap_rd=rd,sap_se=se,sap_ci_low=rd-qnorm(.975)*se,sap_ci_high=rd+qnorm(.975)*se,sap_p=2*pnorm(-abs(rd/se)),bio_rd_low=4/60,bio_rd_high=13/60)
stopifnot(abs(rd-8/60)<1e-12,abs(vals["positivity_lower"]+.03)<1e-12)
for(i in seq_along(vals))cat(sprintf("SMS_CASE|%s|%.15g\n",names(vals)[i],vals[i]))
cat("SMS_CASE_PASS independent numerical fixtures\n")
})
