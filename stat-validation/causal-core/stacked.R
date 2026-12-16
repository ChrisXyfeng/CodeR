# Non-cross-fitted AIPW, two discrete strata, saturated or pooled MLE.
# Scope: development arithmetic reference. No arbitrary ML or clinical use.
stacked_aipw_reference <- function(counts,g_form=TRUE,q_form=TRUE) {
 if(!is.matrix(counts)||!is.numeric(counts)||!identical(dim(counts),c(2L,4L))||
    any(!is.finite(counts)|counts<0|counts!=floor(counts)))stop("invalid joint counts")
 if(!is.logical(g_form)||length(g_form)!=1L||is.na(g_form)||
    !is.logical(q_form)||length(q_form)!=1L||is.na(q_form))stop("invalid model flags")
 N<-sum(counts);n0<-rowSums(counts[,1:2]);n1<-rowSums(counts[,3:4])
 if(any(n0==0|n1==0))stop("support")
 g<-if(g_form)n1/(n0+n1) else rep(sum(n1)/N,2)
 q0<-if(q_form)counts[,2]/n0 else rep(sum(counts[,2])/sum(n0),2)
 q1<-if(q_form)counts[,4]/n1 else rep(sum(counts[,4])/sum(n1),2)
 if(any(c(g,q0,q1)<=0|c(g,q0,q1)>=1))stop("boundary")
 W<-rep(1:2,each=4);A<-rep(c(0,0,1,1),2);Y<-rep(c(0,1,0,1),2)
 p<-as.vector(t(counts))/N;gg<-g[W];m0<-q0[W];m1<-q1[W]
 h<-m1-m0+A/gg*(Y-m1)-(1-A)/(1-gg)*(Y-m0)
 psi<-sum(p*h);naive<-h-psi;corrected<-naive
 adjust<-function(form,eligible,residual,deriv){
   masks<-if(form)list(W==1,W==2) else list(rep(TRUE,8))
   out<-rep(0,8)
   for(z in masks){
     mass<-sum(p*z*eligible);grad<-sum(p*z*deriv)
     out<-out+grad*z*eligible*residual/mass
   }
   out
 }
 corrected<-corrected+adjust(g_form,rep(1,8),A-gg,-A*(Y-m1)/gg^2-(1-A)*(Y-m0)/(1-gg)^2)
 corrected<-corrected+adjust(q_form,1-A,Y-m0,-1+(1-A)/(1-gg))
 corrected<-corrected+adjust(q_form,A,Y-m1,1-A/gg)
 # Independent cell functional reference.
 if(g_form||q_form){
   g0<-(n1/(n0+n1))[W];r0<-(counts[,2]/n0)[W];r1<-(counts[,4]/n1)[W]
   ref<-r1-r0+A/g0*(Y-r1)-(1-A)/(1-g0)*(Y-r0)-psi
 } else ref<-A/gg*(Y-m1)-(1-A)/(1-gg)*(Y-m0)
 if(max(abs(corrected-ref))>1e-8)stop("stacked vs cell IF discrepancy")
 se<-sqrt(c(sum(p*naive^2),sum(p*corrected^2))/(N-1))
 if(any(!is.finite(se)|se<=0))stop("variance")
 list(estimate=psi,se=setNames(se,c("naive","stacked")),scope="noncrossfit_discrete_MLE_reference")
}
