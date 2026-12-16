# Binary point-treatment ATE reference; fixed supplied nuisance predictions.
# No fitting of nuisance functions, cross-fitting, clinical execution or inference qualification.
binary_ate_reference <- function(counts,g,q0,q1) {
 if(!is.matrix(counts)||!is.numeric(counts)||ncol(counts)!=4L||nrow(counts)<1L||
    any(!is.finite(counts)|counts<0|counts!=floor(counts)))stop("invalid integer joint counts")
 k<-nrow(counts)
 for(v in list(g,q0,q1))if(!is.numeric(v)||length(v)!=k||any(!is.finite(v)|v<=0|v>=1))stop("invalid nuisance probability")
 n<-sum(counts); n0<-counts[,1]+counts[,2];n1<-counts[,3]+counts[,4]
 if(n<=0||any(n0==0|n1==0))stop("empirical stratum support missing; no extrapolation")
 y0<-counts[,2];y1<-counts[,4];mass<-rowSums(counts)/n
 gf<-sum(mass*(q1-q0))
 ht<-sum(y1/g-y0/(1-g))/n
 haj<-sum(y1/g)/sum(n1/g)-sum(y0/(1-g))/sum(n0/(1-g))
 aipw<-gf+sum((y1-n1*q1)/g-(y0-n0*q0)/(1-g))/n
 update<-function(y,na,p,m) {
   if(sum(y)<=0||sum(y)>=sum(na))stop("boundary fluctuation")
   e<-uniroot(function(e)sum((y-na*plogis(qlogis(m)+e))/p),c(-40,40),tol=1e-12)$root
   z<-plogis(qlogis(m)+e)
   stopifnot(abs(sum((y-na*z)/p)/n)<1e-9)
   z
 }
 t0<-update(y0,n0,1-g,q0);t1<-update(y1,n1,g,q1)
 c(gformula=gf,HT=ht,Hajek=haj,AIPW=aipw,TMLE=sum(mass*(t1-t0)))
}
