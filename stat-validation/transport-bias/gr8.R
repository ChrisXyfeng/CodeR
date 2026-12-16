# GR8: conditional fixed-history binary OC, known conjugate model; synthetic only.
# No clinical data, random history, covariate adjustment, or sample-size recommendation.
# All arm totals and rules are prespecified for this toy experiment.
nt<-30L;nc<-20L;nh<-60L;yh<-24L
quad_nodes <- function(n) {
  j<-seq_len(n-1);b<-j/sqrt(4*j*j-1)
  J<-matrix(0,n,n);J[cbind(j,j+1)]<-b;J[cbind(j+1,j)]<-b
  e<-eigen(J,symmetric=TRUE)
  list(a=(e$values+1)*.25,w=e$vectors[1,]^2)
}
prior <- function(mode,nq=64L){
  switch(mode,zero=list(a=0,w=1),fixed=list(a=.25,w=1),
         normalized=quad_nodes(nq),robust=list(a=c(0,.5),w=c(.5,.5)),
         stop("unknown mode"))
}
# For T~Beta(yt+1,nt-yt+1), P(T>C) = E[BinomialCDF(yt;nt+1,C)].
# Integrate the binomial mass over each control beta component.
decisions <- function(mode,nq=64L) {
  q<-prior(mode,nq);a<-q$a
  A<-1+a*yh;B<-1+a*(nh-yh)
  P<-matrix(NA_real_,nt+1,nc+1);ma<-numeric(nc+1)
  k<-0:(nt+1L)
  for(yc in 0:nc){
    C<-A+yc;D<-B+nc-yc
    lpost<-log(q$w)+lbeta(C,D)-lbeta(A,B)
    w<-exp(lpost-max(lpost));w<-w/sum(w)
    bb<-vapply(seq_along(a),function(i){
      exp(lchoose(nt+1L,k)+lbeta(C[i]+k,D[i]+nt+1L-k)-lbeta(C[i],D[i]))
    },numeric(nt+2L))
    P[,yc+1L]<-cumsum(as.vector(bb%*%w))[seq_len(nt+1L)]
    ma[yc+1L]<-sum(a*w)
  }
  stopifnot(all(is.finite(P)),all(P>=-1e-12),all(P<=1+1e-12))
  list(probability=P,mean_a=ma)
}
oc <- function(P) {
  unlist(lapply(c(.2,.4,.6),function(pc)
    vapply(c(0,.25),function(rd)
      sum(outer(dbinom(0:nt,nt,pc+rd),dbinom(0:nc,nc,pc))*(P>.975)),numeric(1))))
}
# Direct adaptive integral for E(a), with artificial log-likelihood scaling c.
# The same multiplicative constant appears in both numerator and normalizer.
mean_discount_integral <- function(yc,c=0,normalized=TRUE) {
 f<-function(a) {
  A<-1+24*a;B<-1+36*a
  ll<-lbeta(A+yc,B+20-yc)+c*a
  if(normalized)ll<-ll-(lbeta(A,B)+c*a)
  exp(ll)
 }
 # scale to prevent absolute-tolerance artefacts in very small integrals
 scale<-max(f(seq(0,.5,length.out=101)))
 den<-integrate(function(a)f(a)/scale,0,.5,rel.tol=1e-10)$value
 integrate(function(a)a*f(a)/scale,0,.5,rel.tol=1e-10)$value/den
}
self_test<-function(){
 near<-function(x,y,tol=1e-9)stopifnot(isTRUE(all.equal(unname(x),unname(y),tolerance=tol)))
 modes<-c("zero","fixed","normalized","robust")
 expected<-rbind(
 c(.018215032465334388,.42721839356554303,.02090554356306218,.4053089716593182,.024446064983724203,.5083269786968654),
 c(.00047322412969790406,.270855198924295,.014973927242400657,.5151929234195964,.07102418658089758,.8684870463885229),
 c(.001435964243234941,.280028853445206,.015041263815258707,.5050943712849848,.05534143926700794,.750414808842936),
 c(.008539656276162157,.3098143836908851,.015591007776682736,.5035992951970774,.052377224398560955,.6266745241560387))
 d<-lapply(modes,decisions);out<-do.call(rbind,lapply(d,function(x)oc(x$probability)))
 near(out,expected)
 n128<-decisions("normalized",128L)
 stopifnot(max(abs(d[[3]]$probability-n128$probability))<1e-10,
           identical(d[[3]]$probability>.975,n128$probability>.975))
 near(d[[3]]$mean_a[c(5,9,13)],c(.24304563541702945,.2778841662494099,.2444980738549114))
 near(d[[4]]$mean_a[c(5,9,13)],c(.26035455735281493,.3734498993326094,.2668150646928232))
 near(mean_discount_integral(8),d[[3]]$mean_a[9]);near(mean_discount_integral(8,20),mean_discount_integral(8))
 stopifnot(abs(mean_discount_integral(8,20,FALSE)-mean_discount_integral(8,0,FALSE))>.01)
 # Probability check by independent direct integration for one fractional component.
 a<-.25;C<-1+24*a+8;D<-1+36*a+12;yt<-18
 direct<-integrate(function(p)pbeta(p,yt+1,nt-yt+1,lower.tail=FALSE)*dbeta(p,C,D),0,1,rel.tol=1e-10)$value
 near(d[[2]]$probability[yt+1,9],direct)
 # Check old integer-beta reference, when shapes are integers.
 source("implementations/first_wave/borrowing.R")
 near(d[[2]]$probability[yt+1,9],beta_gt(yt+1,nt-yt+1,C,D))
 near((.4/.04+.6/.02)/(1/.04+1/.02),.5333333333333333)
 near(1/(1/.04+1/.02),.0133333333333333)
 stopifnot(all(out[,4]<.8),all(out[2:4,5]>.025))
 rownames(out)<-modes;colnames(out)<-c("null_pc20","alt_pc20","null_pc40","alt_pc40","null_pc60","alt_pc60")
 print(out);print(d[[3]]$mean_a[c(5,9,13)])
 cat("PASS GR8 conditional binary OC, normalized power invariance and independent quadrature replay; no sample reduction\n")
}
if(sys.nframe()==0L)self_test()
