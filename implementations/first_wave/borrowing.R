# Candidate mathematical implementation; base R; not regulatory validated.
# Shape-rate Gamma parameterization. Historical input fixed, not an RWE validity test.
check_num <- function(x) if (!is.numeric(x) || length(x)!=1L || !is.finite(x)) stop("finite scalar required")
check_bin <- function(y,n) {check_num(y);check_num(n);if(n<1 || y<0 || y>n || y!=floor(y) || n!=floor(n)) stop("invalid binomial counts")}
beta_control <- function(y,n,yh,nh,a=0) {
 check_bin(y,n);check_bin(yh,nh);check_num(a);if(a<0||a>1)stop("discount outside [0,1]")
 c(shape1=1+y+a*yh,shape2=1+n-y+a*(nh-yh))
}
gamma_control <- function(d,T,dh,Th,a=0,shape=1,rate=1) {
 for(x in list(d,T,dh,Th,a,shape,rate))check_num(x)
 if(d<0||dh<0||d!=floor(d)||dh!=floor(dh)||T<0||Th<0||(d>0&&T==0)||(dh>0&&Th==0)||a<0||a>1||shape<=0||rate<=0)stop("invalid event-time inputs")
 c(shape=shape+d+a*dh,rate=rate+T+a*Th)
}
# Exact probability for positive integer beta shapes using binomial CDF identity.
beta_gt <- function(at,bt,ac,bc) {
 z<-c(at,bt,ac,bc);if(any(!is.finite(z)|z<1|z!=floor(z)))stop("positive integer shapes required")
 n<-ac+bc-1;j<-seq.int(ac,n)
 sum(exp(lchoose(n,j)+lbeta(at+j,bt+n-j)-lbeta(at,bt)))
}
beta_mom <- function(a,b)c(mean=a/(a+b),var=a*b/((a+b)^2*(a+b+1)))
# Robust two-component mixture; not a fitted multi-study MAP.
mix_control <- function(y,n,yh=32,nh=80,a=.25,w=.5) {
 check_num(w);if(w<=0||w>=1)stop("mixture weight outside (0,1)")
 h<-beta_control(y,n,yh,nh,a);v<-beta_control(y,n,yh,nh,0)
 pa<-1+a*yh;pb<-1+a*(nh-yh)
 l1<-log(w)+lbeta(h[1],h[2])-lbeta(pa,pb)
 l0<-log1p(-w)+lbeta(v[1],v[2])-lbeta(1,1)
 q<-plogis(l1-l0)
 m1<-beta_mom(h[1],h[2]);m0<-beta_mom(v[1],v[2]);m<-q*m1[1]+(1-q)*m0[1]
 vv<-q*(m1[2]+(m1[1]-m)^2)+(1-q)*(m0[2]+(m0[1]-m)^2)
 list(h=unname(h),v=unname(v),weight=q,mean=unname(m),var=unname(vv))
}
# Exact operating characteristics conditional on fixed historical y=32,n=80.
# Coverage is of moment-normal interval, NOT exact equal-tailed credible interval.
oc <- function(label,nt,nc,mode) {
 if(!mode %in% c("zero","fixed","gate","mixture"))stop("unknown mode")
 pr<-est<-vv<-matrix(0,nt+1,nc+1);borrow<-numeric(nc+1)
 for(yc in 0:nc) {
   if(mode=="mixture") {
     mc<-mix_control(yc,nc);cm<-mc$mean;cv<-mc$var;borrow[yc+1]<-20*mc$weight
   } else {
     a<-if(mode=="fixed" || (mode=="gate" && abs(yc/nc-.4)<=.15+1e-12)) .25 else 0
     bc<-beta_control(yc,nc,32,80,a);bm<-beta_mom(bc[1],bc[2]);cm<-bm[1];cv<-bm[2];borrow[yc+1]<-80*a
   }
   for(yt in 0:nt) {
     at<-yt+1;bt<-nt-yt+1;tm<-beta_mom(at,bt)
     pr[yt+1,yc+1]<-if(mode=="mixture") mc$weight*beta_gt(at,bt,mc$h[1],mc$h[2])+(1-mc$weight)*beta_gt(at,bt,mc$v[1],mc$v[2]) else beta_gt(at,bt,bc[1],bc[2])
     est[yt+1,yc+1]<-tm[1]-cm;vv[yt+1,yc+1]<-tm[2]+cv
   }
 }
 out<-list();k<-0
 for(pc in c(.25,.4,.55)) for(delta in c(0,.2)) {
   pt<-pc+delta;w<-outer(dbinom(0:nt,nt,pt),dbinom(0:nc,nc,pc))
   err<-est-delta;k<-k+1
   out[[k]]<-data.frame(design=label,nt=nt,nc=nc,pc=pc,pt=pt,success=sum(w*(pr>.975)),bias=sum(w*err),rmse=sqrt(sum(w*err^2)),moment_normal_coverage=sum(w*(abs(err)<=qnorm(.975)*sqrt(vv))),mean_nominal_contribution=sum(dbinom(0:nc,nc,pc)*borrow))
 }
 do.call(rbind,out)
}
run_grid <- function() do.call(rbind,list(oc("full_zero",80,80,"zero"),oc("reduced_zero",80,60,"zero"),oc("reduced_fixed",80,60,"fixed"),oc("reduced_gate",80,60,"gate"),oc("reduced_mixture",80,60,"mixture")))
