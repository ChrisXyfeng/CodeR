# Synthetic multi-source simulation — candidate base-R implementation.
# Usage (from Study-1): Rscript simulation/R/run_simulation.R pilot /tmp/dia_r_pilot
# Confirmatory requires explicit DIA_CONFIRM=approved after independent R validation.
args <- commandArgs(trailingOnly=TRUE)
phase <- if(length(args)) args[1] else "pilot"
stopifnot(phase %in% c("pilot","confirm"))
if(phase=="confirm" && Sys.getenv("DIA_CONFIRM")!="approved") stop("Confirmatory gate not approved")
outdir <- if(length(args)>1) args[2] else file.path(tempdir(),paste0("dia_",phase))
if(Sys.getenv("DIA_FUNCTIONS_ONLY")!="1") dir.create(outdir,recursive=TRUE,showWarnings=FALSE)
alpha <- .05; threshold <- .15
P <- rbind(c(0,0,0,0,0),c(-.05,-.05,.04,.04,.02),c(-.02,.01,.03,0,0),c(-.06,0,-.06,0,-.04),c(-.10,0,-.10,0,-.10),c(-.06,0,-.06,0,.04),c(0,.03,0,-.03,0))
N <- rbind(c(100,200,200,200,200,200),c(50,400,400,400,400,400),c(200,50,200,50,200,400))
config <- read.csv("simulation/pilot/python_reference/scenarios.csv",stringsAsFactors=FALSE)
stopifnot(nrow(config)==231, !anyDuplicated(config$id), sum(config$confirm_R)==1008000)
layout <- function(k) {
  if(k==1) return(list(cs=3L,ts=2L))
  if(k==2) return(list(cs=c(3L,6L),ts=2L))
  list(cs=c(3L,5L,6L),ts=c(2L,4L))
}
coeff <- function(x,cs,ts,p) {
  h <- numeric(6); h[1] <- 1-sum(x); h[ts] <- x; h[cs] <- -p
  stopifnot(abs(sum(h))<1e-10)
  h
}
opt <- function(n,cs,ts,B,D,p,mode) {
  cap <- p[seq_along(ts)]; d <- D-B[seq_along(ts)]
  calc <- function(x) {
    h <- coeff(x,cs,ts,p); S <- sum(h^2/n); b <- sum(p*B)+sum(x*d)
    ds <- 2*(-h[1]/n[1]+x/n[ts])
    switch(mode, var=list(f=S,g=ds), mse=list(f=S/4+b^2,g=ds/4+2*b*d),
           robust=list(f=sqrt(log(40)*S/2)+b,g=sqrt(log(40)/2)*ds/(2*sqrt(S))+d))
  }
  r <- optim(cap/2,function(x) calc(x)$f,function(x) calc(x)$g,method="L-BFGS-B",
             lower=rep(0,length(cap)),upper=cap,control=list(factr=1,pgtol=1e-10))
  g <- calc(r$par)$g
  if(r$convergence!=0 || any(!ifelse(r$par<1e-7,g>=-1e-6,ifelse(r$par>cap-1e-7,g<=1e-6,abs(g)<1e-6)))) stop("KKT failure")
  r$par
}
project <- function(l,u,cs,ts,B,D) {
  l <- as.matrix(l);u <- as.matrix(u)
  zl <- pmax(0,apply(sweep(l[,cs,drop=FALSE],2,B,"-"),1,max))
  zu <- pmin(1,apply(sweep(u[,cs,drop=FALSE],2,B,"+"),1,min))
  tl <- l[,1];tu <- u[,1]
  if(length(ts)) {
    B1 <- B[seq_along(ts)]
    tl <- pmax(tl,apply(sweep(l[,ts,drop=FALSE],2,B1+D,"-"),1,max))
    tu <- pmin(tu,apply(sweep(u[,ts,drop=FALSE],2,B1+D,"+"),1,min))
  }
  lo <- tl-zu;hi <- tu-zl
  if(length(ts)) {
    cc <- cs[seq_along(ts)]
    lo <- pmax(lo,apply(sweep(l[,ts,drop=FALSE]-u[,cc,drop=FALSE],2,D,"-"),1,max))
    hi <- pmin(hi,apply(sweep(u[,ts,drop=FALSE]-l[,cc,drop=FALSE],2,D,"+"),1,min))
  }
  ok <- tl<=tu+1e-12 & zl<=zu+1e-12 & lo<=hi+1e-12
  cbind(lo=ifelse(ok,lo,NA_real_),hi=ifelse(ok,pmax(lo,hi),NA_real_))
}
cp <- function(x,n,err) {
  l <- numeric(length(x));u <- rep(1,length(x));j <- x>0
  l[j] <- qbeta(err/2,x[j],n-x[j]+1);j <- x<n
  u[j] <- qbeta(1-err/2,x[j]+1,n-x[j]);cbind(l,u)
}
cpbox <- function(count,n,cs,ts,B,D) {
  ids <- c(1,cs,ts);l <- matrix(0,nrow(count),6);u <- matrix(1,nrow(count),6)
  for(j in ids) { z <- cp(count[,j],n[j],alpha/length(ids));l[,j]<-z[,1];u[,j]<-z[,2] }
  project(l,u,cs,ts,B,D)
}
fit <- function(count,n,k,D) {
  lay <- layout(k);cs<-lay$cs;ts<-lay$ts
  B<-ifelse(cs==6,.04,.06);D<-D[seq_along(ts)];p<-rep(1/k,k);cap<-p[seq_along(ts)]
  y <- sweep(count,2,n,"/");R<-nrow(y);ans<-list()
  weighted <- function(x,robust,M=1) {
    if(is.null(dim(x))) x <- matrix(rep(x,each=R),R,length(ts))
    h<-matrix(0,R,6);h[,1]<-1-rowSums(x);h[,ts]<-x;h[,cs]<-matrix(rep(-p,each=R),R,k)
    q<-rowSums(y*h);S<-rowSums(sweep(h^2,2,n,"/"));b<-as.vector(sum(p*B)+x%*%(D-B[seq_along(ts)]))
    if(robust) {H<-sqrt(S*log(2*M/alpha)/2)+b;H1<-sqrt(S*log(M/alpha)/2)+b}
    else {se<-sqrt(rowSums(sweep(h^2*y*(1-y),2,n,"/")));H<-qnorm(1-alpha/2)*se;H1<-qnorm(1-alpha)*se}
    cbind(lo=q-H,hi=q+H,L=q-H1,q=q,W=rowSums(x))
  }
  xs<-list(M0=rep(0,length(ts)),M1=cap,M2=opt(n,cs,ts,B,D,p,"var"),
           M3=sweep(abs(sweep(y[,ts,drop=FALSE],1,y[,1],"-"))<=.05+1e-12,2,cap,"*"))
  for(nm in names(xs)) {
    ans[[paste0(nm,"a")]]<-weighted(xs[[nm]],FALSE)
    ans[[paste0(nm,"b")]]<-weighted(xs[[nm]],TRUE,if(nm=="M3") 2^length(ts) else 1)
  }
  ans$M4<-weighted(opt(n,cs,ts,B,D,p,"robust"),TRUE)
  ans$M7<-weighted(opt(n,cs,ts,B,D,p,"mse"),TRUE)
  for(nm in c("M5","M6")) {
    z<-if(nm=="M5") cpbox(count,n,cs,integer(),B,numeric()) else cpbox(count,n,cs,ts,B,D)
    ans[[nm]]<-cbind(z,L=z[,1],q=rep(NA_real_,R),W=rep(NA_real_,R))
  }
  ans
}
mean_or_na <- function(x) if(all(is.na(x))) NA_real_ else mean(x,na.rm=TRUE)
if(Sys.getenv("DIA_FUNCTIONS_ONLY")!="1") {
RNGkind("L'Ecuyer-CMRG")
set.seed(if(phase=="pilot") 2026121501L else 2026121502L)
stream <- .Random.seed
rows<-list();pairs<-list();failures<-list()
for(i in seq_len(nrow(config))) {
  s<-config[i,];R<-if(phase=="pilot") s$pilot_R else s$confirm_R
  assign(".Random.seed",stream,envir=.GlobalEnv);stream<-parallel::nextRNGStream(stream)
  n<-N[s$size,];b<-P[s$profile,];tau<-s$tau;theta<-c(.6,.6+b[2],.6-tau+b[1],.6+b[4],.6-tau+b[3],.6-tau+b[5])
  lay<-layout(s$k);cs<-lay$cs;ts<-lay$ts;B<-ifelse(cs==6,.04,.06);D<-c(s$D1,s$D2)[seq_along(ts)]
  valid0<-all(abs(theta[cs]-(.6-tau))<=B+1e-12)
  valid1<-valid0&&all(abs(theta[cs[seq_along(ts)]]-(.6-tau)-(theta[ts]-.6))<=D+1e-12)
  pop0<-project(matrix(theta,1),matrix(theta,1),cs,integer(),B,numeric())
  pop1<-project(matrix(theta,1),matrix(theta,1),cs,ts,B,D)
  count<-sapply(seq_len(6),function(j) rbinom(R,n[j],theta[j]))
  ans<-tryCatch(fit(count,n,s$k,c(s$D1,s$D2)),error=function(e)e)
  if(inherits(ans,"error")) {failures[[length(failures)+1]]<-data.frame(id=s$id,message=conditionMessage(ans));next}
  metric<-list()
  for(nm in names(ans)) {
    z<-ans[[nm]];ok<-is.finite(z[,"lo"]) & is.finite(z[,"hi"]);cover<-ok & z[,"lo"]<=tau+1e-12 & z[,"hi"]>=tau-1e-12
    declare<-is.finite(z[,"L"]) & z[,"L"]>threshold
    width<-ifelse(ok,z[,"hi"]-z[,"lo"],NA_real_)
    full<-if(anyNA(pop1)) NA_real_ else mean(ok & z[,"lo"]<=pop1[1,1]+1e-12 & z[,"hi"]>=pop1[1,2]-1e-12)
    mc<-cp(c(sum(cover),sum(declare)),R,.05)
    audit_cov_lower<-if(sum(cover)==0) 0 else qbeta(.05,sum(cover),R-sum(cover)+1)
    audit_decl_upper<-if(sum(declare)==R) 1 else qbeta(.95,sum(declare)+1,R-sum(declare))
    rows[[length(rows)+1]]<-data.frame(id=s$id,phase=s$phase,method=nm,R=R,tau=tau,valid0=valid0,valid1=valid1,
      coverage=mean(cover),coverage_mc_lo=mc[1,1],coverage_mc_hi=mc[1,2],coverage_audit_lower=audit_cov_lower,
      declare=mean(declare),declare_mc_lo=mc[2,1],declare_mc_hi=mc[2,2],declare_audit_upper=audit_decl_upper,
      full_revealed_set_coverage=full,width=mean_or_na(width),median_width=if(all(is.na(width))) NA_real_ else median(width,na.rm=TRUE),
      empty=mean(!ok),W=mean_or_na(z[,"W"]),bias=mean_or_na(z[,"q"]-tau),rmse=sqrt(mean_or_na((z[,"q"]-tau)^2)))
    metric[[nm]]<-list(declare=declare,width=width,cover=cover)
  }
  for(pair in list(c("M4","M0b"),c("M6","M5"),c("M4","M6"))) {
    a<-metric[[pair[1]]];b<-metric[[pair[2]]];d<-as.numeric(a$declare)-as.numeric(b$declare);w<-a$width-b$width;cw<-as.numeric(a$cover)-as.numeric(b$cover)
    pairs[[length(pairs)+1]]<-data.frame(id=s$id,comparison=paste(pair,collapse="-"),declare_diff=mean(d),declare_mcse=sd(d)/sqrt(R),coverage_diff=mean(cw),coverage_mcse=sd(cw)/sqrt(R),width_diff=mean_or_na(w),both_nonempty=mean(is.finite(w)))
  }
}
write.csv(do.call(rbind,rows),file.path(outdir,"summary.csv"),row.names=FALSE)
write.csv(do.call(rbind,pairs),file.path(outdir,"pairs.csv"),row.names=FALSE)
write.csv(if(length(failures)) do.call(rbind,failures) else data.frame(id=character(),message=character()),file.path(outdir,"failures.csv"),row.names=FALSE)
writeLines(capture.output(sessionInfo()),file.path(outdir,"sessionInfo.txt"))
if(length(failures)) stop("Scenario failures: inspect failures.csv")

}
