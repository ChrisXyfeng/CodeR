# GR6: two-stage synthetic static regimes. No patient input.
# A0 random .5; L1 affected by A0, A1 depends on L1; Y binary.
# Only saturated g-formula is estimated from observed cells here.
# HT/Hajek use true g; AIPW uses fixed oracle or deliberately wrong nuisance.
# No general learned longitudinal AIPW, TMLE, DML or clinical qualification.
pop <- function(s) {
  z<-expand.grid(Y=0:1,B=0:1,L=0:1,A=0:1)
  a<-z$A;l<-z$L;b<-z$B;y<-z$Y
  pr<-ifelse(a==1,.25,.75);e<-ifelse(l==1,1-s,s)
  q<-.1+.15*a+.1*b+.4*l
  bern<-function(x,p)ifelse(x==1,p,1-p)
  p<-.5*0+.5*bern(l,pr)*bern(b,e)*bern(y,q)
  stopifnot(abs(sum(p)-1)<1e-12,all(p>0))
  list(z=z,p=p,e=e)
}
score <- function(z,e,d,gok,qok){
 a<-z$A;l<-z$L;b<-z$B;y<-z$Y
 m<-as.numeric(a==d);adh<-m*(b==d)
 q2<-if(qok).1+.25*d+.4*l else rep(.35,nrow(z))
 q1<-if(qok).1+.25*d+.4*(if(d==1).25 else .75) else .35
 gd<-if(d==1)e else 1-e
 w<-if(gok)adh/(.5*gd) else adh/.25
 q1+m/.5*(q2-q1)+w*(y-q2)
}
reference <- function(n,s,seed,R=5000L){
 x<-pop(s);z<-x$z;a<-z$A;l<-z$L;b<-z$B;y<-z$Y;e<-x$e
 set.seed(seed)
 C<-t(rmultinom(R,n,x$p))
 vals<-list();scores<-list()
 for(d in 0:1){
  m<-a==d;adh<-m & b==d
  gd<-if(d==1)e else 1-e;w<-adh/(.5*gd)
  total<-function(v)as.vector(C%*%v)
  gf<-rep(0,R);ok<-rep(TRUE,R);na<-total(m)
  for(j in 0:1){
    cell<-adh & l==j;den<-total(cell)
    ok<-ok & den>0 & na>0
    gf<-gf+total(m & l==j)/na*total(cell*y)/den
  }
  gf[!ok]<-NA_real_
  ht<-total(w*y)/n
  ss<-list(score(z,e,d,TRUE,TRUE),score(z,e,d,FALSE,TRUE),score(z,e,d,TRUE,FALSE),score(z,e,d,FALSE,FALSE))
  vals[[d+1]]<-cbind(crude=total(adh*y)/total(adh),gformula=gf,ht_true=ht,hajek_true=ht/(total(w)/n),
                      aipw_oracle=total(ss[[1]])/n,aipw_Q_only=total(ss[[2]])/n,aipw_g_only=total(ss[[3]])/n,aipw_both_wrong=total(ss[[4]])/n)
  scores[[d+1]]<-ss[[1]]
 }
 V<-vals[[2]]-vals[[1]]
 sc<-scores[[2]]-scores[[1]]
 est<-as.vector(C%*%sc)/n
 se<-sqrt(pmax(0,(as.vector(C%*%(sc^2))-n*est^2)/(n-1)/n))
 cov<-mean(se>0 & abs(est-.05)<=qnorm(.975)*se)
 out<-do.call(rbind,lapply(seq_len(ncol(V)),function(i){
  v<-V[,i];v<-v[is.finite(v)]
  data.frame(n=n,s=s,seed=seed,reps=R,method=colnames(V)[i],valid=length(v),bias=mean(v)-.05,rmse=sqrt(mean((v-.05)^2)),sd=sd(v),mcse_bias=sd(v)/sqrt(length(v)),coverage_all=if(i==5)cov else NA_real_)
 }))
 out
}
self_test<-function(){
 near<-function(x,y)stopifnot(isTRUE(all.equal(unname(x),unname(y),tolerance=1e-10)))
 # Exact population targets and score means, all four nuisance combinations.
 for(s in c(.2,.02)){
  x<-pop(s);p<-x$p;z<-x$z
  for(k in list(c(TRUE,TRUE),c(FALSE,TRUE),c(TRUE,FALSE))){
   near(sum(p*(score(z,x$e,1,k[1],k[2])-score(z,x$e,0,k[1],k[2]))),.05)
  }
  stopifnot(abs(sum(p*(score(z,x$e,1,FALSE,FALSE)-score(z,x$e,0,FALSE,FALSE)))-.05)>.1)
 }
 # Heterogeneous point-treatment targets; do not conflate ATO and ATE.
 p<-c(.7,.3);e<-c(.1,.8);delta<-c(.05,.4)
 av<-function(w)sum(w*delta)/sum(w)
 near(c(av(p),av(p*e),av(p*(1-e)),av(p*e*(1-e))),c(.155,.3209677419354839,.08043478260869565,.20135135135135132))
 grid<-expand.grid(s=c(.2,.02),n=c(400,1200))
 all<-do.call(rbind,lapply(seq_len(nrow(grid)),function(i)reference(grid$n[i],grid$s[i],2026121600L+i)))
 print(all,row.names=FALSE,digits=9)
 # Directional engineering checks, not nominal coverage acceptance.
 a<-subset(all,n==400 & s==.02 & method=="gformula")
 stopifnot(a$valid<5000L,a$valid>4000L)
 stopifnot(all(subset(all,method=="aipw_both_wrong")$bias>.1),
           all(abs(subset(all,method=="aipw_Q_only")$bias)<.02),
           all(abs(subset(all,method=="aipw_g_only")$bias)<.04))
 stopifnot(subset(all,n==400 & s==.02 & method=="gformula")$rmse > subset(all,n==400 & s==.2 & method=="gformula")$rmse)
 cat("PASS GR6 longitudinal exact identities and independent R synthetic simulation; no clinical qualification\n")
}
if(sys.nframe()==0L)self_test()
