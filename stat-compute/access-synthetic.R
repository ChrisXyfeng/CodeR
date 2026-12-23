# Controlled, entirely synthetic fixtures: arbitrary currency units, no client data or real prices.
# Base R 4.x; source from the existing public synthetic CI or run Rscript access-synthetic.R.
local({
options(digits=16)
O<-list()
record<-function(id,...){x<-c(...);stopifnot(!is.null(names(x)),all(is.finite(x)));O[[id]]<<-x}
eq<-function(a,b,t=1e-8)stopifnot(length(a)==length(b),all(abs(a-b)<=t*pmax(1,abs(b))))
# T01 efficiency frontier: discard strict, then extended dominance on sorted effect axis.
c0<-c(S=100,A=170,B=180,D=150);q<-c(S=1,A=1.2,B=1.6,D=.8)
strict<-sapply(seq_along(q),function(i)any(q>=q[i]&c0<=c0[i]&(q>q[i]|c0<c0[i])))
f<-names(sort(q[!strict]));repeat{sl<-diff(c0[f])/diff(q[f]);bad<-which(diff(sl)<=0);if(!length(bad))break;f<-f[-(bad[1]+1)]}
stopifnot(identical(f,c("S","B")));eq(-10/.2,10/(-.2))
record("T01",dc=80,dq=.6,icer=unname(diff(c0[f])/diff(q[f])),nmb=150*.6-80,strict=sum(strict),extended=length(q)-sum(strict)-length(f),neg_icer=-10/.2)
# T02 one common unit price, 3 units per strategy difference, 40 other cost offset.
prices<-c(60,80,90);dc<-3*prices-40;inmb<-500*.4-dc;ep<-uniroot(function(z)500*.4-(3*z-40),c(0,150))$root;eq(ep,80);eq(inmb[2],0)
record("T02",price=ep,dc60=dc[1],icer60=dc[1]/.4,nmb60=inmb[1],nmb90=inmb[3])
# T03 mutually exclusive death/other exit, then birthday migration among surviving children.
n<-c(100,180);active<-sum(n);dth<-out<-age<-0
for(t in 1:5){new<-c(10+8-2,12+6-3); n<-n+new;d<-n*c(.01,.03);e<-n*c(.04,.02);a<-(n[1]-d[1]-e[1])*.2;n<-n-d-e+c(-a,a);dth<-dth+sum(d);out<-out+sum(e);age<-age+a;active<-active+sum(new);eq(sum(n)+dth+out,active)}
record("T03",child5=n[1],adult5=n[2],age_migrations=age,deaths=dth,other_exits=out,unique_new=5*31)
# T04-06 cohort contribution matrix. Eligible incident cohorts are disjoint across years.
# Old annual users are independent annual person-years including overlap. Starts at start of year; second year only on continuation.
bia<-function(nscale=1,uptakescale=1,p=90,continuation=.7,scope=1){
 old<-seq(100,116,4); new<-seq(30,70,10);dual<-4:8
 u<-c(.2,.35,.5,.6,.7)*uptakescale
 stopifnot(all(u>=0 & u<=1),continuation>=0,continuation<=1,p>=0,nscale>=0,scope>=0,scope<=1)
 eligible<-(new-dual)*nscale*scope; starts<-eligible*u
 exposure<-matrix(0,5,6); for(i in 1:5){exposure[i,i]<-starts[i];exposure[i,i+1]<-starts[i]*continuation}
 act<-colSums(exposure)[1:5]
 old_delta<-old*(p-100)*.7; new_delta<-act*(p*.7-.5*50*.7)
 # same fund comparisons: counterfactual self-payers pay outside fund; comparator displaced only in 50%.
 list(starts=starts,active=act,delta=old_delta+new_delta,old=old_delta,new=new_delta,tail=colSums(exposure)[6],dual=sum(dual))
}
m<-bia();eq(m$active[2],(40-5)*.35+.7*(30-4)*.2)
record("T04",three=sum(m$delta[1:3]),five=sum(m$delta),year1=m$delta[1],year5=m$delta[5],course_tail=m$tail)
record("T05",existing_funded=100,initiations=sum(m$starts),private_conversion=sum(m$starts)*.3,current_comparator_switch=sum(m$starts)*.5,new_clinical=sum(m$starts)*.2)
record("T06",net5=sum(m$delta),old5=sum(m$old),new5=sum(m$new),overlap5=m$dual,nopricechange=sum(bia(p=100)$delta),noscope=sum(bia(scope=0)$delta))
# T07 three-state time-inhomogeneous half-cycle model; death before progression each cycle; age and time clocks distinct.
ped<-function(effect){ x<-c(1,0,0);qal<-cost<-0; for(i in 1:8){age<-15+i; pa<-age<18; hd<-if(pa).01 else .025; sd<-if(pa).04 else .10; prog<-if(pa).10 else .14
 rr<-if(effect=="none")1 else if(effect=="persist").60 else if(i<=2).60 else if(i<=4).80 else 1
 P<-rbind(c((1-hd)*(1-prog*rr),(1-hd)*prog*rr,hd),c(0,1-sd,sd),c(0,0,1));eq(rowSums(P),rep(1,3))
 y<-as.vector(x%*%P);eq(sum(y),1);h<-(x+y)/2;discount<-1.03^(i-.5)
 qal<-qal+sum(h*c(if(pa).93 else .86,if(pa).65 else .54,0))/discount
 cost<-cost+sum(h*c(100,500,0))/discount;x<-y}
 c(q=qal,cost=cost,dead=x[3])}
p0<-ped("none");pw<-ped("wane");pp<-ped("persist");stopifnot(pp[1]>pw[1],pw[1]>p0[1])
record("T07",q_control=unname(p0[1]),q_wane=unname(pw[1]),q_persist=unname(pp[1]),death_wane=unname(pw[3]),cost_wane=unname(pw[2]))
# T08 signed claim lines: [total, covered, fund, individual account, household cash, other]. Ledger, not social resource cost.
lines<-rbind(c(800,650,400,60,310,30),c(500,350,200,50,230,20),c(-100,-100,-50,-10,-40,0))
eq(lines[,1],rowSums(lines[,3:6]));agg<-colSums(lines);eq(agg,c(1200,900,550,100,500,50))
record("T08",total=agg[1],covered=agg[2],out_of_list=agg[1]-agg[2],fund=agg[3],account=agg[4],cash=agg[5],other=agg[6])
# T09 exact finite joint PSA (not MC; no RNG). 0.4/0.1/0.1/0.4 joint cells.
DQ<-c(.12,.12,.28,.28);DC<-c(1500,4500,1500,4500);w<-c(.4,.1,.1,.4);nm<-20000*DQ-DC
mu<-sum(DQ*w);mc<-sum(DC*w);rho<-sum(w*(DQ-mu)*(DC-mc))/sqrt(sum(w*(DQ-mu)^2)*sum(w*(DC-mc)^2))
eq(rho,.6);record("T09",rho=rho,mean_inmb=sum(w*nm),ceac=sum(w[nm>0]),indep_ceac=mean(nm>0),evpi=sum(w*pmax(nm,0))-max(0,sum(w*nm)))
# T10 unweighted factorial budget scenarios: do not claim probabilistic intervals.
g<-expand.grid(nscale=c(.8,1.2),uptakescale=c(.75,1.25),p=c(80,100),continuation=c(.50,.85),scope=c(.5,1))
zz<-apply(g,1,function(v)sum(do.call(bia,as.list(v))$delta));record("T10",scenarios=nrow(g),low=min(zz),high=max(zz),base=sum(m$delta))
# T11 fixed installments; outcome-gated cash, unresolved amounts and refunds. Due dates not service costs.
up<-c(10000,0,0);fixed<-c(4000,3000,3000);gate<-c(4000,30*75,30*50+30*4);rebate<-c(10000,-15*20,-5*20)
pv<-function(cash)sum(cash/1.03^(0:2));eq(sum(up),sum(fixed));stopifnot(pv(fixed)<pv(up))
record("T11",upfront=sum(up),fixed=sum(fixed),fixed_pv=pv(fixed),conditional_cash=sum(gate),conditional_pv=pv(gate),pending_lower=0,pending_upper=300,refunded_net=sum(rebate),refunded_pv=pv(rebate))
# T12 distinct negative rule assertions; strict technical guards for these synthetic fixtures only.
valid<-list(ids=c("one","two"),p=c(.2,.8),shares=c(.35,.65),n=c(2,5),mode="nominal_cash",booking=1L,due=1L,admitted=c("old","new"),covered=c("old","new"),old_delta=-700,claimed_fund=550,labels=c("cost","utility"))
validate<-function(z){
 stopifnot(!anyDuplicated(z$ids),all(is.finite(z$p)),all(z$p>=0 & z$p<=1),
           all(z$shares>=0),sum(z$shares)<=1+1e-12,all(z$n>=0),z$mode=="nominal_cash",
           z$booking>=z$due,all(z$admitted %in% z$covered),
           abs(z$old_delta-bia()$old[1])<1e-8,abs(z$claimed_fund-agg[3])<1e-8,
           identical(z$labels,c("cost","utility")));TRUE}
stopifnot(validate(valid))
mutations<-list(ids=c("one","one"),p=c(-.01,1.01),shares=c(.6,.55),n=-1,mode="discounted",booking=0L,
                admitted=c("old","outside"),old_delta=0,claimed_fund=1200,labels=c("utility","cost"))
caught<-vapply(names(mutations),function(k){z<-valid;z[[k]]<-mutations[[k]];inherits(try(validate(z),silent=TRUE),"try-error")},logical(1))
stopifnot(all(caught));record("T12",rejected=sum(caught),expected=10)
# Emit machine-readable, locale-independent numeric rows and log marker for independent comparison.
for(id in names(O)){for(nm in names(O[[id]])){cat(sprintf("CRA_NUM|%s|%s|%.15g\n",id,nm,O[[id]][[nm]]))}}
cat("CRA_SYNTHETIC 12/12 groups executed; 10/10 intentional invalid inputs rejected.\n"); print(sessionInfo())
})
