# Purely synthetic. Amounts in model currency units; no product, secret price or real records.
old <- c(100,110,120,130,140); candidates <- seq(50,90,10); overlap <- seq(10,18,2)
uptake <- c(.25,.4,.5,.6,.75); mix <- c(selfpay=.4, comparator=.3, untreated=.3)
budget <- function(old,candidates,overlap,uptake,mix) {
 stopifnot(length(old)==length(candidates),length(old)==length(overlap),length(old)==length(uptake),
     all(old>=0),all(candidates>=overlap),all(overlap>=0),all(overlap<=old),
     all(uptake>=0 & uptake<=1),abs(sum(mix)-1)<1e-10,all(mix>=0))
 starts<-(candidates-overlap)*uptake
 courses <- starts+c(0,head(starts,-1L))*.5
 baseline <- 100*.8*old+30*mix["comparator"]*courses
 proposed <- 80*.8*(old+courses)
 data.frame(year=seq_along(old),starts,clinical_new=unname(mix["untreated"])*starts,new_courses=courses,
    baseline=unname(baseline),proposal=proposed,delta=unname(proposed-baseline))
}
x<-budget(old,candidates,overlap,uptake,mix)
print(x,digits=11,row.names=FALSE)
stopifnot(max(abs(x$delta-c(-1050,-429,148,802,1786)))<1e-6)
stopifnot(abs(sum(head(x$delta,3L))+1331)<1e-6,abs(sum(x$delta)-1257)<1e-6)
tail_q <- .5*tail(x$starts,1)
tail_baseline <- 30*mix["comparator"]*tail_q; tail_policy <- 64*tail_q
stopifnot(abs(tail_policy-1728)<1e-6,abs(tail_policy-tail_baseline-1485)<1e-6)
stopifnot(inherits(try(budget(old,candidates,c(51,overlap[-1]),uptake,mix),silent=TRUE),"try-error"))
cat("SYNTHETIC CASE6 PASS; 3y=",sum(head(x$delta,3L))," 5y=",sum(x$delta)," tail difference=",tail_policy-tail_baseline,"\n")
