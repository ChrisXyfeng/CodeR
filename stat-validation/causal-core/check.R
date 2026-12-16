# Generic finite-distribution reference. No project data or clinical use.
args <- commandArgs(TRUE); stopifnot(length(args)==2)
source(args[1]); source(args[2])
eq <- function(x,y) stopifnot(isTRUE(all.equal(unname(x),unname(y),tolerance=1e-8)))
C <- matrix(c(360,40,70,30,50,50,160,240),2,byrow=TRUE)
g <- c(.2,.8); q0 <- c(.1,.5); q1 <- c(.3,.6)
truth <- .15
a <- binary_ate_reference(C,g,q0,q1)
eq(a,rep(truth,5))
qwrong0 <- c(.2,.2); qwrong1 <- c(.4,.4); gwrong <- c(.5,.5)
b <- binary_ate_reference(C,g,qwrong0,qwrong1)
d <- binary_ate_reference(C,gwrong,q0,q1)
e <- binary_ate_reference(C,gwrong,qwrong0,qwrong1)
eq(b["AIPW"],truth); eq(d["AIPW"],truth); eq(e["AIPW"],.36)
eq(b["TMLE"],truth); eq(d["TMLE"],truth); eq(e["TMLE"],.36)
# Exact population remainder for AIPW with limiting nuisance functions.
remainder <- sum(.5*(gwrong-g)*((qwrong1-q1)/gwrong+(qwrong0-q0)/(1-gwrong)))
eq(e["AIPW"]-truth,remainder)
# Empirical fitted-cell AIPW and sandwich vs independent cell IF check.
for (gg in c(TRUE,FALSE)) for (qq in c(TRUE,FALSE)){
  z <- stacked_aipw_reference(C,gg,qq)
  eq(z$estimate,if(gg||qq) truth else .36)
  stopifnot(all(is.finite(z$se)),all(z$se>0))
  print(list(g_correct=gg,q_correct=qq,estimate=z$estimate,se=z$se))
}
# An unsupported stratum must fail rather than receive a fabricated estimate.
bad <- C; bad[1,3:4] <- 0
stopifnot(inherits(try(binary_ate_reference(bad,g,q0,q1),silent=TRUE),"try-error"))
# A and U independent; Y=U; selection S=1 iff A=1 or U=1.
z <- expand.grid(A=0:1,U=0:1); z$Y<-z$U; z$S<-z$A==1|z$U==1
eq(with(z,mean(Y[A==1])-mean(Y[A==0])),0)
eq(with(z,mean(Y[A==1&S])-mean(Y[A==0&S])),-.5)
cat("PASS fixed binary ATE, DR remainder, TMLE, stacked IF, positivity and collider checks\n")
print(rbind(both_correct=a,Q_wrong=b,g_wrong=d,both_wrong=e))
sessionInfo()
