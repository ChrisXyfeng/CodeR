# Independent base-R replay; no actual project computation.
design <- function(p0,p1,alpha=.025,power=.8,limit=500L,lower=FALSE) {
  stopifnot(all(is.finite(c(p0,p1,alpha,power))),all(c(p0,p1,alpha,power)>0),all(c(p0,p1,alpha,power)<1),limit>=1,limit<=500)
  stopifnot(if(lower) p1<p0 else p1>p0)
  for(n in seq_len(limit)) {
    k <- if(lower) 0:n else n:0
    a <- if(lower) pbinom(k,n,p0) else pbinom(k-1,n,p0,lower.tail=FALSE)
    b <- if(lower) pbinom(k,n,p1) else pbinom(k-1,n,p1,lower.tail=FALSE)
    idx <- which(a<=alpha & b>=power)
    if(length(idx)) {
      j <- tail(idx,1)
      return(c(n=n,k=k[j],alpha=a[j],power=b[j]))
    }
  }
  stop("no feasible design")
}
h <- design(.8,.9); l <- design(.2,.1,lower=TRUE)
stopifnot(h["n"]==107,h["k"]==94,l["n"]==107,l["k"]==13)
stopifnot(abs(h["alpha"]-.023319145528521865)<1e-12,abs(h["power"]-.8191082360429728)<1e-12,max(abs(h[c("alpha","power")]-l[c("alpha","power")]))<1e-12)
drift <- pbinom(93,107,.83,lower.tail=FALSE)
stopifnot(abs(drift-.110620963000986)<1e-12,abs(pbinom(13,107,.17)-drift)<1e-12)
stopifnot(inherits(try(design(.8,.9,limit=106L),silent=TRUE),"try-error"))
stopifnot(abs(max(0,.82+.90-1)-.72)<1e-12,min(.82,.90)==.82)
print(h);print(l);print(drift);cat("PASS independent base R fixed-binomial reference\n")
