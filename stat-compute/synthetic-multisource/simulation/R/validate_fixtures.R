# From Study-1: Rscript simulation/R/validate_fixtures.R <fixture-dir>
args <- commandArgs(trailingOnly=TRUE)
stopifnot(length(args)==1)
folder <- args[1]
# Source only functions, bypass the run script command line via isolated environment.
e <- new.env()
e$commandArgs <- function(trailingOnly=FALSE) character()
Sys.setenv(DIA_FUNCTIONS_ONLY="1")
sys.source("simulation/R/run_simulation.R",envir=e)
Sys.unsetenv("DIA_FUNCTIONS_ONLY")
counts <- read.csv(file.path(folder,"fixture_counts.csv"))
expected <- read.csv(file.path(folder,"fixture_expected.csv"),na.strings=c("","NA"))
actual <- list()
for(case in unique(counts$case)) {
  s <- counts[counts$case==case,]
  z <- e$fit(as.matrix(s[paste0("c",1:6)]),e$N[s$size[1],],s$k[1],c(s$D1[1],s$D2[1]))
  for(m in names(z)) actual[[length(actual)+1]] <- data.frame(case=case,row=s$row,method=m,z[[m]],check.names=FALSE)
}
actual <- do.call(rbind,actual)
key <- c("case","row","method")
stopifnot(!anyDuplicated(actual[key]),!anyDuplicated(expected[key]),nrow(actual)==nrow(expected))
joined <- merge(actual,expected,by=key,suffixes=c(".r",".py"),all=TRUE)
stopifnot(nrow(joined)==nrow(expected))
errors <- numeric()
for(v in c("lo","hi","L","q","W")) {
  a<-joined[[paste0(v,".r")]]; b<-joined[[paste0(v,".py")]]
  stopifnot(identical(is.na(a),is.na(b)))
  d<-abs(a-b); errors[v]<-max(c(0,d[is.finite(d)]))
}
stopifnot(all(errors<2e-6))
# Closed inclusion at exactly 5 pp; all dual groups use equal source shares.
n<-rep(100,6); cts<-matrix(c(50,55,40,45,40,40),1)
z<-e$fit(cts,n,3,c(.03,.03))
stopifnot(abs(z$M3a[1,"W"]-2/3)<1e-10)
# CP endpoints: zero and all events.
cp<-e$cp(c(0,10),10,.05)
stopifnot(cp[1,1]==0,cp[2,2]==1,abs(cp[1,2]-(1-.025^(1/10)))<1e-12)
write.csv(data.frame(metric=names(errors),max_abs_error=as.numeric(errors)),file.path(folder,"cross_language_errors.csv"),row.names=FALSE)
writeLines(c(sprintf("PASS: %d fixture-method rows; %d designs",nrow(joined),length(unique(counts$case))),capture.output(print(errors))),file.path(folder,"validation.txt"))
print(errors)
