# Generic synthetic rule checks. No real clinical parameters or data.
normalize_key <- function(x) toupper(trimws(x))
classify <- function(values, dictionary) {
  stopifnot(all(c("alias","class") %in% names(dictionary)),
    !anyNA(dictionary$alias), !anyNA(dictionary$class),
    all(nzchar(normalize_key(dictionary$alias))), all(nzchar(dictionary$class)))
  values <- normalize_key(values)
  values <- values[!is.na(values) & nzchar(values)]
  if (!length(values)) return("UNKNOWN")
  hits <- unique(dictionary$class[normalize_key(dictionary$alias) %in% values])
  if (length(hits)>1L) return("CONFLICT")
  if (!length(hits)) return("UNMAPPED")
  # No silent inference from unmapped nonempty component.
  if (any(!values %in% normalize_key(dictionary$alias))) return("PARTIAL")
  hits
}
# Unit conversion only with explicit rule, dimension and verified method.
convert <- function(value, unit, method, rules) {
  stopifnot(length(value)==1L,length(unit)==1L,length(method)==1L)
  if (is.na(value)||!is.finite(value)||is.na(unit)||is.na(method)) return(NA_real_)
  r <- rules[which(rules$unit==unit & rules$method==method),,drop=FALSE]
  if(nrow(r)!=1L || !is.finite(r$factor)||r$factor<=0) return(NA_real_)
  value*r$factor
}
# Relative-day selection, only by valid time and status. Conflicting ties unresolved.
select_time <- function(d, target, lo, hi) {
  stopifnot(is.numeric(d$day),is.logical(d$valid),!anyNA(d$key),
            !anyDuplicated(d$key),lo<=target,target<=hi)
  i <- which(!is.na(d$day)&is.finite(d$day)&d$day>=lo&d$day<=hi&!is.na(d$valid)&d$valid)
  if(!length(i)) return(list(status="NO_VALID",key=NA_character_))
  best <- i[abs(d$day[i]-target)==min(abs(d$day[i]-target))]
  if(length(best)!=1L) return(list(status="TIE_UNRESOLVED",key=NA_character_))
  list(status="SELECTED",key=d$key[best])
}
# Complete-reference design-weighted point estimates only; explicit stratum probabilities.
# Unknown reference/algorithm or zero inclusion probability blocks computation.
weighted_metrics <- function(x, frame) {
  stopifnot(!anyDuplicated(frame$stratum),!anyNA(frame$stratum),
    !anyNA(frame$prob),all(is.finite(frame$prob)),all(frame$prob>0&frame$prob<=1),
    !anyDuplicated(x$id),!anyNA(x$id),!anyNA(x$stratum),
    all(x$stratum %in% frame$stratum))
  if(!setequal(unique(x$stratum),frame$stratum) || anyNA(x$reference) || anyNA(x$algorithm)) return(NULL)
  stopifnot(all(x$reference %in% c(0,1)),all(x$algorithm %in% c(0,1)))
  w <- 1/frame$prob[match(x$stratum,frame$stratum)]
  a <- sum(w[x$reference==1&x$algorithm==1]); b <- sum(w[x$reference==0&x$algorithm==1])
  c <- sum(w[x$reference==1&x$algorithm==0]); d <- sum(w[x$reference==0&x$algorithm==0])
  ratio <- function(n,m) if(m>0) n/m else NA_real_
  c(TP=a,FP=b,FN=c,TN=d,Se=ratio(a,a+c),Sp=ratio(d,b+d),PPV=ratio(a,a+b),NPV=ratio(d,c+d))
}
dict <- data.frame(alias=c("AA","A1","BB"),class=c("A","A","B"))
stopifnot(classify(c(" aa ","A1"),dict)=="A",classify(c("AA","BB"),dict)=="CONFLICT",
  classify(c("AA","unseen"),dict)=="PARTIAL",classify("unseen",dict)=="UNMAPPED",
  classify(c(NA,""),dict)=="UNKNOWN")
rules <- data.frame(unit=c("u","v"),method=c("m","m"),factor=c(1,10))
stopifnot(convert(2,"v","m",rules)==20,is.na(convert(2,"v","n",rules)),
  is.na(convert(2,NA,"m",rules)),is.na(convert(2,"v","m",rbind(rules,rules[2,]))))
f <- data.frame(key=c("p","q","r","s"),day=c(7,9,11,13),valid=c(TRUE,TRUE,TRUE,TRUE),value=c(99,2,5,1))
stopifnot(select_time(f,10,8,12)$status=="TIE_UNRESOLVED",
  select_time(f,9,8,12)$key=="q",select_time(f,10,10,10)$status=="NO_VALID")
f$value <- rev(f$value)
stopifnot(select_time(f,9,8,12)$key=="q")
# Synthetic design: positive stratum sampled fully, negative stratum sampled half.
x <- data.frame(id=letters[1:6],stratum=c(rep("p",3),rep("n",3)),
  algorithm=c(1,1,1,0,0,0),reference=c(1,1,0,1,0,0))
frame <- data.frame(stratum=c("p","n"),prob=c(1,.5))
m <- weighted_metrics(x,frame)
stopifnot(isTRUE(all.equal(unname(m),c(2,1,2,4,.5,.8,2/3,2/3))),
  is.null(weighted_metrics(x[x$stratum=="p",],frame)))
x$reference[1]<-NA
stopifnot(is.null(weighted_metrics(x,frame)),
  inherits(try(weighted_metrics(x,transform(frame,prob=c(1,0))),silent=TRUE),"try-error"))
cat("Generic mapping, unit, time and weighted validation fixtures PASS\n")
print(m)
