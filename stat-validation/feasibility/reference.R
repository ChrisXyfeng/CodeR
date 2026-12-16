# Generic synthetic feasibility diagnostics; no real study inputs.
# Tri-state eligibility: FALSE dominates UNKNOWN, unless an explicit non-reproducible rule remains.
combine_eligibility <- function(x) {
  stopifnot(length(x)>0L, all(x %in% c("PASS","FAIL","UNKNOWN","NOT_REPRODUCIBLE")))
  if (any(x=="FAIL")) return("FAIL")
  if (any(x=="NOT_REPRODUCIBLE")) return("NOT_REPRODUCIBLE")
  if (any(x=="UNKNOWN")) return("UNKNOWN")
  "PASS"
}
# Counts include all eligible target IDs; never condition on successful measurement.
availability <- function(ids, events, lo, hi) {
  stopifnot(!anyNA(ids), !anyDuplicated(ids), lo<=hi,
    all(c("id","day","component","sample","valid") %in% names(events)),
    !anyNA(events$id), all(events$id %in% ids),
    all(events$component %in% c("X","Z")),
    is.logical(events$valid))
  s <- vapply(ids, function(id) {
    e <- events[events$id==id & !is.na(events$day) & events$day>=lo & events$day<=hi,,drop=FALSE]
    if (!nrow(e)) return("NO_WINDOW_RECORD")
    v <- e[!is.na(e$valid) & e$valid,,drop=FALSE]
    if (!all(c("X","Z") %in% v$component)) return("INCOMPLETE_OR_INVALID")
    # Require explicit common specimen identifier and identical date; never treat same-day alone as paired.
    x <- v[v$component=="X" & !is.na(v$sample) & nzchar(v$sample),,drop=FALSE]
    z <- v[v$component=="Z" & !is.na(v$sample) & nzchar(v$sample),,drop=FALSE]
    p <- merge(x,z,by=c("sample","day"))
    if (!nrow(p)) return("PAIR_UNCONFIRMED")
    "PAIR_AVAILABLE"
  }, character(1))
  lev <- c("NO_WINDOW_RECORD","INCOMPLETE_OR_INVALID","PAIR_UNCONFIRMED","PAIR_AVAILABLE")
  table(factor(s,levels=lev))
}
# Pure synthetic fixed fixture; components intentionally arbitrary, no outcome values.
e <- data.frame(id=c("a","a","b","b","c","c","d","e","e","f","f"),
 day=c(9,9,10,10,10,10,11,8,8,12,12),
 component=c("X","Z","X","Z","X","Z","X","X","Z","X","Z"),
 sample=c("a1","a1",NA,NA,"c1","c2","d1","e1","e1","f1","f1"),
 valid=c(TRUE,TRUE,TRUE,TRUE,TRUE,TRUE,TRUE,TRUE,TRUE,TRUE,NA))
out <- availability(letters[1:7],e,9,12)
stopifnot(identical(as.integer(out),c(2L,2L,2L,1L)),sum(out)==7,
 combine_eligibility(c("PASS","UNKNOWN"))=="UNKNOWN",
 combine_eligibility(c("PASS","NOT_REPRODUCIBLE"))=="NOT_REPRODUCIBLE",
 combine_eligibility(c("FAIL","UNKNOWN","NOT_REPRODUCIBLE"))=="FAIL",
 combine_eligibility(c("PASS","PASS"))=="PASS",
 sum(availability(character(0),e[FALSE,],9,12))==0)
bad <- try(availability(c("a","a"),e[FALSE,],9,12),silent=TRUE)
stopifnot(inherits(bad,"try-error"))
cat("Generic feasibility fixture PASS; denominator=7; counts=",paste(as.integer(out),collapse=","),"\n",sep="")
