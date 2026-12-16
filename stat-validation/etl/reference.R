# DG3: built-in synthetic R ETL fixture. No patient input, file IO or real source access.
# Reference internal model only; not CDISC or OMOP conformance.
fixture <- function() {
 raw<-data.frame(
   row_id=sprintf("R%02d",1:12),
   source=c(rep("S1",8),rep("S2",4)),
   local_id=c("a","a","a","b","b","z","a","a","a","a","q","a"),
   event_id=c("e1","e1","e2","e3","e3","e4","e5","e6","e1","e7","e8","e9"),
   event_type=c("order","order","admin","admin","admin","admin","admin","admin","admin","admin","admin","result"),
   event_day=c("2026-01-01","2026-01-01","2026-01-02","2026-01-03","2026-01-03","2026-01-03","2026-02-30","2026-01-05","2026-01-02","2026-01-03","2026-01-03","2026-01-05"),
   value=c(1000,1000,1000,2,3,1,1,2,1,1,1,NA_real_),
   unit=c("mg","mg","mg","g","g","g","g","unknown","g","g","g",NA_character_),
   stringsAsFactors=FALSE)
 links<-data.frame(source=c("S1","S1","S2","S2","S2"),local_id=c("a","b","a","q","q"),
                   person=c("P1","P2","P1","P3","P4"),stringsAsFactors=FALSE)
 list(raw=raw,links=links)
}
synthetic_etl <- function() {
 f<-fixture();raw<-f$raw; links<-f$links
 stopifnot(!anyDuplicated(raw$row_id))
 ledger<-data.frame(row_id=raw$row_id,state=rep("pending",nrow(raw)),target_id=rep(NA_character_,nrow(raw)),reason=rep(NA_character_,nrow(raw)),stringsAsFactors=FALSE)
 target<-data.frame(target_id=character(),person=character(),event_type=character(),event_day=character(),original_value=numeric(),original_unit=character(),value_g=numeric(),source=character(),event_id=character(),row_id=character(),stringsAsFactors=FALSE)
 # Scoped compound key; no cross-source merging by coincident event/local ID.
 groups<-split(seq_len(nrow(raw)),paste(raw$source,raw$event_id,sep=":"))
 payload<-setdiff(names(raw),"row_id")
 for (idx in groups) {
  idx<-idx[order(raw$row_id[idx])]
  i<-idx[1];x<-raw[i,,drop=FALSE]
  if(nrow(unique(raw[idx,payload,drop=FALSE]))!=1L){
    ledger$state[idx]<-"quarantine";ledger$reason[idx]<-"conflicting_source_key";next
  }
  p<-unique(links$person[links$source==x$source & links$local_id==x$local_id])
  parsed<-tryCatch(as.Date(x$event_day,format="%Y-%m-%d"),error=function(e)as.Date(NA_character_))
  date_ok<-!is.na(parsed) && identical(format(parsed,"%Y-%m-%d"),x$event_day)
  why<-if(length(p)!=1L)if(length(p)==0L)"unlinked"else "ambiguous_link" else if(!date_ok)"invalid_date" else if(x$event_type %in% c("order","admin") && (is.na(x$value)||!is.finite(x$value)||!x$unit %in% c("g","mg")))"unsupported_value_or_unit" else if(!x$event_type %in% c("order","admin","result"))"unknown_event_type" else NA_character_
  if(!is.na(why)){ledger$state[idx]<-"quarantine";ledger$reason[idx]<-why;next}
  id<-paste(x$source,x$event_id,sep=":")
  vg<-if(x$event_type %in% c("order","admin"))x$value*(if(x$unit=="mg") .001 else 1) else NA_real_
  target<-rbind(target,data.frame(target_id=id,person=p,event_type=x$event_type,event_day=x$event_day,original_value=x$value,original_unit=x$unit,value_g=vg,source=x$source,event_id=x$event_id,row_id=x$row_id,stringsAsFactors=FALSE))
  ledger$state[i]<-"retained";ledger$target_id[i]<-id;ledger$reason[i]<-"mapped"
  if(length(idx)>1L){dup<-idx[-1];ledger$state[dup]<-"duplicate_exact";ledger$target_id[dup]<-id;ledger$reason[dup]<-"identical_payload_within_source_key"}
 }
 stopifnot(!any(ledger$state=="pending"),!anyDuplicated(target$target_id),nrow(ledger)==nrow(raw),
   sum(ledger$state=="retained")==nrow(target),
   all(ledger$target_id[ledger$state!="quarantine"] %in% target$target_id),
   all(is.na(ledger$target_id[ledger$state=="quarantine"])),identical(raw,f$raw))
 list(target=target[order(target$target_id),],ledger=ledger,actual_project_execution=FALSE,ffp_confirmed=FALSE,release=FALSE)
}
self_test <- function() {
 a<-synthetic_etl();b<-synthetic_etl();stopifnot(identical(a,b))
 l<-a$ledger;t<-a$target
 stopifnot(nrow(t)==5L,sum(l$state=="duplicate_exact")==1L,sum(l$state=="quarantine")==6L,
  identical(l$reason[c(4,5,6,7,8,11)],c("conflicting_source_key","conflicting_source_key","unlinked","invalid_date","unsupported_value_or_unit","ambiguous_link")),
  all(t$person=="P1"),sum(t$event_type=="order")==1L,sum(t$event_type=="admin")==3L,
  all(t$value_g[t$event_type %in% c("order","admin")]==1),
  is.na(t$value_g[t$event_type=="result"]),is.na(t$original_value[t$event_type=="result"]),
  all(c("S1:e1","S2:e1") %in% t$target_id),
  l$target_id[1]==l$target_id[2],!a$release,!a$actual_project_execution,!a$ffp_confirmed)
 print(l);print(t)
 cat("PASS DG3 deterministic synthetic ETL: 12 rows reconciled, 5 targets, 1 exact duplicate, 6 quarantined; no clinical validation or release\n")
}
if(sys.nframe()==0L)self_test()
