# KDIGO creatinine branch only. No urine output/RRT/pediatric eGFR is inferred.
.akiDatetimeProjection <- function(ctx,source) {
  ev<-ctx$ir$events[[source$event]]
  table<-ev$table
  if(!table %in% c("measurement","observation"))
    .numberReject("KDIGO requires a direct measurement or observation event.","number_source_invalid")
  role<-.roleOf(ctx$handle,table)
  column<-paste0(table,"_datetime")
  cols<-.reduceTableColumns(ctx,table)
  if(!column %in% cols$column_name)return(list(expr="NULL",type="text",role="private"))
  # The physical key and person join recover only the exact admitted event's
  # timestamp. It is not a predicate/returned analytic column or a client name.
  expr<-paste0("(SELECT ak.",column," FROM ",.reduceTable(ctx,table)," ak WHERE ak.",
    role$event_key," = e.event_id AND ak.",role$person," = e.person_id)")
  list(expr=expr,type="text",role="private")
}
.akiTime <- function(x) {
  # Do not let as.POSIXct silently accept a date-only value or trailing junk.
  out<-rep(NA_real_,length(x));x<-as.character(x)
  ok<-!is.na(x)&grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}[ T][0-9]{2}:[0-9]{2}:[0-9]{2}([.][0-9]+)?(Z|[+]00:00)?$",x)
  if(any(ok)) {
    v<-sub("(Z|[+]00:00)$","",x[ok]);v<-sub("T"," ",v,fixed=TRUE)
    t<-suppressWarnings(as.POSIXct(v,format="%Y-%m-%d %H:%M:%OS",tz="UTC"))
    valid<-!is.na(t)&format(t,"%Y-%m-%d %H:%M:%S",tz="UTC")==substr(v,1,19)
    t[!valid]<-NA;out[ok]<-as.numeric(t)
  }
  out
}
.akiPriorMin <- function(time,value,window) {
  # Monotone deque, linear after sorting. Equal-time rows are inserted only
  # after the group's answers; ties cannot create a fictitious prior sample.
  time<-.clinicalDouble(time);value<-.clinicalDouble(value)
  n<-length(time);out<-rep(NA_real_,n)
  good<-which(is.finite(time)&is.finite(value)&value>0)
  ix<-good[order(time[good])];if(!length(ix))return(out)
  q<-integer(length(ix));head<-1L;tail<-0L;at<-1L
  while(at<=length(ix)) {
    end<-at
    while(end<length(ix)&&time[ix[end+1L]]==time[ix[at]])end<-end+1L
    now<-time[ix[at]]
    while(head<=tail&&time[q[head]]<now-window)head<-head+1L
    if(head<=tail)out[ix[at:end]]<-value[q[head]]
    for(j in ix[at:end]) {
      while(head<=tail&&value[q[tail]]>=value[j])tail<-tail-1L
      tail<-tail+1L;q[tail]<-j
    }
    at<-end+1L
  }
  out
}
.akiStages <- function(value,time) {
  value<-.clinicalDouble(value);time<-.clinicalDouble(time)
  lo48<-.akiPriorMin(time,value,48*3600)
  lo7<-.akiPriorMin(time,value,7*86400)
  out<-rep(NA_integer_,length(value))
  ok<-is.finite(value)&value>0&is.finite(time)&is.finite(lo7)
  out[ok]<-0L
  # A few ULPs at a decimal clinical boundary must not make 1.3-1 miss 0.3.
  ge<-function(x,y)x>=y-8*.Machine$double.eps*pmax(1,abs(x),abs(y))
  acute<-ok&((!is.na(lo48)&ge(value-lo48,.3))|ge(value,1.5*lo7))
  out[acute]<-1L
  out[which(acute&ge(value,2*lo7))]<-2L
  out[which(acute&(ge(value,3*lo7)|ge(value,4)))]<-3L
  out
}
.numberAkiRecord <- function(ctx,node,name,cons) {
  d<-node$derived;r<-d$reducer;.numberReducerCheck(r)
  input<-d$input
  if(!identical(input$derived$kind,"number_rows")||!input$derived$value %in% c("value","value_as_number"))
    .numberReject("KDIGO requires unreduced numeric creatinine event values.","number_source_invalid")
  ev<-ctx$ir$events[[input$derived$source$event]]
  if(is.null(ev$table)||!ev$table %in% c("measurement","observation"))
    .numberReject("KDIGO requires one direct measurement or observation event.","number_source_invalid")
  unit<-.numberPresentedUnit(ctx$ir,input)
  if(!unit %in% c("coordinate:creatinine_mg_dl","coordinate:idms_creatinine_mg_dl","coordinate:creatinine_umol_l"))
    .numberReject("Normalize creatinine to its documented mg/dL or micromol/L coordinate.","number_unit_conflict")
  # Keep the lookback outside the final reducer window. Consumer association
  # still limits records to this person/episode; no foreign population lookup.
  operand<-input;operand$derived$window<-NULL
  inner_cons<-cons;inner_cons$time_window<-NULL
  rec<-.numberEventRecord(ctx,operand,.numberDependencyName(name,"daily"),inner_cons,
    private_datetime=d$time_precision=="datetime")
  type<-.reduceValueType(r$fn,"integer")
  names_out<-.reduceColumnNames(name,r)
  columns<-setNames(lapply(names_out,function(n).fragmentColumn(type,TRUE,"measure")),names_out)
  for(n in names(columns))attr(columns[[n]],"privacy_class")<-2L
  evaluate<-function() {
    roster<-.reduceRosterFrame(ctx,cons$roster);keys<-roster$cohort_row_id
    rows<-rec$evaluate();value<-rows[[names(rec$columns)[1L]]]
    value<-.numberPresent(.clinicalDouble(.numberUnwrap(value)),input$number_spec %||% list(),
      unit=.numberSourceUnit(ctx,input),available=rec$available,ranges=attr(value,"number_ranges"))
    if(!is.numeric(value)||is.factor(value)) .numberReject("KDIGO requires numeric creatinine.","number_type_unsupported")
    value<-.clinicalDouble(value)
    if(unit=="coordinate:creatinine_umol_l")value<-value/88.4
    time<-if(d$time_precision=="date")as.numeric(rows$start_date)*86400 else .akiTime(rows$observed_at %||% rep(NA_character_,nrow(rows)))
    # Inconsistent CDM date/timestamp pairs are invalid, not silently reordered.
    if(d$time_precision=="datetime")time[which(is.na(rows$start_date)|floor(time/86400)!=as.numeric(rows$start_date))]<-NA_real_
    rows$aki_time<-time
    rows$v<-rep(NA_integer_,nrow(rows))
    for(ix in .reduceGroups(rows$row_key,keys))rows$v[ix]<-.akiStages(value[ix],time[ix])
    bounds<-.reduceBoundsR(ctx,cons,r$window,"KDIGO assessment window")
    rows<-.reduceWindowFilter(rows,bounds)
    if(!is.null(cons$time_window))rows<-.reduceWindowFilter(rows,.reduceBoundsR(ctx,cons,cons$time_window,"KDIGO output window"))
    out<-data.frame(row_key=keys)
    anchors<-if(r$fn=="closest_value").reduceAnchorDates(ctx,cons,.reduceAnchor(r)) else NULL
    # Selection is by actual sample time, with the established event-key tie order.
    result<-.reduceApply(r$fn,rows,keys,r,c("aki_time","source_ns","event_id"),anchors,"integer")
    for(j in seq_along(columns)) {
      x<-.reduceCoerce(result[[j]],type);if(r$fn=="cv")x<-x/100
      x[!bounds$defined|!rec$available]<-NA;out[[names(columns)[j]]]<-x
    }
    out
  }
  list(stream=rec$stream,reducer=NULL,columns=columns,evaluate=evaluate,
    available=rec$available,declared_empty_value=NA,event_grain=FALSE)
}
