# WHO calculations are private, deterministic numeric operands.
# Reference data stay in the WHO packages; only their exported APIs are used.
.clinicalDouble <- function(x) {
  if(inherits(x,"integer64")) {
    # Never dispatch clinical fractions through integer64 arithmetic or leak an
    # overflow warning. A round trip retains every exactly representable value,
    # including large integers subsequently scaled by a declared unit conversion.
    out<-suppressWarnings(as.double(x))
    back<-suppressWarnings(bit64::as.integer64(out))
    out[!((back==x) %in% TRUE)]<-NA_real_;return(out)
  }
  as.double(x)
}
# The WHO growth references are optional server packages (Suggests): dsOMOP installs and
# runs without them, for example on Rock images whose CRAN snapshot predates anthro and
# anthroplus 1.1.0. A plan that asks for a growth number is refused while they are missing.
.growthPackage <- function(reference) if(identical(reference,"who2006"))"anthro" else "anthroplus"
.growthPackageAvailable <- function(pkg) {
  requireNamespace(pkg,quietly=TRUE)&&utils::packageVersion(pkg)>=package_version("1.1.0")
}
.growthPackageCheck <- function(reference) {
  pkg<-.growthPackage(reference)
  if(!.growthPackageAvailable(pkg))
    .numberReject(paste0("WHO growth references need the R package ",pkg,
      " (>= 1.1.0) on this server; ask the server administrator to install it."),
      "number_dependency_unavailable")
  invisible(TRUE)
}
.growthInputsCheck <- function(ctx,d,inputs) {
  .growthPackageCheck(d$reference)
  required<-c("age","sex",if(d$indicator!="weight_for_age")"height",
    if(d$indicator!="height_for_age")"weight")
  aliases<-vapply(inputs,function(i)i$alias,"")
  if(!setequal(setdiff(aliases,"oedema"),required)||anyDuplicated(aliases))
    .numberReject("Growth requires age, sex and the indicator's height/weight operands.","number_dependency_invalid")
  if(d$reference=="who2007"&&d$indicator=="weight_for_height")
    .numberReject("WHO 2007 has no weight-for-height reference.","number_spec_invalid")
  units<-c(age=d$age_unit,sex="1",height="coordinate:cm",weight="coordinate:kg",oedema="1")
  for(i in inputs) {
    unit<-if(i$stage=="presented").numberPresentedUnit(ctx$ir,i$variable) else .numberSourceUnit(ctx,i$variable)
    if(!identical(unit,unname(units[i$alias])))
      .numberReject("Growth operands require the documented age, sex, cm and kg coordinates.","number_unit_conflict")
  }
  invisible(TRUE)
}
.growthValues <- function(d,frame) {
  for(k in intersect(c("age","sex","height","weight","oedema"),names(frame)))
    frame[[k]]<-.clinicalDouble(frame[[k]])
  n<-nrow(frame);age<-frame$age
  months<-if(d$age_unit=="days")age/30.4375 else age
  if(d$output=="position_flag") {
    out<-as.integer(d$reference=="who2006"&d$measure=="height"&months<9)
    out[!is.finite(age)|age<0]<-NA_integer_;return(out)
  }
  out<-if(d$output=="zscore")rep(NA_real_,n) else rep(NA_integer_,n)
  valid<-is.finite(age)&age>=0&frame$sex %in% c(1,2)
  if(d$reference=="who2006")valid<-valid&months<60 else
    valid<-valid&months>=60&months<if(d$indicator=="weight_for_age")121 else 229
  height<-if(d$indicator=="weight_for_age"||is.null(frame$height))rep(NA_real_,n) else frame$height
  weight<-if(d$indicator=="height_for_age"||is.null(frame$weight))rep(NA_real_,n) else frame$weight
  if(d$reference=="who2007"&&d$measure=="length")height<-height-.7
  if(d$indicator!="weight_for_age")valid<-valid&is.finite(height)&height>0
  if(d$indicator!="height_for_age") {
    valid<-valid&is.finite(weight)&weight>0
    if(!is.null(frame$oedema))valid<-valid&frame$oedema %in% 0
  }
  ix<-which(valid)
  if(!length(ix))return(out)
  .growthPackageCheck(d$reference)
  # The closed indicator map selects only documented result columns. WHO handles
  # position adjustment, interpolation, tail extension, two decimals and flags.
  # Conditions from calculations on private measurements must not be released.
  result<-suppressWarnings(suppressMessages(if(d$reference=="who2006") {
    anthro::anthro_zscores(sex=frame$sex[ix],age=age[ix],
      is_age_in_month=d$age_unit=="months",weight=weight[ix],lenhei=height[ix],
      measure=if(d$measure=="length")"l" else "h",oedema="n")
  } else {
    anthroplus::anthroplus_zscores(sex=frame$sex[ix],age_in_months=months[ix],
      height_in_cm=height[ix],weight_in_kg=weight[ix],oedema="n")
  }))
  column<-if(d$reference=="who2006")switch(d$indicator,
    height_for_age="len",weight_for_age="wei",weight_for_height="wfl",bmi_for_age="bmi") else
    switch(d$indicator,height_for_age="hfa",weight_for_age="wfa",bmi_for_age="bfa")
  if(is.null(column)).numberReject("Unsupported WHO reference indicator.","number_spec_invalid")
  z<-result[[paste0("z",column)]]
  value<-if(d$output=="zscore")z else as.integer(result[[paste0("f",column)]])
  value[!is.finite(z)]<-NA
  out[ix]<-value
  out
}
