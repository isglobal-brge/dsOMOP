# WHO reference data and calculations are private, deterministic numeric operands.
# Formula independently implemented from the WHO LMS specification; reference
# data retain their separate upstream licence in inst/growth.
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
.growthInputsCheck <- function(ctx,d,inputs) {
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
.growthTable <- function(reference,indicator) {
  # Only public, installed files from this closed map; no analyst paths or URLs.
  file<-switch(reference,
    who2006=switch(indicator,height_for_age="lenanthro",weight_for_age="weianthro",
      bmi_for_age="bmianthro",weight_for_length="wflanthro",weight_for_height="wfhanthro"),
    who2007=switch(indicator,height_for_age="hfawho2007",weight_for_age="wfawho2007",bmi_for_age="bfawho2007"))
  if(is.null(file)).numberReject("Unsupported WHO reference indicator.","number_spec_invalid")
  utils::read.delim(system.file("growth",paste0(file,".txt"),package="dsOMOP"),stringsAsFactors=FALSE)
}
.growthLms <- function(y,l,m,s,extended=TRUE) {
  z<-rep(NA_real_,length(y))
  ok<-is.finite(y)&y>0&is.finite(l)&is.finite(m)&m>0&is.finite(s)&s>0
  zero<-ok&l==0
  z[zero]<-log(y[zero]/m[zero])/s[zero]
  nz<-ok&l!=0
  z[nz]<-expm1(l[nz]*log(y[nz]/m[nz]))/(l[nz]*s[nz])
  if(extended) {
    centile<-function(k) {
      v<-rep(NA_real_,length(y));v[zero]<-m[zero]*exp(s[zero]*k)
      valid<-nz&(1+l*s*k)>0
      v[valid]<-m[valid]*(1+l[valid]*s[valid]*k)^(1/l[valid]);v
    }
    for(sign in c(-1,1)) {
      a<-centile(sign*3);b<-centile(sign*2)
      ix<-which(is.finite(z)&sign*z>3)
      z[ix]<-sign*3+(y[ix]-a[ix])/abs(a[ix]-b[ix])
    }
  }
  z[!is.finite(z)]<-NA_real_;z
}
.growthLookup <- function(table,sex,x,step=1,interpolate=TRUE) {
  grid<-if("age" %in% names(table))table$age else table[[2L]]
  low<-if(interpolate)floor(x/step+1e-10)*step else floor(x+.5)
  key<-function(s,g)paste(s,round(g,8),sep="/")
  at<-match(key(sex,low),key(table$sex,grid))
  out<-table[at,c("l","m","s"),drop=FALSE]
  if(interpolate) {
    fraction<-(x-low)/step
    ix<-which(is.finite(fraction)&fraction>1e-9)
    hi<-match(key(sex[ix],low[ix]+step),key(table$sex,grid))
    for(k in names(out))out[[k]][ix]<-out[[k]][ix]+fraction[ix]*(table[[k]][hi]-out[[k]][ix])
  }
  out
}
.growthValues <- function(d,frame) {
  for(k in intersect(c("age","sex","height","weight","oedema"),names(frame)))
    frame[[k]]<-.clinicalDouble(frame[[k]])
  n<-nrow(frame);age<-frame$age
  months<-if(d$age_unit=="days")age/30.4375 else age
  days<-floor(if(d$age_unit=="months")age*30.4375+.5 else age+.5)
  sex<-frame$sex;sex[!sex %in% c(1,2)]<-NA_real_
  if(d$output=="position_flag") {
    out<-as.integer(d$reference=="who2006"&d$measure=="height"&months<9)
    out[!is.finite(age)|age<0]<-NA_integer_;return(out)
  }
  height<-frame$height;weight<-frame$weight
  if(!is.null(height)) {
    height[!is.finite(height)|height<=0]<-NA_real_
    if(d$reference=="who2006") {
      if(d$measure=="height")height[which(days<731&months>=9)]<-height[which(days<731&months>=9)]+.7
      if(d$measure=="length")height[which(days>=731)]<-height[which(days>=731)]-.7
    } else if(d$measure=="length")height<-height-.7
  }
  if(!is.null(weight))weight[!is.finite(weight)|weight<=0]<-NA_real_
  y<-switch(d$indicator,height_for_age=height,weight_for_age=weight,
    weight_for_height=weight,bmi_for_age=weight/(height/100)^2)
  valid<-is.finite(age)&age>=0&!is.na(sex)
  if(d$reference=="who2006")valid<-valid&months<60&days<=1856 else
    valid<-valid&months>=60&months<if(d$indicator=="weight_for_age")121 else 229
  if(d$indicator!="height_for_age"&&!is.null(frame$oedema))valid<-valid&frame$oedema %in% 0
  if(d$indicator=="weight_for_height") {
    lms<-data.frame(l=rep(NA_real_,n),m=rep(NA_real_,n),s=rep(NA_real_,n))
    for(length_mode in c(TRUE,FALSE)) {
      ix<-which(valid & (days<731)==length_mode)
      if(!length(ix))next
      ind<-if(length_mode)"weight_for_length" else "weight_for_height"
      lms[ix,]<-.growthLookup(.growthTable("who2006",ind),sex[ix],height[ix],.1)
    }
  } else lms<-.growthLookup(.growthTable(d$reference,d$indicator),sex,
    if(d$reference=="who2006")days else months,interpolate=d$reference=="who2007")
  z<-.growthLms(y,lms$l,lms$m,lms$s,d$indicator!="height_for_age")
  z[!valid]<-NA_real_
  # WHO anthro / anthroplus return two decimals and flag that returned value.
  # This is the definition's precision; later numeric presentation composes.
  z<-round(z,2L)
  if(d$output=="zscore")return(z)
  limits<-switch(d$indicator,height_for_age=c(-6,6),weight_for_age=c(-6,5),c(-5,5))
  as.integer(z<limits[1L]|z>limits[2L])
}
