.elixhauserCodes <- function() {
  data<-utils::read.csv(system.file("clinical","elixhauser.csv",package="dsOMOP"),stringsAsFactors=FALSE)
  categories<-lapply(seq_len(nrow(data)),function(i) {
    codes<-strsplit(data$icd10_prefixes[i],"|",fixed=TRUE)[[1L]]
    dotted<-ifelse(nchar(codes)>3,paste0(substr(codes,1,3),".",substring(codes,4)),codes)
    list(category=data$category[i],weight=as.integer(data$weight[i]),patterns=unique(paste0(c(codes,dotted),"%")))
  })
  list(source_vocabulary=c("ICD10","ICD10CM"),categories=categories)
}
.elixhauserDefinition <- function(handle) {
  resolved<-.resolveScoreConcepts(handle,"elixhauser")
  # Reuse the OHDSI CHF/COPD sets where an existing definition matches the
  # clinical category. All other categories use the published ICD mappings.
  ohdsi<-.comorbidityCategories("charlson")
  seeds<-list(chf=ohdsi$chf$concepts,cpd=ohdsi$copd$concepts)
  data<-utils::read.csv(system.file("clinical","elixhauser.csv",package="dsOMOP"),stringsAsFactors=FALSE)
  entries<-lapply(seq_len(nrow(data)),function(i) {
    category<-data$category[i]
    found<-Filter(function(x)x$category==category,resolved)
    concepts<-unique(c(unlist(lapply(found,function(x)x$concepts)),seeds[[category]]))
    if(length(concepts))concepts<-unique(c(concepts,.vocabGetDescendants(handle,concepts,include_self=TRUE)$concept_id))
    list(category=category,weight=as.integer(data$weight[i]),concepts=as.integer(concepts),
      excluded_by=if(nzchar(data$exclude_if[i]))data$exclude_if[i] else character())
  })
  list(mode="simple_weighted",entries=entries)
}
