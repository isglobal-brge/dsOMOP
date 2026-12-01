# Type-only metadata: never inspect values, support or observed domains.
# Shared by the public-plan and admitted-release codebook builders.
.presentationSemantic <- function(type, semantic = "structural") {
  if (type == "Date") return("date")
  if (semantic %in% c("numeric", "structural", "unresolved")) {
    if (type == "character") return("character")
    if (type == "logical") return("logical")
    if (type %in% c("factor", "ordered_factor")) return("category")
  }
  semantic
}
