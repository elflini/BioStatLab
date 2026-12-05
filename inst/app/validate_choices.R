# Regression tests for the v0.5.3 empty-selection error.
library(BioStatLab)
choices <- BioStatLab:::lab_choices
m <- data.frame(Variable=c("id","x","g"), Description=c("ID","Measurement","Group"),
                Type=c("id","continuous","category"), SemanticType=c("ID","연속형","이분형"),
                MetadataSource=rep("확장 사전 정의",3),stringsAsFactors=FALSE)
stopifnot(identical(choices(NULL), character(0)),
          identical(choices(m[FALSE,,drop=FALSE]),character(0)),
          identical(choices(m[1,,drop=FALSE]),character(0)),
          identical(unname(choices(m[1,,drop=FALSE],FALSE)),"id"),
          identical(unname(choices(m)),c("x","g")),
          identical(unname(choices(m,FALSE)),m$Variable),
          identical(names(choices(m[2,,drop=FALSE])),"x · Measurement [연속형]"))
# Empty interaction candidates, empty categories and empty numeric candidates.
for (type in c("continuous","category","id")) {
  stopifnot(identical(choices(m[m$Type==type & m$Variable=="not_present",,drop=FALSE]),character(0)))
}
changed <- m[2,,drop=FALSE];changed$MetadataSource <- "확장 사전 정의 · 사용자 분석 유형 변경"
stopifnot(grepl("(분석 유형: continuous)",names(choices(changed)),fixed=TRUE))
missing <- m[2,,drop=FALSE];missing$Description <- NA_character_;missing$SemanticType <- NA_character_;missing$MetadataSource <- NA_character_
stopifnot(identical(choices(missing),stats::setNames("x","x")))
# Optional covariate map must be empty, retaining the original row count.
for (v in list(NULL,character(0))) {
  z <- BioStatLab:::lab_adv_terms(data.frame(y=1:4),v,character())
  stopifnot(length(z$map)==0L,nrow(z$frame)==4L,ncol(z$frame)==0L)
}
# Audit the exact helper on every catalog dataset, including empty subsets.
catalog <- dataset_catalog()
for(ds in catalog$Dataset) {
  d <- get_data(ds,pbc_population="all")
  meta <- variable_dictionary(d,ds)
  for(type in c("continuous","category","id")) {
    sub <- meta[meta$Type==type,,drop=FALSE]
    ch <- choices(sub,exclude_id=FALSE)
    stopifnot(length(ch)==nrow(sub),identical(unname(ch),as.character(sub$Variable)))
  }
  stopifnot(identical(choices(meta[FALSE,,drop=FALSE]),character(0)))
}
cat("Empty-selection regression checks passed for all catalog datasets.\n")
