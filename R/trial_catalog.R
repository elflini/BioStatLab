# Curated dataset registry; public source packages provide all patient records.
dataset_catalog <- local({
  cache <- NULL
  function() {
  if(!is.null(cache)) return(cache)
  f <- system.file("app", "trial_catalog.tsv", package="BioStatLab")
  cache <<- utils::read.delim(f, fileEncoding="UTF-8", colClasses="character", quote="\"", na.strings=character(), check.names=FALSE)
  cache
  }
})
lab_trial <- function(dataset) {
  z <- dataset_catalog(); ix <- match(dataset,z$Dataset)
  if(length(ix)!=1L || is.na(ix)) stop("Unknown teaching dataset: ",dataset)
  z[ix,,drop=FALSE]
}
lab_words <- function(x) if(length(x)&&!is.na(x)&&nzchar(x)) strsplit(x," ",fixed=TRUE)[[1L]] else character()
lab_baseline <- function(dataset) lab_words(lab_trial(dataset)$Baseline)
lab_group <- function(dataset, vars) {
  g<-lab_trial(dataset)$Group
  if(dataset %in% c("cgd","cgd0") && !g %in% vars && "treatment" %in% vars) g<-"treatment"
  if(dataset=="indo_rct" && !g %in% vars) g<-intersect(c("rx","treatment","trt","group","randomized"),vars)[1L]
  if(length(g)&&!is.na(g)&&g %in% vars) g else ""
}
lab_dataset_choices <- function() {
  z<-dataset_catalog()
  lapply(split(z, factor(z$Package,levels=unique(z$Package))), function(a) stats::setNames(a$Dataset,paste0(a$Object," · ",a$Title,ifelse(a$Design=="실제 임상시험","",paste0(" [",a$Design,"]")))))
}
lab_source_url <- function(dataset) {
  z<-lab_trial(dataset)
  if(z$Package %in% c("survival","MASS")) paste0("https://stat.ethz.ch/R-manual/R-devel/library/",z$Package,"/html/",z$Topic,".html") else paste0("https://cran.r-project.org/web/packages/",z$Package,"/refman/",z$Package,".html")
}
lab_patient_count <- function(d,dataset) {
  z<-lab_trial(dataset); ids<-lab_words(z$ID)
  if(length(ids)&&all(ids %in% names(d))) {
    v<-d[ids]; v<-v[stats::complete.cases(v),,drop=FALSE]
    return(nrow(unique(v)))
  }
  if(z$Unit=="환자") nrow(d) else NA_integer_
}
lab_row_warning <- function(dataset) {
  z<-lab_trial(dataset)
  if(z$Unit!="환자") paste0("관측 단위: ",z$Unit,". 한 환자가 여러 행에 등장합니다. 현재 기술통계와 Table 1의 N 및 백분율은 관측 행 기준이며 환자별 기저 특성이나 독립표본 추론으로 해석하지 마세요.") else ""
}
get_data <- function(dataset = "ACTG175", pbc_population = c("randomized", "all")) {
  pbc_population <- match.arg(pbc_population)
  z<-lab_trial(dataset); pkg<-z$Package; obj<-z$Object
  if(!requireNamespace(pkg,quietly=TRUE)) stop("Required package not installed: ",pkg)
  # Many survival objects share a data() topic (e.g., cancer, pbc, udca).
  d<-tryCatch(getExportedValue(pkg,obj),error=function(e)NULL)
  if(!is.data.frame(d)) {
    e<-new.env(parent=baseenv())
    topics<-unique(c(obj,z$Topic,if(pkg=="survival")c("cancer","pbc","udca","cgd") else character()))
    for(t in topics) {
      suppressWarnings(try(utils::data(list=t,package=pkg,envir=e),silent=TRUE))
      if(exists(obj,envir=e,inherits=FALSE)) {d<-get(obj,envir=e,inherits=FALSE);break}
    }
  }
  if(!is.data.frame(d)) stop("Cannot load ",pkg,"::",obj,". Update the source package if necessary.")
  d<-as.data.frame(d)
  if(dataset=="PBC" && pbc_population=="randomized") d<-d[!is.na(d$trt)&d$trt %in% c(1,2),,drop=FALSE]
  rownames(d)<-NULL
  d
}
