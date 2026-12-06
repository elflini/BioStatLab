library(BioStatLab)
ns <- asNamespace('BioStatLab')
notes <- character()
notify <- function(ui, ...) notes <<- c(notes, ui)
seen <- FALSE
before <- getOption('warn')
x <- withCallingHandlers(ns$lab_app_warnings({warning('model did not converge'); 42}, session=TRUE, notify=notify), warning=function(w) {seen <<- TRUE; invokeRestart('muffleWarning')})
stopifnot(identical(x,42), !seen, identical(notes,'model did not converge'))
notes <- character()
patch <- paste0(sub('[.][0-9]+$','',as.character(getRversion())),'.999')
ns$lab_app_warnings(warning(paste0("package 'example' was built under R version ",patch)), session=TRUE, notify=notify)
stopifnot(length(notes)==0L)
seen <- FALSE
withCallingHandlers(ns$lab_app_warnings(warning('direct warning'), session=NULL), warning=function(w) {seen <<- TRUE; invokeRestart('muffleWarning')})
stopifnot(seen, inherits(try(ns$lab_app_warnings(stop('error'),session=TRUE,notify=notify),silent=TRUE),'try-error'), identical(getOption('warn'),before))

# Benign localized row-name warnings must not reach the console or UI.
notes <- character(); seen <- FALSE
for (msg in c('row names were found from a short variable and have been discarded',
              '행 이름이 짧은 변수에서 발견되어 제거되었습니다.')) {
  withCallingHandlers(ns$lab_app_warnings(warning(msg),session=TRUE,notify=notify),
    warning=function(w) {seen <<- TRUE; invokeRestart('muffleWarning')})
}
stopifnot(!seen, length(notes)==0L)
# Mosaic tile construction must not emit any warnings even outside Shiny.
d <- data.frame(treat=c(0,0,1,1,1),symptom=c(0,1,0,0,1))
p <- withCallingHandlers(BioStatLab::plot_bivariate(d,'treat','symptom',
  types=c(treat='categorical',symptom='categorical'),kind='mosaic'),
  warning=function(w) stop(conditionMessage(w)))
stopifnot(nrow(p$data)==4L, sum(p$data$N)==nrow(d))
