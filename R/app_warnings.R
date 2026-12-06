# App-local warning handling. Direct R calls keep ordinary warning semantics.
lab_r_patch_warning <- function(w) {
  msg <- conditionMessage(w)
  if (!grepl('^package .+ was built under R version [0-9]+[.][0-9]+[.][0-9]+$', msg)) return(FALSE)
  built <- sub('^.* R version ', '', msg)
  current <- as.character(getRversion())
  identical(sub('[.][0-9]+$', '', built), sub('[.][0-9]+$', '', current))
}

lab_quiet_startup <- function(expr) {
  withCallingHandlers(suppressPackageStartupMessages(expr), warning=function(w) {
    if (lab_r_patch_warning(w)) tryInvokeRestart('muffleWarning')
  })
}

# Exact benign base-R data.frame diagnostic, in English and Korean.
lab_benign_rowname_warning <- function(w) {
  msg <- trimws(conditionMessage(w))
  msg <- sub('[.]$', '', msg)
  msg %in% c('row names were found from a short variable and have been discarded',
             '행 이름이 짧은 변수에서 발견되어 제거되었습니다')
}

lab_app_warnings <- function(expr, session=shiny::getDefaultReactiveDomain(),
                             notify=shiny::showNotification) {
  if (is.null(session)) return(force(expr))
  notes <- character()
  on.exit({
    if (length(notes)) {
      # Do not let a disconnected browser mask the original analysis/error.
      try(notify(paste(unique(notes), collapse='\n'), type='warning',
                 duration=NULL, closeButton=TRUE, session=session), silent=TRUE)
    }
  }, add=TRUE)
  withCallingHandlers(force(expr), warning=function(w) {
    if (!lab_r_patch_warning(w) && !lab_benign_rowname_warning(w)) notes <<- c(notes, conditionMessage(w))
    tryInvokeRestart('muffleWarning')
  })
}
