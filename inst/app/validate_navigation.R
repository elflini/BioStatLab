library(BioStatLab)
ui <- paste(as.character(BioStatLab:::app_ui()), collapse="\n")
stopifnot(!grepl('data-value="execution"',ui,fixed=TRUE),
          !grepl('data-value="advanced_survival"',ui,fixed=TRUE),
          grepl('data-value="survival"',ui,fixed=TRUE))
surv <- paste(as.character(BioStatLab:::lab_survival_tabs()),collapse="\n")
for (m in c("km","logrank","cox","parametric","aft","competing","stratified_cox","time_cox","startstop","frailty")) {
  stopifnot(grepl(paste0('data-value="',m,'"'),surv,fixed=TRUE))
  ns <- if(m %in% BioStatLab:::lab_surv_methods) "surv_" else "adv_"
  stopifnot(grepl(paste0('id="lazy_',ns,m,'"'),surv,fixed=TRUE))
  leaf<-as.character(BioStatLab:::lab_module_registry()[[paste0(ns,m)]]$ui())
  stopifnot(grepl(paste0('id="',ns,m,'-run"'),leaf,fixed=TRUE))
}
# A Shiny checkbox group is a div, not a selectize input.
check_group <- function(html,id) {
  tags <- regmatches(html,gregexpr('<div[^>]*>',html,perl=TRUE))[[1]]
  any(grepl(paste0('id="',id,'"'),tags,fixed=TRUE) &
      grepl('shiny-input-checkboxgroup',tags,fixed=TRUE))
}
for (m in c("lmm","glmm","gee","mi","competing","stratified_cox","time_cox","startstop","frailty")) {
  html <- paste(as.character(BioStatLab:::lab_adv_ui("test",m)),collapse="\n")
  stopifnot(check_group(html,"test-covariates"))
}
for (m in c("missing","mi")) {
  html <- paste(as.character(BioStatLab:::lab_adv_ui("test",m)),collapse="\n")
  stopifnot(check_group(html,"test-variables"))
}
rm_ui <- paste(as.character(BioStatLab:::lab_adv_ui("test","rm_anova")),collapse="\n")
stopifnot(grepl('id="test-repeated"',rm_ui,fixed=TRUE), !check_group(rm_ui,"test-covariates"))
cat("Navigation and advanced checkbox UI checks passed.\n")
