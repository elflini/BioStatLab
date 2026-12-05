library(BioStatLab)
ns <- asNamespace("BioStatLab")
registry <- ns$lab_module_registry()
stopifnot(length(registry)==40L, !anyDuplicated(names(registry)))
html <- paste(as.character(ns$app_ui()),collapse="\n")
for (id in names(registry)) {
  stopifnot(grepl(paste0('id="lazy_',id,'"'),html,fixed=TRUE),
            !grepl(paste0('id="ready_',id,'"'),html,fixed=TRUE))
}
# One cold read/dictionary per distinct curated data key; overrides do not
# mutate the cached dictionary or mix up PBC populations.
loads <- 0L; dicts <- 0L
loader <- function(dataset,pbc_population) {
  loads <<- loads+1L
  data.frame(x=seq_len(if(pbc_population=="all")5L else 3L),g=1)
}
dictionary <- function(data,dataset) {
  dicts <<- dicts+1L
  data.frame(Variable=names(data),Type=c("continuous","category"),MetadataSource="base")
}
cache <- ns$lab_data_cache(loader,dictionary)
a <- cache("PBC"); b <- cache("PBC"); c <- cache("PBC","all")
stopifnot(identical(a,b), loads==2L,dicts==2L,nrow(c$data)==5L)
changed <- ns$lab_dictionary_overrides(a$dictionary,list(x="category"))
stopifnot(changed$Type[1]=="category",cache("PBC")$dictionary$Type[1]=="continuous")
for(ds in c("ACTG175","PBC")) {
  d <- get_data(ds); base <- variable_dictionary(d,ds)
  v <- base$Variable[base$Type=="continuous"][1L]; o<-setNames(list("category"),v)
  stopifnot(identical(ns$lab_dictionary_overrides(base,o),variable_dictionary(d,ds,o)))
}
# Fast execution calls the function once and propagates warnings and errors.
calls<-0L; warned<-FALSE
x<-withCallingHandlers(ns$lab_execute(NULL,"test",function(){calls<<-calls+1L;warning("test");42},list()),warning=function(w){warned<<-TRUE;invokeRestart("muffleWarning")})
stopifnot(x==42,calls==1L,warned,inherits(try(ns$lab_execute(NULL,"test",stop,list("error")),silent=TRUE),"try-error"))
# Verify lazy initialization/one-time binding without a browser, using a mock leaf.
shiny::testServer(function(input,output,session){
  mounted <- shiny::reactiveVal(0L)
  spec <- list(id="test",main="regression",sub="reg_tabs",value="simple_linear",ui=function()shiny::div("test"),server=function(store,log,active)mounted(shiny::isolate(mounted())+1L))
  ns$lab_mount_modules(input,output,NULL,NULL,list(test=spec))
}, {
  session$setInputs(main_tab="home",reg_tabs="simple_linear")
  stopifnot(mounted()==0L)
  session$setInputs(main_tab="regression")
  stopifnot(mounted()==0L)
  session$setInputs(ready_test="ready")
  stopifnot(mounted()==1L)
  session$setInputs(main_tab="home",ready_test="again")
  session$setInputs(main_tab="regression")
  stopifnot(mounted()==1L)
})
shiny::testServer(function(input,output,session){
  hits<-shiny::reactiveVal(0L);active<-shiny::reactive(isTRUE(input$visible))
  ns$lab_observe_active(active,input$value,{hits(hits()+1L)})
}, {
  session$setInputs(visible=FALSE,value=1);stopifnot(hits()==0L)
  session$setInputs(visible=TRUE);stopifnot(hits()==1L)
  session$setInputs(visible=FALSE,value=2);stopifnot(hits()==1L)
  session$setInputs(visible=TRUE);stopifnot(hits()==2L)
  session$setInputs(visible=FALSE);session$setInputs(visible=TRUE);stopifnot(hits()==2L)
})
cat("Lazy module, cache, fast execution and observer checks passed.\n")
