# One-time mounting of analysis modules, with an input-binding handshake.
lab_lazy_slot <- function(id) shiny::uiOutput(paste0("lazy_",id))
lab_lazy_content <- function(id, ui) shiny::tagList(
  ui(), shiny::div(style="display:none", `aria-hidden`="true",
    shiny::textInput(paste0("ready_",id),NULL,value="ready")))

lab_module_registry <- function() {
  entries <- list()
  add <- function(id,main,sub=NULL,value=NULL,ui,server,needs_data=TRUE) {
    force(id);force(main);force(sub);force(value);force(ui);force(server);force(needs_data)
    entries[[id]] <<- list(id=id,main=main,sub=sub,value=value,ui=ui,server=server,needs_data=needs_data)
  }
  add("desc","descriptive",ui=function()mod_descriptive_ui("desc"),server=function(store,log,active)mod_descriptive_server("desc",store,log,active))
  groups <- list(tt=c("ttest","wilcoxon"),an=c("one_way","two_way","kruskal"),cat=c("chi","risk","mcnemar","diagnostic"),surv=lab_surv_methods)
  mains <- c(tt="ttest",an="anova",cat="categorical",surv="survival")
  for(g in names(groups)) for(m in groups[[g]]) local({
    method<-m;id<-paste0(g,"_",m)
    add(id,mains[[g]],paste0(g,"_tabs"),method,
      function()mod_inference_ui(id,method),function(store,log,active)mod_inference_server(id,method,store,log,active))
  })
  for(i in seq_along(lab_reg_methods)) local({
    method<-lab_reg_methods[i];prefix<-if(i<=4L)"reg"else "logit";id<-paste0(prefix,"_",method)
    add(id,if(i<=4L)"regression"else "logistic",paste0(prefix,"_tabs"),method,
      function()lab_reg_ui(id,method),function(store,log,active)lab_reg_server(id,method,store,log,active))
  })
  for(m in names(lab_glm_titles)) local({
    method<-m;id<-m
    add(id,"glm","glm_tabs",method,function()lab_glm_ui(id,method),function(store,log,active)lab_glm_server(id,method,store,log,active))
  })
  for(m in names(lab_adv_titles)) local({
    method<-m;id<-paste0("adv_",m)
    main<-if(m=="ancova")"ancova"else if(m %in% c("rm_anova","lmm","glmm","gee"))"longitudinal"else if(m %in% c("missing","mi"))"missing"else "survival"
    sub<-switch(main,ancova=NULL,longitudinal="long_tabs",missing="missing_tabs",survival="surv_tabs")
    add(id,main,sub,method,function()lab_adv_ui(id,method),function(store,log,active)lab_adv_server(id,method,store,log,active))
  })
  for(i in 1:3) local({
    id<-c("sample_size","power_analysis","precision_design")[i];value<-c("Sample size","Power analysis","Precision & estimation")[i]
    title<-c("Required sample size","Statistical power","Precision-based sample size")[i];kind<-if(i==3L)"precision"else "power"
    add(id,"power","power_tabs",value,function()lab_power_ui(id,title,kind),function(store,log,active)lab_power_server(id,log,active),FALSE)
  })
  entries
}
lab_mount_modules <- function(input,output,store,log,registry=lab_module_registry()) {
  for(entry in registry) local({
    spec<-entry;id<-spec$id
    active<-shiny::reactive({identical(input$main_tab,spec$main) && (is.null(spec$sub)||identical(input[[spec$sub]],spec$value))})
    mounted<-shiny::reactiveVal(FALSE)
    shiny::observeEvent(active(),{if(active())mounted(TRUE)},ignoreInit=FALSE)
    output[[paste0("lazy_",id)]]<-shiny::renderUI({shiny::req(mounted());shiny::isolate(lab_lazy_content(id,spec$ui))})
    # Wait until the browser has bound the newly inserted inputs, so initial
    # updateSelectInput/updateCheckboxGroupInput messages are not lost.
    shiny::observeEvent(input[[paste0("ready_",id)]],{
      if(isTRUE(getOption("BioStatLab.performance",FALSE))) message("[BioStatLab] Mount: ",id)
      spec$server(store,log,active)
    },once=TRUE,ignoreNULL=TRUE)
  })
  invisible(NULL)
}

# Only rebuild selectors when visible AND their dependency values changed.
# On re-entry, apply the newest data/settings once, without resetting unchanged inputs.
lab_observe_active <- function(active,event,handler,ignoreInit=FALSE,priority=0) {
  env<-parent.frame();ev<-substitute(event);act<-substitute(handler)
  seen<-FALSE;previous<-NULL
  shiny::observe({
    if(!isTRUE(active()))return(invisible(NULL))
    current<-eval(ev,env)
    if(is.null(current))return(invisible(NULL))
    if(seen && identical(current,previous))return(invisible(NULL))
    first<-!seen;seen<<-TRUE;previous<<-current
    if(first && ignoreInit)return(invisible(NULL))
    # Evaluate temporary selector values in a fresh scope, not in the
    # module environment (where they can overwrite reactive functions).
    shiny::isolate(eval(act,new.env(parent=env)))
  },priority=priority)
}

# Per-session cache: only curated data and its unmodified dictionary are stored.
lab_data_cache <- function(loader=get_data,dictionary=variable_dictionary) {
  e<-new.env(parent=emptyenv())
  function(dataset,population="randomized") {
    key<-paste(dataset,if(dataset=="PBC")population else "default",sep="::")
    if(!exists(key,e,inherits=FALSE)) {
      data<-lab_execute(NULL,"Data / Load",loader,list(dataset=dataset,pbc_population=population),kind="data")
      meta<-lab_execute(NULL,"Data / Dictionary",dictionary,list(data=data,dataset=dataset))
      assign(key,list(data=data,dictionary=meta),e)
    }
    get(key,e,inherits=FALSE)
  }
}
lab_dictionary_overrides <- function(meta,overrides=NULL) {
  if(length(overrides)) for(k in intersect(names(overrides),meta$Variable)) {
    i<-match(k,meta$Variable);meta$Type[i]<-overrides[[k]]
    meta$MetadataSource[i]<-paste0(meta$MetadataSource[i]," · 사용자 분석 유형 변경")
  }
  meta
}

# Register only outputs that actually exist, and reuse the registration on rerun.
lab_register_result_outputs <- function(output,last,table_renderer,plot_renderer) {
  nt<-0L;np<-0L
  shiny::observeEvent(last(),{
    r<-last()$result
    n<-length(r$tables);p<-length(r$plots)
    if(n>nt)for(i in seq.int(nt+1L,n))local({j<-i;output[[paste0("tbl",j)]]<-table_renderer(j)})
    if(p>np)for(i in seq.int(np+1L,p))local({j<-i;output[[paste0("plot",j)]]<-plot_renderer(j)})
    nt<<-max(nt,n);np<<-max(np,p)
  },ignoreNULL=TRUE,priority=10)
}
