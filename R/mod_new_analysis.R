lab_new_results <- function(input,output,session,last,method,prediction=NULL) {
  ns<-session$ns;get<-function(){x<-last();shiny::req(x);x$result}
  logit<-method %in% c("simple_logistic","multiple_logistic")
  classification_sections<-c("Confusion matrix","Classification","ROC coordinates","Predictions","Calibration")
  output$results<-shiny::renderUI({x<-last();if(is.null(x))return(lab_hint("분석 결과가 여기에 표시됩니다."));lab_teach_results_ui(x$result,method,ns,exclude=if(logit)classification_sections else character())})
  if(logit)output$classifier_results<-shiny::renderUI({x<-last();if(is.null(x))return(lab_hint("먼저 모형을 적합하세요."));lab_teach_results_ui(x$result,method,ns,include=classification_sections,header=FALSE)})
  lab_register_result_outputs(output,last,function(j){force(j);DT::renderDT({r<-get();shiny::req(length(r$tables)>=j);cl<-logit&&identical(names(r$tables)[j],"Classification");lab_dt(if(cl)lab_classification_display(r$tables[[j]])else r$tables[[j]],page=if(cl)50 else 10,wide=TRUE)})},
    function(j){force(j);shiny::renderPlot({r<-get();shiny::req(length(r$plots)>=j);lab_app_warnings(print(r$plots[[j]]))},res=105)})
  export_result<-function(){r<-get();if(logit)r$tables[["Classification metrics"]]<-lab_classification_display(r$tables$Classification);if(!is.null(prediction))r<-lab_export_prediction(r,prediction());r}
  export_code<-function(){x<-last();shiny::req(x);c(x$code,if(!is.null(prediction))lab_prediction_code(prediction()))}
  output$all_results<-lab_download_results(paste0("BioStatLab_",method,"_results.zip"),export_result,export_code)
  output$all_pdf<-lab_download_plots(paste0("BioStatLab_",method,"_plots.pdf"),function(){r<-export_result();shiny::req(length(r$plots));r$plots})
}

# One registry drives both design menus and the inputs for each method.
lab_power_ui <- function(id,title,kind="power") {
  ns<-shiny::NS(id);d<-lab_power_defaults
  num<-function(k,l,min,max,step=.01)shiny::numericInput(ns(k),l,d[[k]],min=min,max=max,step=step)
  sl<-function(k,l,min,max,step)shiny::sliderInput(ns(k),l,min=min,max=max,value=d[[k]],step=step)
  fields<-list(
    effect=num("effect","Effect size (d / f / w / |rho| / f²; see design note)",.001,20,.01),
    df=num("df","Tested degrees of freedom",1,100,1),groups=num("groups","Number of groups",2,20,1),predictors=num("predictors","Predictor / adjustment degrees of freedom",1,100,1),
    p1=sl("p1","p1: control / reference risk (McNemar p01)",.001,.999,.001),p2=sl("p2","p2: treatment risk (McNemar p10)",.001,.999,.001),
    hr=num("hr","Hazard ratio (HR / subdistribution HR)",.01,100,.01),event_fraction=sl("event_fraction","Expected event fraction by study end",.001,1,.001),
    sd_ratio=num("sd_ratio","SD ratio (treatment / control)",.01,100,.01),
    means_text=shiny::textInput(ns("means_text"),"Group means (comma-separated)",d$means_text),sds_text=shiny::textInput(ns("sds_text"),"Group SDs (comma-separated)",d$sds_text),
    levels_a=num("levels_a","Factor A levels",2,20,1),levels_b=num("levels_b","Factor B levels",2,20,1),term=shiny::selectInput(ns("term"),"Target term",c("A main effect"="A","B main effect"="B","A × B interaction"="interaction"),selected=d$term),
    r2_outcome=sl("r2_outcome","Outcome R² explained by baseline covariates",0,.99,.01),ratio=num("ratio","Effect ratio (OR / rate ratio / mean ratio / time ratio)",.01,100,.01),allocation=sl("allocation","Proportion exposed",.01,.99,.01),r2_x=sl("r2_x","Predictor R² explained by other covariates",0,.99,.01),sd_x=num("sd_x","SD (predictor or outcome; see design note)",.00001,1e6,.01),
    rate=num("rate","Baseline rate or mean",.00001,1e6,.01),exposure=num("exposure","Exposure per subject / visit",.00001,1e6,.01),dispersion=num("dispersion","Dispersion (phi)",.001,1000,.01),theta=num("theta","NB2 size (theta)",.001,1000,.01),cv=num("cv","Coefficient of variation (CV)",.001,20,.01),
    visits=num("visits","Measurements per subject",2,100,1),rho=sl("rho","Within-subject correlation",0,.99,.01),x_variance=num("x_variance","Predictor variance (within risk set / stratum)",.00001,1e6,.01),shape=num("shape","Common Weibull shape",.01,20,.01),
    delta=num("delta","Target contrast (same scale as pilot SE)",-1e6,1e6,.01),pilot_n=num("pilot_n","Pilot independent units (N0)",2,1e7,1),pilot_se=num("pilot_se","Pilot standard error of target contrast",.000001,1e6,.001),fmi=sl("fmi","Fraction of missing information (FMI)",0,.99,.01),imputations=num("imputations","Number of imputations",1,1000,1),
    margin=num("margin","Target CI half-width (estimation scale)",.000001,1e6,.005),sensitivity=sl("sensitivity","Expected sensitivity",.001,.999,.001),specificity=sl("specificity","Expected specificity",.001,.999,.001),prevalence=sl("prevalence","Expected case prevalence / fraction",.001,.999,.001),auc=sl("auc","Expected AUC",.5,.999,.001))
  specs<-Filter(function(z)z$kind==kind,lab_power_specs)
  panels<-lapply(names(fields),function(k){methods<-names(specs)[vapply(specs,function(z)k %in% z$keys,logical(1))];if(!length(methods))return(NULL);expr<-paste0("[",paste(sprintf("'%s'",methods),collapse=","),"].includes(input.method)");shiny::conditionalPanel(expr,fields[[k]],ns=ns)})
  shiny::tagList(lab_panel("STEP 01 · 설계 설정",title,lab_hint("독립적인 연구설계 가정으로 계산합니다. N은 분석 가능한 대상자(대응표본은 쌍, frailty는 독립 군집) 수입니다."),shiny::selectInput(ns("method"),"분석 방법",lab_power_choices(kind)),
    lab_row(sl("alpha","유의수준 α (precision: 1−α CI)",.001,.15,.001),if(kind=="power")sl("target","목표 검정력",.5,.99,.01),num("n","현재 분석 가능 총 N",2,1000000,1),sl("dropout","예상 탈락률",0,.5,.01)),
    shiny::uiOutput(ns("formula")),do.call(lab_row,panels),shiny::textOutput(ns("status"))),
    lab_panel("STEP 02 · 결과 및 그래프",if(kind=="precision")"Sample size and CI precision"else "Sample size and power curves",shiny::uiOutput(ns("results")),lab_code(ns("code"))))
}
lab_power_server <- function(id,log,active=function()TRUE) shiny::moduleServer(id,function(input,output,session){
  last<-shiny::reactiveVal(NULL);msg<-shiny::reactiveVal("설정을 변경하면 자동 계산됩니다.")
  settings<-shiny::reactive({shiny::req(input$method);sp<-lab_power_specs[[input$method]];shiny::req(sp);keys<-unique(c("alpha","n","dropout",if(sp$kind=="power")"target",sp$keys));s<-stats::setNames(lapply(keys,function(k)input[[k]]),keys);shiny::req(all(lengths(s)==1));c(list(method=input$method),s)})
  debounced<-shiny::debounce(settings,500)
  lab_observe_active(active,debounced(),{s<-debounced();last(NULL);tryCatch({r<-lab_execute(log,paste("Design /",s$method),power_trial,list(settings=s),kind="analysis");code<-paste0("library(BioStatLab)\nsettings <- ",lab_literal(s),"\nresult <- BioStatLab::power_trial(settings)\nfor (nm in names(result$tables)) print(result$tables[[nm]])\nfor (p in result$plots) print(p)");last(list(result=r,code=code));msg("계산 완료")},error=function(e)msg(paste("계산 불가:",conditionMessage(e))))},ignoreInit=FALSE)
  output$formula<-shiny::renderUI({shiny::req(input$method);lab_power_math(input$method)})
  output$status<-shiny::renderText(msg());code<-shiny::reactive({x<-last();if(is.null(x))"# Set the design first."else x$code});output$code<-shiny::renderText(code());lab_new_results(input,output,session,last,id);code
})
lab_reg_titles<-c(correlation="Correlation",simple_linear="Simple Linear Regression",multiple_linear="Multiple Linear Regression",polynomial="Polynomial Regression",simple_logistic="Simple Logistic Regression",multiple_logistic="Multiple Logistic Regression")
lab_reg_ui<-function(id,method){
  ns<-shiny::NS(id);logit<-method %in% c("simple_logistic","multiple_logistic");multi<-method %in% c("multiple_linear","multiple_logistic");cor<-method=="correlation";sel<-function(k,l,ch=NULL,...)shiny::selectInput(ns(k),l,ch,...);trans<-c("None"="none","Natural log"="log","Square root"="sqrt","Log(1+x)"="log1p")
  shiny::tagList(lab_panel("STEP 01 · 분석 설정",unname(lab_reg_titles[method]),shiny::uiOutput(ns("population")),lab_row(sel("y",if(logit)"이분형 결과변수"else "결과변수 Y"),sel("x","설명변수 X"),if(logit)sel("positive","사건 범주 (Y=1)"),sel("alpha","유의수준 α",c("0.01"=.01,"0.05"=.05,"0.10"=.10),selected=.05)),
    if(!cor)lab_row(if(!logit)sel("y_transform","Y 변환",trans,selected="none"),sel("x_transform","X 변환 (연속형인 경우)",trans,selected="none"),if(!logit)sel("degree","X 다항식 차수",c("Linear"=1,"Quadratic"=2,"Cubic"=3),selected=if(method=="polynomial")2 else 1)),
    if(multi)shiny::tagList(shiny::div(class="lab-checkbox-panel",shiny::checkboxGroupInput(ns("covariates"),"추가 공변량 (복수 선택)",choices=NULL)),sel("interaction","X와 상호작용할 추가 공변량",c("없음 (None)"="__none__"),selected="__none__",selectize=FALSE)),if(!cor)shiny::uiOutput(ns("references")),shiny::actionButton(ns("run"),"분석 실행"),shiny::textOutput(ns("status")),lab_hint("변수 또는 모형 설정을 바꾼 후 분석 실행을 누르세요. 데이터/필터 변경 시 결과가 초기화됩니다. 완전 관측값만 분석합니다.")),
    lab_panel("STEP 02 · 분석 원리","Model",lab_math_panel(unname(lab_regression_tex[method]),if(!cor)"기본 모형입니다. 실제 분석에서는 선택한 변수 변환, 다항항 및 상호작용항을 반영합니다."else NULL),lab_hypothesis_intro(method)),
    lab_panel("STEP 03 · 결과 및 진단","Results, model fit and diagnostics",shiny::uiOutput(ns("results")),if(!cor)shiny::uiOutput(ns("profile_ui")),lab_code(ns("code"))),
    if(logit)lab_panel("STEP 04 · 분류 성능","Confusion matrix and classification performance",shiny::sliderInput(ns("cut"),"분류 기준값 (실행 후 즉시 갱신)",0,1,.5,step=.01),lab_hint("예측확률이 기준값 이상이면 양성(1)으로 분류합니다. 양성은 STEP 01에서 지정한 사건입니다. 모형 재적합 없이 혼동행렬, 지표, ROC의 현재 지점 및 개인별 분류를 갱신합니다."),shiny::uiOutput(ns("classifier_results"))))
}
lab_reg_server<-function(id,method,store,log,active=function()TRUE)shiny::moduleServer(id,function(input,output,session){
  ns<-session$ns;logit<-method %in% c("simple_logistic","multiple_logistic");multi<-method %in% c("multiple_linear","multiple_logistic");cor<-method=="correlation";last<-shiny::reactiveVal(NULL);msg<-shiny::reactiveVal("분석 조건을 설정하고 분석 실행을 누르세요.")
  choose<-function(ch,w){v<-intersect(w,unname(ch));if(length(v))v[1]else if(length(ch))unname(ch)[1]else character()}
  lab_observe_active(active,list(store$raw_key(),store$type_revision()),{m<-store$dictionary();ds<-store$dataset();d<-store$raw();ch<-store$choices();n<-ch$numeric;g<-ch$category;all<-ch$all;bin<-g[m$Unique[match(unname(g),m$Variable)]==2L];yc<-if(logit)bin else n;yv<-choose(yc,if(logit)c("cens","pep","event","death","rel","fustat")else if(ds=="PBC")c("bili","albumin")else c("cd420","Postwt","age"));xc<-if(cor||method=="polynomial")n else all;xc<-xc[!unname(xc) %in% yv];xv<-choose(xc,if(ds=="PBC")c("albumin","age")else c("cd40","Prewt","age"));shiny::updateSelectInput(session,"y",choices=yc,selected=yv);shiny::updateSelectInput(session,"x",choices=xc,selected=xv);if(!logit&&!cor)shiny::updateSelectInput(session,"y_transform",selected="none");if(multi){cv<-all[!unname(all)%in%c(yv,xv)];shiny::updateCheckboxGroupInput(session,"covariates",choices=cv,selected=intersect(if(ds=="PBC")c("age","protime","edema")else c("age","gender","arms"),unname(cv)))}} ,ignoreInit=FALSE)
  levs<-store$levels
  if(logit)lab_observe_active(active,list(input$y,store$data()),{l<-levs(input$y);shiny::updateSelectInput(session,"positive",choices=c("사건 코드 선택"="",l),selected=if(length(input$y)==1L && input$y %in% c("cens","pep","death","rel","fustat")&&"1" %in% l)"1"else "")},ignoreInit=FALSE)
  vars<-shiny::reactive(unique(setdiff(c(input$x,if(multi)input$covariates),input$y)))
  if(multi)lab_observe_active(active,list(input$x,input$covariates,input$y,store$raw_key(),store$type_revision()),{v<-setdiff(vars(),input$x);m<-store$dictionary();ch<-lab_choices(m[m$Variable %in% v,,drop=FALSE]);shiny::updateSelectInput(session,"interaction",choices=c("없음 (None)"="__none__",ch),selected=if(length(input$interaction)&&input$interaction %in% v)input$interaction else "__none__")},ignoreInit=FALSE)
  catvars<-shiny::reactive({v<-vars();t<-store$types();v[v %in% names(t)[t=="category"]]})
  # Reference IDs are based on column position, not raw user-visible names.
  refid<-function(v)paste0("ref_",match(v,names(store$data())))
  if(!cor)output$references<-shiny::renderUI({v<-catvars();if(!length(v))return(NULL);shiny::tagList(shiny::h3("기준범주 (Reference levels)"),lab_row(lapply(v,function(k)shiny::selectInput(ns(refid(k)),k,choices=levs(k),selected=shiny::isolate(input[[refid(k)]])))))})
  output$population<-shiny::renderUI({d<-store$data();shiny::div(class="lab-metrics",lab_metric("데이터",store$dataset()),lab_metric("분석 대상 (행)",nrow(d)),lab_metric("변수",ncol(d)))})
  shiny::observeEvent(list(store$data(),store$type_revision()),{last(NULL);msg("데이터 또는 유형이 변경되었습니다. 분석 실행을 누르세요.")},ignoreInit=TRUE)
  makecode<-function(prefix,s,ds)paste0(prefix,"\n\nsettings <- ",lab_literal(s),"\nresult <- BioStatLab::analyse_trial(d, method = ",lab_literal(method),", settings = settings, types = types, dataset = ",lab_literal(ds),")\nfor (nm in names(result$tables)) { cat('\\n', nm, '\\n'); print(result$tables[[nm]]) }\nif (!is.null(result$teaching)) print(result$teaching)\nfor (p in result$plots) print(p)",if(logit)"\nprint(BioStatLab:::lab_classification_display(result$tables$Classification))"else "")
  shiny::observeEvent(input$run,{last(NULL);tryCatch({shiny::req(input$x,input$y,input$alpha);s<-list(x=input$x,y=input$y,alpha=as.numeric(input$alpha),positive=if(logit)input$positive else "",covariates=if(multi)input$covariates else character(),interaction=if(multi&&length(input$interaction)==1L&&input$interaction!="__none__")input$interaction else "",x_transform=if(cor)"none"else input$x_transform,y_transform=if(logit||cor)"none"else input$y_transform,degree=if(logit||cor)1L else as.integer(input$degree),references=stats::setNames(lapply(catvars(),function(v)input[[refid(v)]]),catvars()),cut=if(logit)input$cut else .5);if(logit)lab_require(length(s$positive)==1&&nzchar(s$positive),"Select the event code.");args<-list(data=store$data(),method=method,settings=s,types=store$types(),dataset=store$dataset());r<-lab_execute(log,paste("Regression /",lab_reg_titles[method]),analyse_trial,args,kind="analysis");prefix<-store$code();ds<-store$dataset();last(list(result=r,settings=s,prefix=prefix,dataset=ds,code=makecode(prefix,s,ds)));msg("분석 완료")},error=function(e)msg(paste("분석 불가:",conditionMessage(e))))},ignoreInit=TRUE)
  if(logit)shiny::observeEvent(input$cut,{a<-last();if(!is.null(a)){tryCatch({a$result<-lab_execute(log,"Logistic / classification threshold",lab_update_classifier,list(r=a$result,cut=input$cut),kind="analysis",aliases=c(r="previous_result"));a$settings$cut<-input$cut;a$code<-makecode(a$prefix,a$settings,a$dataset);last(a)},error=function(e)msg(conditionMessage(e)))}},ignoreInit=TRUE)
  prediction<-if(!cor)lab_register_prediction(input,output,session,last,method)else NULL
  output$status<-shiny::renderText(msg());code<-shiny::reactive({x<-last();if(is.null(x))"# Run the analysis first."else x$code});output$code<-shiny::renderText(code());lab_new_results(input,output,session,last,method,prediction=prediction);code
})
lab_reg_tabs<-function(id,methods)shiny::div(class="lab-desc-tabs",do.call(shiny::tabsetPanel,c(list(id=paste0(id,"_tabs"),type="tabs"),lapply(methods,function(m)shiny::tabPanel(unname(lab_reg_titles[m]),value=m,lab_lazy_slot(paste0(id,"_",m)))))))
lab_power_tabs<-function()shiny::div(class="lab-desc-tabs",shiny::tabsetPanel(id="power_tabs",shiny::tabPanel("Sample size",lab_lazy_slot("sample_size")),shiny::tabPanel("Power analysis",lab_lazy_slot("power_analysis")),shiny::tabPanel("Precision & estimation",lab_lazy_slot("precision_design"))))
