lab_glm_ui <- function(id,method){
  ns<-shiny::NS(id);count<-method=="glm_count";bin<-method=="glm_binomial"
  sel<-function(k,l,ch=NULL,...)shiny::selectInput(ns(k),l,ch,...)
  shiny::tagList(
    lab_panel("STEP 01 · 분석 설정",unname(lab_glm_titles[method]),shiny::uiOutput(ns("population")),
      lab_hint(switch(method,glm_gaussian="연속형 결과변수: PBC의 albumin 또는 ACTG175의 cd420 등. Gaussian identity는 OLS와 같은 계수를 추정합니다.",glm_binomial="이분형 결과변수: ACTG175의 cens 또는 indo_rct의 pep. 사건 범주를 명시적으로 선택합니다. 기존 Logistic Regression 탭과 별도로 link를 비교할 수 있습니다.",glm_count="계수자료 예: medicaldata::polyps의 용종 수 또는 MASS::epil의 y. epil은 데이터 탭에서 period 한 범주만 선택하여 환자당 1행으로 제한하세요. 정수라는 조건만으로 계수형 자료가 되는 것은 아니므로 실제 사건 수를 선택하세요. 반복측정 GLM/GEE는 별도 개발 대상입니다.",glm_positive="양의 연속형 자료: PBC의 bili, copper 등. 0 또는 음수를 임의로 제거하지 않습니다.")),
      lab_row(sel("family","분포 (Family)",lab_glm_families(method)),sel("link","연결함수 (Link)",lab_glm_links(unname(lab_glm_families(method))[1])),sel("alpha","유의수준 α",c("0.01"=.01,"0.05"=.05,"0.10"=.10),selected=.05)),
      lab_row(sel("y",if(bin)"이분형 결과변수 Y"else "결과변수 Y"),sel("x","주 설명변수 X"),if(bin)sel("positive","사건 범주 (Y=1)"),sel("x_transform","X 변환 (연속형)",c("None"="none","Natural log"="log","Square root"="sqrt","Log(1+x)"="log1p"))),
      shiny::div(class="lab-checkbox-panel lab-glm-covariates",shiny::checkboxGroupInput(ns("covariates"),"추가 공변량 (복수 선택)",choices=NULL,width="100%")),
      lab_row(sel("interaction","X와 상호작용할 추가 공변량",c("없음 (None)"="__none__"),selected="__none__",selectize=FALSE),if(count)sel("exposure","Offset: 양의 노출량 변수 (log)",c("없음 (동일 노출량 가정)"=""))),
      if(count)shiny::checkboxInput(ns("compare"),"Poisson / Quasi-Poisson / Negative Binomial 비교",TRUE),
      shiny::uiOutput(ns("references")),shiny::actionButton(ns("run"),"분석 실행"),shiny::textOutput(ns("status")),lab_hint("설정 변경 후 분석 실행을 누르세요. 데이터/필터 변경 시 결과를 초기화합니다. 완전 관측값만 분석하며 반복 관측을 독립 자료로 처리하지 않습니다.")),
    lab_panel("STEP 02 · 분석 원리","Generalized linear model",shiny::uiOutput(ns("formula")),lab_hint("g(E[Y|X]) = β₀ + βᵀX. 분포는 반응변수의 확률 구조, link는 평균과 선형예측자의 관계를 정의합니다. Offset은 계수를 1로 고정합니다."),lab_hypothesis_intro(method)),
    lab_panel("STEP 03 · 결과 및 진단","Model fit, diagnostics and prediction",shiny::uiOutput(ns("results")),shiny::uiOutput(ns("profile_ui")),lab_code(ns("code"))))
}
lab_glm_server<-function(id,method,store,log,active=function()TRUE)shiny::moduleServer(id,function(input,output,session){
  ns<-session$ns;count<-method=="glm_count";bin<-method=="glm_binomial";pos<-method=="glm_positive"
  last<-shiny::reactiveVal(NULL);msg<-shiny::reactiveVal("분석 조건을 설정하고 분석 실행을 누르세요.")
  choose<-function(ch,w){v<-intersect(w,unname(ch));if(length(v))v[1]else if(length(ch))unname(ch)[1]else character()}
  shiny::observeEvent(input$family,{if(length(input$family)==1L)shiny::updateSelectInput(session,"link",choices=lab_glm_links(input$family),selected=unname(lab_glm_links(input$family))[1])},ignoreInit=FALSE)
  lab_observe_active(active,list(store$raw_key(),store$type_revision()),{
    m<-store$dictionary();d<-store$raw();ds<-store$dataset();ch<-store$choices();all<-ch$all;n<-ch$numeric;g<-ch$category
    valid<-function(v){z<-stats::na.omit(clean_values(d[[v]]));length(z)>0L && is.numeric(z) && (if(count)all(z>=0 & z==floor(z))else if(pos)all(z>0)else TRUE)}
    yc<-if(bin)g[m$Unique[match(unname(g),m$Variable)]==2L]else n[vapply(unname(n),valid,logical(1))]
    yv<-choose(yc,if(bin)c("cens","pep","event","death")else if(count)c("y","number12m","number3m","baseline")else if(pos)c("bili","copper","cd420")else c("albumin","cd420","Postwt"));if(count && !ds %in% c("epil","polyps"))yv<-"";xc<-all[!unname(all)%in%yv];xv<-choose(xc,if(count)c("trt","treatment","base","age")else if(pos)c("albumin","cd40","age")else c("cd40","age","Prewt","trt"))
    shiny::updateSelectInput(session,"y",choices=if(count)c("계수형 결과변수 선택"="",yc)else yc,selected=yv);shiny::updateSelectInput(session,"x",choices=xc,selected=xv)
    cv<-all[!unname(all)%in%c(yv,xv)];preferred<-if(ds=="epil")c("base","age")else if(ds=="polyps")c("baseline","age")else if(ds=="PBC")c("age","sex","edema")else c("age","gender","arms")
    shiny::updateCheckboxGroupInput(session,"covariates",choices=cv,selected=intersect(preferred,unname(cv)))
    if(count){ex<-n[vapply(unname(n),function(v){z<-stats::na.omit(clean_values(d[[v]]));length(z)>0L&&all(z>0)},logical(1))];shiny::updateSelectInput(session,"exposure",choices=c("없음 (동일 노출량 가정)"="",ex),selected="")}
  },ignoreInit=FALSE)
  levs<-store$levels
  if(bin)lab_observe_active(active,list(input$y,store$data()),{l<-levs(input$y);shiny::updateSelectInput(session,"positive",choices=c("사건 코드 선택"="",l),selected=if(length(input$y)==1L&&input$y %in% c("cens","pep","event","death")&&"1" %in% l)"1"else "")},ignoreInit=FALSE)
  vars<-shiny::reactive(unique(setdiff(c(input$x,input$covariates),input$y)))
  lab_observe_active(active,list(input$x,input$covariates,input$y,store$raw_key(),store$type_revision()),{v<-setdiff(vars(),input$x);m<-store$dictionary();ch<-lab_choices(m[m$Variable %in% v,,drop=FALSE]);shiny::updateSelectInput(session,"interaction",choices=c("없음 (None)"="__none__",ch),selected=if(length(input$interaction)&&input$interaction %in% v)input$interaction else "__none__")},ignoreInit=FALSE)
  catvars<-shiny::reactive({v<-vars();t<-store$types();v[v %in% names(t)[t=="category"]]})
  refid<-function(v)paste0("ref_",match(v,names(store$data())))
  output$references<-shiny::renderUI({v<-catvars();if(!length(v))return(NULL);shiny::tagList(shiny::h3("기준범주 (Reference levels)"),lab_row(lapply(v,function(k)shiny::selectInput(ns(refid(k)),k,choices=levs(k),selected=shiny::isolate(input[[refid(k)]])))))})
  output$population<-shiny::renderUI({d<-store$data();shiny::div(class="lab-metrics",lab_metric("데이터",store$dataset()),lab_metric("분석 대상 (행)",nrow(d)),lab_metric("변수",ncol(d)))})
  output$formula<-shiny::renderUI({shiny::req(input$family,input$link);variance<-switch(input$family,`gaussian`="\\phi",`binomial`="\\mu(1-\\mu)",`poisson`="\\mu",`quasipoisson`="\\phi\\mu",`negative_binomial`="\\mu+\\mu^2/\\theta",`Gamma`="\\phi\\mu^2",`inverse.gaussian`="\\phi\\mu^3");eta<-switch(input$link,`identity`="\\mu",`log`="\\log(\\mu)",`logit`="\\log\\frac{\\mu}{1-\\mu}",`probit`="\\Phi^{-1}(\\mu)",`cloglog`="\\log[-\\log(1-\\mu)]",`inverse`="\\frac{1}{\\mu}",`1/mu^2`="\\frac{1}{\\mu^2}");shiny::req(variance,eta);lab_math_panel(paste0("\\begin{aligned}",eta,"&=\\beta_0+\\vec{\\beta}^\\top\\mathbf X",if(count&&length(input$exposure)&&nzchar(input$exposure))"+\\log(T)"else "","\\\\ \\operatorname{Var}(Y\\mid\\mathbf X)&=",variance,"\\end{aligned}"))})
  shiny::observeEvent(list(store$data(),store$type_revision()),{last(NULL);msg("데이터 또는 유형이 변경되었습니다. 분석 실행을 누르세요.")},ignoreInit=TRUE)
  shiny::observeEvent(input$run,{last(NULL);tryCatch({shiny::req(input$x,input$y,input$family,input$link,input$alpha);s<-list(x=input$x,y=input$y,family=input$family,link=input$link,alpha=as.numeric(input$alpha),positive=if(bin)input$positive else "",covariates=setdiff(input$covariates,input$x),interaction=if(length(input$interaction)==1L&&input$interaction!="__none__")input$interaction else "",x_transform=input$x_transform,references=stats::setNames(lapply(catvars(),function(v)input[[refid(v)]]),catvars()),exposure=if(count)input$exposure else "",compare=if(count)isTRUE(input$compare)else FALSE);r<-lab_execute(log,paste("GLM /",lab_glm_titles[method]),analyse_trial,list(data=store$data(),method=method,settings=s,types=store$types(),dataset=store$dataset()),kind="analysis");code<-paste0(store$code(),"\n\nsettings <- ",lab_literal(s),"\nresult <- BioStatLab::analyse_trial(d, method = ",lab_literal(method),", settings = settings, types = types, dataset = ",lab_literal(store$dataset()),")\nfor (nm in names(result$tables)) { cat('\\n', nm, '\\n'); print(result$tables[[nm]]) }\nif (!is.null(result$teaching)) print(result$teaching)\nfor (p in result$plots) print(p)");last(list(result=r,code=code));msg("분석 완료")},error=function(e)msg(paste("분석 불가:",conditionMessage(e))))},ignoreInit=TRUE)
  prediction<-lab_register_prediction(input,output,session,last,method)
  output$status<-shiny::renderText(msg());code<-shiny::reactive({a<-last();if(is.null(a))"# Run the analysis first."else a$code});output$code<-shiny::renderText(code());lab_new_results(input,output,session,last,method,prediction=prediction);code
})
lab_glm_tabs<-function()shiny::div(class="lab-desc-tabs",do.call(shiny::tabsetPanel,c(list(id="glm_tabs",type="tabs"),lapply(names(lab_glm_titles),function(m)shiny::tabPanel(unname(lab_glm_titles[m]),value=m,lab_lazy_slot(m))))))
