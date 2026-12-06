# Shared analysis module. Each subtab has its own namespace and last-run snapshot.
lab_analysis_titles <- c(ttest="t-test",wilcoxon="Wilcoxon tests",one_way="One-way ANOVA",two_way="Two-way ANOVA",kruskal="Kruskal–Wallis",chi="Chi-square & Fisher",risk="Risk & Odds",mcnemar="McNemar Test",diagnostic="Diagnostic Test",km="Kaplan–Meier",logrank="Log-rank Test",cox="Cox PH",parametric="Parametric Survival",aft="AFT Model")
lab_analysis_formula <- c(ttest="t = (estimate − null value) / SE",wilcoxon="Rank-based tests: ranks of observations or absolute paired differences",one_way="Y_ij = μ + α_i + ε_ij; F = MS_between / MS_within",two_way="Y_ijk = μ + α_i + β_j + (αβ)_ij + ε_ijk",kruskal="H compares group rank sums; ties are corrected",chi="χ² = Σ (O − E)² / E; E = row total × column total / N",risk="RD = p_A − p_B; RR = p_A / p_B; OR = ad / bc",mcnemar="χ² = (b − c)² / (b + c)",diagnostic="Sensitivity = TP/(TP+FN); Specificity = TN/(TN+FP)",km="S(t) = ∏ (1 − d_i / n_i)",logrank="Compare observed and expected events across risk sets",cox="h(t|X) = h₀(t) exp(βᵀX)",parametric="L = ∏ f(t_i)^δ_i S(t_i)^(1−δ_i)",aft="log(T) = β₀ + βᵀX + σ ε; time ratio = exp(β)")
lab_surv_methods <- c("km","logrank","cox","parametric","aft")
mod_inference_ui <- function(id,method) {
  ns<-shiny::NS(id);sel<-function(k,label,choices=NULL,...)shiny::selectInput(ns(k),label,choices,...)
  cond<-function(expr,...)shiny::conditionalPanel(expr,...,ns=ns)
  surv<-method %in% lab_surv_methods; t<-method %in% c("ttest","wilcoxon"); an<-method %in% c("one_way","two_way","kruskal")
  controls<-if(t)shiny::tagList(sel("design","검정 설계",c("독립 두 집단"="independent","단일 표본"="one","대응 표본"="paired")),sel("y","첫 번째 / 결과변수"),cond("input.design === 'paired'",sel("x","두 번째 측정")),cond("input.design === 'independent'",sel("group","집단 변수"),sel("a","집단 A"),sel("b","집단 B")),shiny::numericInput(ns("mu"),"귀무가설 평균 / 위치 차이",0)) else if(an)shiny::tagList(sel("y","결과변수 (연속형)"),sel("group","요인 A"),if(method=="two_way")shiny::tagList(sel("group2","요인 B"),sel("anova_model","분산분석 모형",c("주효과 모형 (A + B)"="main","상호작용 모형 (A × B)"="interaction"),selected="interaction"),sel("subgroup","Subgroup ANOVA 기준 요인",c("요인 B (층별 A 비교)"="a_within_b","요인 A (층별 B 비교)"="b_within_a","양방향"="both","수행하지 않음"="none")),cond("input.subgroup !== 'none'",sel("subgroup_method","서브그룹 분석 방법",c("층별 일원분산분석 (개별 잔차분산)"="separate","선택 모형 기반 (공통 잔차분산)"="pooled"))),sel("simple_direction","Simple effects 기준 요인",c("요인 B (층별 A 비교)"="a_within_b","요인 A (층별 B 비교)"="b_within_a","양방향"="both","수행하지 않음"="none")))) else if(method=="chi")shiny::tagList(sel("group","행 변수"),sel("group2","열 변수"),sel("mode","교차표 표시 방식",c("빈도 및 행 백분율"="row","빈도 및 열 백분율"="column","빈도 및 전체 백분율"="total","빈도만"="count"))) else if(method=="risk")shiny::tagList(sel("group","집단 변수"),sel("a","비교군 A"),sel("b","기준군 B"),sel("event","이분형 결과변수"),sel("positive","사건 범주")) else if(method=="mcnemar")shiny::tagList(sel("design","대응 자료 유형",c("연속형 두 측정값 이분화"="threshold","이분형 두 측정값"="binary")),cond("input.design === 'threshold'",sel("y","첫 번째 측정"),sel("x","두 번째 측정"),shiny::numericInput(ns("cut"),"양성 기준 (값 미만)",200)),cond("input.design === 'binary'",sel("group","첫 번째 이분형 변수"),sel("a","첫 측정 양성 코드"),sel("group2","두 번째 이분형 변수"),sel("b","두 번째 양성 코드"))) else if(method=="diagnostic")shiny::tagList(sel("y","연속형 검사 점수"),sel("event","이분형 참조 상태"),sel("positive","참조 양성 코드"),sel("direction","양성 방향",c("기준값 미만"="lt","기준값 이상"="ge")),shiny::sliderInput(ns("cut"),"검사 양성 기준값",min=0,max=1000,value=200)) else if(surv)shiny::tagList(sel("time","추적관찰 시간"),sel("event","사건 상태 변수"),sel("positive","사건 코드"),sel("censor","중도절단 코드"),if(method!="parametric")sel("group","집단 변수 (선택 사항)"),if(method %in% c("cox","aft"))shiny::div(class="lab-checkbox-panel",shiny::checkboxGroupInput(ns("covariates"),"추가 공변량",choices=NULL)),if(method=="logrank")sel("rho","검정 가중치",c("Log-rank (rho=0)"="0","Peto-Peto (rho=1)"="1","Gehan-Breslow"="2","Tarone-Ware"="3")),if(method=="aft")sel("distribution","AFT 분포",c("Weibull"="weibull","Exponential"="exponential","Log-normal"="lognormal","Log-logistic"="loglogistic")))
  shiny::tagList(lab_panel("STEP 01 · 분석 설정",unname(lab_analysis_titles[method]),shiny::uiOutput(ns("population")),lab_row(controls,sel("alpha","유의수준 α",c("0.01"="0.01","0.05"="0.05","0.10"="0.10"),selected="0.05"),if(method %in% c("one_way","two_way","kruskal","logrank"))sel("adjust","다중비교 보정",c("Holm"="holm","Bonferroni"="bonferroni","BH (FDR)"="BH","없음"="none"))),shiny::actionButton(ns("run"),"분석 실행"),shiny::textOutput(ns("status")),if(surv)lab_hint("단일 사건·우측 중도절단 자료만 사용합니다. 세 가지 이상 상태 코드는 자동으로 중도절단으로 바꾸지 않습니다. 경쟁위험 또는 반복사건 자료는 Survival Analysis의 해당 하위 메뉴를 이용하세요."),lab_hint("결과는 실행 시점의 설정으로 저장됩니다. 설정 변경 후 분석 실행을 다시 누르세요. 데이터 또는 필터가 변경되면 결과를 초기화합니다.")),
    lab_panel("STEP 02 · 분석 원리","Model and test statistic",if(method=="two_way")shiny::uiOutput(ns("anova_formula"))else lab_inference_math(method),shiny::uiOutput(ns("hypothesis_intro"))),
    lab_panel("STEP 03 · 분석 결과","Results and diagnostics",shiny::uiOutput(ns("results")),lab_code(ns("code"))))
}
mod_inference_server <- function(id,method,store,log,active=function()TRUE) shiny::moduleServer(id,function(input,output,session){
  ns<-session$ns;last<-shiny::reactiveVal(NULL);msg<-shiny::reactiveVal("분석 조건을 설정하고 분석 실행을 누르세요.");surv<-method %in% lab_surv_methods
  choose<-function(choices,wanted){x<-intersect(wanted,unname(choices));if(length(x))x[1L]else if(length(choices))unname(choices)[1L]else character()}
  lab_observe_active(active,list(store$raw_key(),store$type_revision()),{
    m<-store$dictionary();ch<-store$choices();n<-ch$numeric;g<-ch$category;a<-ch$all;ds<-store$dataset();defg<-lab_group(ds,unname(g));raw<-store$raw()
    bin<-g[m$Unique[match(unname(g),m$Variable)]==2L]
    yn<-if(method=="diagnostic")c("cd40","bili","age")else c("cd420","Postwt","albumin","age"); xn<-c("cd40","Prewt","bili","age");if(method=="mcnemar")yn<-c("cd40","Prewt","albumin");if(method=="mcnemar")xn<-c("cd420","Postwt","bili")
    if(method %in% c("ttest","wilcoxon","one_way","two_way","kruskal","mcnemar","diagnostic"))shiny::updateSelectInput(session,"y",choices=n,selected=choose(n,yn))
    if(method %in% c("ttest","wilcoxon","mcnemar"))shiny::updateSelectInput(session,"x",choices=n,selected=choose(n,xn))
    gg<-if(method=="mcnemar")bin else g
    if(method!="parametric"&&method!="diagnostic")shiny::updateSelectInput(session,"group",choices=if(surv)c("전체 (그룹 없음)"="",gg)else gg,selected=if(surv&&(!nzchar(defg)))""else choose(gg,c(defg,"gender","sex")))
    if(method %in% c("chi","two_way","mcnemar"))shiny::updateSelectInput(session,"group2",choices=gg,selected=choose(gg,c("gender","sex","cens",setdiff(unname(gg),defg))))
    if(method %in% c("risk","diagnostic")||surv) {e<-if(surv)g else bin;shiny::updateSelectInput(session,"event",choices=e,selected=choose(e,c("cens","status","fustat","death","rel","outcome","pep")))}
    if(surv)shiny::updateSelectInput(session,"time",choices=n,selected=choose(n,c("days","time","futime","rfstime","edrel")))
    if(method %in% c("cox","aft")) {cv<-setdiff(unname(a),c("days","time","futime","rfstime","edrel","cens","status","fustat","death","rel",defg));shiny::updateCheckboxGroupInput(session,"covariates",choices=a,selected=intersect(c("age","cd40","albumin","bili"),cv))}
  },ignoreInit=FALSE)
  levels_for<-store$levels
  if(method %in% c("ttest","wilcoxon","risk","mcnemar"))lab_observe_active(active,list(input$group,store$data()),{
    l<-levels_for(input$group);v<-unname(l);shiny::updateSelectInput(session,"a",choices=l,selected=if(method=="risk"||method=="mcnemar")choose(l,c("1",utils::tail(v,1)))else choose(l,v));if(method!="mcnemar")shiny::updateSelectInput(session,"b",choices=l,selected=if(method=="risk")choose(l,c("0",v))else if(length(v)>1)v[2L]else character())
  },ignoreInit=FALSE)
  if(method=="mcnemar")lab_observe_active(active,list(input$group2,store$data()),{l<-levels_for(input$group2);shiny::updateSelectInput(session,"b",choices=l,selected=choose(l,c("1",utils::tail(unname(l),1))))},ignoreInit=FALSE)
  if(method %in% c("risk","diagnostic")||surv)lab_observe_active(active,list(input$event,store$data()),{
    l<-levels_for(input$event);v<-unname(l);ds<-store$dataset();p<-if(surv&&ds=="PBC")"2"else if(surv&&ds=="lung")"2"else "1";c0<-if(surv&&ds=="lung")"1"else "0"
    # Unknown status codings must be explicitly selected, not guessed.
    known<-switch(ds,ACTG175="cens",PBC="status",lung="status",aml="status",veteran="status",ovarian="fustat",colon="status",GBSG2="cens",gbsg="status",myeloid="death",nwtco="rel","")
    if(surv && !identical(input$event,known)){p<-"";c0<-""}
    shiny::updateSelectInput(session,"positive",choices=c("코드 선택"="",l),selected=if(p %in% v)p else "")
    if(surv)shiny::updateSelectInput(session,"censor",choices=c("코드 선택"="",l),selected=if(c0 %in% v)c0 else "")
  },ignoreInit=FALSE)
  if(method=="diagnostic")lab_observe_active(active,list(input$y,store$data()),{d<-store$data();v<-input$y;if(length(v)&&v %in% names(d)&&is.numeric(d[[v]])){r<-range(clean_values(d[[v]]),na.rm=TRUE);if(all(is.finite(r))&&diff(r)>0)shiny::updateSliderInput(session,"cut",min=r[1],max=r[2],value=stats::median(d[[v]],na.rm=TRUE),step=diff(r)/200)}},ignoreInit=FALSE)
  if(method=="two_way")output$anova_formula<-shiny::renderUI(lab_inference_math(method,input$anova_model))
  output$hypothesis_intro<-shiny::renderUI(lab_hypothesis_intro(method,input$design,if(is.null(input$mu))0 else input$mu,anova_model=input$anova_model))
  output$population<-shiny::renderUI({d<-store$data();shiny::div(class="lab-metrics",lab_metric("데이터",store$dataset()),lab_metric("분석 대상 (행)",nrow(d)),lab_metric("변수",ncol(d)))})
  shiny::observeEvent(store$data(),{last(NULL);msg("데이터가 변경되었습니다. 분석 실행을 누르세요.")},ignoreInit=TRUE)
  shiny::observeEvent(store$type_revision(),{last(NULL);msg("변수 유형이 변경되었습니다. 분석 실행을 누르세요.")},ignoreInit=TRUE)
  run<-function(){
    last(NULL);msg("분석 중...");tryCatch({
      keys<-c("design","y","x","group","group2","a","b","mu","mode","event","positive","censor","time","covariates","cut","direction","distribution","adjust","rho","alpha","anova_model","subgroup","subgroup_method","simple_direction")
      s<-stats::setNames(lapply(keys,function(k)input[[k]]),keys);s$alpha<-as.numeric(s$alpha);s$rho<-as.numeric(s$rho);if(is.null(s$group))s$group<-"";s$covariates<-as.character(s$covariates)
      if(method=="risk"||surv||method=="diagnostic")lab_require(length(s$positive)==1L&&nzchar(s$positive),"Select the event/positive code explicitly.")
      if(surv)lab_require(length(s$censor)==1L&&nzchar(s$censor),"Select the censor code explicitly.")
      args<-list(data=store$data(),method=method,settings=s,types=store$types(),dataset=store$dataset())
      ans<-lab_execute(log,paste("Analysis /",lab_analysis_titles[method]),analyse_trial,args,kind="analysis")
      code<-paste0(store$code(),"\n\nsettings <- ",lab_literal(s),"\nresult <- BioStatLab::analyse_trial(d, method = ",lab_literal(method),", settings = settings, types = types, dataset = ",lab_literal(store$dataset()),")\nfor (nm in names(result$tables)) { cat('\\n', nm, '\\n'); print(result$tables[[nm]]) }\nif (!is.null(result$teaching)) print(result$teaching)\nfor (p in result$plots) print(p)\ncat(result$note, '\\n')")
      last(list(result=ans,code=code));msg("분석 완료 · 아래 결과 및 저장 버튼을 확인하세요.")
    },error=function(e){msg(paste("분석 불가:",conditionMessage(e)))})
  }
  shiny::observeEvent(input$run,run(),ignoreInit=TRUE)
  # Threshold exploration updates the ROC/confusion results after the first run.
  if(method=="diagnostic")shiny::observeEvent(input$cut,{if(!is.null(last()))run()},ignoreInit=TRUE)
  output$status<-shiny::renderText(msg());get<-function(){x<-last();shiny::req(x);x$result};code<-shiny::reactive({x<-last();if(is.null(x))"# Run the analysis first." else x$code});output$code<-shiny::renderText(code())
  output$results<-shiny::renderUI({x<-last();if(is.null(x))return(lab_hint("분석 결과가 여기에 표시됩니다."));lab_teach_results_ui(x$result,method,ns)})
  lab_register_result_outputs(output,last,function(j){force(j);DT::renderDT({r<-get();shiny::req(length(r$tables)>=j);lab_dt(r$tables[[j]],wide=TRUE)})},
    function(j){force(j);shiny::renderPlot({r<-get();shiny::req(length(r$plots)>=j);lab_app_warnings(print(r$plots[[j]]))},res=105)})
  if(method=="risk"){
    output$risk_explorer<-shiny::renderUI({
      r<-get(); v<-r$tables$Risk; shiny::req(nrow(v)==2L)
      cap<-max(5000,as.numeric(v$N));
      shiny::div(class="lab-plot-card",shiny::h3("Interactive RR & OR"),
        lab_row(shiny::sliderInput(ns("risk_na"),"Group A sample size",min=10,max=cap,value=max(10,v$N[1]),step=1),
          shiny::sliderInput(ns("risk_nb"),"Group B sample size",min=10,max=cap,value=max(10,v$N[2]),step=1),
          shiny::sliderInput(ns("risk_pa"),"Group A event risk",min=.01,max=.99,value=min(.99,max(.01,v$Risk[1])),step=.01),
          shiny::sliderInput(ns("risk_pb"),"Group B event risk",min=.01,max=.99,value=min(.99,max(.01,v$Risk[2])),step=.01)),
        shiny::plotOutput(ns("risk_live"),height="420px"))
    })
    output$risk_live<-shiny::renderPlot({
      r<-get();shiny::req(input$risk_na,input$risk_nb,input$risk_pa,input$risk_pb)
      print(lab_risk_teaching_plot(input$risk_na,input$risk_nb,input$risk_pb,input$risk_pa,r$alpha))
    },res=105)
  }
  output$all_results<-lab_download_results(paste0("BioStatLab_",method,"_results.zip"),get,function(){x<-last();shiny::req(x);x$code})
  output$all_pdf<-lab_download_plots(paste0("BioStatLab_",method,"_plots.pdf"),function(){r<-get();shiny::req(length(r$plots));r$plots})
  code
})
lab_inference_tabs <- function(id,methods) shiny::div(class="lab-desc-tabs",do.call(shiny::tabsetPanel,c(list(id=paste0(id,"_tabs"),type="tabs"),lapply(methods,function(m)shiny::tabPanel(unname(lab_analysis_titles[m]),value=m,lab_lazy_slot(paste0(id,"_",m)))))))
