mod_data_ui <- function(id) {
  ns<-shiny::NS(id)
  shiny::tagList(
    lab_panel("STEP 01 · 데이터 선택","Clinical trial datasets",
      lab_row(shiny::selectInput(ns("dataset"),"실습 데이터",lab_dataset_choices(),selected="ACTG175"),shiny::uiOutput(ns("extra"))),
      shiny::uiOutput(ns("study")),shiny::uiOutput(ns("metrics")),lab_code(ns("source_code")),shiny::tags$details(shiny::tags$summary("전체 실습 데이터 카탈로그"),DT::DTOutput(ns("catalog")),shiny::downloadButton(ns("catalog_csv"),"카탈로그 CSV"))),
    lab_panel("STEP 02 · 변수 목록 및 특성","Data dictionary",
      lab_hint("원자료의 값은 보존됩니다. SemanticType은 변수의 측정 척도, Role은 분석 역할, Type은 실제 분석에 사용하는 유형입니다. 계수형·시간은 숫자형, 순서형·이분형·명목형은 범주형으로 기본 연결됩니다. 필요하면 분석 유형만 변경할 수 있습니다."),
      lab_row(shiny::selectInput(ns("type_var"),"변수",choices=NULL),shiny::selectInput(ns("new_type"),"분석 유형",c("연속형"="continuous","범주형"="category","식별번호 / 날짜 / 분석 제외"="id")),shiny::div(class="lab-actions",shiny::actionButton(ns("apply_type"),"유형 적용"),shiny::actionButton(ns("reset_type"),"초기화",class="btn-outline-secondary"))),
      DT::DTOutput(ns("dictionary")),shiny::downloadButton(ns("dict_csv"),"변수 설명서 CSV")),
    lab_panel("STEP 03 · 데이터 미리보기","Data preview",DT::DTOutput(ns("preview")),shiny::downloadButton(ns("raw_csv"),"선택 데이터 CSV")),
    lab_panel("STEP 04 · 분석 대상 선택","Analysis population",
      lab_row(shiny::selectInput(ns("filter_var"),"필터 변수 (선택 사항)",choices=c("전체 데이터 (필터 없음)"=""),selected="",selectize=FALSE),shiny::selectizeInput(ns("filter_levels"),"포함할 범주 (미선택 = 전체)",choices=NULL,multiple=TRUE)),
      shiny::div(class="lab-actions",shiny::actionButton(ns("reset_filter"),"전체 데이터로 초기화",class="btn-outline-secondary")),
      shiny::uiOutput(ns("filter_metrics")),lab_hint("필터를 적용하면 모든 분석 탭에 동일하게 반영됩니다. 특정 범주를 선택할 경우 해당 변수의 결측 관측은 제외됩니다."),
      shiny::downloadButton(ns("analysis_csv"),"분석 대상 CSV"),lab_code(ns("filter_code"))))
}

mod_data_server <- function(id,log,requested=function()TRUE) shiny::moduleServer(id,function(input,output,session){
  ns<-session$ns
  overrides<-shiny::reactiveVal(NULL)
  type_revision<-shiny::reactiveVal(0L)
  output$extra<-shiny::renderUI({
    if(input$dataset=="PBC") shiny::radioButtons(ns("pbc_pop"),"PBC 분석 집단",c("무작위배정 312명"="randomized","전체 공개자료 418명"="all"),selected="randomized",inline=TRUE)
  })
  dataset<-shiny::reactive(input$dataset)
  cache<-lab_data_cache()
  raw_key<-shiny::reactive({shiny::req(requested(),input$dataset);c(input$dataset,if(input$dataset=="PBC" && identical(input$pbc_pop,"all"))"all"else "randomized")})
  cached<-shiny::reactive({k<-raw_key();tryCatch(cache(k[1],k[2]),error=function(e)shiny::validate(shiny::need(FALSE,conditionMessage(e))))})
  raw<-shiny::reactive(cached()$data)
  shiny::observeEvent(raw_key(),{
    d<-raw();overrides(NULL); m<-cached()$dictionary
    shiny::updateSelectInput(session,"type_var",choices=lab_choices(m,FALSE),selected=names(d)[1L])
    shiny::updateSelectInput(session,"filter_var",choices=c("전체 데이터 (필터 없음)"="",lab_choices(m[m$Type=="category",,drop=FALSE])),selected="")
    shiny::updateSelectizeInput(session,"filter_levels",choices=character(),selected=character(),server=TRUE)
  },ignoreInit=FALSE,priority=20)
  dictionary<-shiny::reactive(lab_dictionary_overrides(cached()$dictionary,overrides()))
  types<-shiny::reactive({m<-dictionary();stats::setNames(m$Type,m$Variable)})
  shiny::observeEvent(list(input$type_var,types()),{
    v<-input$type_var;if(length(v)&&v %in% names(types()))shiny::updateSelectInput(session,"new_type",selected=types()[[v]])
  },ignoreInit=FALSE)
  shiny::observeEvent(input$apply_type,{
    v<-input$type_var;d<-raw();shiny::req(v %in% names(d),input$new_type)
    if(input$new_type=="continuous" && !is.numeric(d[[v]])){shiny::showNotification("연속형으로 지정하려면 원자료가 숫자형이어야 합니다.",type="error");return()}
    o<-overrides();o[[v]]<-input$new_type;overrides(o);type_revision(type_revision()+1L)
  })
  shiny::observeEvent(input$reset_type,{overrides(NULL);type_revision(type_revision()+1L)})
  shiny::observeEvent(type_revision(),{
    m<-dictionary();choices<-lab_choices(m[m$Type=="category",,drop=FALSE]);sel<-if(length(input$filter_var)&&input$filter_var %in% choices)input$filter_var else ""
    shiny::updateSelectInput(session,"filter_var",choices=c("전체 데이터 (필터 없음)"="",choices),selected=sel)
  },ignoreInit=TRUE)
  shiny::observeEvent(list(raw(),input$filter_var),{
    d<-raw();v<-input$filter_var
    lev<-if(length(v)&&nzchar(v)&&v %in% names(d))sort(unique(as.character(stats::na.omit(clean_values(d[[v]]))))) else character()
    choices<-stats::setNames(lev,label_levels(lev,dataset(),if(length(v))v else ""))
    shiny::updateSelectizeInput(session,"filter_levels",choices=choices,selected=character(),server=TRUE)
  },ignoreInit=FALSE)
  shiny::observeEvent(input$reset_filter,{
    shiny::updateSelectInput(session,"filter_var",selected="")
    shiny::updateSelectizeInput(session,"filter_levels",choices=character(),selected=character(),server=TRUE)
  })
  selection<-shiny::reactive({
    d<-raw();v<-input$filter_var;l<-input$filter_levels
    if(length(v)&&nzchar(v)&&v %in% names(d)&&length(l)) {
      l<-intersect(l,unique(as.character(stats::na.omit(clean_values(d[[v]])))))
      if(length(l))return(list(variable=v,levels=l))
    }
    NULL
  })
  active<-shiny::reactive({d<-raw();s<-selection();if(!is.null(s))d<-d[!is.na(clean_values(d[[s$variable]])) & as.character(d[[s$variable]]) %in% s$levels,,drop=FALSE];d})
  # Share labelled category levels across active selectors for this population.
  level_cache<-shiny::reactive({d<-active();ds<-dataset();e<-new.env(parent=emptyenv());function(v){
    if(length(v)!=1L || is.na(v) || !v %in% names(d))return(character())
    if(!exists(v,e,inherits=FALSE)){
      x<-sort(unique(as.character(stats::na.omit(clean_values(d[[v]])))))
      assign(v,stats::setNames(x,label_levels(x,ds,v)),e)
    }
    get(v,e,inherits=FALSE)
  }})
  choices<-shiny::reactive({m<-dictionary();list(all=lab_choices(m),including_id=lab_choices(m,FALSE),numeric=lab_choices(m[m$Type=="continuous",,drop=FALSE]),category=lab_choices(m[m$Type=="category",,drop=FALSE]))})
  source_code<-shiny::reactive({
    shiny::req(input$dataset)
    z<-lab_trial(input$dataset)
    paste0("# Source: ",z$Package,"::",z$Object,"\n# help(",lab_literal(z$Topic),", package = ",lab_literal(z$Package),")\nd <- BioStatLab::get_data(",lab_literal(input$dataset),if(input$dataset=="PBC")paste0(", pbc_population = ",lab_literal(if(identical(input$pbc_pop,"all"))"all" else "randomized")),")")
  })
  analysis_code<-shiny::reactive({
    s<-selection(); filter<-if(!is.null(s))paste0("\nd <- d[!is.na(d[[",lab_literal(s$variable),"]]) & as.character(d[[",lab_literal(s$variable),"]]) %in% ",lab_literal(s$levels),", , drop = FALSE]") else ""
    paste0("library(BioStatLab)\n",source_code(),filter,"\n# Non-finite numbers and blank strings are treated as missing.\nmeta <- variable_dictionary(d, dataset = ",lab_literal(dataset()),", overrides = ",lab_literal(overrides()),")\ntypes <- setNames(meta$Type, meta$Variable)")
  })
  output$study<-shiny::renderUI({
    z<-lab_trial(dataset()); w<-lab_row_warning(dataset())
    shiny::tagList(lab_essential_note(shiny::strong(paste0(z$Title," · ",z$Design,". ")),z$Description),lab_essential_note(paste0("출처: ",z$Package,"::",z$Object," · 관측 단위: ",z$Unit,". "),shiny::tags$a(href=lab_source_url(dataset()),target="_blank",rel="noopener noreferrer","공식 R 도움말 / 변수 정의")),if(nzchar(w))shiny::div(class="alert alert-warning",w),lab_hint("공개 자료의 교육 이용 조건과 출처를 준수하세요. 원자료의 코드와 행 구조를 변경하지 않습니다. 사전 정의된 통계적 유형과 분석 역할을 표시합니다. 미등록 변수는 임시 분석 유형이며 직접 확인·변경하세요."))
  })
  output$metrics<-shiny::renderUI({d<-raw();m<-dictionary();n<-lab_patient_count(d,dataset());shiny::div(class="lab-metrics",lab_metric("관측 행",format(nrow(d),big.mark=",")),lab_metric("환자/대상자",if(is.na(n))"확인 불가" else format(n,big.mark=",")),lab_metric("변수",ncol(d)),lab_metric("숫자형 / 범주형",paste(sum(m$Type=="continuous"),sum(m$Type=="category"),sep=" / ")),lab_metric("미등록 변수",sum(m$SemanticType=="미정의")))})
  output$filter_metrics<-shiny::renderUI({d<-raw();a<-active();n<-lab_patient_count(a,dataset());shiny::div(class="lab-metrics",lab_metric("선택 데이터 (행)",nrow(d)),lab_metric("분석 대상 (행)",nrow(a)),lab_metric("제외 (행)",nrow(d)-nrow(a)),lab_metric("분석 대상자",if(is.na(n))"확인 불가" else n))})
  catalog_view<-function() {z<-dataset_catalog();z[c("Package","Object","Title","Design","Unit","Description")]}
  output$catalog<-DT::renderDT(lab_dt(catalog_view(),wide=TRUE,searching=TRUE))
  output$catalog_csv<-lab_download("BioStatLab_trial_catalog.csv",catalog_view)
  output$dictionary<-DT::renderDT(lab_dt(dictionary(),wide=TRUE,searching=TRUE))
  output$preview<-DT::renderDT(lab_dt(raw(),digits=6,wide=TRUE,searching=TRUE),server=TRUE)
  output$source_code<-shiny::renderText(paste0("library(BioStatLab)\n",source_code()))
  output$filter_code<-shiny::renderText(analysis_code())
  output$dict_csv<-lab_download("BioStatLab_dictionary.csv",dictionary)
  output$raw_csv<-lab_download("BioStatLab_selected_data.csv",raw)
  output$analysis_csv<-lab_download("BioStatLab_analysis_data.csv",active)
  list(raw=raw,raw_key=raw_key,data=active,dataset=dataset,types=types,dictionary=dictionary,code=analysis_code,type_revision=type_revision,choices=choices,levels=function(v)level_cache()(v))
})
