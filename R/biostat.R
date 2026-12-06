# Home catalog: display the public object name, retain its stable internal key.
lab_home_catalog_data <- function() {
  z <- dataset_catalog()
  z <- z[order(tolower(z$Package), tolower(z$Object)), , drop=FALSE]
  data.frame(Key=z$Dataset, Package=z$Package, Dataset=z$Object,
    Research=z$Research, Learning=z$Learning,
    Description=paste0("[",z$Design," · ",z$Unit,"] ",z$Description),
    stringsAsFactors=FALSE, check.names=FALSE)
}

lab_home_catalog <- function() {
  d <- lab_home_catalog_data()
  names(d) <- c("Key","패키지","데이터","연구내용","주요 학습 활용","데이터셋 설명")
  DT::datatable(d, rownames=FALSE, escape=TRUE, selection="none",
    class="compact stripe hover", filter="none",
    options=list(searching=TRUE, pageLength=35, lengthMenu=c(10,20,35,50),
      scrollX=TRUE, autoWidth=FALSE, order=list(),
      columnDefs=list(list(targets=0, visible=FALSE, searchable=FALSE),
        list(targets=1, width="10%"),
        list(targets=2, width="12%", render=DT::JS(
          "function(data,type,row,meta){if(type !== 'display') return data; return $('<a>',{href:'#',class:'lab-dataset-link',text:data}).prop('outerHTML');}")),
        list(targets=3,width="19%"),list(targets=4,width="23%"),list(targets=5,width="36%"))),
    callback=DT::JS("table.on('click', 'a.lab-dataset-link', function(e) { e.preventDefault(); var row = table.row($(this).closest('tr')).data(); if (row) Shiny.setInputValue('home_dataset', row[0], {priority: 'event'}); });"))
}

app_home <- function() {
  shiny::tagList(
    shiny::div(class="lab-hero",shiny::div(class="lab-kicker","INTERACTIVE BIOSTATISTICS · LEARNING EDITION"),shiny::h1("BioStatLab"),shiny::p("임상시험 자료로 배우는 R 기반 바이오통계 실습 플랫폼"),shiny::p(class="lab-hint",paste0("Version ",utils::packageVersion("BioStatLab")," · Local R / Shiny"))),
    lab_panel("DATASETS","Clinical trial data catalog",
      lab_hint(paste0(length(unique(dataset_catalog()$Package)),"개 패키지 · ",nrow(dataset_catalog()),"개 데이터 항목. 데이터셋 이름을 클릭하면 데이터 탭에서 해당 자료가 선택됩니다.")),
      shiny::div(class="lab-home-catalog", DT::DTOutput("home_catalog")),
      shiny::downloadButton("home_catalog_csv","카탈로그 CSV"),
      lab_hint("학습용 공개자료입니다. 자료 유형과 관측 단위를 설명에 표시합니다. 주요 학습 활용은 추천 분석입니다. 동일 연구의 여러 자료 형태가 포함됩니다.")))
}

app_ui <- function() {
  css<-system.file("app","style.css",package="BioStatLab")
  shiny::addResourcePath("biostatlab-math",system.file("app","mathjax",package="BioStatLab"))
  shiny::fluidPage(theme=bslib::bs_theme(version=5,bg="#F5F7FA",fg="#253343",primary="#31475E",secondary="#5E6B78"),
    shiny::tags$head(shiny::tags$meta(name="viewport",content="width=device-width, initial-scale=1"),shiny::tags$title("BioStatLab"),shiny::tags$script(src="biostatlab-math/math-ui.js"),shiny::tags$script(src="biostatlab-math/tex-svg.js",defer=NA),shiny::tags$script(shiny::HTML(paste(readLines(system.file("app","copy.js",package="BioStatLab"),warn=FALSE),collapse="\n"))),shiny::tags$style(shiny::HTML(paste(readLines(css,warn=FALSE,encoding="UTF-8"),collapse="\n")))),
    shiny::div(class="lab-header",shiny::div(class="lab-header-inner",shiny::div(shiny::div(class="lab-brand","BioStatLab"),shiny::div(class="lab-subtitle","Jin Hyun Nam (Bio-Health Big Data Lab)")),shiny::span(class="lab-version",paste0("v",utils::packageVersion("BioStatLab"))))),
    shiny::div(class="lab-main",shiny::tabsetPanel(id="main_tab",selected="home",type="tabs",
      shiny::tabPanel("Home",value="home",app_home()),
      shiny::tabPanel("데이터",value="data",mod_data_ui("data")),
      shiny::tabPanel("기술통계",value="descriptive",lab_lazy_slot("desc")),
      shiny::tabPanel("t-test",value="ttest",lab_inference_tabs("tt",c("ttest","wilcoxon"))),
      shiny::tabPanel("ANOVA",value="anova",lab_inference_tabs("an",c("one_way","two_way","kruskal"))),
      shiny::tabPanel("Categorical Analysis",value="categorical",lab_inference_tabs("cat",c("risk","chi","mcnemar","diagnostic"))),
      shiny::tabPanel("Regression",value="regression",lab_reg_tabs("reg",lab_reg_methods[1:4])),
      shiny::tabPanel("Logistic Regression",value="logistic",lab_reg_tabs("logit",lab_reg_methods[5:6])),
      shiny::tabPanel("GLM",value="glm",lab_glm_tabs()),
      shiny::tabPanel("Survival Analysis",value="survival",lab_survival_tabs()),
      shiny::tabPanel("ANCOVA",value="ancova",lab_lazy_slot("adv_ancova")),
      shiny::tabPanel("Longitudinal Analysis",value="longitudinal",lab_adv_tabs("long",c("rm_anova","lmm","glmm","gee"))),
      shiny::tabPanel("Missing Data & MI",value="missing",lab_adv_tabs("missing",c("missing","mi"))),
      shiny::tabPanel("Sample size & Power",value="power",lab_power_tabs()))))
}

app_server <- function(input,output,session) {
  log<-NULL # R Execution menu was removed; no preview/log serialization.
  requested<-shiny::reactiveVal(FALSE)
  shiny::observeEvent(input$main_tab,{
    if(!input$main_tab %in% c("home","power"))requested(TRUE)
  },priority=100)
  store<-mod_data_server("data",log,requested)
  lab_mount_modules(input,output,store,log)
  output$home_catalog <- DT::renderDT(lab_home_catalog(), server=FALSE)
  output$home_catalog_csv <- lab_download("BioStatLab_trial_catalog.csv", function() lab_home_catalog_data()[,-1L,drop=FALSE])
  shiny::observeEvent(input$home_dataset, {
    key <- input$home_dataset
    if(!is.character(key) || length(key)!=1L || is.na(key) || !key %in% dataset_catalog()$Dataset) return()
    shiny::updateSelectInput(session,"data-dataset",selected=key)
    shiny::updateTabsetPanel(session,"main_tab",selected="data")
  }, ignoreInit=TRUE)
}

biostat <- function(launch.browser=interactive(),host="127.0.0.1",port=NULL,...) {
  app<-lab_quiet_startup(shiny::shinyApp(ui=app_ui(),server=app_server))
  shiny::runApp(app,launch.browser=launch.browser,host=host,port=port,...)
}

