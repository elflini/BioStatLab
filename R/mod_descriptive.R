lab_desc_missing_ui <- function(id, selected="exclude") shiny::radioButtons(id,"범주형 결측값 처리",
  choices=c("결측 제외"="exclude","결측 포함 (실제 결측만 표시)"="include"),selected=selected,inline=TRUE)
mod_descriptive_ui <- function(id) {
  ns<-shiny::NS(id)
  shiny::tagList(
    lab_panel("STEP 01 · 분석 대상","Descriptive statistics",shiny::uiOutput(ns("population"))),
    shiny::div(class="lab-desc-tabs",
      shiny::tabsetPanel(id=ns("detail_tab"),selected="summary",type="tabs",
        shiny::tabPanel("수치·범주형 요약",value="summary",
          lab_panel("STEP 02 · 변수 요약","Numerical and categorical summary",
            lab_export_ui(ns,has_plots=FALSE,id="summary_all"),
            shiny::div(class="lab-summary-selectors",
              shiny::div(class="lab-checkbox-panel",
                shiny::div(class="lab-actions",shiny::actionButton(ns("num_all"),"전체 선택",class="btn-outline-secondary btn-sm"),shiny::actionButton(ns("num_none"),"선택 해제",class="btn-outline-secondary btn-sm")),
                shiny::checkboxGroupInput(ns("num_vars"),"연속형 변수 (복수 선택)",choices=character(),selected=character(),width="100%")),
              shiny::div(class="lab-checkbox-panel",
                shiny::div(class="lab-actions",shiny::actionButton(ns("cat_all"),"전체 선택",class="btn-outline-secondary btn-sm"),shiny::actionButton(ns("cat_none"),"선택 해제",class="btn-outline-secondary btn-sm")),
                shiny::checkboxGroupInput(ns("cat_vars"),"범주형 변수 (복수 선택)",choices=character(),selected=character(),width="100%"))),
            lab_row(shiny::selectInput(ns("confidence"),"평균 신뢰수준",c("90%"=.90,"95%"=.95,"99%"=.99),selected=.95)),
            shiny::h3(class="lab-summary-heading","Continuous variables"),
            DT::DTOutput(ns("summary")),lab_hint("평균의 신뢰구간은 Student t분포를 사용합니다. 표준편차는 표본 표준편차이며 분위수는 R의 type 7입니다."),
            shiny::h3(class="lab-summary-heading","Categorical variables"),
            lab_desc_missing_ui(ns("summary_missing")),DT::DTOutput(ns("category_summary")),lab_hint("결측 제외: 비결측 N 기준. 결측 포함: 전체 N 기준이며 실제 결측이 있을 때만 Missing (NA)를 표시합니다."),lab_code(ns("summary_code")))),
        shiny::tabPanel("단변량 분석",value="univariate",
          lab_panel("STEP 03 · 단변량 분석","Distribution and frequency",
            lab_export_ui(ns,has_plots=TRUE,id="uni_all",pdf_id="uni_graph_all_pdf"),
            lab_row(shiny::selectInput(ns("uni_var"),"변수",NULL),shiny::uiOutput(ns("plot_menu"))),
            shiny::uiOutput(ns("uni_missing_ui")),shiny::h3(class="lab-summary-heading","Descriptive statistics"),DT::DTOutput(ns("uni_table")),shiny::h3(class="lab-summary-heading","Visualization"),lab_palette_input(ns("uni_palette")),shiny::uiOutput(ns("uni_palette_preview")),shiny::uiOutput(ns("uni_plot")),lab_code(ns("uni_code")))),
        shiny::tabPanel("이변량 분석",value="bivariate",
          lab_panel("STEP 04 · 이변량 분석","Bivariate descriptive analysis",
            lab_export_ui(ns,has_plots=TRUE,id="bi_all",pdf_id="bi_graph_all_pdf"),
            lab_row(shiny::selectInput(ns("x"),"변수 X",NULL),shiny::selectInput(ns("y"),"변수 Y",NULL),shiny::selectInput(ns("pct_mode"),"교차표 표시 방식",c("빈도 및 행 백분율"="row","빈도 및 열 백분율"="column","빈도 및 전체 백분율"="total","빈도만"="count"))),
            shiny::uiOutput(ns("bi_missing_ui")),shiny::uiOutput(ns("pair_metrics")),shiny::uiOutput(ns("bi_pair_summary_ui")),shiny::uiOutput(ns("bi_table_heading")),DT::DTOutput(ns("bi_table")),shiny::uiOutput(ns("bi_covariance_ui")),shiny::h3(class="lab-summary-heading","Visualization"),lab_row(shiny::uiOutput(ns("bi_plot_menu")),lab_palette_input(ns("bi_palette"))),shiny::uiOutput(ns("bi_palette_preview")),shiny::uiOutput(ns("bi_plot")),lab_hint("표와 그림은 동일한 관측쌍을 사용합니다. 연속형 결측은 항상 제외하며, 범주형 결측은 선택한 기준에 따라 별도 범주로 포함할 수 있습니다."),lab_code(ns("bi_code")))),
        shiny::tabPanel("기저 특성표",value="table1",
          lab_panel("STEP 05 · 기저 특성 표","Table 1",
            lab_export_ui(ns,has_plots=FALSE,id="t1_all_results"),
            lab_row(shiny::selectInput(ns("t1_group"),"그룹 변수",NULL),shiny::selectInput(ns("t1_stat"),"연속형 표시 방식",c("Mean (SD)"="mean_sd","Median [Q1, Q3]"="median_iqr","두 방식"="both"))),
            shiny::radioButtons(ns("t1_missing"),"결측값 처리",choices=c("결측값 제외 (변수별 유효 관측값)"="exclude","결측값 포함 (범주형에 Missing 표시)"="include"),selected="exclude",inline=TRUE),
            shiny::div(class="lab-checkbox-panel lab-t1-checklist",
              shiny::div(class="lab-actions",shiny::actionButton(ns("t1_all"),"전체 선택",class="btn-outline-secondary btn-sm"),shiny::actionButton(ns("t1_none"),"선택 해제",class="btn-outline-secondary btn-sm"),shiny::actionButton(ns("t1_baseline"),"기본 변수 복원",class="btn-outline-secondary btn-sm")),
              shiny::checkboxGroupInput(ns("t1_vars"),"포함 변수 (복수 선택)",choices=character(),selected=character(),width="100%")),
            lab_hint("체크한 변수만 표시됩니다. 그룹 변수와 식별번호는 표에서 자동 제외됩니다. 치료 후 측정값을 선택하면 순수한 기저 특성표가 아님에 주의하세요."),
            shiny::div(class="lab-table1",DT::DTOutput(ns("t1"))),shiny::uiOutput(ns("t1_missing_note")),lab_hint("연속형 요약은 두 옵션 모두 변수별 비결측 관측값으로 계산합니다. 열 제목의 N은 해당 그룹의 전체 관측 행 수이며, 연속형 통계량의 유효 N과 다를 수 있습니다. 기본 선택은 기저변수입니다. 기술통계표이므로 가설검정은 포함하지 않습니다."),lab_code(ns("t1_code"))))
      )
    )
  )
}

mod_descriptive_server <- function(id,store,log,active=function()TRUE) shiny::moduleServer(id,function(input,output,session){
  ns<-session$ns; d<-store$data; types<-store$types; dataset<-store$dataset
  baseline <- lab_baseline
  lab_observe_active(active,store$raw_key(),{
    m<-store$dictionary(); a<-lab_choices(m); n<-lab_choices(m[m$Type=="continuous",,drop=FALSE]); g<-lab_choices(m[m$Type=="category",,drop=FALSE]);
    ds<-dataset(); default_pair<-switch(ds,ACTG175=c("cd40","cd420"),PBC=c("albumin","bili"),head(unique(c(unname(n),unname(a))),2)); group<-lab_group(ds,unname(g))
    v<-setdiff(intersect(baseline(ds),unname(a)),group)
    shiny::updateCheckboxGroupInput(session,"num_vars",choices=n,selected=head(unname(n),6L))
    shiny::updateCheckboxGroupInput(session,"cat_vars",choices=g,selected=head(unname(g),6L))
    shiny::updateSelectInput(session,"uni_var",choices=a,selected=if(length(default_pair))default_pair[1L] else head(unname(a),1))
    shiny::updateSelectInput(session,"x",choices=a,selected=if(length(default_pair))default_pair[1L] else character())
    shiny::updateSelectInput(session,"y",choices=a,selected=if(length(default_pair)>1L)default_pair[2L] else character())
    shiny::updateSelectInput(session,"t1_group",choices=c("전체 (그룹 없음)"="",g),selected=if(group %in% g)group else "")
    shiny::updateCheckboxGroupInput(session,"t1_vars",choices=a,selected=v)
  },ignoreInit=FALSE,priority=5)
  # Refresh selectors after type overrides without resetting other choices.
  lab_observe_active(active,store$type_revision(),{
    m<-store$dictionary(); a<-lab_choices(m); n<-lab_choices(m[m$Type=="continuous",,drop=FALSE]);g<-lab_choices(m[m$Type=="category",,drop=FALSE]);
    selected<-union(input$num_vars,input$cat_vars)
    shiny::updateCheckboxGroupInput(session,"num_vars",choices=n,selected=intersect(unname(n),selected))
    shiny::updateCheckboxGroupInput(session,"cat_vars",choices=g,selected=intersect(unname(g),selected))
    for(k in c("uni_var","x","y")){old<-input[[k]];shiny::updateSelectInput(session,k,choices=a,selected=if(length(old)&&old %in% a)old else head(unname(a),1L))}
    shiny::updateSelectInput(session,"t1_group",choices=c("전체 (그룹 없음)"="",g),selected=if(length(input$t1_group)&&input$t1_group %in% g)input$t1_group else "")
    shiny::updateCheckboxGroupInput(session,"t1_vars",choices=a,selected=intersect(input$t1_vars,unname(a)))
  },ignoreInit=TRUE,priority=4)
  output$population<-shiny::renderUI({a<-d();shiny::tagList(shiny::div(class="lab-metrics",lab_metric("데이터",dataset()),lab_metric("분석 대상 (행)",nrow(a)),lab_metric("변수",ncol(a)),lab_metric("결측 셀",sum(vapply(a,function(x)sum(is.na(clean_values(x))),integer(1))))),if(nzchar(lab_row_warning(dataset())))shiny::div(class="alert alert-warning",lab_row_warning(dataset())))})
  missing_policy<-function(value) if(identical(value,"include")) "include" else "exclude"
  conf_level<-shiny::reactive({v<-suppressWarnings(as.numeric(input$confidence));if(length(v)==1L&&is.finite(v)&&v>0&&v<1)v else .95})
  summary_missing<-shiny::reactive(missing_policy(input$summary_missing))
  uni_missing<-shiny::reactive(missing_policy(input$uni_missing))
  bi_missing<-shiny::reactive(missing_policy(input$bi_missing))
  summary_choices<-function(type) {m<-store$dictionary();lab_choices(m[m$Type==type,,drop=FALSE])}
  shiny::observeEvent(input$num_all,shiny::updateCheckboxGroupInput(session,"num_vars",selected=unname(summary_choices("continuous"))))
  shiny::observeEvent(input$num_none,shiny::updateCheckboxGroupInput(session,"num_vars",selected=character()))
  shiny::observeEvent(input$cat_all,shiny::updateCheckboxGroupInput(session,"cat_vars",selected=unname(summary_choices("category"))))
  shiny::observeEvent(input$cat_none,shiny::updateCheckboxGroupInput(session,"cat_vars",selected=character()))
  summary_vars<-shiny::reactive(intersect(names(types())[types()=="continuous"],input$num_vars))
  category_vars<-shiny::reactive(intersect(names(types())[types()=="category"],input$cat_vars))
  summaries<-shiny::reactive({v<-summary_vars();shiny::validate(shiny::need(length(v)>0,"연속형 변수를 체크하세요."));lab_execute(log,"Descriptive / Summary",describe_data,list(data=d(),variables=v,conf=conf_level()))})
  categories<-shiny::reactive({v<-category_vars();shiny::validate(shiny::need(length(v)>0,"범주형 변수를 체크하세요."));lab_execute(log,"Descriptive / Categorical summary",describe_categories,list(data=d(),variables=v,dataset=dataset(),missing=summary_missing()))})
  output$summary<-DT::renderDT(lab_dt(summaries(),wide=TRUE))
  output$category_summary<-DT::renderDT(lab_dt(categories(),page=20,wide=TRUE))
  summary_code<-shiny::reactive({
    v<-summary_vars();g<-category_vars()
    parts<-c(store$code(),if(length(v))paste0("print(describe_data(d, variables = ",lab_literal(v),", conf = ",conf_level(),"))"),if(length(g))paste0("print(describe_categories(d, variables = ",lab_literal(g),", dataset = ",lab_literal(dataset()),", missing = ",lab_literal(summary_missing()),"))"))
    paste(parts,collapse="\n\n")
  })
  output$summary_code<-shiny::renderText(summary_code())
  uni<-shiny::reactive({v<-input$uni_var;shiny::validate(shiny::need(length(v)==1 && v %in% names(types()) && types()[[v]]!="id","분석 변수를 선택하세요."));v})
  uni_type<-shiny::reactive(types()[[uni()]])
  palette_value<-function(v) if(length(v)==1L && v %in% names(lab_plot_palettes())) v else "warm"
  uni_palette<-shiny::reactive(palette_value(input$uni_palette))
  bi_palette<-shiny::reactive(palette_value(input$bi_palette))
  output$uni_palette_preview<-shiny::renderUI(lab_palette_preview(uni_palette()))
  output$bi_palette_preview<-shiny::renderUI(lab_palette_preview(bi_palette()))
  uni_menu<-shiny::reactive(lab_uni_plots(uni_type()))
  output$plot_menu<-shiny::renderUI({
    choices<-uni_menu(); old<-shiny::isolate(input$kind)
    selected<-if(length(old) && old %in% c(choices,"all"))old else unname(choices)[1L]
    shiny::tagList(shiny::selectInput(ns("kind"),"그래프",c(choices,"전체 그래프"="all"),selected=selected),
      if(uni_type()=="continuous") shiny::sliderInput(ns("bins"),"히스토그램 구간 수",min=5,max=60,value=shiny::isolate(if(length(input$bins))input$bins else 20L)))
  })
  kind<-shiny::reactive({choices<-unname(uni_menu()); if(length(input$kind)&&input$kind %in% c(choices,"all"))input$kind else choices[1L]})
  uni_kinds<-shiny::reactive(if(kind()=="all") unname(uni_menu()) else kind())
  bins<-shiny::reactive(if(length(input$bins))input$bins else 20L)
  output$uni_missing_ui<-shiny::renderUI(if(uni_type()=="category")lab_desc_missing_ui(ns("uni_missing"),shiny::isolate(uni_missing())))
  uni_table<-shiny::reactive({a<-d();v<-uni();if(uni_type()=="continuous")lab_execute(log,"Descriptive / Univariate summary",describe_data,list(data=a,variables=v,conf=conf_level())) else lab_execute(log,"Descriptive / Frequency",frequency_table,list(data=a,variable=v,dataset=dataset(),missing=uni_missing()))})
  output$uni_table<-DT::renderDT(lab_dt(uni_table(),wide=TRUE))
  # Cache the actual plot object for rendering and export; no second analysis.
  plot_cards<-function(prefix,kinds,menu,height) shiny::tagList(
    shiny::div(class="lab-plot-grid",lapply(kinds,function(k) shiny::div(class="lab-plot-card",shiny::h3(names(menu)[match(k,unname(menu))]),shiny::plotOutput(ns(paste0(prefix,k)),height=height)))))
  output$uni_plot<-shiny::renderUI(plot_cards("uni_graph_",uni_kinds(),uni_menu(),"360px"))
  uni_plots<-list()
  for(k in unique(c(unname(lab_uni_plots("continuous")),unname(lab_uni_plots("category"))))) local({
    kk<-k
    obj<-shiny::reactive({
      shiny::req(kk %in% uni_kinds())
      tryCatch(lab_execute(log,"Descriptive / Distribution plot",plot_distribution,list(data=d(),variable=uni(),type=uni_type(),kind=kk,bins=bins(),dataset=dataset(),missing=uni_missing(),palette=uni_palette()),kind="plot"),error=function(e)shiny::validate(shiny::need(FALSE,conditionMessage(e))))
    })
    uni_plots[[kk]] <<- obj
    lab_register_plot(output,paste0("uni_graph_",kk),obj)
  })
  output$uni_graph_all_pdf<-lab_download_plots("BioStatLab_univariate_all.pdf",function() lapply(uni_kinds(),function(k)uni_plots[[k]]()))
  uni_code<-shiny::reactive({v<-lab_literal(uni());plots<-vapply(uni_kinds(),function(k)paste0("print(plot_distribution(d, ",v,", type = ",lab_literal(uni_type()),", kind = ",lab_literal(k),", bins = ",bins(),", dataset = ",lab_literal(dataset()),", missing = ",lab_literal(uni_missing()),", palette = ",lab_literal(uni_palette()),"))"),character(1));paste0(store$code(),"\n\n",if(uni_type()=="continuous")paste0("print(describe_data(d, ",v,", conf = ",conf_level(),"))") else paste0("print(frequency_table(d, ",v,", dataset = ",lab_literal(dataset()),", missing = ",lab_literal(uni_missing()),"))"),"\n",paste(plots,collapse="\n"))})
  output$uni_code<-shiny::renderText(uni_code())
  selected_pair<-shiny::reactive({x<-input$x;y<-input$y; a<-names(types())[types()!="id"];shiny::validate(shiny::need(length(x)==1&&length(y)==1&&x %in% a&&y %in% a&&x!=y,"서로 다른 두 분석 변수를 선택하세요."));c(x,y)})
  both_continuous<-shiny::reactive({p<-selected_pair();all(types()[p]=="continuous")})
  output$bi_missing_ui<-shiny::renderUI(if(!both_continuous())lab_desc_missing_ui(ns("bi_missing"),shiny::isolate(bi_missing())))
  paired_data<-shiny::reactive({p<-selected_pair();lab_desc_pair_data(d(),p[1],p[2],types(),bi_missing())})
  output$pair_metrics<-shiny::renderUI({n<-nrow(paired_data());total<-nrow(d());shiny::div(class="lab-metrics",lab_metric("분석 집단",total),lab_metric("사용 관측쌍",n),lab_metric("제외",total-n))})
  bi_pair_summary<-shiny::reactive({shiny::req(both_continuous());describe_data(paired_data(),selected_pair(),conf=conf_level())})
  output$bi_pair_summary_ui<-shiny::renderUI(if(both_continuous())shiny::tagList(shiny::h3(class="lab-summary-heading","Descriptive statistics (paired observations)"),DT::DTOutput(ns("bi_pair_summary"))))
  output$bi_pair_summary<-DT::renderDT(lab_dt(bi_pair_summary(),wide=TRUE))
  output$bi_table_heading<-shiny::renderUI({p<-selected_pair();shiny::h3(class="lab-summary-heading",if(both_continuous())"Correlation and covariance" else if(any(types()[p]=="continuous"))"Descriptive statistics by group" else "Cross-tabulation")})
  bi<-shiny::reactive({p<-selected_pair();tryCatch(lab_execute(log,"Descriptive / Bivariate",bivariate_summary,list(data=d(),x=p[1],y=p[2],types=types(),dataset=dataset(),mode=if(length(input$pct_mode))input$pct_mode else "row",missing=bi_missing(),conf=conf_level())),error=function(e)shiny::validate(shiny::need(FALSE,conditionMessage(e))))})
  output$bi_table<-DT::renderDT(lab_dt(bi(),wide=TRUE))
  bi_covariance<-shiny::reactive({shiny::req(both_continuous());p<-selected_pair();bivariate_covariance(d(),p[1L],p[2L])})
  output$bi_covariance_ui<-shiny::renderUI(if(both_continuous())shiny::tagList(shiny::h3(class="lab-summary-heading","Covariance matrix"),DT::DTOutput(ns("bi_covariance"))))
  output$bi_covariance<-DT::renderDT(lab_dt(bi_covariance(),wide=TRUE))
  bi_menu<-shiny::reactive({p<-selected_pair();lab_bi_plots(types()[[p[1]]]=="continuous",types()[[p[2]]]=="continuous")})
  output$bi_plot_menu<-shiny::renderUI({choices<-bi_menu();old<-shiny::isolate(input$bi_kind);selected<-if(length(old)&&old %in% c(choices,"all"))old else unname(choices)[1L];shiny::selectInput(ns("bi_kind"),"그래프 선택",c(choices,"전체 그래프"="all"),selected=selected,width="100%")})
  bi_kinds<-shiny::reactive({choices<-unname(bi_menu()); k<-input$bi_kind; if(length(k)&&k=="all")choices else if(length(k)&&k %in% choices)k else choices[1L]})
  output$bi_plot<-shiny::renderUI(plot_cards("bi_graph_",bi_kinds(),bi_menu(),"380px"))
  bi_plots<-list()
  for(k in unique(c(unname(lab_bi_plots(TRUE,TRUE)),unname(lab_bi_plots(TRUE,FALSE)),unname(lab_bi_plots(FALSE,FALSE))))) local({
    kk<-k
    obj<-shiny::reactive({
      shiny::req(kk %in% bi_kinds());p<-selected_pair()
      tryCatch(lab_execute(log,"Descriptive / Bivariate plot",plot_bivariate,list(data=d(),x=p[1],y=p[2],types=types(),dataset=dataset(),kind=kk,missing=bi_missing(),conf=conf_level(),palette=bi_palette()),kind="plot"),error=function(e)shiny::validate(shiny::need(FALSE,conditionMessage(e))))
    })
    bi_plots[[kk]] <<- obj
    lab_register_plot(output,paste0("bi_graph_",kk),obj)
  })
  output$bi_graph_all_pdf<-lab_download_plots("BioStatLab_bivariate_all.pdf",function() lapply(bi_kinds(),function(k)bi_plots[[k]]()))
  bi_code<-shiny::reactive({p<-selected_pair();args<-paste0(lab_literal(p[1]),", ",lab_literal(p[2]),", types = types, dataset = ",lab_literal(dataset()),", missing = ",lab_literal(bi_missing()));plots<-vapply(bi_kinds(),function(k)paste0("print(plot_bivariate(d, ",args,", kind = ",lab_literal(k),", conf = ",conf_level(),", palette = ",lab_literal(bi_palette()),"))"),character(1));extra<-if(both_continuous())paste0("pair_data <- d[is.finite(d[[",lab_literal(p[1]),"]]) & is.finite(d[[",lab_literal(p[2]),"]]), , drop = FALSE]\nprint(describe_data(pair_data, variables = ",lab_literal(p),", conf = ",conf_level(),"))\nprint(bivariate_covariance(d, ",lab_literal(p[1]),", ",lab_literal(p[2]),"))\n")else "";paste0(store$code(),"\n\n",extra,"print(bivariate_summary(d, ",args,", mode = ",lab_literal(if(length(input$pct_mode))input$pct_mode else "row"),", conf = ",conf_level(),"))\n",paste(plots,collapse="\n"))})
  output$bi_code<-shiny::renderText(bi_code())
  shiny::observeEvent(input$t1_all,shiny::updateCheckboxGroupInput(session,"t1_vars",selected=setdiff(unname(lab_choices(store$dictionary())),input$t1_group)))
  shiny::observeEvent(input$t1_none,shiny::updateCheckboxGroupInput(session,"t1_vars",selected=character()))
  shiny::observeEvent(input$t1_baseline,{
    a<-unname(lab_choices(store$dictionary()));v<-intersect(baseline(dataset()),a)
    shiny::updateCheckboxGroupInput(session,"t1_vars",selected=setdiff(v,input$t1_group))
  })
  tvars<-shiny::reactive({v<-intersect(input$t1_vars,names(types())[types()!="id"]);v<-setdiff(v,input$t1_group);shiny::validate(shiny::need(length(v)>0,"Table 1에 포함할 기저 변수를 선택하세요. 일부 자료는 기본 기저변수 세트가 정의되지 않았습니다."));v})
  tg<-shiny::reactive({g<-input$t1_group;if(length(g)&&nzchar(g)&&g %in% names(types())[types()=="category"])g else NULL})
  t1_missing<-shiny::reactive(if(identical(input$t1_missing,"include")) "include" else "exclude")
  output$t1_missing_note<-shiny::renderUI(lab_hint(if(t1_missing()=="include") "범주형 백분율은 결측값을 포함한 그룹 전체 N 기준입니다. 실제 결측이 있을 때만 Missing (NA) 범주를 표시하며 그룹 변수 결측은 별도 그룹으로 표시합니다." else "범주형 백분율은 변수별 비결측 관측값 기준입니다. 그룹 변수 결측은 표 전체에서 제외하며 다른 변수의 결측은 해당 변수에서만 제외합니다."))
  t1<-shiny::reactive(tryCatch(lab_execute(log,"Descriptive / Table 1",table_one,list(data=d(),variables=tvars(),group=tg(),types=types(),dataset=dataset(),continuous=if(length(input$t1_stat))input$t1_stat else "mean_sd",digits=3L,missing=t1_missing())),error=function(e)shiny::validate(shiny::need(FALSE,conditionMessage(e)))))
  output$t1<-DT::renderDT(lab_dt(t1(),page=20,wide=TRUE))
  t1_code<-shiny::reactive(paste0(store$code(),"\n\nprint(table_one(d, variables = ",lab_literal(tvars()),", group = ",lab_literal(tg()),", types = types, dataset = ",lab_literal(dataset()),", continuous = ",lab_literal(if(length(input$t1_stat))input$t1_stat else "mean_sd"),", digits = 3L, missing = ",lab_literal(t1_missing()),"))"))
  output$t1_code<-shiny::renderText(t1_code())
  output$summary_all<-lab_download_results("BioStatLab_descriptive_summary.zip",function(){
    t<-list();if(length(summary_vars()))t[["Continuous summary"]]<-summaries();if(length(category_vars()))t[["Categorical summary"]]<-categories();shiny::req(length(t));lab_result(t)
  },summary_code)
  output$uni_all<-lab_download_results("BioStatLab_univariate.zip",function(){k<-uni_kinds();lab_result(list(Univariate=uni_table()),stats::setNames(lapply(k,function(v)uni_plots[[v]]()),k))},uni_code)
  output$bi_all<-lab_download_results("BioStatLab_bivariate.zip",function(){k<-bi_kinds();lab_result(c(if(both_continuous())list(`Paired descriptive statistics`=bi_pair_summary())else list(),list(Bivariate=bi()),if(both_continuous())list(`Covariance matrix`=bi_covariance())else list()),stats::setNames(lapply(k,function(v)bi_plots[[v]]()),k))},bi_code)
  output$t1_all_results<-lab_download_results("BioStatLab_Table1.zip",function()lab_result(list(`Table 1`=t1())),t1_code)
  list(summary=summary_code,uni=uni_code,bi=bi_code,t1=t1_code)
})
