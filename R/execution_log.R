# Common per-session execution recorder. No global history or automatic disk writes.
lab_new_log <- function(limit=100L) {
  entries <- shiny::reactiveVal(list())
  serial <- 0L
  echo <- shiny::reactiveVal(FALSE)
  append <- function(entry) {
    serial <<- serial + 1L
    entry$id <- serial
    old <- shiny::isolate(entries())
    entries(utils::tail(c(old,list(entry)),limit))
    if(isTRUE(shiny::isolate(echo()))) {
      cat(lab_log_text(entry),"\n",sep="")
    }
    invisible(entry)
  }
  list(entries=entries,append=append,clear=function() entries(list()),echo=echo)
}

# Print the returned object without rounding it to the display-table precision.
# Bound previews for large/custom data, and never print an imported dataset.
lab_result_text <- function(value, kind="value") {
  if(kind=="analysis") return(lab_limit_text(paste(c(value$note,unlist(lapply(names(value$tables),function(nm)c(paste0("\n",nm,":"),lab_result_text(value$tables[[nm]])))),if(!is.null(value$teaching)&&nrow(value$teaching))c("Hypotheses and interpretation:",lab_result_text(value$teaching)),paste("Plot objects:",paste(names(value$plots),collapse=", "))),collapse="\n")))
  if(kind=="data") return(sprintf("Returned data.frame: %d rows x %d columns\nRaw observations are not recorded.",nrow(value),ncol(value)))
  if(kind=="plot") return(paste("Returned object:",paste(class(value),collapse=", "),"\nPlot object returned; displayed or exported by the graphics renderer."))
  if(is.data.frame(value) || is.matrix(value)) {
    preview <- value[seq_len(min(40L,nrow(value))),seq_len(min(12L,ncol(value))),drop=FALSE]
    out <- utils::capture.output(print(preview))
    if(nrow(value)>40L || ncol(value)>12L) out <- c(out,sprintf("[Preview: first %d rows x %d columns of %d x %d]",nrow(preview),ncol(preview),nrow(value),ncol(value)))
  } else if(is.atomic(value) && length(value)>100L) {
    out <- c(utils::capture.output(print(utils::head(value,100L))),sprintf("[First 100 of %d values]",length(value)))
  } else out <- utils::capture.output(print(value))
  lab_limit_text(paste(out,collapse="\n"))
}
lab_limit_text <- function(x, limit=16000L) {
  x <- paste(x,collapse="\n")
  if(nchar(x,type="chars")>limit) paste0(substr(x,1L,limit),"\n[Output truncated]") else x
}

# All args are evaluated before timing. Displayed arguments correspond to the
# actual invocation; data and type vectors are represented by symbolic names.
# The evaluated function is not called a second time to produce the log.
lab_execute <- function(log, step, fun, args, kind="value", aliases=c(data="d",types="types"), draw=FALSE) {
  if(is.null(log)) {
    timing<-isTRUE(getOption("BioStatLab.performance",FALSE))
    if(timing) {
      before<-proc.time()[["elapsed"]]
      on.exit(message(sprintf("[BioStatLab] %s: %.3f s",step,proc.time()[["elapsed"]]-before)),add=TRUE)
    }
    value<-lab_app_warnings(do.call(fun,args))
    if(draw){lab_app_warnings(print(value));return(invisible(value))}
    return(value)
  }
  fun_name <- paste(deparse(substitute(fun)),collapse="")
  rendered <- vapply(seq_along(args),function(i) {
    key <- names(args)[i]
    val <- if(key %in% names(aliases)) unname(aliases[[key]]) else lab_literal(args[[i]])
    paste0(key," = ",val)
  },character(1))
  context <- if("data" %in% names(args) && is.data.frame(args$data)) sprintf("d: %d rows x %d columns",nrow(args$data),ncol(args$data)) else ""
  command <- paste0(fun_name,"(",paste(rendered,collapse=", "),")")
  if(draw) command <- paste0("print(",command,")")
  notes <- character(); stdout <- character(); failure <- NULL; value <- NULL
  started <- Sys.time(); before <- proc.time()[["elapsed"]]
  tryCatch({
    stdout <- utils::capture.output({
      value <- withCallingHandlers({
        result <- do.call(fun,args)
        if(draw) print(result)
        result
      },warning=function(w) notes <<- c(notes,paste("Warning:",conditionMessage(w))),
        message=function(m) notes <<- c(notes,paste("Message:",conditionMessage(m))))
    })
  },error=function(e) failure <<- e)
  elapsed <- max(0,proc.time()[["elapsed"]]-before)
  # req()/validate() are control flow, not failed statistical analyses.
  if(!is.null(failure) && inherits(failure,"shiny.silent.error")) stop(failure)
  result_text <- if(!is.null(failure)) paste("Error:",conditionMessage(failure)) else
    tryCatch(lab_result_text(value,kind),error=function(e) paste("Output preview unavailable:",conditionMessage(e)))
  log$append(list(step=step,time=format(started,"%Y-%m-%d %H:%M:%OS3"),command=command,
                  elapsed=elapsed,status=if(is.null(failure)) if(any(startsWith(notes,"Warning:"))) "Warning" else "OK" else "Error",
                  context=context,output=result_text,notes=lab_limit_text(notes),stdout=lab_limit_text(stdout)))
  if(!is.null(failure)) stop(failure)
  if(draw) invisible(value) else value
}
lab_log_text <- function(e) {
  paste0("[",e$id,"] ",e$time," | ",e$step," | ",e$status," | ",sprintf("%.3f s",e$elapsed),
         if(nzchar(e$context))paste0("\n",e$context)else "",
         "\n> ",e$command,"\n",if(nzchar(e$stdout))paste0(e$stdout,"\n")else "",e$output,
         if(nzchar(e$notes))paste0("\n",e$notes)else "","\n")
}

mod_execution_ui <- function(id) {
  ns<-shiny::NS(id)
  shiny::tagList(
    lab_panel("R EXECUTION · 01","R Execution Log",
      lab_hint("실제로 호출된 분석 함수의 기록입니다. 결과를 재계산하지 않습니다. 표시된 d와 types는 호출 시점의 데이터 및 변수 유형을 뜻합니다. 실행시간은 실제 분석 함수 호출에 걸린 시간이며 별도 그래프 렌더링 및 브라우저 전송 시간은 제외됩니다."),
      shiny::checkboxInput(ns("echo"),"실제 실행 기록을 R 콘솔에도 출력",FALSE),
      shiny::uiOutput(ns("metrics")),
      shiny::div(class="lab-actions",shiny::actionButton(ns("clear"),"Clear Log",class="btn-outline-secondary"),shiny::downloadButton(ns("download_log"),"Download Log (.txt)")),
      shiny::selectInput(ns("entry"),"실행 기록 선택",choices=NULL),
      shiny::verbatimTextOutput(ns("detail")),lab_copy_button(ns("detail"),"Copy R Output"),
      lab_hint("최근 100건을 세션 메모리에 보관합니다. 원자료 행 전체는 저장하지 않으며 분석 결과는 최대 40행·12열 및 텍스트 16,000자로 제한합니다. 로그에는 분석 결과와 변수명이 포함되므로 공유에 주의하세요. 숨겨진 탭은 Shiny가 필요할 때 계산합니다.")),
    lab_panel("R EXECUTION · 02","R Code / Reproducible Script",
      lab_hint("현재 설정의 재현 코드입니다. 실행 기록과는 별개이며, 결과를 다시 계산해 만든 로그가 아닙니다. 각 분석의 마지막 실행 설정을 사용합니다."),
      shiny::selectInput(ns("section"),"코드 범위",c("전체 분석"="all","데이터 불러오기 및 필터"="data","연속형 및 범주형 변수 요약"="summary","단변량 분석"="uni","이변량 분석"="bi","Table 1"="t1",stats::setNames(names(lab_analysis_titles),unname(lab_analysis_titles)), "Sample size"="sample_size", "Power analysis"="power_analysis", stats::setNames(names(lab_reg_titles),unname(lab_reg_titles)), stats::setNames(names(lab_glm_titles),unname(lab_glm_titles)),stats::setNames(names(lab_adv_titles),unname(lab_adv_titles)))),
      shiny::verbatimTextOutput(ns("script")),shiny::div(class="lab-actions",lab_copy_button(ns("script"),"Copy Code"),shiny::downloadButton(ns("download_script"),"Download R Script (.R)"))))
}
mod_execution_server <- function(id, log, code_providers) shiny::moduleServer(id,function(input,output,session) {
  shiny::observeEvent(input$echo,log$echo(isTRUE(input$echo)),ignoreInit=FALSE)
  shiny::observeEvent(input$clear,log$clear())
  shiny::observeEvent(log$entries(),{
    e<-log$entries(); ids<-vapply(e,function(x)as.character(x$id),character(1)); labels<-vapply(e,function(x)paste0("#",x$id," | ",x$time," | ",x$step," | ",x$status," | ",sprintf("%.3f s",x$elapsed)),character(1))
    shiny::updateSelectInput(session,"entry",choices=stats::setNames(rev(ids),rev(labels)),selected=if(length(ids))utils::tail(ids,1L)else character())
  },ignoreInit=FALSE)
  output$metrics<-shiny::renderUI({e<-log$entries();shiny::div(class="lab-metrics",lab_metric("기록 건수",length(e)),lab_metric("마지막 실행시간",if(length(e))sprintf("%.3f s",utils::tail(e,1L)[[1]]$elapsed)else "—"),lab_metric("오류 건수",sum(vapply(e,function(x)x$status=="Error",logical(1)))))})
  output$detail<-shiny::renderText({e<-log$entries();if(!length(e))return("아직 실행 기록이 없습니다. 데이터 또는 분석 탭에서 분석을 실행하세요."); ids<-vapply(e,function(x)as.character(x$id),character(1)); i<-match(input$entry,ids); if(length(i)!=1L||is.na(i))i<-length(e); lab_log_text(e[[i]])})
  output$download_log<-shiny::downloadHandler(filename=function()"BioStatLab_execution_log.txt",content=function(file)writeLines(enc2utf8(vapply(log$entries(),lab_log_text,character(1))),file,useBytes=TRUE))
  script<-shiny::reactive({
    keys<-if(is.null(input$section)||input$section=="all")names(code_providers)else input$section
    blocks<-vapply(keys,function(k)tryCatch({paste0("# ---- ",k," ----\n",code_providers[[k]]())},error=function(e)paste0("# ---- ",k," ----\n# Not available: complete the settings in the corresponding tab.")),character(1))
    paste(c("# BioStatLab v0.2.0 | Current reproducible settings", "# Sections are independently reproducible; repeated setup is intentional.",blocks),collapse="\n\n")
  })
  output$script<-shiny::renderText(script())
  output$download_script<-shiny::downloadHandler(filename=function()"BioStatLab_analysis.R",content=function(file)writeLines(enc2utf8(script()),file,useBytes=TRUE))
})
