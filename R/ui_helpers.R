lab_panel <- function(step,title,...) shiny::div(class="lab-panel",shiny::div(class="lab-step",step),shiny::h2(title),...)
lab_row <- function(...) shiny::div(class="lab-controls",...)
lab_metric <- function(label,value) shiny::div(class="lab-metric",shiny::div(class="lab-metric-label",label),shiny::div(class="lab-metric-value",value))
lab_code <- function(id) shiny::tags$details(class="lab-code",shiny::tags$summary("R 코드"),shiny::verbatimTextOutput(id),lab_copy_button(id))
# Routine instructional prose is omitted throughout the app.
lab_hint <- function(...) NULL
# Keep source metadata and analysis-specific diagnostic information visible.
lab_essential_note <- function(...) shiny::div(class="lab-hint",...)
# Display policy only: the data and numeric sort keys remain unrounded.
lab_is_p_column <- function(nm) {
  grepl("(^p$|^p[_. -]?(value|adj|adjusted|pooled|welch|gg|hf|raw|unadjusted|exact|asymptotic|bonferroni|holm)($|[_. -])|^pr\\(|^p[ -]?value$|^p[.]?adj$)",nm,ignore.case=TRUE)
}
lab_display_number <- function(x,p_value=FALSE,integer=FALSE) {
  vapply(as.numeric(x),function(z){
    if(is.na(z))return("NA")
    if(!is.finite(z))return(if(z>0)"Inf"else "-Inf")
    if(p_value && z>=0 && z<0.00001)return("<0.00001")
    if(integer && z==trunc(z))return(sprintf("%.0f",z))
    a<-abs(z)
    if(a>0 && a<0.00001)return(sprintf("%.3e",z))
    near<-p_value && any(abs(z-c(.01,.05,.10))<.0005 & z!=c(.01,.05,.10))
    digits<-if((a>0 && a<.001)||near)5L else 3L
    if(near && any(round(z,5)==c(.01,.05,.10) & z!=c(.01,.05,.10))) {
      q<-c(.01,.05,.10)[which.min(abs(z-c(.01,.05,.10)))]
      return(paste0(if(z<q)"<"else ">",sprintf("%.5f",q)))
    }
    if(round(z,digits)==0)z<-0
    sprintf(paste0("%.",digits,"f"),z)
  },character(1),USE.NAMES=FALSE)
}
lab_result_headers <- function(nm) {
  short<-c(R_squared="R\u00b2",Adjusted_R_squared="Adj. R\u00b2",Residual_SE="Res. SE",p_value="p-value",P_value="p-value",p_adjusted="Adj. p",CI_lower="CI lower",CI_upper="CI upper",Prediction_lower="PI lower",Prediction_upper="PI upper",LogLik="LogLik",Mean_squared_error="MSE",Standard_error="SE",Statistic="Statistic")
  j<-match(nm,names(short));out<-nm;out[!is.na(j)]<-unname(short[j[!is.na(j)]])
  # Other long names wrap at underscores rather than expanding the whole table.
  gsub("_"," ",out,fixed=TRUE)
}
lab_dt <- function(x, digits=3, page=10, wide=FALSE, searching=FALSE) {
  shiny::validate(shiny::need(is.data.frame(x) && nrow(x)>0,"표시할 결과가 없습니다."))
  if(searching){
    # Data catalog/dictionary/raw preview retain their previous behavior.
    x[]<-lapply(x,function(v)if(is.numeric(v))round(v,digits) else v)
    return(DT::datatable(x,rownames=FALSE,escape=TRUE,class="compact stripe hover",filter="none",options=list(searching=TRUE,pageLength=page,lengthMenu=c(10,20,50,100),scrollX=TRUE,autoWidth=TRUE,dom=paste0(if(wide)"l"else "","frtip"),columnDefs=list(list(className="dt-center",targets="_all")))))
  }
  # Orthogonal display rendering: sort/filter/type use the original numeric value.
  # The p-value limit is HTML-escaped for a DataTables display cell.
  render<-function(pval,count){DT::JS(paste0("function(data,type,row,meta){if(type!=='display')return data;",
    "if(data===null||data===undefined||data==='')return 'NA';",
    "var z=Number(data);if(!Number.isFinite(z))return String(data);var a=Math.abs(z);",
    "var p=",if(pval)"true"else "false",";var count=",if(count)"true"else "false",";",
    "if(p&&z>=0&&z<0.00001)return '&lt;0.00001';",
    "if(count&&Number.isInteger(z))return z.toFixed(0);",
    "if(a>0&&a<0.00001)return z.toExponential(3);",
    "var near=p&&[0.01,0.05,0.10].some(function(q){return z!==q&&Math.abs(z-q)<0.0005;});",
    "var d=(a>0&&a<0.001)||near?5:3;var t=z.toFixed(d);if(near){var q=[0.01,0.05,0.10].find(function(k){return Number(t)===k&&z!==k;});if(q!==undefined)return (z<q?'&lt;':'&gt;')+q.toFixed(5);}return Number(t)===0?(0).toFixed(d):t;}") )}
  # which() preserves the names of a named logical vector. DataTables
  # columnDefs is a JavaScript array, not a named object.
  nums<-unname(which(vapply(x,is.numeric,logical(1))))
  pcols<-lab_is_p_column(names(x))
  counts<-vapply(seq_along(x),function(i){v<-x[[i]];is.integer(v)||grepl("^(N($|[_. ])|n($|[_. ])|df[0-9]*$|Df$|Res[.]Df$|Row$|Count$|Frequency$|Events?$|TP$|FP$|TN$|FN$|Total$|Excluded$|Missing$|Observed$|Predicted_class$|Required_N$|Sample_size$)",names(x)[i])},logical(1))
  defs<-unname(c(lapply(nums,function(i)list(targets=i-1L,render=render(pcols[i],counts[i]&&!pcols[i]))),list(list(className="dt-center",targets="_all"))))
  # Only the outer array is unnamed; each definition must remain a named list.
  paged<-nrow(x)>page
  DT::datatable(x,rownames=FALSE,escape=TRUE,class="lab-result-table stripe hover",filter="none",width="100%",colnames=lab_result_headers(names(x)),options=list(searching=FALSE,pageLength=page,lengthMenu=c(10,20,50,100),scrollX=FALSE,autoWidth=FALSE,ordering=nrow(x)>1L,paging=paged,info=paged,dom=paste0(if(wide&&paged)"l"else "","rt",if(paged)"ip"else ""),columnDefs=defs))
}
lab_choices <- function(m,exclude_id=TRUE) {
  # paste0() recycles a length-zero argument to "" by default. Return
  # before adding constant label suffixes when there are no eligible fields.
  if(is.null(m) || !nrow(m)) return(character(0))
  if(exclude_id)m<-m[!is.na(m$Type) & m$Type!="id",,drop=FALSE]
  if(!nrow(m)) return(character(0))
  vars<-as.character(m$Variable)
  label<-vars
  if("Description" %in% names(m)) {
    has_desc<-!is.na(m$Description) & nzchar(m$Description)
    if(any(has_desc)) label[has_desc]<-paste(vars[has_desc],m$Description[has_desc],sep=" · ")
  }
  if("SemanticType" %in% names(m)) {
    has_type<-!is.na(m$SemanticType) & nzchar(m$SemanticType)
    if(any(has_type)) label[has_type]<-paste0(label[has_type]," [",m$SemanticType[has_type],"]")
  }
  if("MetadataSource" %in% names(m)) {
    changed<-!is.na(m$MetadataSource) & grepl("사용자 분석 유형 변경",m$MetadataSource,fixed=TRUE)
    if(any(changed)) label[changed]<-paste0(label[changed]," (분석 유형: ",m$Type[changed],")")
  }
  stats::setNames(vars,label)
}
lab_literal <- function(x) paste(deparse(x,width.cutoff=500L),collapse="\n")
# Excel recognizes UTF-8 reliably when the CSV starts with its byte-order mark.
# Let write.csv handle quoting, missing values and numeric precision; then copy
# the encoded bytes in binary mode (no locale or newline conversion).
lab_write_csv <- function(file, data) {
  tmp <- tempfile(fileext=".csv")
  on.exit(unlink(tmp), add=TRUE)
  utils::write.csv(data, tmp, row.names=FALSE, na="", fileEncoding="UTF-8")
  src <- base::file(tmp, open="rb")
  on.exit(close(src), add=TRUE, after=FALSE)
  dst <- base::file(file, open="wb")
  on.exit(close(dst), add=TRUE, after=FALSE)
  bom <- as.raw(c(0xEF, 0xBB, 0xBF))
  writeBin(bom, dst)
  first <- readBin(src, "raw", n=3L)
  if (!identical(first, bom)) writeBin(first, dst)
  repeat {
    chunk <- readBin(src, "raw", n=65536L)
    if (!length(chunk)) break
    writeBin(chunk, dst)
  }
  invisible(file)
}
lab_download <- function(filename, data) shiny::downloadHandler(
  filename=function()filename, contentType="text/csv; charset=UTF-8",
  content=function(file)lab_write_csv(file, data()))

lab_copy_button <- function(target,label="Copy Code") {
  shiny::tags$button(type="button",class="btn btn-outline-secondary lab-copy",`data-copy-target`=target,label)
}

# Common export helpers: analysis modules reuse the same reactive plot object.
lab_write_png <- function(file,plot,width=8,height=5) {
  lab_app_warnings(ggplot2::ggsave(filename=file,plot=plot,device="png",width=width,height=height,units="in",dpi=300,bg="white",limitsize=TRUE))
}
lab_write_pdf <- function(file,plots,width=8,height=5) {
  stopifnot(length(plots)>0L,all(vapply(plots,inherits,logical(1),"ggplot")))
  if(capabilities("cairo")) grDevices::cairo_pdf(filename=file,width=width,height=height,onefile=TRUE) else grDevices::pdf(file=file,width=width,height=height,onefile=TRUE)
  dev<-grDevices::dev.cur()
  on.exit(grDevices::dev.off(dev),add=TRUE)
  lab_app_warnings(for(p in plots) print(p))
  invisible(file)
}
lab_download_plots <- function(filename,plots) shiny::downloadHandler(
  filename=function()filename,contentType="application/pdf",
  content=function(file)lab_write_pdf(file,plots()))
lab_register_plot <- function(output,id,plot) {
  output[[id]]<-shiny::renderPlot(lab_app_warnings(print(plot())),res=105)
  invisible(NULL)
}

lab_export_ui <- function(ns,has_plots=TRUE,id="all_results",pdf_id="all_pdf") {
  shiny::div(class="lab-actions lab-export-actions lab-bulk-export",
    shiny::downloadButton(ns(id),"전체 결과 및 그림 ZIP"),
    if(has_plots)shiny::downloadButton(ns(pdf_id),"전체 그래프 PDF"))
}
lab_export_filename <- function(i,label,ext) {
  label<-gsub("[^A-Za-z0-9_-]+","_",label)
  label<-gsub("^_+|_+$","",label)
  if(!nzchar(label))label<-"result"
  sprintf("%03d_%s.%s",i,substr(label,1L,100L),ext)
}
lab_write_result_zip <- function(file,r,code=NULL) {
  root<-tempfile("biostatlab_export_");dir.create(root);on.exit(unlink(root,recursive=TRUE),add=TRUE)
  dir.create(file.path(root,"tables"));dir.create(file.path(root,"plots"))
  tables<-r$tables;plots<-r$plots
  if(!is.null(r$extras$fitted_explanation)){info<-r$extras$fitted_explanation;tables[["Coefficient interpretation"]]<-info$table;writeLines(enc2utf8(c(info$plain,info$note)),file.path(root,"fitted_model.txt"),useBytes=TRUE);writeLines(enc2utf8(info$tex),file.path(root,"fitted_model.tex"),useBytes=TRUE)}
  if(is.data.frame(r$teaching)&&nrow(r$teaching))tables[["Hypotheses and interpretations"]]<-r$teaching
  for(i in seq_along(tables))lab_write_csv(file.path(root,"tables",lab_export_filename(i,names(tables)[i],"csv")),as.data.frame(tables[[i]]))
  if(length(plots)){
    for(i in seq_along(plots))lab_write_png(file.path(root,"plots",lab_export_filename(i,names(plots)[i],"png")),plots[[i]])
    lab_write_pdf(file.path(root,"plots","all_plots.pdf"),plots)
  }
  notes<-c(r$note,if(length(r$alpha))paste0("Alpha: ",r$alpha),if(length(r$teaching_notes))unlist(lapply(names(r$teaching_notes),function(k)if(length(r$teaching_notes[[k]]))paste(k,paste(r$teaching_notes[[k]],collapse=" "),sep=": "))))
  writeLines(enc2utf8(notes),file.path(root,"analysis_notes.txt"),useBytes=TRUE)
  if(length(code))writeLines(enc2utf8(code),file.path(root,"analysis.R"),useBytes=TRUE)
  zip::zip(zipfile=file,files=list.files(root,recursive=TRUE),root=root,mode="mirror")
  invisible(file)
}
lab_download_results <- function(filename,result,code=function()NULL) shiny::downloadHandler(
  filename=function()filename,contentType="application/zip",
  content=function(file)lab_write_result_zip(file,result(),code()))
lab_export_prediction <- function(r,p) {
  profile<-p$profile
  profile$Value<-vapply(p$values[profile$Variable],function(v)if(is.numeric(v))format(v,digits=17,trim=TRUE,scientific=FALSE)else as.character(v),character(1))
  r$tables[["Interactive predictor profile"]]<-profile
  r$tables[["Interactive prediction"]]<-p$export
  curve<-cbind(data.frame(Axis=p$focal),p$curve)
  for(v in setdiff(names(p$values),p$focal))curve[[paste0("Fixed: ",v)]]<-p$values[[v]]
  r$tables[["Interactive prediction curve"]]<-curve
  r$plots[["Interactive prediction"]]<-p$plot
  r
}
