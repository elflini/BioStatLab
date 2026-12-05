# Run in a fresh R session for each installed version (0.6.11 and 0.7.0).
# Output files are written to the chosen directory. No package is installed or modified.
benchmark_biostatlab <- function(root=getwd(), repeats=5L) {
  stopifnot(repeats>=2L)
  dir.create(root,recursive=TRUE,showWarnings=FALSE)
  suppressPackageStartupMessages(library(BioStatLab))
  ns<-asNamespace("BioStatLab");version<-as.character(packageVersion("BioStatLab"))
  newer<-exists("lab_data_cache",ns,inherits=FALSE)
  timeit<-function(label,fun,n=repeats) {
    t<-vapply(seq_len(n),function(i)unname(system.time(invisible(fun()))[["elapsed"]]),numeric(1))
    data.frame(Version=version,Task=label,Repeats=n,Median_seconds=median(t),Min_seconds=min(t),Max_seconds=max(t))
  }
  rows<-list();add<-function(x)rows[[length(rows)+1L]]<<-x
  # This measures server-side HTML construction, not full browser startup.
  add(timeit("Initial UI HTML construction",function()as.character(ns$app_ui())))
  html<-paste(as.character(ns$app_ui()),collapse="\n")
  cold<-function(ds) {d<-get_data(ds);list(data=d,dictionary=variable_dictionary(d,ds))}
  if(newer){cache<-ns$lab_data_cache();first<-function() {q<-ns$lab_data_cache();q("PBC")};access<-function(ds)cache(ds)} else {first<-function()cold("PBC");access<-cold}
  add(timeit("PBC cold data + dictionary",first))
  invisible(access("ACTG175"));invisible(access("PBC"))
  add(timeit("ACTG175 and PBC repeated selection (both)",function(){access("ACTG175");access("PBC")}))
  d<-get_data("PBC");m<-variable_dictionary(d,"PBC");types<-setNames(m$Type,m$Variable)
  s<-list(x="albumin",y="bili",alpha=.05,positive="",covariates=c("age","protime","edema"),interaction="",x_transform="none",y_transform="none",degree=1L,references=list(edema="0"),cut=.5)
  args<-list(data=d,method="multiple_linear",settings=s,types=types,dataset="PBC")
  log<-if(newer)NULL else ns$lab_new_log()
  run<-function()ns$lab_execute(log,"Regression / benchmark",analyse_trial,args,kind="analysis")
  add(timeit("Regression engine + app execution wrapper",run))
  result<-run();add(timeit("Regression tables and plots UI construction",function()as.character(ns$lab_teach_results_ui(result,"multiple_linear",identity))))
  out<-do.call(rbind,rows);out$Initial_HTML_bytes<-nchar(html,type="bytes")
  out$Process_R_memory_MB<-sum(gc()[,2])
  utils::write.csv(out,file.path(root,paste0("BioStatLab_benchmark_",version,".csv")),row.names=FALSE)
  saveRDS(list(tables=result$tables,teaching=result$teaching),file.path(root,paste0("BioStatLab_reference_",version,".rds")))
  print(out,row.names=FALSE)
  old<-file.path(root,"BioStatLab_reference_0.6.11.rds");new<-file.path(root,"BioStatLab_reference_0.7.0.rds")
  if(all(file.exists(c(old,new))))print(all.equal(readRDS(old),readRDS(new),tolerance=1e-10))
  invisible(out)
}
