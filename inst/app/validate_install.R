library(BioStatLab)
# Public source datasets, with original codes and missingness preserved.
a <- get_data("ACTG175")
p <- get_data("PBC")
pall <- get_data("PBC", "all")
stopifnot(nrow(a) == 2139L, ncol(a) == 27L,
          nrow(p) == 312L, ncol(p) == 20L, nrow(pall) == 418L,
          all(p$trt %in% c(1,2)), sum(p$trt==1)==158L, sum(p$trt==2)==154L)
md <- variable_dictionary(p, "PBC")
stopifnot(md$Type[md$Variable=="stage"]=="category",md$Type[md$Variable=="id"]=="id")
s <- describe_data(p,"albumin")
stopifnot(isTRUE(all.equal(s$Mean,mean(p$albumin,na.rm=TRUE))),
          isTRUE(all.equal(s$SD,sd(p$albumin,na.rm=TRUE))))
z <- data.frame(x=c(1,2,3,4,NA,Inf), g=c("A","A","B","B","B","A"), h=c("Y","N","Y","Y","N","N"))
s <- describe_data(z,"x")
stopifnot(s$N==4,s$Missing==2,s$Mean==2.5,
          isTRUE(all.equal(c(s$CI_lower,s$CI_upper),as.numeric(t.test(1:4)$conf.int))))
f <- frequency_table(z,"g")
stopifnot(sum(f$N)==6,sum(f$Percent)==100)
ct <- cross_table(z,"g","h","row")
stopifnot(ct[1,"N"]=="2 (66.7%)",ct[3,"Total"]=="6 (100.0%)")
ct2 <- cross_table(z,"g","h","column")
stopifnot(ct2[1,"N"]=="2 (66.7%)",ct2[3,"N"]=="3 (100.0%)")
ty <- c(x="continuous",g="category",h="category")
t1 <- table_one(z,c("x","h"),"g",ty)
stopifnot(nrow(t1)>0,all(c("Overall (N=6)","A (N=3)","B (N=3)") %in% names(t1)))
b <- bivariate_summary(z,"x","g",ty)
stopifnot(nrow(b)==2,all(b$N==2),all(b$Mean==c(1.5,3.5)))
# Plot construction.
stopifnot(inherits(plot_distribution(p,"albumin"),"ggplot"),
          inherits(plot_bivariate(p,"albumin","bili",dataset="PBC"),"ggplot"))
# Check that the installed package can construct its Shiny UI.
ui <- BioStatLab:::app_ui()
stopifnot(inherits(ui,"shiny.tag") || inherits(ui,"shiny.tag.list"))
cat("BioStatLab core smoke checks passed. Launch biostat() for browser validation.\n")

# Execution logger: returned object unchanged, single real call, warning/error,
# bounded history and independent per-session stores.
log <- BioStatLab:::lab_new_log(limit=3L)
other <- BioStatLab:::lab_new_log()
calls <- 0L
actual <- function(x) {calls <<- calls+1L; x*2}
execute <- BioStatLab:::lab_execute
out <- execute(log,"test",actual,list(x=3))
stopifnot(identical(out,6),calls==1L)
e <- shiny::isolate(log$entries())
stopifnot(length(e)==1L,e[[1]]$status=="OK",grepl("actual(x = 3)",e[[1]]$command,fixed=TRUE),e[[1]]$elapsed>=0,grepl("6",e[[1]]$output))
warn_fn <- function(x) {warning("test warning"); x}
suppressWarnings(execute(log,"warning",warn_fn,list(x=1)))
err_fn <- function(x) stop("test error")
stopifnot(inherits(try(execute(log,"error",err_fn,list(x=1)),silent=TRUE),"try-error"))
e <- shiny::isolate(log$entries())
stopifnot(e[[2]]$status=="Warning",e[[3]]$status=="Error",grepl("test error",e[[3]]$output))
execute(log,"data",identity,list(x=data.frame(secret="not recorded")),kind="data",aliases=c(x="d"))
e <- shiny::isolate(log$entries())
stopifnot(length(e)==3L,e[[1]]$id==2L,!grepl("secret|not recorded",e[[3]]$output),length(shiny::isolate(other$entries()))==0L)
log$clear();stopifnot(length(shiny::isolate(log$entries()))==0L)
cat("BioStatLab execution-log smoke checks passed.\n")

# v0.1.2: multi-variable frequency summaries, missing denominators and empty data.
w <- data.frame(g=c("A","A","B",NA,""), h=c(1,2,2,Inf,NA),
                empty=factor(rep(NA_character_,5),levels=c("Yes","No")))
cs <- describe_categories(w,c("g","h","empty"),missing="include")
for (v in c("g","h")) {
  k <- cs[cs$Variable==v,,drop=FALSE]
  stopifnot(sum(k$N)==5L,sum(k$Percent)==100,
            k$N[k$Level=="Missing (NA)"]==2L)
}
stopifnot(cs$N[cs$Variable=="empty"]==5L,cs$Percent[cs$Variable=="empty"]==100)
zero <- describe_categories(w[0,,drop=FALSE],"g")
stopifnot(nrow(zero)==0L,nrow(describe_categories(w,character()))==0L)
# Verify the reset and independent checkbox groups are present in the UI.
ui_html <- paste(c(as.character(BioStatLab:::app_ui()),unlist(lapply(BioStatLab:::lab_module_registry(),function(z)as.character(z$ui())))),collapse="\n")
stopifnot(grepl("data-reset_filter",ui_html,fixed=TRUE),
          grepl("desc-num_vars",ui_html,fixed=TRUE),
          grepl("desc-cat_vars",ui_html,fixed=TRUE),
          grepl("desc-category_summary",ui_html,fixed=TRUE))
cat("BioStatLab v0.1.2 summary and UI smoke checks passed.\n")

# v0.1.3: all four descriptive sections remain in one namespaced tabset.
sub_ui <- paste(as.character(BioStatLab:::mod_descriptive_ui("desc")),collapse="\n")
stopifnot(grepl('id="desc-detail_tab"',sub_ui,fixed=TRUE),
          all(vapply(c("summary","univariate","bivariate","table1"),function(x)grepl(paste0('data-value="',x,'"'),sub_ui,fixed=TRUE),logical(1))),
          all(vapply(c("desc-population","desc-summary","desc-category_summary","desc-uni_plot","desc-bi_plot","desc-t1"),function(x)grepl(paste0('id="',x,'"'),sub_ui,fixed=TRUE),logical(1))))
cat("BioStatLab v0.1.3 descriptive subtab UI checks passed.\n")

# v0.1.4: combined Table 1 cell, graph menus and construction of every graph.
tb <- table_one(z,c("x","h"),"g",ty,continuous="both")
ix <- tb$Variable=="x" & tb[["Statistic / Level"]]=="Mean (SD); Median [Q1, Q3]"
stopifnot(sum(ix)==1L, tb[["Overall (N=6)"]][ix]=="2.50 (1.29); 2.50 [1.75, 3.25]",
          sum(tb$Variable=="x")==1L, !any(tb$Variable=="g"))
for (method in c("mean_sd","median_iqr")) {
  tt <- table_one(z,"x","g",ty,continuous=method)
  stopifnot(nrow(tt)==1L)
}
zz <- data.frame(x=1:12,y=c(3,5,4,8,6,9,11,10,15,12,14,18),g=rep(c("A","B"),each=6),h=rep(c("N","Y"),6))
zt <- c(x="continuous",y="continuous",g="category",h="category")
for (v in c("x","g")) for (k in unname(BioStatLab:::lab_uni_plots(zt[[v]]))) {
  obj <- plot_distribution(zz,v,type=zt[[v]],kind=k)
  stopifnot(inherits(obj,"ggplot")); invisible(ggplot2::ggplot_build(obj))
}
for (pair in list(c("x","y"),c("x","g"),c("g","x"),c("g","h"))) {
  ks <- BioStatLab:::lab_bi_plots(zt[[pair[1]]]=="continuous",zt[[pair[2]]]=="continuous")
  for (k in unname(ks)) {
    obj <- plot_bivariate(zz,pair[1],pair[2],types=zt,kind=k)
    stopifnot(inherits(obj,"ggplot")); invisible(ggplot2::ggplot_build(obj))
  }
}
stopifnot(inherits(plot_bivariate(zz,"g","h",zt,percent=TRUE),"ggplot"),
          all(vapply(c("desc-t1_vars","desc-t1_all","desc-t1_none","desc-t1_baseline","desc-bi_plot_menu"),function(x)grepl(paste0('id="',x,'"'),sub_ui,fixed=TRUE),logical(1))))
cat("BioStatLab v0.1.4 plot and Table 1 smoke checks passed.\n")

# Launcher and shared-bin group histograms.
stopifnot(is.function(biostat), !"run_app" %in% getNamespaceExports("BioStatLab"),
          !exists("run_app", envir=asNamespace("BioStatLab"), inherits=FALSE),
          grepl("shiny::runApp", paste(deparse(body(biostat)), collapse=" "), fixed=TRUE),
          "histogram" %in% unname(BioStatLab:::lab_bi_plots(TRUE,FALSE)),
          "histogram" %in% unname(BioStatLab:::lab_bi_plots(FALSE,TRUE)),
          !"histogram" %in% unname(BioStatLab:::lab_bi_plots(TRUE,TRUE)),
          !"histogram" %in% unname(BioStatLab:::lab_bi_plots(FALSE,FALSE)))
for (pair in list(c("g","x"),c("x","g"))) {
  ph <- plot_bivariate(zz,pair[1],pair[2],types=zt,kind="histogram")
  h <- ggplot2::ggplot_build(ph)$data[[1L]]
  stopifnot(sum(h$count)==nrow(zz), length(unique(h$group))==2L,
            identical(sort(h$xmin[h$group==1]),sort(h$xmin[h$group==2])))
}
zc <- zz; zc$x <- 3
hc <- ggplot2::ggplot_build(plot_bivariate(zc,"g","x",types=zt,kind="histogram"))$data[[1L]]
stopifnot(sum(hc$count)==nrow(zc))
cat("BioStatLab v0.1.5 launcher and group histogram checks passed.\n")

# v0.1.6: verify common export helpers and table controls.
stopifnot(all(vapply(c("desc-uni_csv","desc-bi_csv","desc-summary_csv","desc-category_csv","desc-t1_csv"),function(x)grepl(paste0('id="',x,'"'),sub_ui,fixed=TRUE),logical(1))))
export_plot <- plot_distribution(zz,"x",type="continuous",kind="histogram")
export_png <- tempfile(fileext=".png"); export_pdf <- tempfile(fileext=".pdf")
BioStatLab:::lab_write_png(export_png,export_plot)
BioStatLab:::lab_write_pdf(export_pdf,list(export_plot,export_plot))
stopifnot(file.info(export_png)$size>0,file.info(export_pdf)$size>0,
          identical(readBin(export_png,"raw",n=8),as.raw(c(137,80,78,71,13,10,26,10))),
          identical(readChar(export_pdf,nchars=4,useBytes=TRUE),"%PDF"))
unlink(c(export_png,export_pdf))
cat("BioStatLab v0.1.6 export smoke checks passed.\n")

# v0.1.7: verify every registered dataset can be loaded and described.
registry <- dataset_catalog()
stopifnot(nrow(registry)==35L, !anyDuplicated(registry$Dataset), sum(registry$Package=="survival")==21L, !"custom" %in% registry$Dataset)
for (key in registry$Dataset) {
  dd <- get_data(key); md <- variable_dictionary(dd,key)
  stopifnot(is.data.frame(dd), nrow(dd)>0L,ncol(dd)>0L,nrow(md)==ncol(dd),identical(md$Variable,names(dd)), all(md$Type %in% c("continuous","category","id")))
  if(any(md$Type=="continuous")) invisible(describe_data(dd,head(md$Variable[md$Type=="continuous"],1L)))
  if(any(md$Type=="category")) invisible(describe_categories(dd,head(md$Variable[md$Type=="category"],1L),key))
  message("Checked: ",key," (",nrow(dd)," rows, ",ncol(dd)," columns)")
}
stopifnot(BioStatLab:::lab_patient_count(get_data("colon"),"colon")==929L,
          BioStatLab:::lab_patient_count(get_data("retinopathy"),"retinopathy")==197L,
          BioStatLab:::lab_patient_count(get_data("respiratory"),"respiratory")==111L,
          !grepl('data-file',ui_html,fixed=TRUE),grepl('data-catalog',ui_html,fixed=TRUE),
          inherits(try(get_data("custom"),silent=TRUE),"try-error"))
cat("BioStatLab v0.1.7 clinical data catalog checks passed.\n")

# v0.1.8: home catalog metadata and stable navigation keys.
home <- BioStatLab:::lab_home_catalog_data()
stopifnot(nrow(home)==35L, !anyDuplicated(home$Key),
  setequal(home$Key,registry$Dataset),
  all(nzchar(home$Research)),all(nzchar(home$Learning)),all(nzchar(home$Description)),
  identical(home$Key[home$Dataset=="pbc" & home$Package=="survival"],"PBC"),
  identical(home$Key[home$Dataset=="ACTG175"],"ACTG175"))
stopifnot(inherits(BioStatLab:::lab_home_catalog(),"datatables"),
  grepl('home_catalog',ui_html,fixed=TRUE),
  !grepl('go_data',ui_html,fixed=TRUE),!grepl('go_desc',ui_html,fixed=TRUE),
  !grepl('Analysis modules',ui_html,fixed=TRUE))
cat("BioStatLab v0.1.8 home catalog checks passed. Verify link navigation in the browser.\n")

# v0.2.0: exercise all new methods with fixed data, check against R reference functions.
set.seed(20261204)
n <- 240L
g <- factor(rep(c("A","B","C"),each=80L)); h <- factor(rep(rep(c("F","M"),each=40L),3))
x <- rnorm(n); y <- 5+as.integer(g)*.4+as.integer(h)*.2+.5*x+rnorm(n)
pre <- y+rnorm(n,.2,.7); e <- rbinom(n,1,plogis(x)); evtime <- rexp(n,rate=exp(.25*x+.1*as.integer(g))/.5); censor <- rexp(n,rate=.7)
z <- data.frame(pidnum=seq_len(n),x=x,y=y,pre=pre,g=g,h=h,event=e,time=pmin(evtime,censor)+.01,status=as.integer(evtime<=censor),binary2=rbinom(n,1,.5))
types <- c(pidnum="id",x="continuous",y="continuous",pre="continuous",g="category",h="category",event="category",time="continuous",status="category",binary2="category")
s <- list(alpha=.05,design="independent",y="y",x="pre",group="g",group2="h",a="A",b="B",mu=0,mode="row",event="event",positive="1",censor="0",time="time",covariates=c("x","h"),cut=5,direction="ge",distribution="weibull",adjust="holm",rho=0)
go <- function(m, overrides=list()) analyse_trial(z,m,utils::modifyList(s,overrides),types,"ACTG175")
r <- go("ttest");ref <- t.test(y[g=="A"],y[g=="B"]);stopifnot(isTRUE(all.equal(r$tables$Test$p_value[2],ref$p.value)),length(r$plots)==5L)
for(des in c("one","paired")) stopifnot(nrow(go("ttest",list(design=des))$tables$Test)==1L)
for(des in c("one","paired","independent")) stopifnot(nrow(go("wilcoxon",list(design=des))$tables$Test)==1L)
r <- go("one_way");stopifnot(isTRUE(all.equal(r$tables$ANOVA[1,"F value"],anova(lm(y~g))[1,"F value"])))
r <- go("two_way");stopifnot(nrow(r$tables$`Type III ANOVA`)==4L,nrow(r$tables$`Cell means`)==6L)
r <- go("kruskal");stopifnot(isTRUE(all.equal(r$tables$Test$p_value,kruskal.test(y,g)$p.value)),nrow(r$tables$Posthoc)==3L)
r <- go("chi");stopifnot(isTRUE(all.equal(r$tables$Test$p_value[1],chisq.test(table(g,h),correct=FALSE)$p.value)))
r <- go("risk");stopifnot(nrow(r$tables$Effects)==3L)
r <- go("mcnemar",list(design="threshold"));stopifnot(nrow(r$tables$Discordance)==1L)
r <- go("mcnemar",list(design="binary",group="event",group2="binary2",a="1",b="1"));stopifnot(nrow(r$tables$Discordance)==1L)
r <- go("diagnostic",list(y="x",cut=0));stopifnot(r$tables$Metrics$Estimate[8]>=0,r$tables$Metrics$Estimate[8]<=1)
ss <- list(event="status",positive="1",censor="0")
r <- go("km",ss);stopifnot(nrow(r$tables$`KM steps`)>0,all(r$tables$`KM steps`$Survival>=0))
for(rho in 0:3) {r<-go("logrank",c(ss,list(rho=rho)));stopifnot(is.finite(r$tables$Test$p_value),nrow(r$tables$Pairwise)==3L)}
r <- go("cox",ss);stopifnot(nrow(r$tables$`Adjusted hazard ratios`)>0,nrow(r$tables$`PH test`)>0)
r <- go("parametric",c(ss,list(group="")));stopifnot(nrow(r$tables$`Model comparison`)==7L,any(is.finite(r$tables$`Model comparison`$AIC)))
r <- go("aft",ss);stopifnot(nrow(r$tables$Coefficients)>0,nrow(r$tables$Predictions)>0)
# Actual ACTG175 t and KM reference checks; no inference for duplicated IDs.
ac<-get_data("ACTG175"); ar<-analyse_trial(ac,"ttest",list(alpha=.05,design="independent",y="cd420",group="arms",a="0",b="1",mu=0),dataset="ACTG175")
stopifnot(isTRUE(all.equal(ar$tables$Test$p_value[2],t.test(ac$cd420[ac$arms==0],ac$cd420[ac$arms==1])$p.value)))
km<-analyse_trial(ac,"km",list(alpha=.05,time="days",event="cens",positive="1",censor="0",group="arms"),dataset="ACTG175")
stopifnot(nrow(km$tables$`KM steps`)>0, inherits(try(analyse_trial(rbind(z,z[1,]),"ttest",s,types,"ACTG175"),silent=TRUE),"try-error"))
stopifnot(all(vapply(c("tt_ttest-run","an_two_way-run","cat_diagnostic-run","surv_parametric-run"),function(k)grepl(paste0('id="',k,'"'),ui_html,fixed=TRUE),logical(1))))
cat("BioStatLab v0.2.0 inference smoke checks passed. Open each tab and verify downloads in the browser.\n")

# v0.3.0: native R regression/power reference checks.
ps <- list(method="two_t",alpha=.05,target=.8,n=100,dropout=.1,effect=.5,df=1,groups=3,predictors=4,p1=.2,p2=.35,hr=.7,event_fraction=.5)
for (m in unname(BioStatLab:::lab_power_methods)) {
  pp<-ps;pp$method<-m;pr<-power_trial(pp);N<-pr$tables$Design$Required_N
  stopifnot(is.finite(N),pr$tables$Design$Achieved_power>=pp$target,pr$tables$Design$Recruit_N>=N, length(pr$plots)==2L)
  b<-BioStatLab:::lab_power_block(pp);if(N-b>=BioStatLab:::lab_power_min(pp))stopifnot(BioStatLab:::lab_power_value(N-b,pp)<pp$target)
}
pow<-power_trial(ps)$tables$Design
stopifnot(abs(pow$Current_power-power.t.test(n=50,delta=.5,sd=1,sig.level=.05,type="two.sample",strict=TRUE)$power)<1e-8)
rs<-list(alpha=.05,x="x",y="y",positive="1",covariates=c("g","h"),interaction="",x_transform="none",y_transform="none",degree=1L,references=list(g="A",h="F"),cut=.5)
r<-analyse_trial(z,"correlation",rs,types,"ACTG175");stopifnot(abs(r$tables$Summary$Pearson-cor(x,y))<1e-10)
r<-analyse_trial(z,"simple_linear",rs,types,"ACTG175");ref<-lm(y~x);stopifnot(max(abs(r$tables$Coefficients$Beta-coef(ref)))<1e-9,abs(r$tables$Fit$R_squared-summary(ref)$r.squared)<1e-10)
r<-analyse_trial(z,"multiple_linear",rs,types,"ACTG175");ref<-lm(y~x+g+h);stopifnot(max(abs(r$tables$Coefficients$Beta-coef(ref)))<1e-8,abs(r$tables$Fit$Adjusted_R_squared-summary(ref)$adj.r.squared)<1e-9)
rs$degree<-2L;r<-analyse_trial(z,"polynomial",rs,types,"ACTG175");stopifnot(nrow(r$tables$`Model comparison`)==3L,nrow(r$tables$`Nested model tests`)==3L)
rs$interaction<-"g";r<-analyse_trial(z,"multiple_linear",rs,types,"ACTG175");stopifnot(nrow(r$tables$`Nested model tests`)==1L)
rs$y<-"event";rs$degree<-1L;rs$interaction<-"";r<-analyse_trial(z,"multiple_logistic",rs,types,"ACTG175");ref<-glm(e~x+g+h,family=binomial());stopifnot(max(abs(r$tables$Coefficients$Beta-coef(ref)))<1e-8,abs(r$tables$Classification$AUC-.5)>=0)
r2<-BioStatLab:::lab_update_classifier(r,.8);stopifnot(identical(r$tables$Coefficients,r2$tables$Coefficients),identical(r$tables$Classification$AUC,r2$tables$Classification$AUC),r2$tables$Classification$TP<=r$tables$Classification$TP)
pbc0<-get_data("PBC");rp<-analyse_trial(pbc0,"multiple_linear",list(alpha=.05,x="albumin",y="bili",covariates=c("age","protime","edema"),interaction="",x_transform="none",y_transform="log",degree=1L,references=list(),cut=.5),dataset="PBC");stopifnot(is.finite(rp$tables$Fit$R_squared))
stopifnot(all(vapply(c("sample_size-method","power_analysis-method","reg_correlation-run","reg_polynomial-run","logit_multiple_logistic-run"),function(k)grepl(paste0('id="',k,'"'),ui_html,fixed=TRUE),logical(1))))
for(p in rp$plots) invisible(ggplot2::ggplot_build(p))
cat("BioStatLab v0.3.0 power and regression checks passed. Verify Shiny tabs and downloads interactively.\n")
# v0.4.0: GLM coefficients and diagnostics compared with native R functions.
set.seed(404)
gn<-400L; gx<-rnorm(gn); gg<-factor(sample(c("A","B"),gn,replace=TRUE)); ge<-runif(gn,.5,2); gl<-exp(.5+.25*gx+.3*(gg=="B"));
gd<-data.frame(pidnum=seq_len(gn),x=gx,g=gg,exposure=ge,
  normal=1+gx+rnorm(gn),binary=rbinom(gn,1,plogis(.3+.6*gx)),
  count=rnbinom(gn,mu=gl*ge,size=1.2),positive=rgamma(gn,shape=4,scale=gl/4))
gtypes<-c(pidnum="id",x="continuous",g="category",exposure="continuous",normal="continuous",binary="category",count="continuous",positive="continuous")
gs<-list(alpha=.05,x="x",y="normal",covariates="g",interaction="",x_transform="none",references=list(g="A"),positive="1",exposure="",compare=FALSE,family="gaussian",link="identity")
grun<-function(method,settings)analyse_trial(gd,method,settings,gtypes,"ACTG175")
gcheck<-function(res,fit)stopifnot(isTRUE(all.equal(unname(res$tables$Coefficients$Beta),unname(coef(fit)),tolerance=1e-7)),all(vapply(res$plots,inherits,logical(1),"ggplot")),length(res$tables)<=12L,length(res$plots)<=8L)
gr<-grun("glm_gaussian",gs);gcheck(gr,lm(normal~x+g,data=gd));stopifnot(gr$tables$Fit$N==gn)
for(glink in c("logit","probit","cloglog")) {s1<-utils::modifyList(gs,list(y="binary",family="binomial",link=glink));gr<-grun("glm_binomial",s1);gcheck(gr,glm(binary~x+g,data=gd,family=binomial(glink)));stopifnot(gr$tables$Classification$AUC>=0,gr$tables$Classification$AUC<=1)}
for(gfam in c("poisson","quasipoisson","negative_binomial")) {s1<-utils::modifyList(gs,list(y="count",family=gfam,link="log",exposure="exposure",compare=TRUE));gr<-grun("glm_count",s1);gref<-if(gfam=="negative_binomial")MASS::glm.nb(count~x+g+offset(log(exposure)),data=gd)else glm(count~x+g+offset(log(exposure)),data=gd,family=if(gfam=="poisson")poisson()else quasipoisson());gcheck(gr,gref);stopifnot("IRR" %in% names(gr$tables$Coefficients),nrow(gr$tables$`Count model comparison`)==3,all(gr$tables$`Count model comparison`$N==gn));stopifnot(nrow(gr$tables$`Overdispersion tests`)==2L, isTRUE(all.equal(gr$tables$`Overdispersion diagnostics`$Pearson_dispersion,gr$tables$`Count model comparison`$Pearson_dispersion[1])));if(gfam=="quasipoisson")stopifnot(is.na(gr$tables$Fit$AIC),is.na(gr$tables$Fit$BIC))}
for(gfam in c("Gamma","inverse.gaussian")){s1<-utils::modifyList(gs,list(y="positive",family=gfam,link="log"));gr<-grun("glm_positive",s1);gcheck(gr,glm(positive~x+g,data=gd,family=if(gfam=="Gamma")Gamma("log")else inverse.gaussian("log")));stopifnot(all(gr$tables$`Conditional predictions`$Fit>0))}
for(p in gr$plots) invisible(ggplot2::ggplot_build(p))
bad<-gd;bad$positive[1]<-0;stopifnot(inherits(try(analyse_trial(bad,"glm_positive",utils::modifyList(gs,list(y="positive",family="Gamma",link="log")),gtypes,"ACTG175"),silent=TRUE),"try-error"))
bad<-gd;bad$exposure[1]<-0;stopifnot(inherits(try(analyse_trial(bad,"glm_count",utils::modifyList(gs,list(y="count",family="poisson",link="log",exposure="exposure")),gtypes,"ACTG175"),silent=TRUE),"try-error"))
bad<-rbind(gd,gd[1,]);stopifnot(inherits(try(analyse_trial(bad,"glm_gaussian",gs,gtypes,"ACTG175"),silent=TRUE),"try-error"))
stopifnot(all(vapply(paste0(names(BioStatLab:::lab_glm_titles),"-run"),function(k)grepl(paste0('id="',k,'"'),ui_html,fixed=TRUE),logical(1))))
cat("BioStatLab v0.4.0 GLM smoke checks passed. Verify Shiny tabs and downloads interactively.\n")

# v0.4.1: interpretation must follow the actual p-value and execution alpha.
tr<-list(tables=list(Test=data.frame(Test=c("a","b","c"),p_value=c(.05,.051,NA_real_))))
ht<-BioStatLab:::lab_teach_tests(tr,"ttest",list(alpha=.05,design="one",mu=0))
stopifnot(nrow(ht)==3L,ht$Decision[1]!=ht$Decision[2],ht$Decision[2]!=ht$Decision[3],identical(ht$P_value,tr$tables$Test$p_value))
tr<-list(tables=list(Posthoc=data.frame(A="A",B="B",p_value=.01,p_adjusted=.08)))
ht<-BioStatLab:::lab_teach_tests(tr,"kruskal",list(alpha=.05,adjust="holm"))
stopifnot(identical(ht$P_value,.08),grepl("adjusted",ht$P_basis,fixed=TRUE),ht$Decision==BioStatLab:::lab_teach_tests(list(tables=list(Test=data.frame(Test="b",p_value=.08))),"ttest",list(alpha=.05,design="one",mu=0))$Decision)
tr<-go("ttest");stopifnot(nrow(tr$teaching)>=2L,all(tr$teaching$Alpha==s$alpha),all(BioStatLab:::lab_plot_sections("ttest",tr) %in% names(tr$tables)))
tr<-go("one_way");stopifnot(any(tr$teaching$Section=="Posthoc"),all(BioStatLab:::lab_plot_sections("one_way",tr) %in% names(tr$tables)))
stopifnot(all(c("KM summary","PH test") %in% c(BioStatLab:::lab_plot_sections("km",go("km",ss)),BioStatLab:::lab_plot_sections("cox",go("cox",ss)))))
cat("BioStatLab v0.4.1 interpretation and graph placement checks passed. Verify Shiny interactively.\n")

# v0.4.2: Table 1 missing policy and combined summaries.
zm <- data.frame(x=c(1,2,NA,4,Inf,6),g=c("A","A","A","B",NA,"B"),h=c("Y",NA,"N","Y",NA,"N"))
tm <- c(x="continuous",g="category",h="category")
te <- table_one(zm,c("x","h"),"g",tm,continuous="both")
ti <- table_one(zm,c("x","h"),"g",tm,continuous="both",missing="include")
stopifnot(!any(te[[2]] %in% c("Missing, n","Missing (NA)")), !any(ti[[2]]=="Missing, n"),
          identical(names(te)[3:5],c("Overall (N=5)","A (N=3)","B (N=2)")),
          identical(names(ti)[3:6],c("Overall (N=6)","A (N=3)","B (N=2)","Missing (NA) (N=1)")),
          te[["A (N=3)"]][te[[2]]=="Y"]=="1 (50.0%)",
          ti[["A (N=3)"]][ti[[2]]=="Y"]=="1 (33.3%)",
          ti[["Overall (N=6)"]][ti[[2]]=="Missing (NA)"]=="2 (33.3%)",
          ti[["B (N=2)"]][ti[[2]]=="Missing (NA)"]=="0 (0.0%)",
          identical(te[["A (N=3)"]][te$Variable=="x"],ti[["A (N=3)"]][ti$Variable=="x"]),
          sum(ti$Variable=="x")==1L)
no_na <- table_one(zm[complete.cases(zm) & is.finite(zm$x),],c("x","h"),"g",tm,missing="include")
stopifnot(!any(no_na[[2]]=="Missing (NA)"))
all_na <- data.frame(x=c(NA_real_,NA_real_),h=c(NA_character_,NA_character_))
stopifnot(table_one(all_na,"h",types=tm,missing="include")[[3]]=="2 (100.0%)",
          table_one(all_na,"h",types=tm)[[3]]=="—",
          grepl('id="desc-t1_missing"',as.character(BioStatLab:::mod_descriptive_ui("desc")),fixed=TRUE))
cat("BioStatLab v0.4.2 Table 1 missing policy checks passed.\n")

# v0.4.3: unbalanced design, nested test, and subgroup analysis.
local({
  set.seed(433L)
  cells <- expand.grid(g=c("A","B","C"),h=c("F","M"))
  z <- cells[rep(1:6,c(12,19,24,15,20,28)),,drop=FALSE]
  z$pidnum <- seq_len(nrow(z)); z$y <- 3+as.integer(z$g)+as.integer(z$g)*as.integer(z$h)*.6+rnorm(nrow(z))
  ty <- c(g="category",h="category",pidnum="id",y="continuous")
  s <- list(y="y",group="g",group2="h",alpha=.05,adjust="holm",subgroup="both",subgroup_method="pooled")
  go <- function(...) analyse_trial(z,"two_way",utils::modifyList(s,list(...)),ty,"ACTG175")
  m0 <- lm(y~g+h,z,contrasts=list(g="contr.sum",h="contr.sum"))
  m1 <- lm(y~g*h,z,contrasts=list(g="contr.sum",h="contr.sum"))
  r0 <- go(anova_model="main"); r1 <- go(anova_model="interaction")
  eq <- function(x,y) isTRUE(all.equal(as.numeric(x),as.numeric(y),tolerance=1e-8))
  stopifnot(nrow(r0$tables$`Type III ANOVA`)==3L,nrow(r1$tables$`Type III ANOVA`)==4L,
    eq(head(r0$tables$`Type III ANOVA`$F,-1),car::Anova(m0,type=3)[c("g","h"),"F value"]),
    eq(head(r1$tables$`Type III ANOVA`$F,-1),car::Anova(m1,type=3)[c("g","h","g:h"),"F value"]),
    eq(r0$tables$`Interaction model comparison`$p_value,anova(m0,m1)[2,"Pr(>F)"]),
    nrow(r1$tables$`Subgroup ANOVA`)==5L,nrow(r1$tables$`Simple effects`)==9L,
    eq(r1$tables$`Subgroup ANOVA`$p_adjusted,p.adjust(r1$tables$`Subgroup ANOVA`$p_value,"holm")))
  stopifnot(nrow(r1$tables$`Summary - Factor A`)==3L,nrow(r1$tables$`Summary - Factor B`)==2L,nrow(r1$tables$`Summary - A x B`)==6L,nrow(r1$tables$`Posthoc - Factor A`)==3L,nrow(r1$tables$`Posthoc - Factor B`)==1L,tail(r1$tables$`Type III ANOVA`$df,1)==df.residual(m1))
  independent <- go(subgroup="a_within_b",simple_direction="b_within_a",subgroup_method="separate")
  stopifnot(all(independent$tables$`Subgroup ANOVA`$Stratifier=="h"),all(independent$tables$`Simple effects`$Stratifier=="g"))
  p0 <- r0$tables$`Simple effects`;p0 <- p0[p0$Stratifier=="h",]
  stopifnot(eq(p0$Difference[p0$Level=="F"],p0$Difference[p0$Level=="M"]))
  rr <- go(anova_model="interaction",subgroup_method="separate")$tables$`Subgroup ANOVA`
  stopifnot(eq(rr$F[rr$Stratifier=="h" & rr$Level=="F"],anova(lm(y~g,z[z$h=="F",]))[1,"F value"]),
    !"Subgroup ANOVA" %in% names(go(subgroup="none")$tables),
    any(r1$teaching$Section=="Subgroup ANOVA"))
  ui <- as.character(BioStatLab:::mod_inference_ui("two","two_way"))
  stopifnot(all(vapply(c("two-anova_model","two-subgroup","two-subgroup_method"),function(k)grepl(paste0('id="',k,'"'),ui,fixed=TRUE),logical(1))))
})
cat("BioStatLab v0.4.3 two-way ANOVA checks passed.\n")

# v0.4.4: confusion matrix orientation, derived metrics, thresholds and exports.
local({
  update <- BioStatLab:::lab_update_classifier
  view <- BioStatLab:::lab_classification_display
  p <- data.frame(Row=1:10,Observed=c(1,1,1,1,1,0,0,0,0,0),Probability=c(.9,.8,.5,.4,.1,.7,.6,.3,.2,.1))
  raw <- list(tables=list(Predictions=p,Coefficients=data.frame(Beta=1)),plots=list())
  r <- update(raw,.5); a <- r$tables$Classification;m <- r$tables$`Confusion matrix`
  eq <- function(x,y)isTRUE(all.equal(as.numeric(x),as.numeric(y),tolerance=1e-10))
  stopifnot(eq(c(a$TP,a$FN,a$FP,a$TN),c(3,2,2,3)),eq(m[[2]],c(3,2,5)),eq(m[[3]],c(2,3,5)),eq(m$Total,c(5,5,10)),eq(a$Sensitivity,.6),eq(a$Specificity,.6),eq(a$PPV,.6),eq(a$NPV,.6),eq(a$F1,.6),eq(a$Accuracy,.6),eq(a$Error_rate,.4),eq(a$Balanced_accuracy,.6),eq(a$Youden_J,.2),eq(a$LR_positive,1.5),eq(a$LR_negative,2/3),eq(a$MCC,.2),eq(a$Kappa,.2),r$tables$Predictions$Predicted_class[3]==1L)
  stopifnot(nrow(view(a))==26L,eq(view(a)$Value[view(a)$Metric=="Sensitivity / Recall"],.6))
  low<-update(r,0);high<-update(r,1)
  stopifnot(low$tables$Classification$TP==5,low$tables$Classification$FP==5,is.na(low$tables$Classification$NPV),is.na(low$tables$Classification$MCC),is.na(high$tables$Classification$PPV),high$tables$Classification$TN==5,high$tables$Classification$FN==5,identical(a$AUC,low$tables$Classification$AUC),identical(r$tables$Coefficients,high$tables$Coefficients),identical(r$tables$Predictions$Probability,high$tables$Predictions$Probability),identical(r$tables$`ROC coordinates`,high$tables$`ROC coordinates`))
  perfect <- raw;perfect$tables$Predictions$Probability<-ifelse(p$Observed==1,.9,.1);a1<-update(perfect,.5)$tables$Classification
  stopifnot(is.infinite(a1$LR_positive),a1$LR_negative==0,a1$MCC==1,a1$Kappa==1)
  stopifnot(inherits(r$plots$`Confusion matrix heatmap`,"ggplot"),nrow(ggplot2::ggplot_build(r$plots$`Confusion matrix heatmap`)$data[[1]])==4L,
    BioStatLab:::lab_plot_sections("simple_logistic",r)[["Confusion matrix heatmap"]]=="Confusion matrix")
  for(method in c("simple_logistic","multiple_logistic")) {
    h<-as.character(BioStatLab:::lab_reg_ui("lr",method))
    stopifnot(grepl('id="lr-cut"',h,fixed=TRUE),grepl('id="lr-classifier_results"',h,fixed=TRUE))
  }
  # Full regression path uses a fitted model, then only threshold calculations.
  set.seed(44);d<-data.frame(pidnum=seq_len(150),x=rnorm(150),z=rnorm(150));d$event<-rbinom(nrow(d),1,plogis(.2+.8*d$x-.3*d$z))
  ty<-c(pidnum="id",x="continuous",z="continuous",event="category")
  s<-list(alpha=.05,x="x",y="event",positive="1",covariates="z",interaction="",x_transform="none",y_transform="none",degree=1L,references=list(),cut=.5)
  for(method in c("simple_logistic","multiple_logistic")){
    res<-analyse_trial(d,method,s,ty,"ACTG175");res2<-update(res,.8)
    stopifnot(length(res$tables)<=12L,identical(res$tables$Coefficients,res2$tables$Coefficients),eq(res$tables$`Confusion matrix`$Total[3],nrow(d)),res2$tables$Classification$TP<=res$tables$Classification$TP,eq(res$tables$Classification$AUC,res2$tables$Classification$AUC))
    inc<-c("Confusion matrix","Classification","ROC coordinates","Predictions","Calibration")
    id<-shiny::NS("test");u1<-as.character(BioStatLab:::lab_teach_results_ui(res,method,id,exclude=inc));u2<-as.character(BioStatLab:::lab_teach_results_ui(res,method,id,include=inc,header=FALSE));ix<-match("Confusion matrix",names(res$tables));needle<-paste0('id="test-tbl',ix,'"')
    stopifnot(!grepl(needle,u1,fixed=TRUE),grepl(needle,u2,fixed=TRUE))
  }
})
cat("BioStatLab v0.4.4 logistic classification checks passed.\n")

# v0.5.2: all analysis result tables use the no-search default.
for (wide in c(FALSE, TRUE)) {
  result_dt <- BioStatLab:::lab_dt(data.frame(Estimate=c(1,2)), wide=wide)
  browse_dt <- BioStatLab:::lab_dt(data.frame(Value=c(1,2)), wide=wide, searching=TRUE)
  stopifnot(identical(result_dt$x$options$searching,FALSE),
            !grepl("f",result_dt$x$options$dom,fixed=TRUE),
            identical(browse_dt$x$options$searching,TRUE),
            grepl("f",browse_dt$x$options$dom,fixed=TRUE))
}
stopifnot(identical(BioStatLab:::lab_home_catalog()$x$options$searching,TRUE))
cat("BioStatLab v0.5.2 result table options checks passed.\n")

# v0.7.10: Kruskal-Wallis posthoc label and final power tab.
stopifnot("Posthoc" %in% names(go("kruskal")$tables), !"Dunn" %in% names(go("kruskal")$tables))
ui_order <- as.character(BioStatLab:::app_ui())
stopifnot(regexpr('>Missing Data &amp; MI<', ui_order, fixed=TRUE)[1] > 0L, regexpr('>Sample size &amp; Power<', ui_order, fixed=TRUE)[1] > regexpr('>Missing Data &amp; MI<', ui_order, fixed=TRUE)[1])
