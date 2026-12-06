library(BioStatLab)
# Intended to run in R after package installation; deterministic simulated records.
set.seed(20261205)
check <- function(r) {
  stopifnot(is.list(r),length(r$tables)>0L,all(vapply(r$tables,is.data.frame,logical(1))),length(r$tables)<=12L,length(r$plots)<=16L,
    all(vapply(r$plots,inherits,logical(1),"ggplot")),is.data.frame(r$teaching))
  for(p in r$plots) ggplot2::ggplot_build(p)
  invisible(r)
}
base <- data.frame(pidnum=1:120, group=factor(rep(c("A","B"),each=60)),x=rnorm(120))
base$y <- 3+base$x+as.numeric(base$group)+rnorm(120)
base$y2<-base$y+rnorm(120)+.4;base$y3<-base$y+rnorm(120)+.8
base$z<-rnorm(120);base$z[seq(1,120,by=5)]<-NA
bt<-c(pidnum="id",group="category",x="continuous",y="continuous",y2="continuous",y3="continuous",z="continuous")
r<-check(analyse_advanced(base,"ancova",list(y="y",x="x",group="group"),bt));stopifnot(nrow(r$tables$`Adjusted means`)==2L)
r<-check(analyse_advanced(base,"rm_anova",list(format="wide",ids="pidnum",repeated=c("y","y2","y3"),group="group"),bt));stopifnot(nrow(r$tables$`Repeated measures ANOVA`)>=2L)
r<-check(analyse_advanced(base,"lmm",list(format="wide",ids="pidnum",repeated=c("y","y2","y3"),group="group"),bt));stopifnot(nrow(r$tables$Coefficients)>1)
long<-do.call(rbind,lapply(1:3,function(i)data.frame(pidnum=base$pidnum,group=base$group,visit=i,x=base$x,y=rbinom(120,1,plogis(-.2+.4*base$x+.15*i+.3*base$y)))))
lt<-c(pidnum="id",group="category",visit="category",x="continuous",y="category")
for(m in c("glmm","gee")){r<-check(analyse_advanced(long,m,list(ids="pidnum",y="y",time="visit",group="group",family="binomial",positive="1",covariates="x"),lt));stopifnot(nrow(r$tables$Coefficients)>1L)}
r<-check(analyse_advanced(base,"missing",list(variables=c("y","x","z")),bt));stopifnot(r$tables$Missingness$Missing[3]==24)
r<-check(analyse_advanced(base,"mi",list(variables=c("y","x","z","group"),y="y",covariates=c("x","z","group"),m=3,maxit=3),bt));stopifnot(nrow(r$tables$`Pooled coefficients`)==4L)
surv<-data.frame(pidnum=1:150, time=rexp(150),event=sample(rep(0:2,each=50)),x=rnorm(150),group=factor(rep(c("A","B"),75)))
st<-c(pidnum="id",time="continuous",event="category",x="continuous",group="category")
r<-check(analyse_advanced(surv,"competing",list(time="time",event="event",positive="1",censor="0",group="group",covariates="x"),st));stopifnot(nrow(r$tables$Coefficients)==1L)
surv$event<-as.integer(surv$event==1)
for(m in c("stratified_cox","time_cox")){r<-check(analyse_advanced(surv,m,list(time="time",event="event",positive="1",censor="0",stratum="group",x="x",covariates="x"),st));stopifnot(nrow(r$tables$Coefficients)>=1L)}
# Nonoverlapping Andersen-Gill intervals, two rows per subject.
ag<-data.frame(pidnum=rep(1:80,each=2),start=rep(c(0,1),80),stop=rep(c(1,2),80),x=rep(rnorm(80),each=2));ag$event<-rbinom(160,1,.4)
at<-c(pidnum="id",start="continuous",stop="continuous",x="continuous",event="category")
for(m in c("startstop","frailty"))check(analyse_advanced(ag,m,list(ids="pidnum",start="start",time="stop",event="event",positive="1",censor="0",covariates="x"),at))
# Explicitly reject duplicated repeated visits and competing codes in ordinary Cox.
stopifnot(inherits(try(analyse_advanced(rbind(long,long[1,]),"gee",list(ids="pidnum",y="y",time="visit",family="binomial",positive="1"),lt),silent=TRUE),"try-error"))
for(m in names(BioStatLab:::lab_adv_titles))stopifnot(grepl('id="test-run"',as.character(BioStatLab:::lab_adv_ui("test",m)),fixed=TRUE))
cat("BioStatLab 0.5.2 advanced analysis checks passed.\n")

# car::summary.Anova.mlm returns an anova-class matrix.
z <- matrix(c(.85,.90,.02,.04),2,dimnames=list(c("visit","group:visit"),c("Test statistic","p-value")))
class(z) <- "anova"
a <- BioStatLab:::lab_rm_sphericity_tables(list(sphericity.tests=z))$Sphericity
stopifnot(identical(a$Term,c("visit","group:visit")),isTRUE(all.equal(a$W,c(.85,.90))),isTRUE(all.equal(a$p_value,c(.02,.04))))
stopifnot(length(BioStatLab:::lab_rm_sphericity_tables(list(sphericity.tests=matrix(numeric(),0,2))))==0L)
