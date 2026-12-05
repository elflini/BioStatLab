# Compare fitted regression and teaching metadata with base R.
library(BioStatLab)
set.seed(17)
n<-150L
D<-data.frame(albumin=runif(n,2,5),age=runif(n,30,80),edema=factor(rep(c("0","0.5","1"),length.out=n)),protime=runif(n,9,15))
D$bili<-exp(1-.7*D$albumin+.03*D$age+.4*(D$edema=="1")+.02*D$albumin*D$age+rnorm(n,sd=.4))
D$event<-rbinom(n,1,plogis(-1+.2*D$albumin+.01*D$age))
types<-setNames(rep("continuous",ncol(D)),names(D));types[c("edema","event")]<-"category"
s<-list(alpha=.05,x="albumin",y="bili",positive="1",covariates=c("age","edema","protime"),interaction="age",x_transform="none",y_transform="log",degree=1L,references=list(edema="0"),cut=.5)
r<-BioStatLab:::lab_regression(D,s,"multiple_linear",types)
e<-r$extras$fitted_explanation;ref<-lm(log(bili)~albumin+age+edema+protime+albumin:age,D)
stopifnot(isTRUE(all.equal(unname(coef(ref)),e$table$Beta)),e$scale=="log(bili)",r$tables$`Variable coding`$Transformation[1]=="log",any(grepl("albumin:age",e$table$Term,fixed=TRUE)),grepl("log",e$tex,fixed=TRUE),any(grepl("기준: 0",e$table$Interpretation,fixed=TRUE)))
s$interaction<-"";s$y_transform<-"none";r<-BioStatLab:::lab_regression(D,s,"multiple_linear",types);stopifnot(!any(grepl(":",r$tables$Coefficients$Term,fixed=TRUE)),r$extras$fitted_explanation$scale=="bili")
s$degree<-2L;s$x_transform<-"log";r<-BioStatLab:::lab_regression(D,s,"polynomial",types);stopifnot(any(grepl("^2",r$extras$fitted_explanation$table$Model_term,fixed=TRUE)))
s$degree<-1L;s$y<-"event";s$x_transform<-"none";s$interaction<-"edema";r<-BioStatLab:::lab_regression(D,s,"multiple_logistic",types);stopifnot(grepl("log odds",r$extras$fitted_explanation$scale),any(grepl("오즈비",r$extras$fitted_explanation$table$Interpretation,fixed=TRUE)))
cat("Regression fitted equation checks passed.\n")
