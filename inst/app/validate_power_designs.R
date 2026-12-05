library(BioStatLab)
# Every design is evaluable at default inputs and satisfies its integer threshold.
for (m in names(BioStatLab:::lab_power_specs)) {
  s<-BioStatLab:::lab_power_prepare(list(method=m,dropout=.1))
  r<-power_trial(s);a<-r$tables$Design;n<-a$Required_N;b<-BioStatLab:::lab_power_block(s)
  stopifnot(is.finite(n),n%%b==0,a$Recruit_N>=n,length(r$plots)==2L)
  if(BioStatLab:::lab_power_specs[[m]]$kind=="power") {
    stopifnot(a$Achieved_power>=s$target)
    if(n-b>=BioStatLab:::lab_power_min(s))stopifnot(BioStatLab:::lab_power_value(n-b,s)<s$target)
  } else {
    stopifnot(a$Achieved_half_width<=s$margin)
    if(n-b>=BioStatLab:::lab_power_min(s))stopifnot(BioStatLab:::lab_precision_width(n-b,s)>s$margin)
  }
}
N<-function(...)power_trial(list(...))$tables$Design$Required_N
stopifnot(N(method="two_t",effect=.5)==128L)
stopifnot(N(method="paired_t",effect=.5)==34L)
stopifnot(N(method="precision_prop",p1=.5,margin=.05)==385L)
stopifnot(N(method="ancova",effect=.5,r2_outcome=.5)<N(method="two_t",effect=.5))
stopifnot(N(method="negbin",theta=1)>N(method="poisson"))
stopifnot(N(method="mi",fmi=.5)>N(method="mi",fmi=0))
stopifnot(N(method="lmm",rho=.8)>N(method="lmm",rho=.1))
stopifnot(N(method="cox",event_fraction=.25)>N(method="cox",event_fraction=.5))
stopifnot(N(method="factorial",levels_a=2,levels_b=3)%%6==0)
stopifnot(inherits(try(power_trial(list(method="mc",p1=.7,p2=.6)),silent=TRUE),"try-error"))
stopifnot(inherits(try(power_trial(list(method="factorial",levels_a=1)),silent=TRUE),"try-error"))
stopifnot(inherits(try(power_trial(list(method="cox",hr=1)),silent=TRUE),"try-error"))
ui<-paste(as.character(BioStatLab:::lab_power_ui("precision_design","Precision-based sample size","precision")),as.character(BioStatLab:::lab_power_ui("sample_size","Required sample size")))
stopifnot(grepl("precision_design-method",ui,fixed=TRUE),grepl("value=\"glmm\"",ui,fixed=TRUE),grepl("value=\"finegray\"",ui,fixed=TRUE))
cat("All registered design power/precision checks passed.\n")
