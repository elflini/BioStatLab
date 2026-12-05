# Run with BioStatLab installed and its dependencies available.
library(BioStatLab)
set.seed(20261205)
n<-400L
x<-runif(n,1,5);y<-rnorm(n);g<-factor(rep(c("A","B"),length.out=n));exposure<-runif(n,.5,3)
eta<-.3+.2*x+.4*(g=="B")+.2*y
D<-data.frame(x=x,y=y,g=g,exposure=exposure,normal=2+eta+rnorm(n),binary=rbinom(n,1,plogis(eta)),count=rnbinom(n,mu=exp(eta)*exposure,size=2),positive=rgamma(n,shape=8,scale=exp(eta)/8))
types<-c(x="continuous",y="continuous",g="category",exposure="continuous",normal="continuous",binary="category",count="continuous",positive="continuous")
s<-list(alpha=.05,x="x",y="normal",positive="1",covariates=c("y","g"),interaction="g",x_transform="none",y_transform="none",degree=1L,references=list(g="A"),cut=.5,exposure="",compare=FALSE,family="gaussian",link="identity")
check<-function(method,settings,ref,vals,focal="x"){
  r<-analyse_trial(D,method,settings,types,"ACTG175");m<-r$extras$profile
  stopifnot(identical(unname(m$vars),names(vals)),all(names(vals)%in%m$vars),all(names(vals)[!names(vals)%in%settings$exposure]%in%r$tables$`Variable coding`$Original_variable),isTRUE(all.equal(unname(r$tables$Coefficients$Beta),unname(coef(ref)),tolerance=1e-7)))
  p<-BioStatLab:::lab_reg_profile_predict(m,vals,focal)
  nd<-as.data.frame(vals);nd$g<-if("g"%in%names(vals))factor(vals$g,levels=levels(D$g))else NULL
  expected<-if(inherits(ref,"glm"))as.numeric(predict(ref,nd,type="response"))else as.numeric(predict(ref,nd))
  stopifnot(isTRUE(all.equal(p$prediction$Fit,expected,tolerance=1e-7)),p$prediction$Lower<=p$prediction$Fit,p$prediction$Upper>=p$prediction$Fit,identical(p$focal,focal),all(paste0("Input: ",names(vals))%in%names(p$export)),identical(p$profile$Variable,names(vals)))
  invisible(ggplot2::ggplot_build(p$plot));r
}
vals<-list(x=2.5,y=.4,g="B")
check("multiple_linear",s,lm(normal~x+y+g+x:g,D),vals,"g")
check("simple_linear",s,lm(normal~x,D),list(x=2.5))
check("polynomial",utils::modifyList(s,list(degree=2L)),lm(normal~x+I(x^2),D),list(x=2.5))
ss<-utils::modifyList(s,list(y="binary"));r<-check("multiple_logistic",ss,glm(binary~x+y+g+x:g,data=D,family=binomial()),vals,"y")
check("simple_logistic",ss,glm(binary~x,data=D,family=binomial()),list(x=2.5))
r2<-BioStatLab:::lab_update_classifier(r,.9);stopifnot(identical(r$extras$profile,r2$extras$profile),identical(r$tables$Classification$AUC,r2$tables$Classification$AUC))
check("glm_gaussian",s,glm(normal~x+y+g+x:g,data=D,family=gaussian()),vals)
for(link in c("logit","probit","cloglog"))check("glm_binomial",utils::modifyList(ss,list(family="binomial",link=link)),glm(binary~x+y+g+x:g,data=D,family=binomial(link)),vals)
for(fam in c("poisson","quasipoisson","negative_binomial")){
  st<-utils::modifyList(s,list(y="count",family=fam,link="log",exposure="exposure"))
  ref<-if(fam=="negative_binomial")MASS::glm.nb(count~x+y+g+x:g+offset(log(exposure)),data=D)else glm(count~x+y+g+x:g+offset(log(exposure)),data=D,family=if(fam=="poisson")poisson()else quasipoisson())
  r<-check("glm_count",st,ref,c(vals,list(exposure=2)),"exposure");m<-r$extras$profile
  p1<-BioStatLab:::lab_reg_profile_predict(m,c(vals,list(exposure=1)));p2<-BioStatLab:::lab_reg_profile_predict(m,c(vals,list(exposure=2)));stopifnot(isTRUE(all.equal(p2$prediction$Fit,2*p1$prediction$Fit,tolerance=1e-9)))
}
for(fam in c("Gamma","inverse.gaussian")){
  st<-utils::modifyList(s,list(y="positive",family=fam,link="log",interaction=""));ref<-glm(positive~x+y+g,data=D,family=if(fam=="Gamma")Gamma("log")else inverse.gaussian("log"));check("glm_positive",st,ref,vals)
}
# Transformed predictor uses the fitted scale; original name remains intact.
st<-utils::modifyList(s,list(x_transform="log",covariates=character(),interaction=""))
r<-analyse_trial(D,"simple_linear",st,types,"ACTG175");p<-BioStatLab:::lab_reg_profile_predict(r$extras$profile,list(x=log(2.5)));stopifnot(abs(p$prediction$Fit-predict(lm(normal~log(x),D),newdata=data.frame(x=2.5)))<1e-8)
# Guard the inverse-link interval even if prediction outside the domain is requested.
fit<-glm(positive~1,data=D,family=Gamma("inverse"));m<-list(fit=fit,alpha=.05);p<-BioStatLab:::lab_prediction_interval(m,D[1,]);stopifnot(is.finite(p$Fit),p$Lower<=p$Upper)
cat("Shared prediction checks passed; verify sliders and export in a running Shiny session.\n")
