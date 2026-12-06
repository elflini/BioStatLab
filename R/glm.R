# Generalized linear model teaching engine. The existing logistic and OLS modules remain unchanged.
lab_glm_titles <- c(glm_gaussian="Gaussian GLM", glm_binomial="Binomial GLM", glm_count="Count Regression", glm_positive="Positive Continuous GLM")
lab_glm_families <- function(method) switch(method,
  glm_gaussian=c("Gaussian"="gaussian"),
  glm_binomial=c("Binomial"="binomial"),
  glm_count=c("Poisson"="poisson","Quasi-Poisson"="quasipoisson","Negative Binomial"="negative_binomial"),
  glm_positive=c("Gamma"="Gamma","Inverse Gaussian"="inverse.gaussian"),stop("Unknown GLM module"))
lab_glm_links <- function(family) switch(family,
  gaussian=c("Identity"="identity"), binomial=c("Logit"="logit","Probit"="probit","Complementary log-log"="cloglog"),
  poisson=c("Log"="log"),quasipoisson=c("Log"="log"),negative_binomial=c("Log"="log"),
  Gamma=c("Log"="log","Inverse"="inverse"),inverse.gaussian=c("Log"="log","Inverse squared"="1/mu^2"),stop("Unknown family"))
lab_glm_family <- function(family,link) switch(family,gaussian=stats::gaussian(link),binomial=stats::binomial(link),poisson=stats::poisson(link),quasipoisson=stats::quasipoisson(link),Gamma=stats::Gamma(link),inverse.gaussian=stats::inverse.gaussian(link),stop("Unsupported family"))
lab_glm_fit <- function(form,f,family,link,contr=NULL) {
  fit <- if(family=="negative_binomial") MASS::glm.nb(form,data=f,link=log,contrasts=contr) else stats::glm(form,data=f,family=lab_glm_family(family,link),contrasts=contr)
  if(family=="negative_binomial") {lab_require(is.finite(fit$theta) && fit$theta>0,"Negative binomial theta estimation failed.");if(length(fit$th.warn)) warning(paste("Theta estimation:",fit$th.warn),call.=FALSE)}
  lab_require(isTRUE(fit$converged),"Model did not converge. Review the link, data or covariates.")
  lab_require(fit$rank==ncol(stats::model.matrix(fit)) && stats::df.residual(fit)>0 && all(is.finite(stats::coef(fit))),"Singular model or insufficient residual degrees of freedom.")
  fit
}
lab_glm_analysis <- function(d,s,method,types) {
  family<-s$family;link<-s$link;alpha<-s$alpha
  lab_require(length(family)==1L && family %in% unname(lab_glm_families(method)),"Choose an available family.")
  lab_require(length(link)==1L && link %in% unname(lab_glm_links(family)),"Choose an available link function.")
  count<-method=="glm_count";bin<-family=="binomial";pos<-method=="glm_positive"
  lab_require(length(s$y)==1L && s$y %in% names(d),"Select an outcome.")
  vars<-unique(c(s$x,s$covariates));vars<-vars[!is.na(vars)&nzchar(vars)]
  lab_require(length(vars)>0 && all(vars %in% names(d)) && !s$y %in% vars,"Select predictors distinct from the outcome.")
  lab_require(all(types[vars] %in% c("continuous","category")),"ID variables cannot be predictors.")
  if(bin){raw<-lab_cat(d,s$y);lev<-unique(stats::na.omit(raw));lab_require(length(lev)==2L && length(s$positive)==1L && s$positive %in% lev,"Select a binary outcome and explicit event level.");y<-ifelse(is.na(raw),NA_real_,as.numeric(raw==s$positive))}else y<-lab_num(d,s$y)
  observed<-y[!is.na(y)];lab_require(length(observed)>0,"No observed outcome values.")
  if(count)lab_require(all(observed>=0 & observed==floor(observed)),"Count outcome must consist of nonnegative integers.")
  if(pos)lab_require(all(observed>0),"Gamma and inverse Gaussian outcomes must be strictly positive. Do not silently drop zeros or negatives.")
  f<-stats::setNames(data.frame(y,check.names=FALSE),s$y);map<-stats::setNames(vars,vars);refs<-rep("",length(vars));tr<-rep("none",length(vars))
  for(i in seq_along(vars)){
    v<-vars[i];k<-map[[v]]
    if(types[[v]]=="category") {f[[k]]<-factor(lab_cat(d,v));ref<-s$references[[v]];if(length(ref)&&nzchar(ref)){lab_require(ref %in% levels(f[[k]]),"Selected reference does not occur in this population.");f[[k]]<-stats::relevel(f[[k]],ref)};if(nlevels(f[[k]]))refs[i]<-levels(f[[k]])[1];tr[i]<-"factor"}
    else {t<-if(i==1L && length(s$x_transform))s$x_transform else "none";f[[k]]<-lab_transform(lab_num(d,v),t);tr[i]<-t}
  }
  offset<-count && length(s$exposure)==1L && nzchar(s$exposure)
  if(offset){lab_require(!s$exposure %in% c(s$y,vars),"Exposure must be different from outcome and covariates.");ex<-lab_num(d,s$exposure);lab_require(all(ex[!is.na(ex)]>0),"Exposure must be strictly positive.");f[[s$exposure]]<-ex}
  ok<-stats::complete.cases(f);f<-droplevels(f[ok,,drop=FALSE]);lab_require(nrow(f)>length(vars)+2,"Insufficient complete cases.")
  for(i in seq_along(vars))if(is.factor(f[[map[i]]])){lab_require(nlevels(f[[map[i]]])>=2,"A factor has fewer than two observed levels.");lab_require(refs[i] %in% levels(f[[map[i]]]),"Selected reference absent in complete cases.")}
  lab_require(length(unique(f[[s$y]]))>1L,"Outcome has no variation in complete cases.")
  main<-unname(map);k<-main[1];inter<-if(length(s$interaction)==1L && s$interaction %in% vars[-1])paste0(lab_model_term(k),":",lab_model_term(s$interaction))else character()
  offset_term<-if(offset)paste0("offset(log(",lab_model_term(s$exposure),"))")else character();rhs<-c(lab_model_term(main),inter,offset_term);form<-stats::reformulate(rhs,lab_model_term(s$y));nullform<-stats::reformulate(if(offset)offset_term else "1",lab_model_term(s$y))
  fac<-main[vapply(f[main],is.factor,logical(1))];contr<-if(length(fac))stats::setNames(as.list(rep("contr.treatment",length(fac))),fac)else NULL
  fit<-lab_glm_fit(form,f,family,link,contr);null<-lab_glm_fit(nullform,f,family,link)
  sm<-summary(fit);a<-sm$coefficients;fixed<-family %in% c("poisson","binomial","negative_binomial");crit<-if(fixed)stats::qnorm(1-alpha/2)else stats::qt(1-alpha/2,stats::df.residual(fit))
  lo<-a[,1]-crit*a[,2];hi<-a[,1]+crit*a[,2];coef<-data.frame(Term=rownames(a),Beta=a[,1],SE=a[,2],Statistic=a[,3],p_value=a[,4],CI_lower=lo,CI_upper=hi,row.names=NULL)
  exp_label<-if(link=="logit")"OR"else if(count && link=="log")if(offset)"IRR"else "Mean_count_ratio" else if(link=="log")"Mean_ratio"else ""
  if(nzchar(exp_label)){coef[[exp_label]]<-exp(coef$Beta);coef[[paste0(exp_label,"_lower")]]<-exp(lo);coef[[paste0(exp_label,"_upper")]]<-exp(hi)}
  pear<-stats::residuals(fit,type="pearson");devr<-stats::residuals(fit,type="deviance");rdf<-stats::df.residual(fit);phi<-sum(pear^2)/rdf;quasi<-family=="quasipoisson"
  ll<-if(quasi)NA_real_ else as.numeric(stats::logLik(fit));df<-fit$rank-null$rank
  stat<-if(fixed)if(family=="negative_binomial")2*(ll-as.numeric(stats::logLik(null)))else stats::deviance(null)-stats::deviance(fit) else (stats::deviance(null)-stats::deviance(fit))/df/sm$dispersion
  stat<-max(0,stat);pval<-if(fixed)stats::pchisq(stat,df,lower.tail=FALSE)else stats::pf(stat,df,rdf,lower.tail=FALSE)
  tabs<-list(Coefficients=coef,`Variable coding`=data.frame(Model_variable=main,Original_variable=vars,Transformation=tr,Reference=refs),Fit=data.frame(Family=family,Link=link,N=nrow(f),Excluded=nrow(d)-nrow(f),Residual_df=rdf,Deviance=stats::deviance(fit),Null_deviance=stats::deviance(null),Pearson_chisq=sum(pear^2),Pearson_dispersion=phi,Deviance_per_df=stats::deviance(fit)/rdf,Estimated_dispersion=sm$dispersion,Theta=if(family=="negative_binomial")fit$theta else NA_real_,LogLik=ll,AIC=if(quasi)NA_real_ else stats::AIC(fit),BIC=if(quasi)NA_real_ else stats::BIC(fit),Converged=fit$converged),`Overall model test`=data.frame(Test=if(fixed)"Likelihood ratio (chi-square)"else "F (dispersion adjusted; approximate except Gaussian)",Statistic=stat,df=df,df2=if(fixed)NA_real_ else rdf,p_value=pval))
  # Diagnose the Poisson baseline on the identical complete-case design.
  poisson_base<-NULL
  if(count){
    poisson_base<-tryCatch(if(family=="poisson")fit else lab_glm_fit(form,f,"poisson","log",contr),error=function(e)e)
    if(inherits(poisson_base,"error")){
      tabs$`Overdispersion diagnostics`<-data.frame(Model="Poisson",Pearson_chisq=NA_real_,Residual_df=NA_real_,Pearson_dispersion=NA_real_,Residual_deviance=NA_real_,Deviance_per_df=NA_real_,Status=conditionMessage(poisson_base))
    }else{
      m<-poisson_base; mu<-as.numeric(stats::fitted(m)); yy<-as.numeric(f[[s$y]]); dfp<-stats::df.residual(m); xp<-sum(stats::residuals(m,type="pearson")^2); dv<-stats::deviance(m)
      tabs$`Overdispersion diagnostics`<-data.frame(Model="Poisson",Pearson_chisq=xp,Residual_df=dfp,Pearson_dispersion=xp/dfp,Residual_deviance=dv,Deviance_per_df=dv/dfp,Status="Fitted")
      # Cameron-Trivedi auxiliary regression, NB2 alternative: Var(Y)=mu+a*mu^2.
      ct<-tryCatch({a<-summary(stats::lm(I(((yy-mu)^2-yy)/mu)~0+mu))$coefficients; c(estimate=a[1,1],se=a[1,2],z=a[1,3])},error=function(e)c(estimate=NA_real_,se=NA_real_,z=NA_real_))
      tabs$`Overdispersion tests`<-data.frame(Test=c("Pearson chi-square (approximate)","Cameron-Trivedi (NB2, one-sided)"),Statistic=c(xp,ct[3]),df=c(dfp,NA_real_),Dispersion_alpha=c(NA_real_,ct[1]),SE=c(NA_real_,ct[2]),p_value=c(stats::pchisq(xp,dfp,lower.tail=FALSE),stats::pnorm(ct[3],lower.tail=FALSE)),row.names=NULL)
    }
  }
  # Common count models use exactly the same response, rows and offset.
  if(count && isTRUE(s$compare)){
    fams<-c("poisson","quasipoisson","negative_binomial")
    tabs$`Count model comparison`<-do.call(rbind,lapply(fams,function(fam){tryCatch({m<-if(fam==family)fit else if(fam=="poisson"&&!inherits(poisson_base,"error"))poisson_base else lab_glm_fit(form,f,fam,"log",contr);q<-sum(stats::residuals(m,type="pearson")^2)/stats::df.residual(m);data.frame(Family=fam,N=stats::nobs(m),Pearson_dispersion=q,Theta=if(fam=="negative_binomial")m$theta else NA_real_,AIC=if(fam=="quasipoisson")NA_real_ else stats::AIC(m),BIC=if(fam=="quasipoisson")NA_real_ else stats::BIC(m),Status="Fitted")},error=function(e)data.frame(Family=fam,N=nrow(f),Pearson_dispersion=NA_real_,Theta=NA_real_,AIC=NA_real_,BIC=NA_real_,Status=conditionMessage(e)))}))
  }
  # Response-scale predictions of the conditional mean, with link-scale Wald CI.
  nd<-f[1,,drop=FALSE];for(v in main)nd[[v]]<-if(is.factor(f[[v]]))factor(levels(f[[v]])[1],levels=levels(f[[v]]))else stats::median(f[[v]])
  if(offset)nd[[s$exposure]]<-1
  grid<-if(is.factor(f[[k]]))levels(f[[k]])else seq(min(f[[k]]),max(f[[k]]),length.out=100)
  iv<-if(length(inter))map[[s$interaction]]else NULL
  ivals<-if(is.null(iv))list(NULL)else if(is.factor(f[[iv]]))as.list(levels(f[[iv]]))else as.list(unique(as.numeric(stats::quantile(f[[iv]],c(.25,.5,.75)))))
  meta<-lab_reg_profile_meta(fit,f,main,k,alpha,bin,s$y,"none",refs,tr,exposure=if(offset)s$exposure else NULL)
  pr<-do.call(rbind,lapply(ivals,function(v){z<-nd[rep(1,length(grid)),,drop=FALSE];z[[k]]<-if(is.factor(f[[k]]))factor(grid,levels=levels(f[[k]]))else grid;if(length(v))z[[iv]]<-if(is.factor(f[[iv]]))factor(v,levels=levels(f[[iv]]))else v;cbind(data.frame(X=grid,Profile=if(length(v))as.character(v)else "Reference profile"),lab_prediction_interval(meta,z))}))
  tabs$`Prediction profile`<-nd[c(main,if(offset)s$exposure)];tabs$`Conditional predictions`<-pr
  fitted<-as.numeric(stats::fitted(fit));dg<-data.frame(Row=which(ok),Observed=f[[s$y]],Fitted=fitted,Pearson=as.numeric(pear),Deviance=as.numeric(devr),Leverage=as.numeric(stats::hatvalues(fit)),Cook=as.numeric(stats::cooks.distance(fit)))
  if(offset)dg$Exposure<-f[[s$exposure]];tabs$`Observation diagnostics`<-dg
  p<-ggplot2::ggplot(pr,ggplot2::aes(X,Fit,colour=Profile,group=Profile));if(is.factor(f[[k]]))p<-p+ggplot2::geom_pointrange(ggplot2::aes(ymin=Lower,ymax=Upper),position=ggplot2::position_dodge(.4),na.rm=TRUE)else p<-p+ggplot2::geom_ribbon(ggplot2::aes(ymin=Lower,ymax=Upper,fill=Profile),alpha=.18,colour=NA,na.rm=TRUE)+ggplot2::geom_line(linewidth=1,na.rm=TRUE)
  cook_ref<-4/stats::df.residual(fit);cook_flag<-dg[is.finite(dg$Cook)&dg$Cook>cook_ref,,drop=FALSE];plots<-list(`Conditional mean`=p+ggplot2::labs(x=paste(s$x,tr[1]),y=if(offset)"Mean count per unit exposure"else if(bin)"Probability"else "Expected response",subtitle="Other covariates fixed at medians/reference levels; mean CI")+ggplot2::theme_minimal(),`Observed vs fitted`=ggplot2::ggplot(dg,ggplot2::aes(Fitted,Observed))+ggplot2::geom_point(colour="#477EA5",alpha=.5)+ggplot2::geom_abline(slope=1,intercept=0,linetype=2)+ggplot2::theme_minimal(),`Pearson residuals`=ggplot2::ggplot(dg,ggplot2::aes(Fitted,Pearson))+ggplot2::geom_point(colour="#477EA5",alpha=.5)+ggplot2::geom_hline(yintercept=0,linetype=2)+ggplot2::theme_minimal(),`Deviance residuals`=ggplot2::ggplot(dg,ggplot2::aes(Fitted,Deviance))+ggplot2::geom_point(colour="#477EA5",alpha=.5)+ggplot2::geom_hline(yintercept=0,linetype=2)+ggplot2::theme_minimal(),`Cook distance`=ggplot2::ggplot(dg,ggplot2::aes(Row,Cook))+ggplot2::geom_segment(ggplot2::aes(xend=Row,y=0,yend=Cook),colour="#477EA5",na.rm=TRUE)+ggplot2::geom_hline(yintercept=cook_ref,linetype="dashed",colour="#31475E",linewidth=.8)+ggplot2::geom_text(data=cook_flag,ggplot2::aes(label=Row),vjust=-0.4,size=3.5,colour="#8C3B2A",check_overlap=TRUE,inherit.aes=TRUE)+ggplot2::annotate("text",x=max(dg$Row,na.rm=TRUE),y=cook_ref,label=sprintf("Reference = 4/(n-p-1) = %.3f",cook_ref),hjust=1,vjust=-0.5,colour="#31475E",size=4)+ggplot2::theme_minimal())
  if(bin){pred<-data.frame(Row=dg$Row,Observed=dg$Observed,Probability=dg$Fitted);tabs$Predictions<-pred;c0<-lab_classifier(pred,.5);tabs$Classification<-c0$table;tabs$`ROC coordinates`<-c0$roc;plots$ROC<-c0$plot}
  note<-paste0("Complete cases: ",nrow(f)," / ",nrow(d),". Model: ",paste(deparse(form),collapse=""),"; Y = ",s$y,"; ",family," / ",link,". See Variable coding. ",if(bin)paste0("Event = ",s$positive,"; ROC/classification at threshold .5 are apparent in-sample performance. ")else "",if(offset)paste0("Offset = log(",s$exposure,"); conditional mean per one exposure unit. ")else if(count)"Equal exposure is assumed; counts, not rates. "else "",if(count)"Pearson dispersion above one may indicate overdispersion, not proof. Quasi-Poisson has no likelihood/AIC/BIC; NB estimates theta, Var(Y)=mu+mu^2/theta. "else "",if(pos)"Positive outcomes only; for inverse links invalid prediction intervals are shown as missing. Gamma/IG information criteria and F tests use R dispersion approximations. "else "",if(nzchar(exp_label))paste0("exp(beta) is ",exp_label," for non-intercept terms without interactions; with interactions it is conditional on the other interacting variable's zero/reference value. ")else "Coefficients are on the link scale. ","Wald mean CI, not an individual prediction interval. GLM residuals need not be normal. Independent observations only; not causal treatment-effect inference.")
  out<-lab_result(tabs,plots,note)
  out$extras<-list(profile=meta)
  out
}
