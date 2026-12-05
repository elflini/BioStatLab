lab_reg_methods<-c("correlation","simple_linear","multiple_linear","polynomial","simple_logistic","multiple_logistic")
lab_transform<-function(x,kind){z<-switch(kind,none=x,log=suppressWarnings(log(x)),sqrt=suppressWarnings(sqrt(x)),log1p=suppressWarnings(log1p(x)),stop("Unknown transformation"));z[!is.finite(z)]<-NA_real_;z}
lab_reg_coef<-function(f,alpha,logistic=FALSE){a<-summary(f)$coefficients;crit<-if(logistic)stats::qnorm(1-alpha/2)else stats::qt(1-alpha/2,stats::df.residual(f));lo<-a[,1]-crit*a[,2];hi<-a[,1]+crit*a[,2];z<-data.frame(Term=rownames(a),Beta=a[,1],SE=a[,2],Statistic=a[,3],p_value=a[,4],CI_lower=lo,CI_upper=hi,row.names=NULL);if(logistic){z$OR<-exp(z$Beta);z$OR_lower<-exp(lo);z$OR_upper<-exp(hi)};z}
lab_reg_fit_table<-function(f){s<-summary(f);data.frame(N=stats::nobs(f),R_squared=s$r.squared,Adjusted_R_squared=s$adj.r.squared,SSE=sum(stats::residuals(f)^2),RMSE=sqrt(mean(stats::residuals(f)^2)),Residual_SE=s$sigma,AIC=stats::AIC(f),BIC=stats::BIC(f))}

# Classical overall and partial F tests for unweighted OLS with an intercept.
# Work on the already fitted complete-case design, including the exact factor
# contrasts and transformed columns. No formula re-evaluation or new NA filter.
lab_reg_overall_anova <- function(fit) {
  y <- stats::model.response(stats::model.frame(fit))
  e <- stats::residuals(fit); fitted <- stats::fitted(fit)
  n <- length(y); df_model <- fit$rank-1L; df_error <- stats::df.residual(fit)
  sse <- sum(e^2); ssr <- sum((fitted-mean(y))^2); sst <- sum((y-mean(y))^2)
  mse <- sse/df_error; msr <- ssr/df_model
  F <- if(is.finite(mse)&&mse>0&&df_model>0)msr/mse else NA_real_
  data.frame(Source=c("Regression (Model)","Residuals (Error)","Total"),
    df=c(df_model,df_error,n-1L),SS=c(ssr,sse,sst),MS=c(msr,mse,NA_real_),
    F=c(F,NA_real_,NA_real_),p_value=c(stats::pf(F,df_model,df_error,lower.tail=FALSE),NA_real_,NA_real_),
    stringsAsFactors=FALSE)
}
lab_reg_partial_f <- function(fit, focal_term=NULL, polynomial_terms=character()) {
  mm <- stats::model.matrix(fit); y <- stats::model.response(stats::model.frame(fit))
  tt <- stats::terms(fit); labels <- attr(tt,"term.labels"); assign <- attr(mm,"assign")
  # drop.scope protects main effects involved in interactions. Explicitly
  # protect lower-order raw powers too, since I(x^2) is a separate R term.
  eligible <- stats::drop.scope(tt)
  if(length(polynomial_terms))eligible <- setdiff(eligible,c(focal_term,utils::head(polynomial_terms,-1L)))
  sse_full <- sum(stats::residuals(fit)^2); df2 <- stats::df.residual(fit); mse <- sse_full/df2
  rows <- lapply(seq_along(labels),function(i){
    term <- labels[i]
    if(!term %in% eligible)return(data.frame(Term=term,df1=NA_integer_,df2=df2,SS=NA_real_,SSE_reduced=NA_real_,SSE_full=sse_full,F=NA_real_,p_value=NA_real_,Status="Retained (hierarchy)",stringsAsFactors=FALSE))
    reduced <- stats::lm.fit(mm[,assign!=i,drop=FALSE],y)
    df1 <- fit$rank-reduced$rank; sse_reduced <- sum(reduced$residuals^2)
    ss <- max(0,sse_reduced-sse_full)
    F <- if(df1>0&&is.finite(mse)&&mse>0)(ss/df1)/mse else NA_real_
    data.frame(Term=term,df1=df1,df2=df2,SS=ss,SSE_reduced=sse_reduced,SSE_full=sse_full,F=F,
      p_value=if(df1>0)stats::pf(F,df1,df2,lower.tail=FALSE)else NA_real_,Status=if(is.finite(F))"Tested"else "Unavailable",stringsAsFactors=FALSE)
  })
  do.call(rbind,rows)
}
lab_classifier <- function(pred,cut) {
  p<-pred$Probability;y<-pred$Observed;cl<-as.integer(p>=cut);tp<-sum(cl==1&y==1);fp<-sum(cl==1&y==0);tn<-sum(cl==0&y==0);fn<-sum(cl==0&y==1);ratio<-function(a,b)if(b>0)a/b else NA_real_
  se<-ratio(tp,tp+fn);sp<-ratio(tn,tn+fp);auc<-(sum(rank(p)[y==1])-sum(y==1)*(sum(y==1)+1)/2)/(sum(y==1)*sum(y==0));ord<-order(p,decreasing=TRUE);pp<-p[ord];yy<-y[ord];last<-!duplicated(pp,fromLast=TRUE);roc<-data.frame(FPR=c(0,cumsum(1-yy)[last]/sum(y==0)),TPR=c(0,cumsum(yy)[last]/sum(y==1)))
  tab<-data.frame(Threshold=cut,TP=tp,FP=fp,TN=tn,FN=fn,Sensitivity=se,Specificity=sp,PPV=ratio(tp,tp+fp),NPV=ratio(tn,tn+fn),Accuracy=(tp+tn)/length(y),F1=ratio(2*tp,2*tp+fp+fn),AUC=auc)
  plot<-ggplot2::ggplot(roc,ggplot2::aes(FPR,TPR))+ggplot2::geom_abline(linetype=2,colour="grey60")+ggplot2::geom_step(colour="#477EA5",linewidth=1)+ggplot2::geom_point(data=data.frame(FPR=1-sp,TPR=se),colour="#31475E",size=3)+ggplot2::coord_equal()+ggplot2::theme_minimal()+ggplot2::labs(x="1 - Specificity",y="Sensitivity",subtitle=paste("Apparent AUC",round(auc,4),"· threshold",round(cut,2)))
  list(table=tab,roc=roc,plot=plot)
}
# Logistic-specific classification results; keep the legacy Classification
# fields (including AUC) for callers, and add the matrix and derived measures.
lab_update_classifier <- function(r,cut) {
  pred<-r$tables$Predictions
  lab_require(length(cut)==1L&&is.finite(cut)&&cut>=0&&cut<=1,"Threshold must be between 0 and 1.")
  lab_require(nrow(pred)>0&&all(is.finite(pred$Probability))&&all(pred$Probability>=0&pred$Probability<=1)&&all(pred$Observed %in% c(0,1))&&length(unique(pred$Observed))==2L,"Both binary outcomes and finite probabilities are required.")
  z<-lab_classifier(pred,cut);a<-z$table
  tp<-as.numeric(a$TP);fp<-as.numeric(a$FP);tn<-as.numeric(a$TN);fn<-as.numeric(a$FN);n<-tp+fp+tn+fn
  ratio<-function(x,y)if(y>0)x/y else NA_real_
  lr<-function(x,y)if(y>0)x/y else if(x>0)Inf else NA_real_
  se<-a$Sensitivity;sp<-a$Specificity;pe<-((tp+fn)*(tp+fp)+(tn+fp)*(tn+fn))/n^2
  a$N<-n;a$Prevalence<-ratio(tp+fn,n);a$Predicted_positive_rate<-ratio(tp+fp,n)
  a$FPR<-ratio(fp,fp+tn);a$FNR<-ratio(fn,fn+tp)
  a$FDR<-ratio(fp,tp+fp);a$FOR<-ratio(fn,tn+fn)
  a$Error_rate<-ratio(fp+fn,n);a$Balanced_accuracy<-(se+sp)/2;a$Youden_J<-se+sp-1
  a$LR_positive<-lr(se,1-sp);a$LR_negative<-lr(1-se,sp)
  a$MCC<-ratio(tp*tn-fp*fn,sqrt((tp+fp)*(tp+fn)*(tn+fp)*(tn+fn)))
  a$Kappa<-ratio(a$Accuracy-pe,1-pe)
  r$tables$Classification<-a
  r$tables$`Confusion matrix`<-data.frame(Observed=c("Positive (1)","Negative (0)","Total"),
    `Predicted positive (1)`=c(tp,fp,tp+fp),`Predicted negative (0)`=c(fn,tn,fn+tn),Total=c(tp+fn,fp+tn,n),check.names=FALSE)
  pred$Predicted_class<-as.integer(pred$Probability>=cut)
  pred$Classification_cell<-ifelse(pred$Observed==1,ifelse(pred$Predicted_class==1,"TP","FN"),ifelse(pred$Predicted_class==1,"FP","TN"))
  pred$Threshold<-cut;r$tables$Predictions<-pred
  r$tables$`ROC coordinates`<-z$roc
  r$plots$ROC<-ggplot2::ggplot(z$roc,ggplot2::aes(FPR,TPR))+ggplot2::geom_abline(linetype=2,colour="grey60")+ggplot2::geom_path(colour="#477EA5",linewidth=1)+ggplot2::geom_point(data=data.frame(FPR=1-sp,TPR=se),colour="#31475E",size=3)+ggplot2::coord_equal(xlim=c(0,1),ylim=c(0,1))+ggplot2::theme_minimal()+ggplot2::labs(x="1 - Specificity",y="Sensitivity",subtitle=paste("Apparent AUC",round(a$AUC,4),"| threshold",round(cut,2)))
  q<-data.frame(Observed=factor(c("Positive (1)","Positive (1)","Negative (0)","Negative (0)"),levels=c("Negative (0)","Positive (1)")),Predicted=factor(c("Positive (1)","Negative (0)","Positive (1)","Negative (0)"),levels=c("Positive (1)","Negative (0)")),Cell=c("TP","FN","FP","TN"),Count=c(tp,fn,fp,tn),Correct=c("Correct","Incorrect","Incorrect","Correct"))
  q$Label<-paste0(q$Cell,"\n",q$Count," (",sprintf("%.1f",100*q$Count/n),"%)")
  r$plots$`Confusion matrix heatmap`<-ggplot2::ggplot(q,ggplot2::aes(Predicted,Observed,fill=Correct))+ggplot2::geom_tile(colour="white",linewidth=1)+ggplot2::geom_text(ggplot2::aes(label=Label),size=5,colour="#253343")+ggplot2::scale_fill_manual(values=c(Correct="#B8C9B4",Incorrect="#E5AA95"),guide="none")+ggplot2::coord_equal()+ggplot2::theme_minimal()+ggplot2::labs(x="Predicted class",y="Observed class",subtitle=paste0("Threshold = ",format(cut,digits=3)," | Cell percentages of N = ",n))
  r
}
# One metric per row for the UI and CSV, with the actual definition alongside it.
lab_classification_display <- function(a) {
  k<-c("Threshold","N","TP","FN","FP","TN","Prevalence","Predicted_positive_rate","Sensitivity","Specificity","PPV","NPV","Accuracy","Error_rate","F1","FPR","FNR","FDR","FOR","Balanced_accuracy","Youden_J","LR_positive","LR_negative","MCC","Kappa","AUC")
  nm<-c("Threshold","N","True positive (TP)","False negative (FN)","False positive (FP)","True negative (TN)","Prevalence","Predicted positive rate","Sensitivity / Recall","Specificity","PPV / Precision","NPV","Accuracy","Error rate","F1 score","False positive rate (FPR)","False negative rate (FNR)","False discovery rate (FDR)","False omission rate (FOR)","Balanced accuracy","Youden index (J)","Positive likelihood ratio (LR+)","Negative likelihood ratio (LR-)","Matthews correlation coefficient (MCC)","Cohen's kappa","ROC AUC (threshold-independent)")
  formula<-c("p >= threshold -> 1","TP + FP + TN + FN","Observed 1, Predicted 1","Observed 1, Predicted 0","Observed 0, Predicted 1","Observed 0, Predicted 0","(TP + FN) / N","(TP + FP) / N","TP / (TP + FN)","TN / (TN + FP)","TP / (TP + FP)","TN / (TN + FN)","(TP + TN) / N","(FP + FN) / N","2TP / (2TP + FP + FN)","FP / (FP + TN)","FN / (FN + TP)","FP / (TP + FP)","FN / (TN + FN)","(Sensitivity + Specificity) / 2","Sensitivity + Specificity - 1","Sensitivity / (1 - Specificity)","(1 - Sensitivity) / Specificity","(TP*TN - FP*FN) / sqrt((TP+FP)(TP+FN)(TN+FP)(TN+FN))","(Accuracy - Pe) / (1 - Pe)","Rank-based AUC; all probabilities")
  description<-c("분류 기준값 (이상은 양성)","평가에 포함된 관측값 수","실제 양성을 양성으로 예측","실제 양성을 음성으로 예측","실제 음성을 양성으로 예측","실제 음성을 음성으로 예측","실제 양성 비율","예측 양성 비율","실제 양성 중 양성 예측 비율","실제 음성 중 음성 예측 비율","예측 양성 중 실제 양성 비율","예측 음성 중 실제 음성 비율","전체 정분류 비율","전체 오분류 비율","Precision과 Recall의 조화평균","실제 음성 중 양성 예측 비율","실제 양성 중 음성 예측 비율","예측 양성 중 실제 음성 비율","예측 음성 중 실제 양성 비율","민감도와 특이도의 평균","민감도와 특이도의 종합 지표","양성 예측의 우도비","음성 예측의 우도비","실제값과 예측값의 이진 상관","우연 일치를 보정한 일치도; Pe는 주변비율 기반 기대 일치도","혼동행렬이 아닌 전체 예측확률로 계산")
  data.frame(Metric=nm,Value=vapply(k,function(v)as.numeric(a[[v]][1]),numeric(1)),Formula=formula,Interpretation=description,check.names=FALSE)
}
# Cook-Weisberg/Breusch-Pagan score test, equivalent to car::ncvTest(lm)
# with its default variance formula (~ fitted values) for unweighted OLS.
# Use the already fitted complete-case model: car::ncvTest internally updates
# its model call, which can fail on local data/contrast objects in Shiny.
lab_ncv_score <- function(fit) {
  e <- as.numeric(stats::residuals(fit)); mu <- as.numeric(stats::fitted(fit))
  n <- length(e)
  unavailable <- function(reason) list(statistic=NA_real_, df=1, p.value=NA_real_, note=reason)
  if (!inherits(fit,"lm") || inherits(fit,"glm") || !is.null(fit$weights))
    return(unavailable("Only unweighted OLS is supported."))
  if (n < 3L || length(mu)!=n || any(!is.finite(c(e,mu))))
    return(unavailable("Insufficient finite residuals or fitted values."))
  s2 <- mean(e^2)
  if (!is.finite(s2) || s2 <= 0) return(unavailable("Residual variance is zero or non-finite."))
  x <- mu - mean(mu); scale <- max(abs(x))
  if (!is.finite(scale) || scale <= .Machine$double.eps * max(abs(mu)))
    return(unavailable("Fitted values are constant; the variance trend is not identifiable."))
  x <- x / scale
  u <- e^2/s2; u <- u - mean(u)
  # Regression sum of squares of the normalized squared residuals on fitted values / 2.
  statistic <- sum(x*u)^2 / (2*sum(x^2))
  if (!is.finite(statistic)) return(unavailable("Non-finite score statistic."))
  list(statistic=statistic, df=1, p.value=stats::pchisq(statistic,1,lower.tail=FALSE), note="")
}
lab_linear_assumptions <- function(fit) {
  e <- stats::residuals(fit)
  safely <- function(expr) tryCatch(expr,error=function(err) list(statistic=NA_real_,p.value=NA_real_,note=conditionMessage(err)))
  sw <- if(length(e)>=3L && length(e)<=5000L && all(is.finite(e)) && stats::sd(e)>0)
    safely(stats::shapiro.test(e)) else list(statistic=NA_real_,p.value=NA_real_,note="Shapiro-Wilk requires 3-5000 nonconstant finite residuals.")
  dw <- safely(lmtest::dwtest(fit,alternative="two.sided"))
  nc <- lab_ncv_score(fit)
  tests <- list(sw,dw,nc)
  data.frame(Test=c("Shapiro-Wilk","Durbin-Watson","Nonconstant variance"),
    Statistic=vapply(tests,function(z) as.numeric(z$statistic)[1],numeric(1)),
    df=c(NA_real_,NA_real_,nc$df),
    p_value=vapply(tests,function(z) as.numeric(z$p.value)[1],numeric(1)),
    Note=vapply(tests,function(z) {
      if(length(z$note)&&nzchar(z$note)) return(z$note)
      if(!is.finite(z$p.value)) return("Test unavailable: non-finite p-value.")
      ""
    },character(1)), stringsAsFactors=FALSE)
}
lab_regression<-function(d,s,method,types) {
  conf<-1-s$alpha; logit<-method %in% c("simple_logistic","multiple_logistic"); multi<-method %in% c("multiple_linear","multiple_logistic")
  lab_require(s$x!=s$y,"Select distinct outcome and predictor.")
  if(method=="correlation") {x<-lab_num(d,s$x);y<-lab_num(d,s$y);ok<-stats::complete.cases(x,y);x<-x[ok];y<-y[ok];lab_require(length(x)>=4&&stats::sd(x)>0&&stats::sd(y)>0,"Need at least four complete, varying pairs.");a<-stats::cor.test(x,y,method="pearson",conf.level=conf);b<-stats::cor.test(x,y,method="spearman",exact=FALSE);p<-ggplot2::ggplot(data.frame(x,y),ggplot2::aes(x,y))+ggplot2::geom_point(alpha=.5,colour="#477EA5")+ggplot2::geom_smooth(method="lm",formula=y~x,level=conf,colour="#31475E")+ggplot2::labs(x=s$x,y=s$y)+ggplot2::theme_minimal();return(lab_result(list(Correlation=rbind(lab_htest(a),lab_htest(b)),Summary=data.frame(N=length(x),Covariance=stats::cov(x,y),Pearson=unname(a$estimate),Spearman=unname(b$estimate))),list(Scatter=p),"Complete pairs; Spearman uses asymptotic inference with ties. Correlation does not imply causation."))}
  vars<-unique(c(s$x,if(multi)s$covariates));vars<-setdiff(vars,s$y);lab_require(length(vars)>0&&all(vars %in% names(d)),"Select predictors.");lab_require(all(types[vars] %in% c("continuous","category")),"ID variables cannot be predictors.")
  if(logit){raw<-lab_cat(d,s$y);lev<-unique(stats::na.omit(raw));lab_require(length(lev)==2L&&s$positive %in% lev,"Choose a binary outcome and explicit event level.");y<-ifelse(is.na(raw),NA_real_,as.numeric(raw==s$positive))}else y<-lab_transform(lab_num(d,s$y),s$y_transform)
  f<-stats::setNames(data.frame(y,check.names=FALSE),s$y);refs<-character(length(vars));tr<-character(length(vars))
  for(i in seq_along(vars)){
    v<-vars[i]
    if(types[[v]]=="category"){
      f[[v]]<-factor(lab_cat(d,v));ref<-s$references[[v]];if(length(ref)&&ref %in% levels(f[[v]]))f[[v]]<-stats::relevel(f[[v]],ref);refs[i]<-if(nlevels(f[[v]]))levels(f[[v]])[1]else "";tr[i]<-"factor"
    }else{
      t<-if(v==s$x)s$x_transform else "none";f[[v]]<-lab_transform(lab_num(d,v),t);tr[i]<-t
    }
  }
  ok<-stats::complete.cases(f);f<-droplevels(f[ok,,drop=FALSE]);lab_require(nrow(f)>length(vars)+2,"Insufficient complete cases.")
  for(i in seq_along(vars)) if(is.factor(f[[vars[i]]])) {lab_require(nlevels(f[[vars[i]]])>=2,"A factor has fewer than two observed levels.");if(nzchar(refs[i]))lab_require(refs[i] %in% levels(f[[vars[i]]]),"Selected reference level absent in complete cases.")}
  if(logit)lab_require(length(unique(f[[s$y]]))==2L,"Both outcomes required in complete cases.")
  k<-vars[1];degree<-if(logit)1L else as.integer(s$degree);if(is.factor(f[[k]]))degree<-1L;lab_require(degree %in% 1:3,"Choose degree 1–3.");if(method=="polynomial")lab_require(!is.factor(f[[k]])&&length(unique(f[[k]]))>=4,"Polynomial comparison requires at least four distinct numeric predictor values.")
  main<-vars;poly<-if(degree>1)paste0("I(",lab_model_term(k),"^",2:degree,")")else character();inter<-if(multi&&length(s$interaction)&&s$interaction %in% vars[-1])paste0(lab_model_term(k),":",lab_model_term(s$interaction))else character();rhs<-c(lab_model_term(main),poly,inter);form<-stats::reformulate(rhs,lab_model_term(s$y));fac<-main[vapply(f[main],is.factor,logical(1))];contr<-if(length(fac))stats::setNames(as.list(rep("contr.treatment",length(fac))),fac)else NULL;fit<-if(logit)stats::glm(form,data=f,family=stats::binomial(),contrasts=contr)else stats::lm(form,data=f,contrasts=contr);mm<-stats::model.matrix(fit);lab_require(fit$rank==ncol(mm)&&stats::df.residual(fit)>0,"Singular model or insufficient residual degrees of freedom.")
  coef<-lab_reg_coef(fit,s$alpha,logit);mapping<-data.frame(Role=c("Outcome",rep("Predictor",length(vars))),Model_variable=c(if(logit)paste0(s$y," (event = ",s$positive,")")else lab_scale_label(s$y,s$y_transform),vapply(seq_along(vars),function(i)lab_scale_label(vars[i],tr[i]),character(1))),Original_variable=c(s$y,vars),Transformation=c(if(logit)"binary event coding"else s$y_transform,tr),Reference=c(if(logit)paste0("event: ",s$positive)else "",refs),stringsAsFactors=FALSE);tabs<-list(Coefficients=coef,`Variable coding`=mapping);plots<-list();note<-paste0("Complete cases: ",nrow(f)," / ",nrow(d),". Model: ",paste(deparse(form),collapse=""),"; y = ",s$y,if(logit)paste0("; event = ",s$positive)else paste0(" (",s$y_transform,")"),". Model terms use the original variable names.")
  nd<-lab_reg_profile_defaults(f,main)
  grid<-if(is.factor(f[[k]]))levels(f[[k]])else seq(min(f[[k]]),max(f[[k]]),length.out=100);iv<-if(length(inter))s$interaction else NULL;ivals<-if(is.null(iv))list(NULL)else if(is.factor(f[[iv]]))as.list(levels(f[[iv]]))else as.list(unique(as.numeric(stats::quantile(f[[iv]],c(.25,.5,.75)))))
  pr<-do.call(rbind,lapply(ivals,function(v){z<-nd[rep(1,length(grid)),,drop=FALSE];z[[k]]<-if(is.factor(f[[k]]))factor(grid,levels=levels(f[[k]]))else grid;if(length(v))z[[iv]]<-if(is.factor(f[[iv]]))factor(v,levels=levels(f[[iv]]))else v;if(logit){a<-stats::predict(fit,z,type="link",se.fit=TRUE);crit<-stats::qnorm(1-s$alpha/2);data.frame(X=grid,Profile=if(length(v))as.character(v)else "Reference profile",Fit=stats::plogis(a$fit),Lower=stats::plogis(a$fit-crit*a$se.fit),Upper=stats::plogis(a$fit+crit*a$se.fit))}else{a<-stats::predict(fit,z,interval="confidence",level=conf);b<-stats::predict(fit,z,interval="prediction",level=conf);data.frame(X=grid,Profile=if(length(v))as.character(v)else "Reference profile",Fit=a[,1],Lower=a[,2],Upper=a[,3],Prediction_lower=b[,2],Prediction_upper=b[,3])}}))
  tabs$`Prediction profile`<-nd[main]
  tabs$`Conditional predictions`<-pr
  p<-ggplot2::ggplot(pr,ggplot2::aes(X,Fit,colour=Profile,group=Profile))
  if(is.factor(f[[k]])) p<-p+ggplot2::geom_pointrange(ggplot2::aes(ymin=Lower,ymax=Upper),position=ggplot2::position_dodge(.4)) else p<-p+ggplot2::geom_ribbon(ggplot2::aes(ymin=Lower,ymax=Upper,fill=Profile),alpha=.15,colour=NA)+ggplot2::geom_line(linewidth=1)
  if(!logit&&!is.factor(f[[k]])&&length(main)==1L) p<-p+ggplot2::geom_point(data=data.frame(X=f[[k]],Fit=f[[s$y]]),mapping=ggplot2::aes(X,Fit),inherit.aes=FALSE,alpha=.35,colour="#777777")+ggplot2::geom_line(ggplot2::aes(y=Prediction_lower),linetype=2,linewidth=.5)+ggplot2::geom_line(ggplot2::aes(y=Prediction_upper),linetype=2,linewidth=.5)
  plots$`Conditional prediction`<-p+ggplot2::labs(x=if(tr[1]=="none")s$x else paste0(s$x," (",tr[1],")"),y=if(logit)"Predicted probability" else paste(s$y,s$y_transform),subtitle="Other covariates fixed at medians / reference levels")+ggplot2::theme_minimal()
  meta<-lab_reg_profile_meta(fit,f,main,k,s$alpha,logit,s$y,if(logit)"none" else s$y_transform,refs,tr)
  if(logit){
    null<-stats::glm(stats::reformulate("1",lab_model_term(s$y)),data=f,family=stats::binomial());lr<-stats::deviance(null)-stats::deviance(fit);df<-fit$rank-1
    tabs$Fit<-data.frame(N=nrow(f),Events=sum(f[[s$y]]),LogLik=as.numeric(stats::logLik(fit)),AIC=stats::AIC(fit),BIC=stats::BIC(fit),McFadden_R2=1-as.numeric(stats::logLik(fit))/as.numeric(stats::logLik(null)),LR=lr,df=df,p_value=stats::pchisq(lr,df,lower.tail=FALSE),Converged=fit$converged)
    tabs$`Likelihood ratio tests`<-local({a<-stats::drop1(fit,test="Chisq");data.frame(Term=rownames(a),a,row.names=NULL,check.names=FALSE)})
    pred<-data.frame(Row=which(ok),Observed=f[[s$y]],Probability=as.numeric(stats::fitted(fit)));tabs$Predictions<-pred
    cal<-data.frame(Bin=cut(rank(pred$Probability,ties.method="average")/nrow(pred),breaks=seq(0,1,.1),include.lowest=TRUE),Predicted=pred$Probability,Observed=pred$Observed);cal<-stats::aggregate(cbind(Predicted,Observed)~Bin,cal,mean);tabs$Calibration<-cal
    tabs$Influence<-data.frame(Row=which(ok),Deviance_residual=stats::residuals(fit,type="deviance"),Leverage=stats::hatvalues(fit),Cook=stats::cooks.distance(fit))
    plots$`Deviance residuals`<-ggplot2::ggplot(data.frame(Probability=pred$Probability,Residual=tabs$Influence$Deviance_residual),ggplot2::aes(Probability,Residual))+ggplot2::geom_point(alpha=.5,colour="#477EA5")+ggplot2::geom_hline(yintercept=0,linetype=2)+ggplot2::theme_minimal()
    plots$Calibration<-ggplot2::ggplot(cal,ggplot2::aes(Predicted,Observed))+ggplot2::geom_abline(linetype=2)+ggplot2::geom_point(colour="#31475E",size=3)+ggplot2::coord_equal(xlim=c(0,1),ylim=c(0,1))+ggplot2::theme_minimal()
    out<-lab_update_classifier(lab_result(tabs,plots,paste(note,"Wald OR intervals; apparent in-sample discrimination/calibration only, not external validation. Check convergence and separation warnings.")),s$cut)
    out$extras<-list(profile=meta,fitted_explanation=lab_reg_fitted_explanation(meta,s,method,coef))
    return(out)
  }
  tabs$Fit<-lab_reg_fit_table(fit)
  tabs$ANOVA<-lab_reg_overall_anova(fit)
  tabs$`Partial F tests`<-lab_reg_partial_f(fit,lab_model_term(k),poly)
  if(degree>1||length(inter)||method=="polynomial"){
    fits<-if(method=="polynomial") lapply(1:3,function(j) stats::lm(stats::reformulate(c(lab_model_term(main),if(j>1)paste0("I(",lab_model_term(k),"^",2:j,")")),lab_model_term(s$y)),data=f)) else list(stats::lm(stats::reformulate(lab_model_term(main),lab_model_term(s$y)),data=f),fit)
    names(fits)<-if(method=="polynomial") c("Linear","Quadratic","Cubic") else c("Main effects","Expanded")
    tabs$`Model comparison`<-do.call(rbind,lapply(names(fits),function(j)data.frame(Model=j,lab_reg_fit_table(fits[[j]]))))
    pairs<-utils::combn(seq_along(fits),2,simplify=FALSE)
    tabs$`Nested model tests`<-do.call(rbind,lapply(pairs,function(j){a<-stats::anova(fits[[j[1]]],fits[[j[2]]]);data.frame(Comparison=paste(names(fits)[j],collapse=" vs "),df1=a$Df[2],df2=a$Res.Df[2],SS=a$`Sum of Sq`[2],SSE_reduced=a$RSS[1],SSE_full=a$RSS[2],F=a$F[2],p_value=a$`Pr(>F)`[2])}))
    if(method=="polynomial") {
      q<-do.call(rbind,lapply(names(fits),function(j){ndp<-setNames(data.frame(grid),k);data.frame(X=grid,Fit=stats::predict(fits[[j]],newdata=ndp),Model=j)}))
      plots$`Polynomial comparison`<-ggplot2::ggplot(q,ggplot2::aes(X,Fit,colour=Model))+ggplot2::geom_point(data=data.frame(X=f[[k]],Fit=f[[s$y]]),inherit.aes=FALSE,mapping=ggplot2::aes(X,Fit),alpha=.35)+ggplot2::geom_line(linewidth=1)+ggplot2::theme_minimal()
    }
  }
  e<-stats::residuals(fit);fv<-stats::fitted(fit);h<-stats::hatvalues(fit);cd<-stats::cooks.distance(fit);sr<-stats::rstandard(fit);diagn<-data.frame(Row=which(ok),Fitted=fv,Residual=e,Standardized=sr,Leverage=h,Cook=cd);tabs$Assumptions<-lab_linear_assumptions(fit)
  tabs$Influence<-diagn[order(diagn$Cook,decreasing=TRUE),]
  if(ncol(mm)>2){v<-mm[,-1,drop=FALSE];vv<-vapply(seq_len(ncol(v)),function(i){a<-stats::lm.fit(cbind(1,v[,-i,drop=FALSE]),v[,i]);sum((v[,i]-mean(v[,i]))^2)/sum(a$residuals^2)},numeric(1));tabs$VIF<-data.frame(Column=colnames(v),VIF=vv)}
  cook_ref<-4/stats::df.residual(fit);cook_flag<-diagn[is.finite(diagn$Cook)&diagn$Cook>cook_ref,,drop=FALSE];plots$`Residuals vs fitted`<-ggplot2::ggplot(diagn,ggplot2::aes(Fitted,Residual))+ggplot2::geom_point(alpha=.5,colour="#477EA5")+ggplot2::geom_hline(yintercept=0,linetype=2)+ggplot2::theme_minimal();plots$`Normal Q-Q`<-lab_qq(e,factor(rep("Residuals",length(e))));plots$`Scale-location`<-ggplot2::ggplot(diagn,ggplot2::aes(Fitted,sqrt(abs(Standardized))))+ggplot2::geom_point(alpha=.5,colour="#477EA5")+ggplot2::theme_minimal();plots$`Cook distance`<-ggplot2::ggplot(diagn,ggplot2::aes(Row,Cook))+ggplot2::geom_col(fill="#CF8A73")+ggplot2::geom_hline(yintercept=cook_ref,linetype="dashed",colour="#31475E",linewidth=.8)+ggplot2::geom_text(data=cook_flag,ggplot2::aes(label=Row),vjust=-0.4,size=3.5,colour="#8C3B2A",check_overlap=TRUE,inherit.aes=TRUE)+ggplot2::annotate("text",x=max(diagn$Row,na.rm=TRUE),y=cook_ref,label=sprintf("Reference = 4/(n-p-1) = %.3f",cook_ref),hjust=1,vjust=-0.5,colour="#31475E",size=4)+ggplot2::theme_minimal();plots$`Residuals vs leverage`<-ggplot2::ggplot(diagn,ggplot2::aes(Leverage,Standardized))+ggplot2::geom_point(alpha=.5,colour="#31475E")+ggplot2::theme_minimal()
  plots$`Residuals vs observation order`<-ggplot2::ggplot(diagn,ggplot2::aes(Row,Residual))+ggplot2::geom_line(colour="#477EA5",alpha=.6)+ggplot2::geom_point(colour="#477EA5",alpha=.55)+ggplot2::geom_hline(yintercept=0,linetype=2)+ggplot2::labs(x="Original row order (complete cases)",y="Residual",subtitle="Durbin-Watson uses the order of retained observations")+ggplot2::theme_minimal()
  nc<-tabs$Assumptions[3L,,drop=FALSE]
  if(is.finite(nc$Statistic))plots$`Nonconstant variance rejection region`<-lab_reject(nc$Statistic,nc$df,s$alpha,"chi")
  out<-lab_result(tabs,plots,paste(note,"OLS. Outcome transforms remain on transformed scale; no automatic back-transform. Durbin-Watson uses row order and tests serial correlation, not general independence. Nonconstant variance is the default fitted-value score test equivalent to car::ncvTest for unweighted OLS. VIF is design-column specific. Dashed single-predictor curves denote individual prediction limits; ribbons denote confidence limits for the mean. ANOVA is the overall regression/error/total decomposition (not sequential Type I sums of squares). Partial F tests compare the full model with a hierarchy-preserving reduced design on identical rows; retained terms are not tested individually. Partial sums of squares are not additive. Nested model tests use the larger model residual variance for each comparison."))
  out$extras<-list(profile=meta,fitted_explanation=lab_reg_fitted_explanation(meta,s,method,coef))
  out
}
