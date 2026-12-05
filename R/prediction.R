# Shared fitted-model prediction for OLS, logistic regression and GLM.
lab_model_term <- function(x) vapply(x,function(v)paste(deparse(as.name(v),backtick=TRUE),collapse=""),character(1),USE.NAMES=FALSE)
lab_reg_profile_defaults <- function(f, vars) {
  nd<-f[1,vars,drop=FALSE]
  for(v in vars) nd[[v]]<-if(is.factor(f[[v]])) factor(levels(f[[v]])[1],levels=levels(f[[v]])) else stats::median(f[[v]])
  nd
}
lab_reg_profile_meta <- function(fit,f,vars,main,alpha,logistic,outcome,outcome_transform,refs,tr,exposure=NULL) {
  if(length(exposure)) {vars<-c(vars,exposure);refs<-c(refs,"");tr<-c(tr,"offset (log)")}
  nd<-lab_reg_profile_defaults(f,vars)
  ranges<-lapply(f[vars],function(x)if(is.factor(x))levels(x)else range(x))
  # Keep the original unit-exposure default, even if 1 is outside the sample range.
  if(length(exposure)){nd[[exposure]]<-1;ranges[[exposure]]<-range(c(ranges[[exposure]],1))}
  list(fit=fit,data=f,vars=vars,main=main,alpha=alpha,logistic=logistic,outcome=outcome,outcome_transform=outcome_transform,exposure=exposure,
       types=stats::setNames(ifelse(vapply(f[vars],is.factor,logical(1)),"category","continuous"),vars),
       levels=lapply(f[vars],function(x)if(is.factor(x))levels(x)else NULL),ranges=ranges,
       references=stats::setNames(refs,vars),transforms=stats::setNames(tr,vars),defaults=nd)
}
lab_reg_profile_value <- function(x) if(is.factor(x))as.character(x[1])else if(is.numeric(x))as.numeric(x[1])else as.character(x[1])
lab_reg_profile_display <- function(x) if(is.numeric(x))lab_display_number(x)else as.character(x)
lab_prediction_label <- function(meta,v) {
  t<-meta$transforms[[v]]
  if(t %in% c("none","factor"))v else if(t=="offset (log)")paste0(v," (exposure; log offset)")else paste0(t,"(",v,")")
}
lab_prediction_interval <- function(meta,nd) {
  fit<-meta$fit;conf<-1-meta$alpha
  if(!inherits(fit,"glm")) {
    a<-stats::predict(fit,newdata=nd,interval="confidence",level=conf)
    b<-stats::predict(fit,newdata=nd,interval="prediction",level=conf)
    return(data.frame(Fit=unname(a[,1]),Lower=unname(a[,2]),Upper=unname(a[,3]),Prediction_lower=unname(b[,2]),Prediction_upper=unname(b[,3]),row.names=NULL))
  }
  a<-stats::predict(fit,newdata=nd,type="link",se.fit=TRUE)
  fam<-fit$family$family;link<-fit$family$link
  fixed<-fam %in% c("binomial","poisson") || inherits(fit,"negbin")
  crit<-if(fixed)stats::qnorm(1-meta$alpha/2)else stats::qt(1-meta$alpha/2,stats::df.residual(fit))
  lo<-a$fit-crit*a$se.fit;hi<-a$fit+crit*a$se.fit
  inv<-fit$family$linkinv
  mu<-suppressWarnings(inv(a$fit));l<-suppressWarnings(inv(lo));h<-suppressWarnings(inv(hi))
  valid<-is.finite(mu);ciok<-is.finite(l)&is.finite(h)
  if(fam %in% c("Gamma","inverse.gaussian")){valid<-valid & mu>0;ciok<-ciok & l>0 & h>0}
  if(link %in% c("inverse","1/mu^2")){valid<-valid & a$fit>0;ciok<-ciok & lo>0 & hi>0}
  data.frame(Fit=ifelse(valid,mu,NA_real_),Lower=ifelse(valid&ciok,pmin(l,h),NA_real_),Upper=ifelse(valid&ciok,pmax(l,h),NA_real_),row.names=NULL)
}
lab_reg_profile_predict <- function(meta,values=NULL,focal=meta$main) {
  vars<-meta$vars;main<-focal
  lab_require(length(main)==1L && main %in% vars,"Select an axis from the fitted predictors.")
  nd<-meta$defaults
  for(v in vars) {
    x<-values[[v]]
    if(is.null(x)||length(x)!=1L)next
    if(meta$types[[v]]=="category"){
      lab_require(as.character(x) %in% meta$levels[[v]],paste("Unknown level:",v));nd[[v]]<-factor(as.character(x),levels=meta$levels[[v]])
    }else{
      x<-as.numeric(x);lab_require(is.finite(x)&&x>=meta$ranges[[v]][1]-1e-10&&x<=meta$ranges[[v]][2]+1e-10,paste("Value outside prediction range:",v));if(v %in% meta$exposure)lab_require(x>0,"Exposure must be positive.");nd[[v]]<-x
    }
  }
  pred<-lab_prediction_interval(meta,nd)
  vals<-lapply(nd,lab_reg_profile_value)
  profile<-data.frame(Variable=vars,Value=vapply(vals,lab_reg_profile_display,character(1)),Type=unname(meta$types[vars]),Transformation=unname(meta$transforms[vars]),Reference=unname(meta$references[vars]),row.names=NULL)
  catx<-meta$types[[main]]=="category"
  grid<-if(catx)meta$levels[[main]]else sort(unique(c(seq(meta$ranges[[main]][1],meta$ranges[[main]][2],length.out=100),vals[[main]])))
  z<-nd[rep(1,length(grid)),,drop=FALSE];z[[main]]<-if(catx)factor(grid,levels=meta$levels[[main]])else grid
  curve<-cbind(data.frame(X=grid),lab_prediction_interval(meta,z));if(catx)curve$X<-factor(curve$X,levels=meta$levels[[main]])
  current<-data.frame(X=if(catx)factor(vals[[main]],levels=meta$levels[[main]])else vals[[main]],Fit=pred$Fit)
  fixed<-setdiff(vars,main)
  subtitle<-if(length(fixed))paste(paste0(fixed,"=",vapply(vals[fixed],lab_reg_profile_display,character(1))),collapse=", ")else "Single-predictor profile"
  isglm<-inherits(meta$fit,"glm");haspi<-!isglm
  ylabel<-if(meta$logistic)"Predicted event probability"else if(length(meta$exposure))"Expected count at selected exposure"else if(meta$outcome_transform=="none")meta$outcome else paste0(meta$outcome_transform,"(",meta$outcome,")")
  p<-ggplot2::ggplot(curve,ggplot2::aes(X,Fit))
  if(catx){
    p<-p+ggplot2::geom_point(colour="#31475E",na.rm=TRUE)+ggplot2::geom_errorbar(ggplot2::aes(ymin=Lower,ymax=Upper),width=.15,colour="#31475E",na.rm=TRUE)
    if(haspi)p<-p+ggplot2::geom_errorbar(ggplot2::aes(ymin=Prediction_lower,ymax=Prediction_upper),width=.28,linetype=2,colour="#6C8396",na.rm=TRUE)
  }else{
    if(haspi)p<-p+ggplot2::geom_line(ggplot2::aes(y=Prediction_lower),linetype=2,linewidth=.5,colour="#6C8396",na.rm=TRUE)+ggplot2::geom_line(ggplot2::aes(y=Prediction_upper),linetype=2,linewidth=.5,colour="#6C8396",na.rm=TRUE)
    if(length(vars)==1L && haspi)p<-p+ggplot2::geom_point(data=data.frame(X=meta$data[[main]],Fit=meta$data[[meta$outcome]]),alpha=.3,colour="grey50")
    p<-p+ggplot2::geom_ribbon(ggplot2::aes(ymin=Lower,ymax=Upper),fill="#BFD5E3",alpha=.35,na.rm=TRUE)+ggplot2::geom_line(colour="#31475E",linewidth=1,na.rm=TRUE)+ggplot2::geom_vline(xintercept=vals[[main]],colour="#CF8A73",linetype=3)
  }
  p<-p+ggplot2::geom_point(data=current,colour="#CF8A73",size=3,na.rm=TRUE)+ggplot2::labs(x=lab_prediction_label(meta,main),y=ylabel,subtitle=paste(strwrap(subtitle,width=90),collapse="\n"),caption=paste0(100*(1-meta$alpha),"% mean CI",if(haspi)"; dashed limits: individual prediction interval"else " (link-scale interval back-transformed)"))+ggplot2::theme_minimal()
  if(meta$logistic)p<-p+ggplot2::coord_cartesian(ylim=c(0,1))
  note<-if(any(!is.finite(unlist(pred,use.names=FALSE))))"Some predictions or interval endpoints are not defined for this profile/link. NA is shown; choose another profile."else if(any(!is.finite(unlist(curve[setdiff(names(curve),"X")],use.names=FALSE))))"Some curve points or interval endpoints are undefined for this link; gaps are left as NA. No model refitting."else "Conditional prediction at the selected covariate values; no model refitting."
  # Retain full numeric precision and original names without collisions in CSV.
  export<-cbind(stats::setNames(as.data.frame(vals,check.names=FALSE),paste0("Input: ",vars)),pred)
  list(profile=profile,prediction=pred,curve=curve,plot=p,values=vals,focal=main,export=export,note=note)
}

# All analysis families use this UI. Changing classification cutoff does not
# regenerate the input controls because the fitted-profile object is unchanged.
lab_register_prediction <- function(input,output,session,last,method) {
  ns<-session$ns;meta<-shiny::reactiveVal(NULL);revision<-shiny::reactiveVal(0L)
  shiny::observeEvent(last(),{
    a<-last();m<-if(is.null(a))NULL else a$result$extras$profile
    if(!identical(shiny::isolate(meta()),m)){meta(m);revision(shiny::isolate(revision())+1L)}
  },ignoreNULL=FALSE)
  id<-function(i)paste0("profile_",revision(),"_",i)
  output$profile_ui<-shiny::renderUI({
    m<-meta();if(is.null(m))return(NULL)
    controls<-lapply(seq_along(m$vars),function(i){v<-m$vars[i];label<-lab_prediction_label(m,v);def<-lab_reg_profile_value(m$defaults[[v]])
      if(m$types[[v]]=="category")return(shiny::selectInput(ns(id(i)),label,choices=m$levels[[v]],selected=def))
      rng<-m$ranges[[v]];span<-diff(rng)
      if(span<=0)return(shiny::numericInput(ns(id(i)),label,def,min=def,max=def))
      shiny::sliderInput(ns(id(i)),label,min=rng[1],max=rng[2],value=def,step=span/200)
    })
    shiny::tagList(shiny::h3("Interactive prediction"),lab_hint("모형에 포함된 모든 설명변수의 값을 조절하세요. 연속형은 슬라이더, 범주형은 선택 메뉴로 조절합니다. 변환된 변수는 모형에 사용된 척도로 표시합니다. 다른 변수는 현재 선택값에 고정됩니다."),
      if(length(m$exposure))lab_hint("Offset은 원래 노출량 척도에서 양수로 조절합니다. 기본값 1은 단위 노출량당 평균을 뜻하며, 다른 값에서는 해당 노출량의 기대 사건 수를 표시합니다."),
      shiny::selectInput(ns(id("axis")),"그래프 X축 변수",choices=stats::setNames(m$vars,vapply(m$vars,function(v)lab_prediction_label(m,v),character(1))),selected=m$main),
      do.call(lab_row,controls),shiny::plotOutput(ns("profile_plot"),height="420px"),
      shiny::textOutput(ns("profile_note")),shiny::h4("Current predictor profile"),DT::DTOutput(ns("profile_values_table")),
      shiny::h4("Prediction at the current profile"),DT::DTOutput(ns("profile_table")),lab_code(ns("profile_code")))
  })
  settings<-shiny::reactive({m<-meta();shiny::req(m);v<-stats::setNames(lapply(seq_along(m$vars),function(i)input[[id(i)]]),m$vars);axis<-input[[id("axis")]];if(is.null(axis))axis<-m$main;list(revision=revision(),values=v,axis=axis)})
  predict_at<-function(s){m<-meta();shiny::req(m,identical(s$revision,revision()));lab_reg_profile_predict(m,s$values,s$axis)}
  result<-shiny::reactive(predict_at(settings()))
  settled<-shiny::debounce(settings,250)
  display_result<-shiny::reactive({s<-settled();shiny::req(identical(s$revision,revision()));if(identical(s,shiny::isolate(settings())))shiny::isolate(result())else predict_at(s)})
  # Debounce input values, not the expensive predict() call itself.
  lab_register_plot(output,"profile_plot",function()display_result()$plot)
  output$profile_note<-shiny::renderText(display_result()$note)
  output$profile_values_table<-DT::renderDT(lab_dt(display_result()$profile,wide=TRUE,page=50))
  output$profile_table<-DT::renderDT(lab_dt(display_result()$prediction,wide=FALSE))
  output$profile_code<-shiny::renderText(lab_prediction_code(display_result()))
  result
}
lab_prediction_code <- function(r) paste0("# Run the analysis code first to create result.\nprofile <- BioStatLab:::lab_reg_profile_predict(result$extras$profile,\n  values = ",lab_literal(r$values),",\n  focal = ",lab_literal(r$focal),")\nprint(profile$profile)\nprint(profile$prediction)\nprint(profile$plot)")
