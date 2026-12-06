# Educational descriptions derived from the fitted design matrix, not live inputs.
lab_scale_label <- function(v,transform="none") {
  switch(transform, log=paste0("log(",v,")"), sqrt=paste0("sqrt(",v,")"),
    log1p=paste0("log(1 + ",v,")"), v)
}
# Dataset variable names and levels are plain text; make TeX-safe labels.
lab_tex_text <- function(x) {
  # Escape each character once to avoid escaping newly inserted commands.
  keys<-c("\\","{","}","_","%","&","#","$","^","~")
  vals<-c("\\backslash{}","\\{","\\}","\\_","\\%","\\&","\\#","\\$","\\textasciicircum{}","\\textasciitilde{}")
  vapply(x,function(z){ch<-strsplit(enc2utf8(z),"",fixed=TRUE)[[1]];i<-match(ch,keys);ch[!is.na(i)]<-vals[i[!is.na(i)]];paste0("\\text{",paste(ch,collapse=""),"}")},character(1),USE.NAMES=FALSE)
}
lab_reg_tex_scale <- function(v,transform="none") {
  z<-lab_tex_text(v)
  switch(transform,log=paste0("\\log(",z,")"),sqrt=paste0("\\sqrt{",z,"}"),log1p=paste0("\\log(1+",z,")"),z)
}
lab_reg_fitted_explanation <- function(meta,s,method,coef) {
  fit<-meta$fit; vars<-meta$vars; mm<-stats::model.matrix(fit); asg<-attr(mm,"assign"); tl<-attr(stats::terms(fit),"term.labels")
  tr<-meta$transforms; ref<-meta$references; outcome<-meta$outcome
  logit<-method %in% c("simple_logistic","multiple_logistic"); yt<-meta$outcome_transform
  scale<-if(logit)paste0("log odds of ",outcome," = ",s$positive)else lab_scale_label(outcome,yt)
  bt<-lab_model_term(vars); names(bt)<-vars
  fmt<-function(x)lab_display_number(x)
  lookup<-list()
  for(v in vars){
    j<-which(tl==bt[[v]]);cols<-colnames(mm)[asg %in% j]
    if(meta$types[[v]]=="category"){
      lev<-setdiff(meta$levels[[v]],ref[[v]])
      if(length(cols)==length(lev))for(i in seq_along(cols))lookup[[cols[i]]]<-list(var=v,term=paste0("I(",v," = ",lev[i],")"),desc=paste0(v," = ",lev[i]," (기준: ",ref[[v]],")"),tex=paste0("\\mathbf{1}_{\\{",lab_tex_text(paste0(v," = ",lev[i])),"\\}}"),factor=TRUE)
    }else if(length(cols)==1L)lookup[[cols]]<-list(var=v,term=lab_scale_label(v,tr[[v]]),desc=lab_scale_label(v,tr[[v]]),tex=lab_reg_tex_scale(v,tr[[v]]),factor=FALSE)
  }
  interaction<-if(length(s$interaction)==1L && s$interaction %in% vars[-1] && method %in% c("multiple_linear","multiple_logistic"))c(meta$main,s$interaction)else character()
  degree<-if(logit||meta$types[[meta$main]]=="category")1L else as.integer(s$degree)
  interpretation<-character(nrow(coef)); equation<-character(nrow(coef)); tex<-character(nrow(coef))
  for(i in seq_len(nrow(coef))){
    nm<-coef$Term[i];b<-coef$Beta[i]; j<-match(nm,colnames(mm));term<-if(!is.na(j)&&asg[j]>0)tl[asg[j]]else ""; item<-lookup[[nm]]
    if(nm=="(Intercept)"){
      equation[i]<-"";tex[i]<-"";interpretation[i]<-paste0("모든 수치형 모형 입력값이 0이고 범주형 변수가 기준범주일 때 ",scale,"의 추정값은 ",fmt(b),"입니다. 실제 자료 범위 밖일 수 있습니다.");next
    }
    label<-nm;mathlabel<-lab_tex_text(nm)
    if(!is.null(item)){
      label<-item$term; mathlabel<-item$tex
      desc<-if(item$factor)paste0(item$desc," 비교 시")else paste0(item$desc," 1단위 증가 시")
      context<-if(item$var %in% interaction)"상호작용 상대 변수의 모형 입력값이 0 또는 기준범주일 때, "else ""
      if(degree>1L&&item$var==meta$main){
        interpretation[i]<-paste0("다항식의 1차 계수는 ",fmt(b),"입니다. 다른 다항항과 함께 해석하며 일정한 1단위 변화량이 아닙니다.")
      }else{
        change<-if(b>=0)paste0(fmt(b)," 증가")else paste0(fmt(abs(b))," 감소")
        interpretation[i]<-paste0(context,"다른 설명변수를 고정하고 ",desc," ",scale,"가 ",change,"합니다.",if(logit)paste0(" 오즈비는 ",fmt(exp(b)),"입니다.")else if(yt=="log")paste0(" 조건부 기하평균의 비는 ",fmt(exp(b)),"입니다.")else "")
      }
    }else if(grepl("^I\\(",term)&&degree>1L){
      power<-as.integer(sub(".*\\^ *([0-9]+)\\)$","\\1",term));if(!is.na(power)){label<-paste0("(",lab_scale_label(meta$main,tr[[meta$main]]),")^",power);mathlabel<-paste0("\\left(",lab_reg_tex_scale(meta$main,tr[[meta$main]]),"\\right)^{",power,"}")}
      interpretation[i]<-paste0("다항항 계수 ",fmt(b),"; 전체 다항식을 함께 사용해 변화량 또는 기울기를 계산합니다.")
    }else if(length(interaction)&&grepl(":",term,fixed=TRUE)){
      a<-names(lookup)[vapply(lookup,function(z)z$var==interaction[1],logical(1))]; c2<-names(lookup)[vapply(lookup,function(z)z$var==interaction[2],logical(1))]
      pair<-NULL
      for(u in a)for(v in c2)if(nm %in% c(paste(u,v,sep=":"),paste(v,u,sep=":"))){label<-paste(lookup[[u]]$term,lookup[[v]]$term,sep=" × ");mathlabel<-paste(lookup[[u]]$tex,lookup[[v]]$tex,sep="\\times ");pair<-list(lookup[[u]],lookup[[v]])}
      change<-if(b>=0)paste0(fmt(b)," 증가")else paste0(fmt(abs(b))," 감소")
      interpretation[i]<-if(is.null(pair))paste0("상호작용 계수 ",fmt(b),"; 주효과와 함께 해석합니다.")else if(!pair[[1]]$factor&&!pair[[2]]$factor)paste0(pair[[2]]$desc,"가 1단위 증가할 때 ",pair[[1]]$desc,"의 기울기가 ",change,"합니다 (",scale," 척도).")else if(pair[[1]]$factor&&pair[[2]]$factor)paste0(pair[[2]]$desc,"에서 ",pair[[1]]$desc,"의 대비가 상대 기준범주 대비 ",change,"합니다 (",scale," 척도).")else {cat<-if(pair[[1]]$factor)pair[[1]]else pair[[2]];num<-if(pair[[1]]$factor)pair[[2]]else pair[[1]];paste0(cat$desc,"에서 ",num$desc,"의 기울기가 기준범주 대비 ",change,"합니다 (",scale," 척도).")}
      if(logit)interpretation[i]<-paste0(interpretation[i]," 오즈비의 비는 ",fmt(exp(b)),"입니다.")
    }else interpretation[i]<-paste0("모형 항 ",nm,"의 계수는 ",fmt(b),"입니다. 해당 모형 항의 척도에서 해석합니다.")
    equation[i]<-label;tex[i]<-mathlabel
  }
  lhs<-if(logit)"\\log\\!\\left(\\frac{\\widehat p}{1-\\widehat p}\\right)"else if(yt=="log")paste0("\\widehat{E}[\\log(",lab_tex_text(outcome),")\\mid X]")else if(yt=="sqrt")paste0("\\widehat{E}[\\sqrt{",lab_tex_text(outcome),"}\\mid X]")else if(yt=="log1p")paste0("\\widehat{E}[\\log(1+",lab_tex_text(outcome),")\\mid X]")else paste0("\\widehat{E}[",lab_tex_text(outcome),"\\mid X]")
  # Split long models into rows; use the same display precision as result tables.
  intercept<-which(coef$Term=="(Intercept)"); idx<-setdiff(seq_len(nrow(coef)),intercept)
  fragments<-vapply(idx,function(i)paste0(if(coef$Beta[i]<0)"-"else "+",fmt(abs(coef$Beta[i])),"\\,",tex[i]),character(1))
  chunks<-split(fragments,ceiling(seq_along(fragments)/3));rhs<-paste(vapply(chunks,paste,character(1),collapse=" "),collapse="\\\\ &\\quad ")
  start<-if(length(intercept))fmt(coef$Beta[intercept[1]])else "0"
  formula_tex<-paste0("\\begin{aligned}",lhs,"&=",start," ",rhs,"\\end{aligned}")
  plain<-paste0(scale," = ",start,paste(vapply(idx,function(i)paste0(if(coef$Beta[i]<0)" - "else " + ",fmt(abs(coef$Beta[i]))," * ",equation[i]),character(1)),collapse=""))
  list(tex=formula_tex,plain=plain,scale=scale,table=data.frame(Term=coef$Term,Beta=coef$Beta,Model_term=ifelse(nzchar(equation),equation,"Intercept"),Interpretation=interpretation,stringsAsFactors=FALSE),
    note=paste0("계수는 반올림하여 표시합니다. I(조건) 또는 굵은 1은 해당 조건이면 1, 아니면 0인 지시변수입니다. ",if(logit)paste0("p는 ",outcome," = ",s$positive,"의 확률입니다. ")else if(yt!="none")"결과와 CI/PI는 변환된 척도입니다. 원척도 산술평균으로 자동 역변환하지 않습니다. "else "", "계수 해석은 조건부 연관성이며 인과효과를 뜻하지 않습니다."))
}
lab_reg_fitted_ui <- function(info) {
  if(is.null(info))return(NULL)
  d<-info$table
  shiny::div(class="lab-fitted-model",shiny::h3("추정된 회귀모형 (Fitted regression model)"),lab_math_panel(info$tex,info$note,show_note=TRUE),
    shiny::h3("공변량별 계수 해석"),shiny::div(class="lab-hyp-scroll",shiny::tags$table(class="lab-hyp-table",
      shiny::tags$thead(shiny::tags$tr(lapply(c("Term","Beta","모형 항","해석"),shiny::tags$th))),
      shiny::tags$tbody(lapply(seq_len(nrow(d)),function(i)shiny::tags$tr(shiny::tags$td(d$Term[i]),shiny::tags$td(lab_display_number(d$Beta[i])),shiny::tags$td(d$Model_term[i]),shiny::tags$td(d$Interpretation[i])))))))
}
