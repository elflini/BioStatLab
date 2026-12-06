# Analysis engines: use real R statistical functions, independently of Shiny.
lab_require <- function(ok,msg) if(!isTRUE(ok)) stop(msg,call.=FALSE)
lab_num <- function(d,v) {
  lab_require(length(v)==1L && v %in% names(d) && is.numeric(d[[v]]),"Select a numeric variable.")
  clean_values(d[[v]])
}
lab_cat <- function(d,v) {
  lab_require(length(v)==1L && v %in% names(d),"Select a categorical variable.")
  as.character(clean_values(d[[v]]))
}
lab_independent <- function(d,dataset) {
  z<-lab_trial(dataset); ids<-lab_words(z$ID)
  if(length(ids) && all(ids %in% names(d))) {
    lab_require(all(stats::complete.cases(d[ids])) && !anyDuplicated(d[ids]),"Repeated/missing participant IDs: select one row per participant in Data first. Clustered/recurrent models are not implemented here.")
  } else lab_require(z$Unit=="환자","This dataset is not documented as one row per patient. Select an appropriate patient-level dataset.")
}
lab_result <- function(tables,plots=list(),note="") list(tables=tables,plots=plots,note=note)
lab_htest <- function(f,name=f$method) {
  val<-function(x,i=1L) if(length(x)>=i)unname(as.numeric(x[i])) else NA_real_
  data.frame(Test=name,Statistic=val(f$statistic),df=val(f$parameter),p_value=f$p.value,
    Estimate=val(f$estimate),CI_lower=val(f$conf.int),CI_upper=val(f$conf.int,2L),df2=val(f$parameter,2L),check.names=FALSE)
}
lab_summ_groups <- function(x,g,conf=.95) {
  t<-do.call(rbind,lapply(split(x,g),function(z)data.frame(Group="",as.list(num_summary(z,conf)),check.names=FALSE)));t$Group<-names(split(x,g));rownames(t)<-NULL;t
}
lab_shapiro <- function(x,g) {
  do.call(rbind,lapply(names(split(x,g)),function(k){z<-split(x,g)[[k]]; f<-if(length(z)>=3L && length(z)<=5000L && length(unique(z))>1L) stats::shapiro.test(z) else NULL;data.frame(Group=k,N=length(z),W=if(is.null(f))NA_real_ else unname(f$statistic),p_value=if(is.null(f))NA_real_ else f$p.value)}))
}
lab_levene <- function(x,g) {
  a<-abs(x-stats::ave(x,g,FUN=stats::median)); f<-stats::anova(stats::lm(a~g)); data.frame(Test="Brown-Forsythe (median-centered Levene)",F=f[1,"F value"],df1=f[1,"Df"],df2=f[2,"Df"],p_value=f[1,"Pr(>F)"])
}
lab_box <- function(x,g,y="Value") ggplot2::ggplot(data.frame(x=x,g=g),ggplot2::aes(g,x,fill=g))+ggplot2::geom_boxplot(alpha=.8)+ggplot2::scale_fill_manual(values=rep(lab_palette,length.out=length(unique(g))))+ggplot2::labs(x=NULL,y=y)+ggplot2::theme_minimal()+ggplot2::theme(legend.position="none")
lab_qq <- function(x,g) ggplot2::ggplot(data.frame(x=x,g=g),ggplot2::aes(sample=x))+ggplot2::stat_qq(colour="#477EA5")+ggplot2::stat_qq_line(colour="#31475E")+ggplot2::facet_wrap(~g,scales="free")+ggplot2::theme_minimal()
lab_reject <- function(stat,df,alpha,kind="t",df2=NULL) {
  if(!is.finite(stat)||!is.finite(df)||df<=0)return(NULL)
  fmt <- function(z) formatC(signif(z, 4L), format = "fg", flag = "#")
  if(kind=="t") {
    crit<-stats::qt(1-alpha/2,df)
    crit_lines <- c(-crit, crit)
    r<-max(4,abs(stat)*1.05,crit*1.35)
    x<-seq(-r,r,length.out=800)
    y<-stats::dt(x,df)
    shade<-abs(x)>=crit
  } else if(kind=="f") {
    crit<-stats::qf(1-alpha,df,df2)
    crit_lines <- crit
    x<-seq(0,max(crit*1.6,stat*1.05),length.out=800)
    y<-stats::df(x,df,df2)
    shade<-x>=crit
  } else {
    crit<-stats::qchisq(1-alpha,df)
    crit_lines <- crit
    x<-seq(0,max(crit*1.6,stat*1.05),length.out=800)
    y<-stats::dchisq(x,df)
    shade<-x>=crit
  }
  y[!is.finite(y)]<-NA_real_
  a<-data.frame(x=x,y=y,shade=shade,tail_group=ifelse(x<0,1L,2L))
  base_breaks <- pretty(range(x, finite = TRUE), n = 6)
  axis_breaks <- sort(unique(c(base_breaks, crit_lines)))
  tol <- max(diff(sort(unique(axis_breaks))), na.rm = TRUE)
  if(!is.finite(tol) || tol <= 0) tol <- max(abs(axis_breaks), 1, na.rm = TRUE) * 1e-6
  axis_labels <- vapply(axis_breaks, function(b) {
    idx <- which(abs(b - crit_lines) <= tol * 1e-4)
    if(length(idx)) paste0("crit=", fmt(crit_lines[idx[1L]])) else fmt(b)
  }, character(1))
  ggplot2::ggplot(a,ggplot2::aes(x,y))+
    ggplot2::geom_area(data=a[shade,],ggplot2::aes(group=tail_group),fill="#E5AA95",alpha=.8,na.rm=TRUE)+
    ggplot2::geom_line(na.rm=TRUE)+
    ggplot2::geom_vline(xintercept=crit_lines, colour="#8FA3B8", linewidth=.8, linetype="22", alpha=.95)+
    ggplot2::geom_vline(xintercept=stat,colour="#31475E",linewidth=1)+
    ggplot2::scale_x_continuous(breaks = axis_breaks, labels = axis_labels)+
    ggplot2::labs(x=paste(kind,"statistic"),y="Density",subtitle=paste("Rejection region, alpha =",alpha))+ggplot2::theme_minimal()
}
lab_two_groups <- function(d,s) {
  g<-lab_cat(d,s$group); x<-lab_num(d,s$y); lev<-c(s$a,s$b)
  lab_require(length(lev)==2L && length(unique(lev))==2L,"Choose two different groups.")
  ok<-!is.na(x)&!is.na(g)&g %in% lev;g<-factor(g[ok],levels=lev);x<-x[ok]
  lab_require(all(table(g)>=2L),"At least two valid observations per selected group are required.")
  list(x=x,g=g,a=x[g==lev[1]],b=x[g==lev[2]])
}
lab_t_analysis <- function(d,s,wilcox=FALSE) {
  a<-lab_num(d,s$y); conf<-1-s$alpha; paired<-s$design=="paired"; indep<-s$design=="independent"
  if(indep){z<-lab_two_groups(d,s);a<-z$a;b<-z$b;x<-z$x;g<-z$g} else if(paired){lab_require(s$y!=s$x,"Choose two different measurements.");b<-lab_num(d,s$x);ok<-!is.na(a)&!is.na(b);a<-a[ok];b<-b[ok];x<-a-b;g<-factor(rep("Difference (first - second)",length(x)))} else {a<-a[!is.na(a)];b<-NULL;x<-a;g<-factor(rep(s$y,length(x)))}
  lab_require(length(a)>=2L,"At least two complete observations are required.")
  plots<-list(Distribution=lab_box(x,g),`Normal Q-Q`=lab_qq(x,g)); tabs<-list(Summary=lab_summ_groups(x,g,conf))
  if(wilcox){
    f<-if(indep||paired)stats::wilcox.test(a,b,paired=paired,mu=s$mu,exact=NULL,correct=TRUE) else stats::wilcox.test(a,mu=s$mu,exact=NULL,correct=TRUE)
    tabs$Test<-lab_htest(f); if(indep){r<-rank(c(a,b));tabs$Ranks<-data.frame(Group=levels(g),N=c(length(a),length(b)),Rank_sum=c(sum(r[seq_along(a)]),sum(r[length(a)+seq_along(b)])))}else {q<-x-s$mu;q<-q[q!=0];r<-rank(abs(q));tabs$Ranks<-data.frame(Sign=c("Negative","Positive"),N=c(sum(q<0),sum(q>0)),Rank_sum=c(sum(r[q<0]),sum(r[q>0])))}
    return(lab_result(tabs,plots,"Wilcoxon: R chooses exact or asymptotic computation according to sample size and ties. Signed-rank assumes symmetry of differences."))
  }
  tabs$Normality<-lab_shapiro(x,g)
  f<-if(indep)stats::t.test(a,b,mu=s$mu,var.equal=FALSE,conf.level=conf) else if(paired)stats::t.test(a,b,paired=TRUE,mu=s$mu,conf.level=conf) else stats::t.test(a,mu=s$mu,conf.level=conf)
  tabs$Test<-lab_htest(f)
  if(indep){f2<-stats::t.test(a,b,mu=s$mu,var.equal=TRUE,conf.level=conf);tabs$Test<-rbind(lab_htest(f2),tabs$Test);tabs$Test$Estimate<-mean(a)-mean(b);tabs$Variance<-lab_levene(x,g)}
  tabs$Difference<-data.frame(Contrast=if(indep)paste(s$a,"-",s$b)else if(paired)paste(s$y,"-",s$x)else s$y,Estimate=if(indep||paired)mean(a)-mean(b)else mean(a),CI_lower=f$conf.int[1],CI_upper=f$conf.int[2],Null=s$mu)
  plots$`Rejection region`<-lab_reject(unname(f$statistic),unname(f$parameter),s$alpha)
  plots$`Mean difference and CI`<-ggplot2::ggplot(tabs$Difference,ggplot2::aes(Estimate,Contrast))+ggplot2::geom_vline(xintercept=s$mu,linetype=2)+ggplot2::geom_segment(ggplot2::aes(x=CI_lower,xend=CI_upper,yend=Contrast),colour="#477EA5",linewidth=1)+ggplot2::geom_point(colour="#31475E",size=3)+ggplot2::theme_minimal()
  lab_result(tabs,plots,"Two-sided tests. Independent groups: Welch and pooled Student results are both shown; the interval and rejection plot use Welch. Paired analysis uses complete pairs from the same participant row.")
}
lab_anova_analysis <- function(d,s,method) {
  x<-lab_num(d,s$y);g<-lab_cat(d,s$group);ok<-!is.na(x)&!is.na(g);h<-NULL
  if(method=="two_way"){lab_require(s$group!=s$group2,"Choose two different factors.");h<-lab_cat(d,s$group2);ok<-ok&!is.na(h)}
  x<-x[ok];g<-factor(g[ok]);lab_require(nlevels(g)>=2L && all(table(g)>=2L),"At least two groups with two observations per group are required.")
  conf<-1-s$alpha; tabs<-list(Summary=lab_summ_groups(x,g,conf)); plots<-list(Distribution=lab_box(x,g,s$y)); adjust<-s$adjust
  if(method=="kruskal"){
    f<-stats::kruskal.test(x,g);r<-rank(x); n<-length(r); ns<-table(g); rs<-tapply(r,g,mean);tie<-sum(table(x)^3-table(x))/(12*(n-1));v<-n*(n+1)/12-tie
    lab_require(v>0,"All observations are tied."); ps<-utils::combn(levels(g),2,simplify=FALSE)
    post<-do.call(rbind,lapply(ps,function(k){z<-(rs[k[1]]-rs[k[2]])/sqrt(v*(1/ns[k[1]]+1/ns[k[2]]));data.frame(A=k[1],B=k[2],Z=unname(z),p_value=2*stats::pnorm(-abs(z)))}));post$p_adjusted<-stats::p.adjust(post$p_value,adjust)
    tabs$Ranks<-data.frame(Group=names(ns),N=as.integer(ns),Rank_sum=as.numeric(rs*ns));tabs$Test<-lab_htest(f);tabs$Posthoc<-post;plots$`Rejection region`<-lab_reject(unname(f$statistic),unname(f$parameter),s$alpha,"chi")
    return(lab_result(tabs,plots,"Kruskal-Wallis with tie correction; Dunn pairwise normal approximation with selected multiplicity adjustment."))
  }
  if(method=="one_way") {
    fit<-stats::lm(x~g); a<-stats::anova(fit); ss<-a$`Sum Sq`;mse<-a$`Mean Sq`[2];df<-a$Df[2];w<-stats::oneway.test(x~g,var.equal=FALSE)
    tabs$ANOVA<-data.frame(Term=rownames(a),a,check.names=FALSE,row.names=NULL);tabs$Welch<-lab_htest(w);tabs$Normality<-lab_shapiro(x,g);tabs$Variance<-lab_levene(x,g)
    tabs$Effect_size<-data.frame(Eta_squared=ss[1]/sum(ss),Omega_squared=(ss[1]-a$Df[1]*mse)/(sum(ss)+mse))
    ps<-utils::combn(levels(g),2,simplify=FALSE);post<-do.call(rbind,lapply(ps,function(k){u<-x[g==k[1]];v<-x[g==k[2]]; dif<-mean(u)-mean(v);se<-sqrt(mse*(1/length(u)+1/length(v)));tt<-dif/se; f<-stats::t.test(u,v,conf.level=conf);data.frame(A=k[1],B=k[2],Difference=dif,pooled_t=tt,p_pooled=2*stats::pt(-abs(tt),df),p_Welch=f$p.value,CI_lower=f$conf.int[1],CI_upper=f$conf.int[2])}));post$p_pooled_adjusted<-stats::p.adjust(post$p_pooled,adjust);post$p_Welch_adjusted<-stats::p.adjust(post$p_Welch,adjust);tabs$Posthoc<-post
    plots$`Normal Q-Q`<-lab_qq(x,g);plots$`Rejection region`<-lab_reject(a$`F value`[1],a$Df[1],s$alpha,"f",df)
    return(lab_result(tabs,plots,"One-way ANOVA, Welch ANOVA, median-centered Levene; posthoc pooled MSE and Welch p-values adjusted separately. Welch intervals are unadjusted."))
  }
  h<-factor(h[ok]);lab_require(nlevels(h)>=2L && all(table(g,h)>=2L),"Two-way ANOVA requires at least two observations in every A × B cell.")
  tabs<-list(`Summary - Factor A`=lab_summ_groups(x,g,conf),`Summary - Factor B`=lab_summ_groups(x,h,conf))
  cell_summary<-do.call(rbind,lapply(levels(g),function(i)do.call(rbind,lapply(levels(h),function(j){z<-x[g==i & h==j];data.frame(Factor_A=i,Factor_B=j,as.list(num_summary(z,conf)),check.names=FALSE,row.names=NULL)}))))
  names(tabs[[1]])[1]<-s$group;names(tabs[[2]])[1]<-s$group2;names(cell_summary)[1:2]<-c(s$group,s$group2);rownames(cell_summary)<-NULL;tabs$`Summary - A x B`<-cell_summary
  model<-if(is.null(s$anova_model)) "interaction" else s$anova_model
  direction<-if(is.null(s$subgroup)) "a_within_b" else s$subgroup
  approach<-if(is.null(s$subgroup_method)) "pooled" else s$subgroup_method
  lab_require(model %in% c("main","interaction"),"Invalid ANOVA model.")
  lab_require(direction %in% c("none","a_within_b","b_within_a","both"),"Invalid subgroup direction.")
  lab_require(approach %in% c("pooled","separate"),"Invalid subgroup analysis method.")
  # Both fits use exactly the same complete cases and sum contrasts.
  main<-stats::lm(x~g+h,contrasts=list(g="contr.sum",h="contr.sum"))
  full<-stats::lm(x~g*h,contrasts=list(g="contr.sum",h="contr.sum"))
  f<-if(model=="main")main else full
  mm<-stats::model.matrix(f);rank<-f$rank;df<-stats::df.residual(f);sse<-sum(stats::residuals(f)^2)
  lab_require(df>0&&rank==ncol(mm)&&sse>0,"Selected model is singular or residual variance is zero.")
  at<-attr(mm,"assign");terms<-attr(stats::terms(f),"term.labels")
  a<-do.call(rbind,lapply(seq_along(terms),function(i){reduced<-stats::lm.fit(mm[,at!=i,drop=FALSE],x);ss<-max(0,sum(reduced$residuals^2)-sse);dff<-rank-reduced$rank;F<-ss/dff/(sse/df);data.frame(Term=terms[i],SS=ss,df=dff,df2=df,MS=ss/dff,F=F,p_value=stats::pf(F,dff,df,lower.tail=FALSE),Partial_eta_squared=ss/(ss+sse))}))
  a$Term<-c(s$group,s$group2,if(model=="interaction")paste(s$group,s$group2,sep=" : "))
  a<-rbind(a,data.frame(Term="Residuals",SS=sse,df=df,df2=NA_real_,MS=sse/df,F=NA_real_,p_value=NA_real_,Partial_eta_squared=NA_real_))
  tabs$`Type III ANOVA`<-a
  tabs$`Model fit`<-do.call(rbind,lapply(c("Main effects","Interaction"),function(k){m<-if(k=="Main effects")main else full;sm<-summary(m);data.frame(Model=k,Selected=(k==(if(model=="main")"Main effects"else "Interaction")),N=stats::nobs(m),Residual_df=stats::df.residual(m),SSE=sum(stats::residuals(m)^2),R_squared=sm$r.squared,Adjusted_R_squared=sm$adj.r.squared,AIC=stats::AIC(m),BIC=stats::BIC(m))}))
  cmp<-stats::anova(main,full)
  tabs$`Interaction model comparison`<-data.frame(Test="Main effects vs interaction",df=cmp$Df[2],df2=cmp$Res.Df[2],SS=cmp$`Sum of Sq`[2],F=cmp$F[2],p_value=cmp$`Pr(>F)`[2])
  cells<-expand.grid(g=levels(g),h=levels(h));cells$g<-factor(cells$g,levels=levels(g));cells$h<-factor(cells$h,levels=levels(h))
  pr<-stats::predict(f,cells,interval="confidence",level=conf);cells<-cbind(cells,as.data.frame(pr));cells$N<-as.numeric(table(g,h));cells$Observed_mean<-as.numeric(tapply(x,list(g,h),mean));tabs$`Cell means`<-cells
  tabs$Normality<-lab_shapiro(stats::residuals(f),factor(rep("Residuals",length(x))));tabs$Variance<-lab_levene(x,interaction(g,h))
  # Simple-effect omnibus and pairwise tests, in either direction. The pooled
  # approach uses the selected model covariance; separate fits use each stratum's MSE.
  newmm<-stats::model.matrix(stats::delete.response(stats::terms(f)),cells,contrasts.arg=f$contrasts);V<-stats::vcov(f)
  # Equal-weight marginal means from the selected factorial model.
  for(aa in c(TRUE,FALSE)){
    lev<-levels(if(aa)g else h); M<-do.call(rbind,lapply(lev,function(k)colMeans(newmm[if(aa)cells$g==k else cells$h==k,,drop=FALSE])))
    posthoc<-do.call(rbind,lapply(utils::combn(seq_along(lev),2,simplify=FALSE),function(pair){L<-M[pair[1],]-M[pair[2],];est<-sum(L*stats::coef(f));se<-sqrt(max(0,drop(L%*%V%*%L)));tt<-if(se>0)est/se else NA_real_;crit<-stats::qt(1-s$alpha/2,df);data.frame(A=lev[pair[1]],B=lev[pair[2]],Difference=est,SE=se,df=df,t=tt,CI_lower=est-crit*se,CI_upper=est+crit*se,p_value=2*stats::pt(-abs(tt),df))}))
    posthoc$p_adjusted<-stats::p.adjust(posthoc$p_value,adjust);tabs[[if(aa)"Posthoc - Factor A" else "Posthoc - Factor B"]]<-posthoc
  }
  pp<-list(); omnibus<-list()
  simple_direction<-if(is.null(s$simple_direction))direction else s$simple_direction
  lab_require(simple_direction %in% c("none","a_within_b","b_within_a","both"),"Invalid simple effect direction.")
  for(pass in c("subgroup","simple")){
  current_direction<-if(pass=="subgroup")direction else simple_direction
  current_approach<-if(pass=="subgroup")approach else "pooled"
  directions<-switch(current_direction,none=character(),a_within_b="a_within_b",b_within_a="b_within_a",both=c("a_within_b","b_within_a"))
  for(dr in directions){
    aa<-dr=="a_within_b";within<-if(aa)h else g;tested<-if(aa)g else h
    wname<-if(aa)s$group2 else s$group;tname<-if(aa)s$group else s$group2
    for(k in levels(within)){
      ix<-which(if(aa)cells$h==k else cells$g==k);lev<-as.character(if(aa)cells$g[ix] else cells$h[ix]);K<-length(ix)
      if(current_approach=="pooled"){
        M<-newmm[ix,,drop=FALSE];beta<-stats::coef(f);covar<-V;dd<-df
      }else{
        idx<-within==k;z<-data.frame(y=x[idx],factor_level=factor(tested[idx],levels=lev));subfit<-stats::lm(y~factor_level,z)
        nd<-data.frame(factor_level=factor(lev,levels=lev));M<-stats::model.matrix(stats::delete.response(stats::terms(subfit)),nd,contrasts.arg=subfit$contrasts)
        beta<-stats::coef(subfit);covar<-stats::vcov(subfit);dd<-stats::df.residual(subfit)
      }
      tag<-paste0(wname," = ",k," / ",tname);valid<-dd>0&&all(is.finite(covar))&&any(diag(covar)>0)
      L<-sweep(M[-1,,drop=FALSE],2,M[1,],"-");est<-drop(L%*%beta);C<-L%*%covar%*%t(L)
      Fstat<-if(valid)tryCatch(drop(crossprod(est,solve(C,est)))/(K-1L),error=function(e)NA_real_)else NA_real_
      if(pass=="subgroup")omnibus[[length(omnibus)+1L]]<-data.frame(Test=tag,Stratifier=wname,Level=k,Factor=tname,N=sum(within==k),df=K-1L,df2=dd,F=Fstat,p_value=stats::pf(Fstat,K-1L,dd,lower.tail=FALSE))
      if(pass=="simple")for(pair in utils::combn(seq_len(K),2,simplify=FALSE)){
        L<-M[pair[1],]-M[pair[2],];est<-sum(L*beta);se<-sqrt(max(0,drop(L%*%covar%*%L)));tt<-if(valid&&is.finite(se)&&se>0)est/se else NA_real_;crit<-stats::qt(1-s$alpha/2,dd)
        pp[[length(pp)+1L]]<-data.frame(Within=tag,Stratifier=wname,Level=k,Factor=tname,A=lev[pair[1]],B=lev[pair[2]],Difference=est,SE=se,df=dd,t=tt,CI_lower=if(is.finite(tt))est-crit*se else NA_real_,CI_upper=if(is.finite(tt))est+crit*se else NA_real_,p_value=2*stats::pt(-abs(tt),dd))
      }
    }
  }
  }
  plots<-list(`Interaction plot`=ggplot2::ggplot(cells,ggplot2::aes(g,fit,colour=h,group=h))+ggplot2::geom_line()+ggplot2::geom_point()+ggplot2::geom_errorbar(ggplot2::aes(ymin=lwr,ymax=upr),width=.08)+ggplot2::labs(x=s$group,y=s$y,colour=s$group2,subtitle=if(model=="main")"Additive model: fitted cell means and pointwise CI"else "Interaction model: fitted cell means and pointwise CI")+ggplot2::theme_minimal(),`Residual Q-Q`=lab_qq(stats::residuals(f),factor(rep("Residuals",length(x)))))
  if(length(omnibus)){
    om<-do.call(rbind,omnibus);om$p_adjusted<-stats::p.adjust(om$p_value,adjust);tabs$`Subgroup ANOVA`<-om
  }
  if(length(pp)){
    post<-do.call(rbind,pp);post$p_adjusted<-stats::p.adjust(post$p_value,adjust);tabs$`Simple effects`<-post
    post$Contrast<-paste(post$A,"−",post$B);plots$`Subgroup contrasts and CI`<-ggplot2::ggplot(post,ggplot2::aes(Difference,Contrast))+ggplot2::geom_vline(xintercept=0,linetype=2,colour="#888888")+ggplot2::geom_segment(ggplot2::aes(x=CI_lower,xend=CI_upper,yend=Contrast),colour="#477EA5",linewidth=.8,na.rm=TRUE)+ggplot2::geom_point(colour="#31475E",size=2,na.rm=TRUE)+ggplot2::facet_wrap(~Within,scales="free_y")+ggplot2::labs(x="Mean difference (pointwise CI; not multiplicity-adjusted)",y=NULL)+ggplot2::theme_minimal()
  }
  lab_result(tabs,plots,paste0("Selected model: ",if(model=="main")"main effects (additive)"else "A × B interaction",". Type III tests with sum contrasts; both models use the same complete cases. ",if(direction=="none")"Subgroup analysis not requested."else if(approach=="pooled")"Subgroup omnibus tests use the selected model residual variance."else "Subgroup ANOVA fits a separate one-way model in each stratum with its own residual variance."," Marginal pairwise comparisons use equal-weight estimated marginal means, with adjustment separately for each factor. Simple effects use the selected factorial model, with direction selected independently. Under an additive model, model-based simple contrasts are equal across strata. Multiplicity adjustment is applied separately across displayed subgroup omnibus tests and simple-effect pairwise contrasts. Pointwise confidence intervals are unadjusted. A significant result in one subgroup but not another does not establish interaction; use the nested model comparison."))
}
lab_matrix <- function(m) {m<-as.matrix(m);data.frame(Group=if(is.null(rownames(m)))seq_len(nrow(m))else rownames(m),as.data.frame.matrix(m),row.names=NULL,check.names=FALSE)}
lab_count_table <- function(m,mode="row") {
  n<-sum(m); full<-stats::addmargins(m); if(mode=="count")return(lab_matrix(full))
  den<-switch(mode,row=matrix(rowSums(full[,seq_len(ncol(m)),drop=FALSE]),nrow(full),ncol(full)),column=matrix(colSums(full[seq_len(nrow(m)),,drop=FALSE]),nrow(full),ncol(full),byrow=TRUE),total=matrix(n,nrow(full),ncol(full)))
  fmt<-matrix(paste0(full," (",ifelse(den>0,sprintf("%.1f%%",100*full/den),"NA"),")"),nrow(full),dimnames=dimnames(full));lab_matrix(fmt)
}
lab_cat_plot <- function(m) {a<-as.data.frame(m);names(a)<-c("Group","Category","N");ggplot2::ggplot(a,ggplot2::aes(Group,N,fill=Category))+ggplot2::geom_col(position="dodge")+ggplot2::scale_fill_manual(values=rep(lab_palette,length.out=ncol(m)))+ggplot2::theme_minimal()}
lab_binary <- function(d,v,pos) {
  x<-lab_cat(d,v); lev<-unique(stats::na.omit(x));lab_require(length(lev)==2L && pos %in% lev,"Select a binary variable and its positive level.");ifelse(is.na(x),NA_integer_,as.integer(x==pos))
}
lab_binom_ci <- function(k,n,alpha) if(n>0) unname(stats::binom.test(k,n,conf.level=1-alpha)$conf.int) else c(NA_real_,NA_real_)
lab_risk_teaching_plot <- function(n1,n2,p_ref,p_obs,alpha=.05) {
  p <- seq(.01,.99,by=.005); q <- p_ref
  z <- stats::qnorm(1-alpha/2)
  rr <- p/q; or <- (p/(1-p))/(q/(1-q))
  sr <- sqrt((1-p)/(n1*p)+(1-q)/(n2*q))
  so <- sqrt(1/(n1*p*(1-p))+1/(n2*q*(1-q)))
  dat <- rbind(data.frame(Risk=p,Measure="Risk ratio",Estimate=rr,Lower=rr*exp(-z*sr),Upper=rr*exp(z*sr)),
               data.frame(Risk=p,Measure="Odds ratio",Estimate=or,Lower=or*exp(-z*so),Upper=or*exp(z*so)))
  ggplot2::ggplot(dat,ggplot2::aes(Risk,Estimate,colour=Measure,fill=Measure))+
    ggplot2::geom_hline(yintercept=1,linetype=2,colour="grey55")+
    ggplot2::geom_ribbon(ggplot2::aes(ymin=Lower,ymax=Upper),alpha=.15,colour=NA)+
    ggplot2::geom_line(linewidth=1)+
    ggplot2::geom_vline(xintercept=p_obs,linetype=3,colour="grey45")+
    ggplot2::geom_point(data=data.frame(Risk=rep(p_obs,2),Measure=c("Risk ratio","Odds ratio"),Estimate=c(p_obs/q,(p_obs/(1-p_obs))/(q/(1-q)))),size=3)+
    ggplot2::scale_colour_manual(values=c("Risk ratio"="#477EA5","Odds ratio"="#C28A45"))+
    ggplot2::scale_fill_manual(values=c("Risk ratio"="#477EA5","Odds ratio"="#C28A45"))+
    ggplot2::scale_y_log10()+ggplot2::coord_cartesian(ylim=c(.001,1000))+
    ggplot2::labs(x="Group A event risk",y="Effect estimate (log scale)",colour=NULL,fill=NULL,
      subtitle=paste0("Group B risk = ",round(q,3)," | N A = ",n1," | N B = ",n2," | ",100*(1-alpha),"% approximate CI"))+
    ggplot2::theme_minimal()+ggplot2::theme(legend.position="bottom")
}

lab_cat_analysis <- function(d,s,method) {
  if(method=="chi") {
    x<-lab_cat(d,s$group);y<-lab_cat(d,s$group2);lab_require(s$group!=s$group2,"Choose distinct variables.");ok<-!is.na(x)&!is.na(y);m<-table(x[ok],y[ok]);lab_require(all(dim(m)>=2L)&&all(rowSums(m)>0)&&all(colSums(m)>0),"At least two observed categories per variable are required.");f<-stats::chisq.test(m,correct=FALSE)
    a<-lab_htest(f);if(all(dim(m)==2L))a<-rbind(a,lab_htest(stats::fisher.test(m)))
    tabs<-list(Contingency=lab_count_table(m,s$mode),Expected=lab_matrix(f$expected),`Pearson residuals`=lab_matrix(f$residuals),`Cell contributions`=lab_matrix(f$residuals^2),Test=a,`Effect size and assumptions`=data.frame(N=sum(m),Cramers_V=sqrt(unname(f$statistic)/(sum(m)*min(dim(m)-1))),Minimum_expected=min(f$expected),Expected_below_5=sum(f$expected<5),Percent_below_5=100*mean(f$expected<5)))
    return(lab_result(tabs,list(Counts=lab_cat_plot(m),`Rejection region`=lab_reject(unname(f$statistic),unname(f$parameter),s$alpha,"chi")),"Pearson test without continuity correction; Fisher exact test for 2 × 2 only."))
  }
  if(method=="risk") {
    x<-lab_cat(d,s$group);y<-lab_binary(d,s$event,s$positive);lab_require(s$group!=s$event,"Choose distinct exposure and outcome variables.");lev<-c(s$a,s$b);lab_require(length(unique(lev))==2L,"Choose distinct exposure and reference levels.");ok<-!is.na(x)&!is.na(y)&x %in% lev;m<-table(factor(x[ok],levels=lev),factor(y[ok],levels=c(1,0),labels=c("Event","No event")));n<-rowSums(m);lab_require(all(n>0),"Both groups must have observations.")
    a<-m[1,1];b<-m[1,2];c0<-m[2,1];dd<-m[2,2];p<-a/n[1];q<-c0/n[2];z<-stats::qnorm(1-s$alpha/2);rd<-p-q;se<-sqrt(p*(1-p)/n[1]+q*(1-q)/n[2]);m2<-if(any(m==0))m+.5 else m; aa<-m2[1,1];bb<-m2[1,2];cc<-m2[2,1];ee<-m2[2,2];rr<-(aa/(aa+bb))/(cc/(cc+ee));or<-aa*ee/(bb*cc);ser<-sqrt(1/aa-1/(aa+bb)+1/cc-1/(cc+ee));seo<-sqrt(1/aa+1/bb+1/cc+1/ee)
    t<-data.frame(Measure=c("Risk difference","Risk ratio","Odds ratio"),Estimate=c(rd,rr,or),Lower=c(rd-z*se,exp(log(rr)-z*ser),exp(log(or)-z*seo)),Upper=c(rd+z*se,exp(log(rr)+z*ser),exp(log(or)+z*seo)))
    return(lab_result(list(Contingency=lab_count_table(m,"row"),Risk=data.frame(Group=lev,Events=m[,1],N=n,Risk=c(p,q)),Effects=t),list(Counts=lab_cat_plot(m)),paste("Wald RD and log-Wald RR/OR intervals.",if(any(m==0))"0.5 added to every cell for RR and OR only (including point estimates)." else "No zero-cell correction.")))
  }
  if(method=="mcnemar") {
    if(s$design=="threshold") {lab_require(s$y!=s$x,"Choose different paired measurements.");a<-lab_num(d,s$y);b<-lab_num(d,s$x);a<-as.integer(a<s$cut);b<-as.integer(b<s$cut)} else {a<-lab_binary(d,s$group,s$a);b<-lab_binary(d,s$group2,s$b);lab_require(s$group!=s$group2,"Choose different paired variables.")}
    m<-table(factor(a,levels=0:1),factor(b,levels=0:1));lab_require(sum(m)>0,"No complete pairs.");b0<-m[1,2];c0<-m[2,1];n<-b0+c0
    t<-if(n>0)rbind(lab_htest(stats::mcnemar.test(m,correct=FALSE)),lab_htest(stats::mcnemar.test(m,correct=TRUE)),lab_htest(stats::binom.test(b0,n,p=.5))) else data.frame(Test="No discordant pairs",Statistic=0,df=1,p_value=NA_real_,Estimate=NA_real_,CI_lower=NA_real_,CI_upper=NA_real_,df2=NA_real_)
    return(lab_result(list(Contingency=lab_count_table(m,"total"),Discordance=data.frame(B=b0,C=c0,Pairs=sum(m)),Test=t),if(n>0)list(`Rejection region`=lab_reject((b0-c0)^2/n,1,s$alpha,"chi"))else list(),"Paired observations: discordance only. Exact p-value is from the binomial test. Threshold mode: both numeric measurements are positive below the same cutoff."))
  }
  # diagnostic score with explicit outcome/reference coding, no package dependency
  x<-lab_num(d,s$y);y<-lab_binary(d,s$event,s$positive);ok<-!is.na(x)&!is.na(y);x<-x[ok];y<-y[ok];lab_require(length(unique(y))==2L,"Both reference states must be present.");score<-if(s$direction=="lt")-x else x;cut<-if(s$direction=="lt")-s$cut else s$cut; pred<-if(s$direction=="lt")score>cut else score>=cut
  tp<-sum(pred&y==1);fp<-sum(pred&y==0);fn<-sum(!pred&y==1);tn<-sum(!pred&y==0);m<-matrix(c(tp,fn,fp,tn),2,dimnames=list(Predicted=c("Positive","Negative"),Reference=c("Positive","Negative")))
  k<-c(tp,tn,tp,tn,tp+tn);n<-c(tp+fn,tn+fp,tp+fp,tn+fn,length(y));ci<-t(vapply(seq_along(k),function(i)lab_binom_ci(k[i],n[i],s$alpha),numeric(2)));se<-tp/(tp+fn);sp<-tn/(tn+fp);auc<-(sum(rank(score)[y==1])-sum(y==1)*(sum(y==1)+1)/2)/(sum(y==1)*sum(y==0))
  tab<-data.frame(Metric=c("Sensitivity","Specificity","PPV","NPV","Accuracy","LR+","LR-","AUC"),Estimate=c(k/n,se/(1-sp),(1-se)/sp,auc),Lower=c(ci[,1],rep(NA_real_,3)),Upper=c(ci[,2],rep(NA_real_,3)))
  ord<-order(score,decreasing=TRUE);end<-cumsum(rle(score[ord])$lengths);roc<-data.frame(FPR=c(0,cumsum(y[ord]==0)[end]/sum(y==0)),TPR=c(0,cumsum(y[ord]==1)[end]/sum(y==1)))
  p<-ggplot2::ggplot(roc,ggplot2::aes(FPR,TPR))+ggplot2::geom_abline(slope=1,intercept=0,linetype=2,colour="grey70")+ggplot2::geom_line(colour="#477EA5",linewidth=1)+ggplot2::geom_point(data=data.frame(FPR=1-sp,TPR=se),colour="#31475E",size=3)+ggplot2::coord_equal()+ggplot2::labs(x="1 - Specificity",y="Sensitivity",subtitle=paste("AUC =",round(auc,4)))+ggplot2::theme_minimal()
  lab_result(list(`Confusion matrix`=lab_matrix(m),Metrics=tab,`ROC coordinates`=roc),list(ROC=p),"Exact binomial confidence intervals for proportions; AUC uses midranks. ROC is a teaching comparison, not validation of a clinical diagnostic test.")
}
# Right-censored, single event survival engines; no automatic event-code guessing.
lab_surv_frame <- function(d,s,types,model=FALSE) {
  t<-lab_num(d,s$time);status<-lab_cat(d,s$event);lab_require(length(s$positive)==1L && length(s$censor)==1L && s$positive!=s$censor,"Choose distinct event and censor codes.");valid<-unique(stats::na.omit(status));lab_require(s$positive %in% valid && s$censor %in% valid,"Both event and censor codes must be observed.");lab_require(all(valid %in% c(s$positive,s$censor)),"Additional event codes exist. Ordinary right-censored models require two codes; select an endpoint explicitly in Data first. Do not treat competing events as censoring by default.")
  f<-data.frame(time=t,event=ifelse(is.na(status),NA_integer_,as.integer(status==s$positive)))
  if(length(s$group)&&nzchar(s$group))f$group<-factor(lab_cat(d,s$group)) else f$group<-factor(rep("Overall",nrow(d)))
  covs<-if(model)unique(s$covariates)else character();covs<-setdiff(covs,c(s$time,s$event));map<-if(length(covs))stats::setNames(paste0("v",seq_along(covs)),covs)else stats::setNames(character(),character())
  for(v in covs){f[[map[[v]]]]<-if(identical(unname(types[v]),"category"))factor(lab_cat(d,v))else lab_num(d,v)}
  f<-droplevels(f[stats::complete.cases(f),,drop=FALSE]);lab_require(nrow(f)>2L && sum(f$event)>0L && all(f$time>=0),"Need nonnegative follow-up and at least one event.")
  list(frame=f,map=map)
}
lab_km_frame <- function(f,conf=.95) {
  fit<-survival::survfit(survival::Surv(time,event)~group,data=f,conf.int=conf);n<-length(fit$time);g<-if(is.null(fit$strata))rep(levels(f$group)[1],n)else rep(sub("^group=","",names(fit$strata)),fit$strata)
  a<-data.frame(Group=g,Time=fit$time,Risk=fit$n.risk,Events=fit$n.event,Censored=fit$n.censor,Survival=fit$surv,Lower=fit$lower,Upper=fit$upper)
  zero<-data.frame(Group=levels(f$group),Time=0,Survival=1,Lower=1,Upper=1);pdat<-rbind(zero,a[c("Group","Time","Survival","Lower","Upper")]);pdat<-pdat[order(pdat$Group,pdat$Time),];plot<-ggplot2::ggplot(pdat,ggplot2::aes(Time,Survival,colour=Group))+ggplot2::geom_step(linewidth=.9)+ggplot2::geom_step(ggplot2::aes(y=Lower),linetype=3,alpha=.65)+ggplot2::geom_step(ggplot2::aes(y=Upper),linetype=3,alpha=.65)+ggplot2::geom_point(data=a[a$Censored>0,],shape=3,size=1.4)+ggplot2::coord_cartesian(ylim=c(0,1))+ggplot2::theme_minimal()+ggplot2::labs(y="Survival probability")
  grid<-seq(0,max(f$time),length.out=6);risk<-do.call(rbind,lapply(levels(f$group),function(k)data.frame(Group=k,Time=grid,N_risk=vapply(grid,function(t)sum(f$time[f$group==k]>=t),integer(1)))))
  rp<-ggplot2::ggplot(risk,ggplot2::aes(Time,Group,label=N_risk))+ggplot2::geom_text()+ggplot2::scale_x_continuous(breaks=grid,labels=function(x)format(round(x,1),trim=TRUE))+ggplot2::labs(title="Number at risk",x="Time",y=NULL)+ggplot2::theme_minimal()
  med<-summary(fit)$table;if(is.null(dim(med)))med<-matrix(med,nrow=1,dimnames=list(levels(f$group)[1],names(med)));med<-data.frame(Group=rownames(med),med,row.names=NULL,check.names=FALSE)
  points<-do.call(rbind,lapply(levels(f$group),function(k){z<-a[a$Group==k,];gmax<-max(f$time[f$group==k]);ts<-grid[grid<=gmax];j<-findInterval(ts,z$Time);data.frame(Group=k,Time=ts,Survival=c(1,z$Survival)[j+1],Lower=c(1,z$Lower)[j+1],Upper=c(1,z$Upper)[j+1])}))
  list(fit=fit,table=a,median=med,risk=risk,points=points,plot=plot,riskplot=rp)
}
lab_rmst <- function(f,tau) {do.call(rbind,lapply(levels(f$group),function(g){z<-f[f$group==g,];fit<-survival::survfit(survival::Surv(time,event)~1,data=z);t<-fit$time[fit$time<tau];s<-fit$surv[fit$time<tau];data.frame(Group=g,Tau=tau,RMST=sum(diff(c(0,t,tau))*c(1,s)))}))}
lab_logrank <- function(f,rho=0) {
  if(rho %in% c(0,1)){z<-survival::survdiff(survival::Surv(time,event)~group,data=f,rho=rho);df<-length(z$n)-1;return(data.frame(Statistic=z$chisq,df=df,p_value=stats::pchisq(z$chisq,df,lower.tail=FALSE)))}
  lev<-levels(f$group);k<-length(lev);U<-numeric(k);V<-matrix(0,k,k)
  for(t in sort(unique(f$time[f$event==1]))){n<-as.numeric(table(factor(f$group[f$time>=t],levels=lev)));d<-as.numeric(table(factor(f$group[f$time==t&f$event==1],levels=lev)));N<-sum(n);D<-sum(d);if(N<=1)next;p<-n/N;w<-if(rho==2)N else sqrt(N);U<-U+w*(d-D*p);V<-V+w^2*D*(N-D)/(N-1)*(diag(p,nrow=k)-tcrossprod(p))}
  e<-eigen(V,symmetric=TRUE);ok<-e$values>max(1,max(abs(e$values)))*1e-10;df<-sum(ok);lab_require(df>0,"No informative risk sets.");stat<-sum(drop(crossprod(e$vectors[,ok,drop=FALSE],U))^2/e$values[ok]);data.frame(Statistic=stat,df=df,p_value=stats::pchisq(stat,df,lower.tail=FALSE))
}
lab_survival_analysis <- function(d,s,method,types) {
  z<-lab_surv_frame(d,s,types,method %in% c("cox","aft"));f<-z$frame;conf<-1-s$alpha;km<-lab_km_frame(f,conf);tau<-min(tapply(f$time,f$group,max));tabs<-list(`KM summary`=km$median,`KM steps`=km$table,`Number at risk`=km$risk,`Survival at selected times`=km$points,RMST=lab_rmst(f,tau));plots<-list(`Kaplan-Meier`=km$plot,`Number at risk`=km$riskplot)
  if(method=="km") {r<-survival::survfit(survival::Surv(time,1-event)~group,data=f);rr<-summary(r)$table;if(is.null(dim(rr)))rr<-matrix(rr,nrow=1,dimnames=list(levels(f$group)[1],names(rr)));tabs$`Reverse KM`<-data.frame(Group=rownames(rr),rr,row.names=NULL,check.names=FALSE);return(lab_result(tabs,plots,paste("RMST point estimates truncated at common maximum follow-up:",round(tau,3),". Reverse KM estimates follow-up.")))}
  if(method=="logrank") {lab_require(nlevels(f$group)>=2L,"Select a grouping variable with at least two levels.");rho<-s$rho;test<-lab_logrank(f,rho);ps<-utils::combn(levels(f$group),2,simplify=FALSE);pairs<-do.call(rbind,lapply(ps,function(k)cbind(data.frame(A=k[1],B=k[2]),lab_logrank(droplevels(f[f$group %in% k,]),rho))));pairs$p_adjusted<-stats::p.adjust(pairs$p_value,s$adjust);tabs$Test<-test;tabs$Pairwise<-pairs;plots$`Rejection region`<-lab_reject(test$Statistic,test$df,s$alpha,"chi");return(lab_result(tabs,plots,"Log-rank and Peto-Peto use survdiff; Gehan-Breslow and Tarone-Ware use risk-set size and square-root risk-set weights. Pairwise multiplicity adjustment."))}
  rhs<-unname(z$map);if(length(s$group)&&nzchar(s$group)&&nlevels(f$group)>1L&&!s$group %in% names(z$map))rhs<-c("group",rhs)
  if(method=="parametric")rhs<-character()
  for(v in rhs)if(is.factor(f[[v]]))lab_require(nlevels(f[[v]])>1L,paste("Only one observed level:",v))
  fo<-stats::reformulate(if(length(rhs))rhs else "1",response="survival::Surv(time,event)")
  if(method=="cox") {
    lab_require(length(rhs)>0,"Choose at least one predictor.");fit<-survival::coxph(fo,data=f,x=TRUE,model=TRUE,ties="efron");sm<-summary(fit);ci<-stats::confint(fit,level=conf);coef<-data.frame(Term=rownames(sm$coefficients),Beta=sm$coefficients[,1],HR=exp(sm$coefficients[,1]),Lower=exp(ci[,1]),Upper=exp(ci[,2]),p_value=sm$coefficients[,5],row.names=NULL);tabs<-list(`Adjusted hazard ratios`=coef,Fit=data.frame(N=fit$n,Events=fit$nevent,LogLik=as.numeric(stats::logLik(fit)),AIC=stats::AIC(fit)))
    crude<-lapply(rhs,function(v){m<-survival::coxph(stats::reformulate(v,response="survival::Surv(time,event)"),data=f,ties="efron");q<-summary(m)$coefficients;cc<-stats::confint(m,level=conf);data.frame(Predictor=v,Term=rownames(q),HR=exp(q[,1]),Lower=exp(cc[,1]),Upper=exp(cc[,2]),p_value=q[,5],row.names=NULL)});tabs$`Crude hazard ratios`<-do.call(rbind,crude)
    ph<-survival::cox.zph(fit);tabs$`PH test`<-data.frame(Term=rownames(ph$table),ph$table,row.names=NULL);r<-stats::residuals(fit,type="martingale");dfb<-stats::residuals(fit,type="dfbeta");if(is.null(dim(dfb)))dfb<-matrix(dfb,ncol=1);tabs$`Observation diagnostics`<-data.frame(Row=rownames(f),Martingale=unname(r),Max_abs_DFBETA=apply(abs(dfb),1,max))
    forest<-ggplot2::ggplot(coef,ggplot2::aes(HR,Term))+ggplot2::geom_vline(xintercept=1,linetype=2)+ggplot2::geom_segment(ggplot2::aes(x=Lower,xend=Upper,yend=Term),colour="#477EA5")+ggplot2::geom_point(colour="#31475E")+ggplot2::scale_x_log10()+ggplot2::theme_minimal()
    pd<-data.frame(Time=rep(ph$x,ncol(ph$y)),Residual=as.vector(ph$y),Term=rep(colnames(ph$y),each=nrow(ph$y)));plots<-list(`Hazard ratio`=forest,`Scaled Schoenfeld`=ggplot2::ggplot(pd,ggplot2::aes(Time,Residual))+ggplot2::geom_point(alpha=.3)+ggplot2::geom_smooth(method="loess",se=FALSE)+ggplot2::facet_wrap(~Term,scales="free_y")+ggplot2::theme_minimal(),`Martingale residuals`=ggplot2::ggplot(data.frame(Time=f$time,Residual=r),ggplot2::aes(Time,Residual))+ggplot2::geom_point(alpha=.5)+ggplot2::geom_hline(yintercept=0,linetype=2)+ggplot2::theme_minimal())
    ll<-km$table;ll<-ll[ll$Time>0 & ll$Survival>0 & ll$Survival<1,];plots$`Log-minus-log`<-ggplot2::ggplot(ll,ggplot2::aes(log(Time),log(-log(Survival)),colour=Group))+ggplot2::geom_step()+ggplot2::theme_minimal();tabs$`Variable coding`<-data.frame(Model_term=c(if("group" %in% rhs)"group",unname(z$map)),Variable=c(if("group" %in% rhs)s$group,names(z$map)))
    nd<-f[1,,drop=FALSE];for(v in rhs)nd[[v]]<-if(is.factor(f[[v]]))factor(levels(f[[v]])[1],levels=levels(f[[v]]))else stats::median(f[[v]])
    if("group" %in% rhs){nd<-nd[rep(1,nlevels(f$group)),,drop=FALSE];nd$group<-factor(levels(f$group),levels=levels(f$group))}
    bh<-survival::basehaz(fit,centered=FALSE);lp<-stats::predict(fit,newdata=nd,type="lp",reference="zero");pr<-do.call(rbind,lapply(seq_len(nrow(nd)),function(i)data.frame(Profile=if("group" %in% rhs)as.character(nd$group[i])else "Reference profile",Time=bh$time,Survival=exp(-bh$hazard*exp(lp[i])))));tabs$`Conditional survival`<-pr;tabs$`Prediction profile`<-nd[rhs];plots$`Conditional survival`<-ggplot2::ggplot(pr,ggplot2::aes(Time,Survival,colour=Profile))+ggplot2::geom_step()+ggplot2::theme_minimal()+ggplot2::labs(subtitle="Median numeric covariates; first factor levels")
    return(lab_result(tabs,plots,"Cox PH (Efron ties), complete-case analysis; reference levels are first factor levels. Conditional survival uses median numeric covariates and first factor levels. Schoenfeld test uses cox.zph default KM transform. No time-dependent or stratified Cox in this release."))
  }
  lab_require(all(f$time>0),"Parametric/AFT distributions require positive follow-up.")
  if(method=="parametric") {
    # Intercept-only likelihood comparisons on the identical set of observations.
    distr<-c("exp","weibull","gompertz","lnorm","llogis","gamma","gengamma");fits<-lapply(distr,function(k)tryCatch(flexsurv::flexsurvreg(fo,data=f,dist=k,cl=conf),error=function(e)e));names(fits)<-distr;grid<-seq(max(min(f$time)/10,1e-8),max(f$time),length.out=150)
    comp<-do.call(rbind,lapply(distr,function(k){m<-fits[[k]];if(inherits(m,"error"))return(data.frame(Distribution=k,LogLik=NA_real_,AIC=NA_real_,BIC=NA_real_,Status=conditionMessage(m)));ll<-as.numeric(stats::logLik(m));np<-length(m$coefficients);data.frame(Distribution=k,LogLik=ll,AIC=-2*ll+2*np,BIC=-2*ll+log(nrow(f))*np,Status="Fitted")}));tabs<-list(`Model comparison`=comp);ok<-distr[!vapply(fits,inherits,logical(1),"error")];lab_require(length(ok)>0,"No distribution could be fitted.")
    est<-do.call(rbind,lapply(ok,function(k){m<-fits[[k]];data.frame(Distribution=k,Parameter=rownames(m$res),m$res,row.names=NULL,check.names=FALSE)}));tabs$Parameters<-est
    makecurve<-function(type)do.call(rbind,lapply(ok,function(k){a<-summary(fits[[k]],type=type,t=grid,ci=FALSE)[[1]];data.frame(Distribution=k,Time=a$time,Estimate=a$est)}));su<-makecurve("survival");ha<-makecurve("hazard");tabs$`Survival predictions`<-su;tabs$`Hazard predictions`<-ha
    overall<-lab_km_frame(transform(f,group=factor("Overall")),conf);curve<-ggplot2::ggplot(su,ggplot2::aes(Time,Estimate,colour=Distribution))+ggplot2::geom_line()+ggplot2::geom_step(data=overall$table,ggplot2::aes(Time,Survival),inherit.aes=FALSE,colour="#253343",linetype=2)+ggplot2::theme_minimal()+ggplot2::labs(y="Survival",subtitle="Dashed: Kaplan-Meier")
    plots<-list(Survival=curve,Hazard=ggplot2::ggplot(ha,ggplot2::aes(Time,Estimate,colour=Distribution))+ggplot2::geom_line()+ggplot2::theme_minimal()+ggplot2::labs(y="Hazard"))
    medians<-do.call(rbind,lapply(ok,function(k){m<-tryCatch(summary(fits[[k]],type="quantile",quantiles=.5,ci=FALSE)[[1]],error=function(e)NULL);data.frame(Distribution=k,Median=if(is.null(m)||!length(m$est))NA_real_ else m$est[1])}));tabs$Median<-medians
    cs<-lapply(ok,function(k){tryCatch({u<-sort(unique(f$time));a<-summary(fits[[k]],type="cumhaz",t=u,ci=FALSE)[[1]];r<-a$est[match(f$time,a$time)];keep<-is.finite(r)&r>=0;lab_require(sum(keep)>2&&sum(f$event[keep])>0,"No finite residuals");fit<-survival::survfit(survival::Surv(r[keep],f$event[keep])~1);data.frame(Distribution=k,Residual=fit$time,Cumulative_hazard=-log(fit$surv),N=sum(keep))},error=function(e)NULL)})
    cs<-do.call(rbind,Filter(Negate(is.null),cs));if(!is.null(cs)&&nrow(cs)){tabs$`Cox-Snell residuals`<-cs;plots$`Cox-Snell residual plot`<-ggplot2::ggplot(cs,ggplot2::aes(Residual,Cumulative_hazard,colour=Distribution))+ggplot2::geom_step(na.rm=TRUE)+ggplot2::geom_abline(intercept=0,slope=1,linetype=2)+ggplot2::theme_minimal()+ggplot2::labs(subtitle="Estimated cumulative hazard of residuals; reference y = x")}
    return(lab_result(tabs,plots,"Seven intercept-only distributions via flexsurvreg. AIC/BIC use identical subjects; check warnings and fit before interpreting results. Non-finite Cox-Snell residuals are excluded from diagnostics."))
  }
  # AFT: survreg's exponential, Weibull, lognormal and loglogistic models.
  fit<-survival::survreg(fo,data=f,dist=s$distribution);sm<-summary(fit);b<-stats::coef(fit);se<-sqrt(diag(stats::vcov(fit)))[seq_along(b)];crit<-stats::qnorm(1-s$alpha/2);coef<-data.frame(Term=names(b),Beta=unname(b),SE=unname(se),Time_ratio=exp(unname(b)),Lower=exp(b-crit*se),Upper=exp(b+crit*se),p_value=2*stats::pnorm(-abs(b/se)),row.names=NULL)
  tabs<-list(Coefficients=coef,Fit=data.frame(N=nrow(f),Events=sum(f$event),Scale=fit$scale,LogLik=as.numeric(stats::logLik(fit)),AIC=stats::AIC(fit),BIC=stats::BIC(fit)),`Variable coding`=data.frame(Model_term=c(if("group" %in% rhs)"group",unname(z$map)),Variable=c(if("group" %in% rhs)s$group,names(z$map))))
  # Model predictions at a fixed illustrative covariate profile (medians and first levels).
  nd<-f[1,,drop=FALSE];for(v in rhs)nd[[v]]<-if(is.factor(f[[v]]))factor(levels(f[[v]])[1],levels=levels(f[[v]]))else stats::median(f[[v]]);if("group" %in% rhs)nd<-nd[rep(1,nlevels(f$group)),,drop=FALSE];if("group" %in% rhs)nd$group<-factor(levels(f$group),levels=levels(f$group))
  p<-seq(.01,.99,length.out=99);q<-stats::predict(fit,newdata=nd,type="quantile",p=p);q<-matrix(q,nrow=nrow(nd),ncol=length(p));pred<-do.call(rbind,lapply(seq_len(nrow(nd)),function(i)data.frame(Profile=if("group" %in% rhs)as.character(nd$group[i])else "Reference profile",Time=q[i,],Survival=1-p)));tabs$Predictions<-pred;if(length(rhs))tabs$`Prediction profile`<-nd[rhs]
  lab_result(tabs,list(`Conditional survival`=ggplot2::ggplot(pred,ggplot2::aes(Time,Survival,colour=Profile))+ggplot2::geom_line()+ggplot2::theme_minimal()),"AFT via survreg; exp(beta) is time ratio for non-intercept terms. Predictions use median numeric covariates and first factor levels; treatment/group profiles vary if selected.")
}
#' Run a teaching analysis using the same R functions as the Shiny app.
analyse_trial <- function(data,method,settings,types=NULL,dataset="ACTG175") {
  stopifnot(is.data.frame(data));lab_independent(data,dataset);s<-settings;lab_require(length(s$alpha)==1L&&is.finite(s$alpha)&&s$alpha>0&&s$alpha<1,"Invalid significance level.")
  if(is.null(types)){m<-variable_dictionary(data,dataset);types<-stats::setNames(m$Type,m$Variable)}
  if(method %in% c("ttest","wilcoxon"))r<-lab_t_analysis(data,s,method=="wilcoxon") else if(method %in% c("one_way","two_way","kruskal"))r<-lab_anova_analysis(data,s,method) else if(method %in% c("chi","risk","mcnemar","diagnostic"))r<-lab_cat_analysis(data,s,method) else if(method %in% c("km","logrank","cox","parametric","aft"))r<-lab_survival_analysis(data,s,method,types) else if(method %in% lab_reg_methods)r<-lab_regression(data,s,method,types) else if(method %in% names(lab_glm_titles))r<-lab_glm_analysis(data,s,method,types) else stop("Unknown method")
  r$plots<-Filter(Negate(is.null),r$plots);r$note<-paste0("Input rows: ",nrow(data),". ",r$note);lab_teaching_enrich(r,method,s)
}
