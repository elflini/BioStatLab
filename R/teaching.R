# Teaching annotations: use the p-values from the last executed analysis, never
# the current (possibly changed) UI settings. Original result tables are kept.
lab_hypothesis_intro <- function(method, design="independent", mu=0, anova_model=NULL) {
  txt <- switch(method,
    ttest=if(identical(design,"one"))paste0("H₀: μ = ",mu,"; H₁: μ ≠ ",mu)else if(identical(design,"paired"))paste0("H₀: μ(D) = ",mu,"; H₁: μ(D) ≠ ",mu," (D = 첫 측정 − 두 번째 측정)")else paste0("H₀: μA − μB = ",mu,"; H₁: μA − μB ≠ ",mu),
    wilcoxon=if(identical(design,"independent"))paste0("H₀: A와 B의 위치 차이 = ",mu," (위치이동 모형); H₁: 위치 차이 ≠ ",mu)else paste0("H₀: ",if(identical(design,"paired"))"대응 차이"else "관측값","의 대칭분포 중심 = ",mu,"; H₁: 중심 ≠ ",mu),
    one_way="H₀: 모든 집단 평균이 같다. H₁: 적어도 한 집단의 평균이 다르다.",
    two_way=if(identical(anova_model,"main"))"주효과 모형: H₀: 해당 요인의 주효과가 없다. H₁: 해당 요인의 주효과가 있다. 별도 중첩모형 비교로 상호작용을 검정합니다."else "상호작용 모형: H₀: 해당 주효과 또는 상호작용이 없다. H₁: 해당 효과가 있다. 서브그룹별 단순효과는 별도 검정합니다.",
    kruskal="H₀: 모든 집단의 분포가 같다. H₁: 적어도 한 집단의 분포가 다르다. 위치 차이 해석에는 유사한 분포 형태가 필요합니다.",
    chi="H₀: 행 변수와 열 변수가 독립이다. H₁: 두 변수가 연관되어 있다.",
    risk="H₀: RD = 0, RR = 1, OR = 1 (각각). H₁: 각각의 비효과 값과 다르다. 별도 p값 대신 신뢰구간을 이용합니다.",
    mcnemar="H₀: p₀₁ = p₁₀. H₁: p₀₁ ≠ p₁₀ (대응 쌍의 주변 양성 비율이 다르다).",
    diagnostic="민감도, 특이도, ROC/AUC의 추정 단계입니다. 현재 별도 가설검정은 수행하지 않습니다.",
    correlation="Pearson: H₀: ρ = 0; H₁: ρ ≠ 0. Spearman: H₀: ρs = 0; H₁: ρs ≠ 0.",
    km="KM 생존확률, 중앙생존시간, RMST의 추정 단계입니다. 집단 비교 검정은 Log-rank 탭에서 수행합니다.",
    logrank="H₀: 모든 집단의 생존함수가 동일하다. H₁: 적어도 한 집단의 생존함수가 다르다.",
    cox="회귀계수: H₀: β = 0 (HR = 1); H₁: β ≠ 0. PH 검정: H₀: 효과가 시간에 따라 변하지 않는다; H₁: 시간에 따라 변한다.",
    parametric="분포 적합 및 비교 단계입니다. AIC/BIC가 작을수록 상대적으로 선호되지만 가설검정이나 절대 적합도 판정은 아닙니다.",
    aft="H₀: β = 0 (시간비 = 1). H₁: β ≠ 0 (시간비 ≠ 1).",
    "H₀: 해당 회귀계수 β = 0 (또는 추가된 모든 계수 = 0). H₁: 해당 계수가 0이 아니다 (또는 적어도 하나가 0이 아니다).")
  shiny::div(class="lab-hypothesis",shiny::h3("연구가설 및 검정 기준"),shiny::p(txt),if(!method %in% c("km","diagnostic","parametric","risk"))lab_hint("대립가설은 비방향성입니다. p ≤ α이면 귀무가설을 기각하고, p > α이면 기각하지 못합니다. 비유의 결과는 귀무가설의 참을 입증하지 않습니다."))
}
lab_teach_tests <- function(r,method,s) {
  a<-s$alpha; ans<-list(); t<-r$tables
  add<-function(tab,h0,h1,yes,no,cols=NULL,idx=NULL,labels=NULL) {
    d<-t[[tab]];if(is.null(d)||!nrow(d))return(invisible(NULL))
    if(is.null(cols))cols<-intersect(c("p_value","p","Pr(>F)","Pr(>Chi)"),names(d))[1L]
    if(!length(cols)||anyNA(cols))return(invisible(NULL))
    if(is.null(idx))idx<-seq_len(nrow(d));if(!length(idx))return(invisible(NULL))
    for(col in cols){if(!col %in% names(d))next
      p<-as.numeric(d[[col]][idx]); n<-length(idx); label<-if(!is.null(labels))rep_len(labels,n)else if(all(c("A","B")%in%names(d)))paste(if("Within"%in%names(d))paste0(d$Within[idx],": ")else "",d$A[idx],"vs",d$B[idx])else if("Comparison"%in%names(d))d$Comparison[idx]else if("Test"%in%names(d))d$Test[idx]else if("Term"%in%names(d))d$Term[idx]else if("Group"%in%names(d))d$Group[idx]else rep(tab,n)
      if("Predictor"%in%names(d))label<-paste(d$Predictor[idx],label,sep=" / ")
      if(length(cols)>1L)label<-paste(label,if(grepl("pooled",col))"(pooled)"else "(Welch)")
      ok<-is.finite(p)&p>=0&p<=1;reject<-ok&p<=a
      dec<-ifelse(!ok,"판정 불가",ifelse(reject,"귀무가설 기각","귀무가설 기각 못함"));interp<-ifelse(!ok,"유효한 p값이 없어 판단할 수 없습니다.",ifelse(reject,rep_len(yes,n),rep_len(no,n)))
      ans[[length(ans)+1L]]<<-data.frame(Section=tab,Test=label,H0=rep_len(h0,n),H1=rep_len(h1,n),Alpha=a,P_value=p,P_basis=if(grepl("adjusted",col))paste0("adjusted (",s$adjust,")")else "original",Decision=dec,Interpretation=interp,stringsAsFactors=FALSE)
    };invisible(NULL)
  }
  generic<-function(tab,h0,h1,yes,no,...)add(tab,h0,h1,yes,no,...)
  means<-function(tab,...)add(tab,"모든 집단의 평균이 같다.","적어도 한 집단 평균이 다르다.","평균 차이의 통계적 근거가 있습니다.","집단 평균 차이의 근거가 충분하지 않습니다.",...)
  pair<-function(tab,cols,rank=FALSE,surv=FALSE) add(tab,if(surv)"두 집단의 생존함수가 같다."else if(rank)"두 집단의 평균 순위가 같다."else "두 집단의 평균이 같다.",if(surv)"두 집단 생존함수가 다르다."else if(rank)"두 집단의 평균 순위가 다르다."else "두 집단 평균이 다르다.","해당 비교에서 차이의 통계적 근거가 있습니다.","해당 비교에서 차이의 근거가 충분하지 않습니다.",cols=cols)
  norm0<-"정규분포를 따른다.";norm1<-"정규분포를 따르지 않는다.";normY<-"정규성 가정에 위배되는 근거가 있습니다.";normN<-"정규성 위배의 근거가 충분하지 않습니다. Q-Q plot도 확인하세요."
  var0<-"집단 분산이 같다.";var1<-"적어도 한 집단 분산이 다르다.";varY<-"등분산성 위배의 근거가 있습니다.";varN<-"등분산성 위배의 근거가 충분하지 않습니다."
  if(method %in% c("ttest","wilcoxon")){
    h<-if(s$design=="one")if(method=="ttest")"모평균 μ"else "대칭분포 중심" else if(s$design=="paired")if(method=="ttest")"대응 차이의 모평균 μD"else "대응 차이의 대칭분포 중심" else if(method=="ttest")"μA − μB"else "위치 차이 (위치이동 모형)"
    add("Test",paste(h,"=",s$mu),paste(h,"≠",s$mu),"귀무가설의 기준값과 차이가 있다는 통계적 근거가 있습니다.","기준값과 차이가 있다는 근거가 충분하지 않습니다.")
  }
  if(method %in% c("ttest","one_way","two_way")){add("Normality",norm0,norm1,normY,normN);add("Variance",var0,var1,varY,varN)}
  if(method=="one_way"){means("ANOVA",idx=which(is.finite(t$ANOVA[["Pr(>F)"]])));means("Welch");pair("Posthoc",c("p_pooled_adjusted","p_Welch_adjusted"))}
  if(method=="two_way"){
    d<-t$`Type III ANOVA`;h0<-c("요인 A의 균등 가중 평균 주효과가 없다.","요인 B의 균등 가중 평균 주효과가 없다.","A와 B의 상호작용이 없다.");h1<-c("요인 A의 주효과가 있다.","요인 B의 주효과가 있다.","A와 B의 상호작용이 있다.");add("Type III ANOVA",h0,h1,"해당 효과의 통계적 근거가 있습니다. 상호작용이 유의하면 단순효과를 함께 확인하세요.","해당 효과의 근거가 충분하지 않습니다.",idx=which(is.finite(d$p_value)));pair("Posthoc - Factor A","p_adjusted");pair("Posthoc - Factor B","p_adjusted");add("Interaction model comparison","A × B 상호작용 계수가 모두 0이다.","적어도 하나의 상호작용 계수가 0이 아니다.","주효과 모형보다 상호작용 모형을 지지하는 근거가 있습니다.","상호작용 항의 추가 효과에 대한 근거가 충분하지 않습니다.");add("Subgroup ANOVA","해당 층에서 비교 요인의 모든 평균이 같다.","해당 층에서 적어도 한 평균이 다르다.","해당 층에서 평균 차이의 근거가 있습니다.","해당 층에서 평균 차이의 근거가 충분하지 않습니다.",cols="p_adjusted");pair("Simple effects","p_adjusted")
  }
  if(method=="kruskal"){add("Test","모든 집단의 분포가 같다.","적어도 한 집단의 분포가 다르다.","집단 간 분포 차이의 근거가 있습니다.","분포 차이의 근거가 충분하지 않습니다.");pair("Posthoc","p_adjusted",rank=TRUE)}
  if(method=="glm_count"){
    add("Overdispersion tests","Poisson 모형의 조건부 분산이 평균과 같다.",c("Poisson 모형의 적합성이 부족하다 (상측 검정).","조건부 분산이 평균보다 크다 (NB2 대안)."),c("Poisson 적합성 부족의 근거가 있습니다. 과산포 등 원인을 확인하세요.","NB2 형태의 과산포 근거가 있습니다."),"해당 검정에서 귀무가설을 기각할 근거가 충분하지 않습니다.")
  }
  if(method=="chi")add("Test","두 범주형 변수가 독립이다.","두 범주형 변수가 연관된다.","두 변수의 연관성에 대한 근거가 있습니다.","연관성의 근거가 충분하지 않습니다.")
  if(method=="mcnemar")add("Test","p01 = p10 (주변 양성 비율이 같다).","p01 ≠ p10.","대응 측정 간 양성 비율 차이의 근거가 있습니다.","대응 측정 간 양성 비율 차이의 근거가 충분하지 않습니다.")
  if(method=="correlation")add("Correlation",c("Pearson ρ = 0","Spearman ρs = 0"),c("Pearson ρ ≠ 0","Spearman ρs ≠ 0"),c("선형 상관의 근거가 있습니다.","순위 상관의 근거가 있습니다."),"상관의 근거가 충분하지 않습니다.")
  if(method=="logrank"){add("Test","모든 집단의 생존함수가 같다.","적어도 한 집단의 생존함수가 다르다.","생존함수 차이의 근거가 있습니다.","생존함수 차이의 근거가 충분하지 않습니다.");pair("Pairwise","p_adjusted",surv=TRUE)}
  if(method=="cox"){
    for(k in c("Adjusted hazard ratios","Crude hazard ratios"))add(k,"β = 0 (HR = 1)","β ≠ 0 (HR ≠ 1)","해당 항의 위험비가 1과 다르다는 근거가 있습니다.","위험비가 1과 다르다는 근거가 충분하지 않습니다.")
    add("PH test","해당 효과가 시간에 따라 일정하다 (GLOBAL: 모든 효과).","해당 효과가 시간에 따라 변한다 (GLOBAL: 적어도 한 효과).","비례위험 가정 위배의 근거가 있습니다.","비례위험 가정 위배의 근거가 충분하지 않습니다.",cols="p")
  }
  if(method %in% c("simple_linear","multiple_linear","polynomial","simple_logistic","multiple_logistic","aft")||grepl("^glm_",method)){
    d<-t$Coefficients; h0<-if(method=="aft")"β = 0 (시간비 = 1)"else if(method %in% c("simple_logistic","multiple_logistic")||identical(s$link,"logit"))"β = 0 (OR = 1)"else "β = 0";h1<-if(method=="aft")"β ≠ 0 (시간비 ≠ 1)"else if(method %in% c("simple_logistic","multiple_logistic")||identical(s$link,"logit"))"β ≠ 0 (OR ≠ 1)"else "β ≠ 0"
    ix<-which(!grepl("^\\(Intercept\\)$",d$Term));add("Coefficients",h0,h1,"다른 모형 항을 고정한 해당 계수가 0과 다르다는 근거가 있습니다.","해당 계수의 효과에 대한 근거가 충분하지 않습니다.",idx=ix)
    # Intercept is a different null, not a ratio between groups.
    ix<-which(grepl("^\\(Intercept\\)$",d$Term));add("Coefficients","절편 β0 = 0 (모형 척도)","절편 β0 ≠ 0","기준 예측자에서 절편이 0과 다르다는 근거가 있습니다.","절편이 0과 다르다는 근거가 충분하지 않습니다.",idx=ix)
    if(method %in% c("simple_linear","multiple_linear","polynomial")){
      add("ANOVA","절편을 제외한 모든 회귀계수가 0이다.","적어도 한 회귀계수가 0이 아니다.","절편만 있는 모형보다 전체 회귀모형의 설명력이 유의하게 높습니다.","절편만 있는 모형보다 전체 회귀모형의 설명력이 높다는 근거가 충분하지 않습니다.",idx=1L,labels="Overall F-test")
      z<-t$`Partial F tests`
      if(!is.null(z))add("Partial F tests","나머지 항을 유지할 때 해당 항의 모든 회귀계수가 0이다.","나머지 항을 유지할 때 해당 항의 계수 중 적어도 하나가 0이 아니다.","다른 모형 항을 보정한 해당 항의 추가 설명력에 대한 통계적 근거가 있습니다.","다른 모형 항을 보정한 해당 항의 추가 설명력에 대한 근거가 충분하지 않습니다.",idx=which(z$Status!="Retained (hierarchy)"))
    }
    z<-t$`Likelihood ratio tests`;if(!is.null(z)){pc<-intersect(c("Pr(>Chi)","Pr(>Chisq)"),names(z));if(length(pc))add("Likelihood ratio tests","나머지 항을 유지할 때 해당 항의 모든 계수가 0이다.","해당 항의 계수 중 적어도 하나가 0이 아니다.","해당 항의 추가 설명력에 대한 근거가 있습니다.","해당 항의 추가 효과에 대한 근거가 충분하지 않습니다.",cols=pc[1],idx=which(!is.na(z[[pc[1]]])))}
    add("Nested model tests","확장 모형의 추가 계수가 모두 0이다.","추가 계수 중 적어도 하나가 0이 아니다.","확장 모형이 유의하게 개선됩니다.","확장 모형의 개선 근거가 충분하지 않습니다.")
    add("Overall model test","절편/offset 이외의 모든 계수가 0이다.","적어도 한 설명변수 계수가 0이 아니다.","전체 모형의 설명 효과에 대한 근거가 있습니다.","전체 모형의 설명 효과에 대한 근거가 충분하지 않습니다.")
    if(method %in% c("simple_logistic","multiple_logistic"))add("Fit","절편 이외의 모든 계수가 0이다.","적어도 한 계수가 0이 아니다.","전체 모형의 설명 효과에 대한 근거가 있습니다.","전체 모형의 설명 효과에 대한 근거가 충분하지 않습니다.",labels=if(method %in% c("simple_logistic","multiple_logistic"))"Likelihood ratio (overall)"else "F test (overall)")
    if(!is.null(t$Assumptions))add("Assumptions",c(norm0,"1차 자기상관이 0이다.","오차의 조건부 분산이 일정하다."),c(norm1,"1차 자기상관이 0이 아니다.","오차분산이 적합값에 따라 달라진다 (score test)."),c(normY,"행 순서에 따른 자기상관의 근거가 있습니다.","등분산성 위배의 근거가 있습니다."),c(normN,"자기상관의 근거가 충분하지 않습니다. 행 순서에 의존합니다.","적합값에 따른 분산 변화의 근거가 충분하지 않습니다. 등분산성을 입증하지는 않습니다."))
  }
  out<-if(length(ans))do.call(rbind,ans)else data.frame(Section=character(),Test=character(),H0=character(),H1=character(),Alpha=numeric(),P_value=numeric(),P_basis=character(),Decision=character(),Interpretation=character());rownames(out)<-NULL;out
}
# Estimation and diagnostic results are not fabricated hypothesis tests.
lab_teach_note <- function(r,method,section,s) {
  t<-r$tables[[section]]
  if(method=="risk"&&section=="Effects")return(paste(vapply(seq_len(nrow(t)),function(i){v<-if(i==1)0 else 1;lo<-t$Lower[i];hi<-t$Upper[i];paste0(t$Measure[i],": ",if(!all(is.finite(c(lo,hi)))||lo>=hi)"신뢰구간으로 판단하기 어렵습니다."else if(lo<=v&&hi>=v)paste0("신뢰구간에 비효과 값 ",v," 포함; 차이 근거가 충분하지 않습니다.")else paste0("신뢰구간에 비효과 값 ",v," 미포함; 해당 근사 구간에서 차이 근거가 있습니다."))},character(1)),collapse=" / "))
  if(method=="two_way"&&section=="Model fit")return("두 모형은 동일한 완전 관측값으로 적합합니다. R², 수정 R², AIC/BIC는 모형 비교 지표입니다.")
  if(method=="two_way"&&section=="Subgroup ANOVA")return("서브그룹별 유의성의 차이가 상호작용을 입증하지 않습니다. 상호작용 여부는 중첩모형 비교를 확인하세요. 표시된 전체 서브그룹 F 검정에 대해 p값을 보정합니다.")
  if(method=="two_way"&&section=="Simple effects")return("표시된 모든 쌍별 비교에 대해 p값을 보정합니다. 신뢰구간은 개별 비교의 미보정 구간입니다.")
  if(section=="Test"&&method=="chi")return("기각영역 그림은 Pearson 카이제곱 검정에 해당합니다. Fisher 검정은 정확확률을 사용합니다.")
  if(section=="Test"&&method=="mcnemar")return("기각영역 그림은 연속성 보정 없는 McNemar 카이제곱 검정입니다. 정확 이항검정의 p값은 별도로 판정합니다.")
  if(section=="Test"&&method=="wilcoxon")return("정확 또는 근사 순위검정의 실제 p값을 이용합니다. 정규 Q-Q 그림은 분포 탐색용이며 이 검정의 귀무분포 그림이 아닙니다.")
  if(section=="PH test")return("GLOBAL 및 항별 검정은 비례위험 가정을 평가합니다. 비유의 결과가 가정 충족을 입증하지 않습니다.")
  if(section %in% c("KM summary","Survival at selected times","RMST","Reverse KM"))return("추정 결과입니다. RMST는 제한 시간까지의 평균 생존시간이며 Reverse KM은 추적기간을 추정합니다. 집단 간 유의성은 Log-rank 탭에서 평가하세요.")
  if(method %in% c("simple_logistic","multiple_logistic")&&section=="Confusion matrix")return("행은 실제 상태, 열은 예측 상태입니다. TP와 TN은 정분류, FP와 FN은 오분류입니다. 히트맵의 백분율은 전체 N을 분모로 합니다.")
  if(method %in% c("simple_logistic","multiple_logistic")&&section=="Classification")return("기준값에 따라 혼동행렬 지표가 달라집니다. 분모가 0이면 NA(정의 불가), 양의 분자를 0으로 나누는 우도비는 Inf로 표시합니다. AUC는 모든 예측확률에서 계산하며 기준값과 무관합니다. 적합 자료 내 성능으로 외부 검증이 아닙니다.")
  if(section %in% c("Metrics","Classification","Calibration"))return("추정/평가 지표입니다. ROC/AUC와 분류 성능은 기준값 및 분석 자료에 의존하며 외부 검증이나 가설검정 결과가 아닙니다.")
  if(section %in% c("Model comparison","Count model comparison"))return("같은 결과변수와 같은 관측값에서 AIC/BIC는 작을수록 상대적으로 선호됩니다. 정보기준 차이는 유의성 검정이 아닙니다.")
  if(method %in% c("simple_linear","multiple_linear","polynomial")){
    if(section=="ANOVA")return("전체 제곱합 SST = 회귀 제곱합 SSR + 잔차 제곱합 SSE. F = MSR / MSE로 절편만 있는 모형과 전체 모형을 비교합니다. 순차적 Type I ANOVA가 아닙니다.")
    if(section=="Partial F tests")return("각 행은 다른 항을 유지한 전체모형과 해당 항만 제거한 축소모형의 비교입니다. F = [(SSE 축소 − SSE 전체)/df1] / (SSE 전체/df2). 범주형 변수는 모든 대비계수를 함께 검정합니다. 제곱합은 서로 중복될 수 있어 합산하지 않습니다. Retained (hierarchy)는 상호작용 또는 상위 다항항의 계층을 유지하기 위해 단독 제거하지 않은 항이며, 해당 항의 단독 검정 결과는 NA입니다. 1 자유도인 제거 가능 항은 해당 회귀계수 t 검정의 제곱과 같습니다.")
    if(section=="Nested model tests")return("동일한 완전 관측자료에서 비교합니다. 각 비교의 분모는 그 비교에서 더 큰 모형의 잔차평균제곱입니다. 상호작용이나 고차 다항항을 포함하는 경우 계층을 유지하는 중첩모형 비교를 참고하세요.")
  }
  if(section=="Fit"&&grepl("^glm_",method))return("Pearson dispersion은 과산포의 참고 지표이며 그 자체는 가설검정이 아닙니다. GLM 잔차는 반드시 정규분포를 따를 필요가 없습니다.")
  if(section=="Effect size and assumptions")return("기대빈도 1 미만 또는 5 미만 셀 비율이 20% 초과이면 Pearson 근사에 주의하세요. 2×2에서는 Fisher 정확검정을 함께 확인할 수 있습니다.")
  if(section %in% c("Influence","Observation diagnostics","VIF"))return("진단 지표는 영향점 또는 다중공선성의 참고 기준이며 별도의 가설검정이 아닙니다. 자동으로 관측값을 제외하지 마세요.")
  NULL
}
# Explicit diagnostic-to-plot mapping for the three linear regression tabs.
lab_linear_residual_plots <- function() c("Residuals vs fitted","Normal Q-Q","Scale-location","Residuals vs observation order")
lab_linear_assumption_plots <- function() list(
  "Shapiro-Wilk"=character(),
  "Durbin-Watson"=character(),
  "Nonconstant variance"="Nonconstant variance rejection region"
)
# Place each existing plot beside its matching table, preserving plot identifiers.
lab_plot_sections <- function(method,r) {
  n<-names(r$plots); dest<-stats::setNames(rep("",length(n)),n)
  map<-function(target,keys){if(target %in% names(r$tables)){k<-intersect(keys,n);dest[k]<<-target}}
  map("Summary",c("Distribution","Scatter"));map("Normality",c("Normal Q-Q","Residual Q-Q"));map("Test",c("Rejection region","Student rejection region","Welch rejection region"));map("Difference","Mean difference and CI")
  if(method=="wilcoxon")map("Summary","Normal Q-Q")
  if(method=="one_way"){map("ANOVA","Rejection region");map("Welch","Welch rejection region")}
  if(method=="two_way"){map("Cell means","Interaction plot");map("Type III ANOVA",grep("^F rejection",n,value=TRUE));map("Interaction model comparison","Interaction comparison F rejection");map("Simple effects","Subgroup contrasts and CI")}
  if(method=="chi"||method=="risk")map("Contingency","Counts")
  if(method=="diagnostic")map("Metrics","ROC")
  if(method=="correlation")map("Correlation",c("Scatter","Pearson rejection region"))
  if(method %in% c("km","logrank")){map("KM summary",c("Kaplan-Meier","Number at risk"))}
  if(method=="cox"){map("Adjusted hazard ratios","Hazard ratio");map("PH test",c("Scaled Schoenfeld","Log-minus-log"));map("Observation diagnostics","Martingale residuals");map("Conditional survival","Conditional survival")}
  if(method=="parametric"){map("Survival predictions","Survival");map("Hazard predictions","Hazard");map("Cox-Snell residuals","Cox-Snell residual plot")}
  if(method=="aft")map("Predictions","Conditional survival")
  map("Conditional predictions",c("Conditional prediction","Conditional mean"));map("Model comparison","Polynomial comparison");map("Assumptions",c("Residuals vs fitted","Normal Q-Q","Scale-location"));if(method %in% c("simple_linear","multiple_linear","polynomial")){map("Assumptions",unlist(lab_linear_assumption_plots(),use.names=FALSE));dest[intersect(lab_linear_residual_plots(),n)]<-"Residual analysis"};map("Influence",c("Cook distance","Residuals vs leverage","Deviance residuals"));map("Calibration","Calibration")
  if(grepl("^glm_",method)){map("Observation diagnostics",c("Observed vs fitted","Pearson residuals","Deviance residuals","Cook distance"));map("Overall model test","Overall rejection region")}
  if(method %in% c("simple_logistic","multiple_logistic"))map("Fit","Overall rejection region")
  if(method %in% c("simple_linear","multiple_linear","polynomial"))map("ANOVA","Overall rejection region")
  if(method %in% c("sample_size","power_analysis","precision_design")){map("Power curve","Power curve");map("Precision curve","Precision curve");map("Sample size curve","Required sample size")}
  map("Confusion matrix","Confusion matrix heatmap");map("Classification","ROC")
  if(method=="diagnostic")map("Metrics","ROC")
  if(method %in% names(lab_adv_titles)){
    map("Adjusted means","Adjusted regression lines");map("Slope homogeneity","Slope F rejection");map("Normality","Normal Q-Q");map("Profiles",c("Mean profiles","Individual trajectories"));map("Observation diagnostics","Residuals vs fitted");if(method=="ancova")map("Normality","Residuals vs fitted");map("Coefficients","Coefficient intervals");map("Pooled coefficients","Coefficient intervals");map("Missingness","Missing percentages");map("Missing patterns","Missingness map");map("Imputation methods","Observed and imputed distributions");map("Chain means","Imputation trace");map("Cumulative incidence","CIF");map("Time varying HR","Time varying HR");map("PH test","Scaled Schoenfeld");map("Baseline cumulative hazard","Stratum baseline hazard");map("Adjusted ANOVA",grep("^Adjusted ANOVA F rejection",n,value=TRUE));map("Repeated measures ANOVA",grep("^Repeated measures ANOVA F rejection",n,value=TRUE));map("Gray test",grep("^Gray rejection",n,value=TRUE))
  }
  dest[!dest %in% c(names(r$tables),"Residual analysis")]<-"";dest
}
lab_teaching_enrich <- function(r,method,s) {
  r$teaching<-lab_teach_tests(r,method,s);r$alpha<-s$alpha;r$teaching_notes<-stats::setNames(lapply(names(r$tables),function(k)lab_teach_note(r,method,k,s)),names(r$tables))
  add<-function(name,stat,df,kind,df2=NULL){if(length(stat)==1L&&length(df)==1L&&is.finite(stat)&&is.finite(df)&&df>0&&(kind!="f"||(length(df2)==1L&&is.finite(df2)&&df2>0))){p<-lab_reject(stat,df,s$alpha,kind,df2);if(!is.null(p))r$plots[[name]]<<-p}}
  t<-r$tables
  if(method=="ttest"&&identical(s$design,"independent")){p<-r$plots[["Rejection region"]];r$plots[["Rejection region"]]<-NULL;r$plots[["Welch rejection region"]]<-p;add("Student rejection region",t$Test$Statistic[1],t$Test$df[1],"t")}
  if(method=="one_way")add("Welch rejection region",t$Welch$Statistic[1],t$Welch$df[1],"f",t$Welch$df2[1])
  if(method=="two_way"){d<-t$`Type III ANOVA`;for(i in which(is.finite(d$F)))add(paste("F rejection:",d$Term[i]),d$F[i],d$df[i],"f",d$df2[i]);q<-t$`Interaction model comparison`;add("Interaction comparison F rejection",q$F[1],q$df[1],"f",q$df2[1])}
  if(method=="correlation")add("Pearson rejection region",t$Correlation$Statistic[1],t$Correlation$df[1],"t")
  if(method %in% c("simple_logistic","multiple_logistic"))add("Overall rejection region",t$Fit$LR,t$Fit$df,"chi")
  if(method %in% c("simple_linear","multiple_linear","polynomial"))add("Overall rejection region",t$ANOVA$F[1],t$ANOVA$df[1],"f",t$ANOVA$df[2])
  if(grepl("^glm_",method)){d<-t$`Overall model test`;add("Overall rejection region",d$Statistic,d$df,if(grepl("chi-square",d$Test,fixed=TRUE))"chi"else "f",d$df2)}
  r
}
lab_hypotheses_ui <- function(d) {
  if(is.null(d)||!nrow(d))return(NULL)
  keys<-paste(d$H0,d$H1,sep="\n")
  shiny::div(class="lab-hypothesis lab-test-hypotheses",shiny::h3("가설 설정"),
    lapply(unique(keys),function(k){z<-d[keys==k,,drop=FALSE];shiny::tagList(
      if(length(unique(keys))>1L)shiny::p(class="lab-test-label",paste(unique(z$Test),collapse=" / ")),
      shiny::p(shiny::tags$b(lab_math("H_0",display=FALSE)," (귀무가설): "),z$H0[1]),
      shiny::p(shiny::tags$b(lab_math("H_1",display=FALSE)," (대립가설): "),z$H1[1]))}))
}
lab_interpretation_ui <- function(d) {
  if(is.null(d)||!nrow(d))return(NULL)
  shiny::div(class="lab-hypothesis lab-test-interpretation",shiny::h3("결과 해석"),
    shiny::div(class="lab-hyp-scroll",shiny::tags$table(class="lab-hyp-table",
      shiny::tags$thead(shiny::tags$tr(lapply(c("검정 / 항목","p-value","α","판정","해석"),shiny::tags$th))),
      shiny::tags$tbody(lapply(seq_len(nrow(d)),function(i)shiny::tags$tr(
        shiny::tags$td(d$Test[i]),
        shiny::tags$td(if(is.finite(d$P_value[i]))paste0(lab_display_number(d$P_value[i],p_value=TRUE),if(d$P_basis[i]!="original")paste0(" (",d$P_basis[i],")")else "")else "NA"),
        shiny::tags$td(lab_display_number(d$Alpha[i])),shiny::tags$td(d$Decision[i]),shiny::tags$td(d$Interpretation[i])))))))
}
# Small native table for each regression assumption, with p-value precision.
lab_assumption_table_ui <- function(row) {
  if(!nrow(row))return(NULL)
  fmt<-function(x)if(length(x)&&is.finite(x))lab_display_number(x)else "NA"
  shiny::div(class="lab-hyp-scroll",shiny::tags$table(class="lab-hyp-table lab-assumption-table",
    shiny::tags$thead(shiny::tags$tr(lapply(c("Test","Statistic","df","p-value"),shiny::tags$th))),
    shiny::tags$tbody(shiny::tags$tr(shiny::tags$td(row$Test[1]),shiny::tags$td(fmt(row$Statistic[1])),
      shiny::tags$td(if(is.finite(row$df[1]))lab_display_number(row$df[1],integer=TRUE)else "—"),
      shiny::tags$td(if(is.finite(row$p_value[1]))lab_display_number(row$p_value[1],p_value=TRUE)else "NA")))))
}
lab_teach_results_ui <- function(r,method,ns,include=NULL,exclude=character(),header=TRUE){
  dest<-lab_plot_sections(method,r);plot_ui<-function(j,residual=FALSE){shiny::div(class=if(residual)"lab-plot-grid lab-residual-grid"else if(method %in% c("km","logrank"))"lab-plot-grid lab-survival-grid"else "lab-plot-grid",lapply(j,function(i)shiny::div(class="lab-plot-card",shiny::h3(names(r$plots)[i]),shiny::plotOutput(ns(paste0("plot",i)),height=if(residual)"360px"else "330px"))))}
  linear<-method %in% c("simple_linear","multiple_linear","polynomial")
  assumption_ui<-function(d,j){
    groups<-lab_linear_assumption_plots()
    titles<-c("정규성 · Shapiro-Wilk","순차 자기상관 · Durbin-Watson","등분산성 · Nonconstant variance score test")
    notes<-c("앞선 Residual analysis의 Normal Q-Q plot을 함께 확인하세요. 비유의 결과는 정규성을 입증하지 않습니다.","앞선 Residual analysis의 관측 순서별 잔차 그림을 참고하세요. 완전 관측값의 행 순서에 따른 1차 자기상관 검정이며 일반적인 독립성을 보장하지 않습니다.","car::ncvTest의 기본 score test와 동일한 카이제곱(자유도 1) 검정입니다. 적합값에 따른 분산 변화를 평가합니다. 앞선 Residual analysis의 Residuals vs fitted 및 Scale-location을 참고하세요.")
    used<-integer()
    parts<-lapply(seq_along(groups),function(k){
      key<-names(groups)[k];ix<-match(groups[[k]],names(r$plots));ix<-ix[!is.na(ix)&ix %in% j];used<<-c(used,ix)
      row<-r$tables$Assumptions[r$tables$Assumptions$Test==key,,drop=FALSE]
      td<-if(is.null(d))NULL else d[d$Test==key,,drop=FALSE]
      shiny::div(class="lab-result-section",shiny::h3(titles[k]),
        lab_hypotheses_ui(td),lab_assumption_table_ui(row),lab_interpretation_ui(td),
        if(nrow(row)&&length(row$Note)&&nzchar(row$Note[1]))lab_essential_note(paste("검정 불가:",row$Note[1])),
        lab_hint(notes[k]),if(length(ix))plot_ui(ix))
    })
    shiny::tagList(parts,if(length(setdiff(j,used)))plot_ui(setdiff(j,used)))
  }
  ord<-seq_along(r$tables)
  if(method %in% c("ttest","one_way","two_way")){preferred<-if(method=="ttest")c("Summary","Normality","Variance","Test","Difference")else if(method=="one_way")c("Summary","Normality","Variance","ANOVA","Welch","Effect_size","Posthoc")else c("Summary - Factor A","Summary - Factor B","Summary - A x B","Normality","Variance","Type III ANOVA","Model fit","Interaction model comparison","Cell means","Posthoc - Factor A","Posthoc - Factor B","Subgroup ANOVA","Simple effects");ord<-unique(c(match(preferred,names(r$tables),nomatch=0L),ord));ord<-ord[ord>0]}
  if(method %in% c("simple_linear","multiple_linear","polynomial","simple_logistic","multiple_logistic")||grepl("^glm_",method)){preferred<-c("Variable coding","Fit","Overall model test","Coefficients","ANOVA","Partial F tests","Likelihood ratio tests","Model comparison","Nested model tests","Overdispersion diagnostics","Overdispersion tests","Count model comparison","Assumptions","Influence","Observation diagnostics","VIF","Prediction profile","Conditional predictions","Confusion matrix","Classification","ROC coordinates","Predictions","Calibration");ord<-unique(c(match(preferred,names(r$tables),nomatch=0L),ord));ord<-ord[ord>0]}
  if(linear){preferred<-c("Variable coding","Fit","Coefficients","ANOVA","Partial F tests","Model comparison","Nested model tests","Prediction profile","Conditional predictions","Assumptions","Influence","VIF");ord<-unique(c(match(preferred,names(r$tables),nomatch=0L),ord));ord<-ord[ord>0]}
  if(!is.null(include))ord<-ord[names(r$tables)[ord] %in% include]
  ord<-ord[!names(r$tables)[ord] %in% exclude]
  shiny::tagList(
    if(header)shiny::tagList(lab_export_ui(ns,has_plots=length(r$plots)>0L),if(!is.null(r$alpha))lab_hint(paste0("실행 시 유의수준 α = ",r$alpha,". 판정은 실행 당시의 설정과 반올림 전 p값을 따릅니다."))),
    lapply(ord,function(i){k<-names(r$tables)[i];d<-if(is.null(r$teaching))NULL else r$teaching[r$teaching$Section==k,,drop=FALSE];j<-which(dest==k)
      shiny::tagList(
        if(linear&&k=="Assumptions"&&any(dest=="Residual analysis")){
          ix<-match(lab_linear_residual_plots(),names(r$plots));ix<-ix[!is.na(ix)&ix %in% which(dest=="Residual analysis")]
          shiny::div(class="lab-result-section lab-residual-section",shiny::h3(class="lab-summary-heading","Residual analysis"),
            lab_hint("잔차의 패턴, 정규성, 분산 변화 및 관측 순서에 따른 변화를 시각적으로 확인합니다. 아래 Assumptions에서 정식 검정을 확인하세요."),plot_ui(ix,residual=TRUE))
        },
        shiny::div(class="lab-result-section",shiny::h3(class="lab-summary-heading",k),
        if(linear&&k=="Assumptions")assumption_ui(d,j)else shiny::tagList(
          lab_hypotheses_ui(d),DT::DTOutput(ns(paste0("tbl",i))),lab_interpretation_ui(d),
          if(k=="Coefficients")lab_reg_fitted_ui(r$extras$fitted_explanation),
          if(length(r$teaching_notes[[k]]))lab_hint(r$teaching_notes[[k]]),if(length(j))plot_ui(j),if(method=="risk"&&k=="Effects")shiny::uiOutput(ns("risk_explorer")))))}),
    if(is.null(include)&&any(dest==""))shiny::tagList(shiny::h3("Additional graphs"),plot_ui(which(dest==""))))
}
