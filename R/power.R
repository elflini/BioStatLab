# Teaching design registry. All N are evaluable people (paired: complete pairs).
# Each method is a specific estimand/design, not a universal sample-size formula.
lab_power_spec <- function(label, group, keys, note, kind="power")
  list(label=label,group=group,keys=keys,note=note,kind=kind)
lab_power_specs <- list(
  one_t=lab_power_spec("One-sample t-test", "Means / rank tests", "effect", "Noncentral t; d = mean difference / SD."),
  paired_t=lab_power_spec("Paired t-test", "Means / rank tests", "effect", "Noncentral t; d uses SD of within-person differences. N = complete pairs."),
  two_t=lab_power_spec("Student two-sample t-test (1:1)", "Means / rank tests", "effect", "Noncentral t; equal group sizes and common SD; d = difference / SD."),
  welch=lab_power_spec("Welch two-sample t-test (1:1)", "Means / rank tests", c("effect","sd_ratio"), "Approximate noncentral t with Satterthwaite df at planning variances; d = difference / SD of control; SD ratio = treatment/control."),
  signed_rank=lab_power_spec("Wilcoxon signed-rank (normal shift)", "Means / rank tests", "effect", "Local normal-shift approximation: asymptotic relative efficiency 3/pi vs paired t; continuous symmetric differences, no ties. d uses SD of differences."),
  rank_sum=lab_power_spec("Wilcoxon rank-sum (normal shift, 1:1)", "Means / rank tests", "effect", "Local normal-shift approximation: efficiency 3/pi vs two-sample t; equal SD and continuous outcomes without ties."),
  anova=lab_power_spec("One-way ANOVA (balanced)", "ANOVA / ANCOVA", c("effect","groups"), "Noncentral F; Cohen f = SD of group means / common within-group SD."),
  welch_anova=lab_power_spec("Welch ANOVA (balanced, specified SDs)", "ANOVA / ANCOVA", c("means_text","sds_text"), "Approximate Welch F using expected inverse-variance weights and Satterthwaite denominator df; enter one mean and SD per group. No exact finite-sample power."),
  factorial=lab_power_spec("Two-way ANOVA (balanced factorial)", "ANOVA / ANCOVA", c("levels_a","levels_b","term","effect"), "Noncentral F for selected A, B or A:B term in a balanced full factorial model. f = RMS of selected effect over cells / residual SD."),
  kruskal=lab_power_spec("Kruskal-Wallis (normal shift)", "ANOVA / ANCOVA", c("effect","groups"), "Local normal-shift approximation using noncentral chi-square and 3/pi efficiency; equal group sizes, common normal scale and no ties. Not exact rank-test power."),
  ancova=lab_power_spec("ANCOVA (adjusted two-group mean)", "ANOVA / ANCOVA", c("effect","r2_outcome","predictors"), "Randomized balanced two-arm design, common slope, approximate noncentral t. d on unadjusted outcome SD; residual variance multiplier 1-R²; predictors = adjustment covariate df (excluding treatment)."),
  ancova_interaction=lab_power_spec("ANCOVA: slope interaction / incremental terms", "ANOVA / ANCOVA", c("effect","df","predictors"), "Fixed-design incremental noncentral F approximation. f² = additional explained variation / full-model residual variation. Tested df and total predictor df include factor and interaction coding."),
  prop=lab_power_spec("Two independent proportions / Fisher planning proxy", "Categorical / diagnostic", c("p1","p2"), "Normal approximation for a two-sided pooled proportion test; equal allocation. Planning proxy only for Fisher exact test, not exact Fisher power."),
  chi=lab_power_spec("Pearson chi-square", "Categorical / diagnostic", c("effect","df"), "Noncentral chi-square; Cohen w; adequate expected cell counts assumed."),
  rr=lab_power_spec("Risk ratio (Wald, 1:1)", "Categorical / diagnostic", c("p1","p2"), "Log risk ratio Wald approximation at specified risks, independent balanced groups, no sparse cells."),
  or=lab_power_spec("Odds ratio (Wald, 1:1)", "Categorical / diagnostic", c("p1","p2"), "Log odds ratio Wald approximation at specified risks; no sparse cells."),
  mc=lab_power_spec("McNemar (paired proportions)", "Categorical / diagnostic", c("p1","p2"), "Normal approximation using discordant-pair probabilities p01 and p10. N = complete pairs."),
  cor=lab_power_spec("Pearson correlation", "Correlation / regression", "effect", "Fisher z normal approximation under bivariate normal sampling; H0: rho = 0."),
  spearman=lab_power_spec("Spearman correlation (pilot-based)", "Correlation / regression", c("delta","pilot_n","pilot_se"), "Pilot information approximation for a planned scalar rank-correlation contrast; enter target difference on the same scale as pilot SE. Preserves distribution and tie structure."),
  reg=lab_power_spec("Multiple linear regression: incremental R-squared", "Correlation / regression", c("effect","df","predictors"), "Fixed-design noncentral F approximation; f² = (R²full - R²reduced)/(1-R²full); tested df and total predictor df."),
  simple_reg=lab_power_spec("Simple linear regression / Gaussian GLM identity", "Correlation / regression", "effect", "Fixed-design noncentral F; f² = R²/(1-R²), one predictor."),
  polynomial=lab_power_spec("Polynomial regression (added terms)", "Correlation / regression", c("effect","df","predictors"), "Fixed-design incremental F approximation; f² for added polynomial terms relative to reduced hierarchical model."),
  logistic=lab_power_spec("Logistic regression (binary predictor)", "Logistic / GLM", c("p1","ratio","allocation","r2_x"), "Wald approximation using risks implied by baseline risk and OR. Var(log OR) under alternative; inflate by 1/(1-R² of predictor on adjustment covariates). Allocation is exposed fraction; N rounded as total, not exact group allocation."),
  logistic_cont=lab_power_spec("Logistic regression (continuous predictor)", "Logistic / GLM", c("p1","ratio","sd_x","r2_x"), "Local Fisher information approximation p(1-p) Var(X)(1-R²); OR per one unit. p is risk at reference predictor; suitable for small/moderate effects, not rare/sparse designs."),
  probit=lab_power_spec("Binomial GLM: probit (binary predictor)", "Logistic / GLM", c("p1","p2","r2_x"), "Wald delta-method approximation for difference of probit-transformed group risks; equal allocation, optional local variance inflation."),
  cloglog=lab_power_spec("Binomial GLM: complementary log-log", "Logistic / GLM", c("p1","p2","r2_x"), "Wald delta-method approximation for difference of cloglog-transformed risks; equal allocation."),
  poisson=lab_power_spec("Poisson regression (rate ratio)", "Logistic / GLM", c("rate","ratio","exposure"), "Two equal groups, constant exposure per subject, independent Poisson counts. Wald log rate ratio with mean = rate × exposure."),
  quasipoisson=lab_power_spec("Quasi-Poisson regression", "Logistic / GLM", c("rate","ratio","exposure","dispersion"), "Same two-group rate contrast, variance = dispersion × mean; normal approximation."),
  negbin=lab_power_spec("Negative binomial regression (NB2)", "Logistic / GLM", c("rate","ratio","exposure","theta"), "Two equal groups, common NB2 size theta; Var(Y)=mu+mu²/theta. Wald log rate ratio."),
  gamma=lab_power_spec("Gamma GLM (log link, mean ratio)", "Logistic / GLM", c("ratio","cv"), "Two equal groups with common CV; Var(Y)=CV² mu²; Wald log mean ratio."),
  inverse_gaussian=lab_power_spec("Inverse Gaussian GLM (log link)", "Logistic / GLM", c("rate","ratio","dispersion"), "Two equal groups, Var(Y)=phi mu³; rate input is baseline mean here. Wald log mean ratio."),
  glm_other=lab_power_spec("GLM other links / adjusted contrast (pilot-based)", "Logistic / GLM", c("delta","pilot_n","pilot_se"), "For inverse / inverse-squared links, adjusted multi-predictor contrasts or other GLM designs: use expected contrast and pilot model SE on the same scale."),
  rm_time=lab_power_spec("Repeated measures ANOVA: within-subject time effect", "Longitudinal / mixed models", c("effect","visits","rho"), "One complete cohort, compound symmetry and equal SD. f = RMS deviation of visit means from grand mean / marginal SD; noncentral F for time."),
  rm_anova=lab_power_spec("Repeated measures ANOVA: group × time", "Longitudinal / mixed models", c("effect","visits","rho"), "Balanced two-arm complete profiles, compound symmetry, equal SD, sphericity. d = RMS of the centered between-arm mean difference across visits / marginal SD. Noncentral F for group × time."),
  lmm=lab_power_spec("LMM: two-group mean over visits", "Longitudinal / mixed models", c("effect","visits","rho"), "Balanced complete visits, Gaussian random-intercept / compound-symmetric covariance. d on marginal SD; variance of subject mean = SD²[1+(m-1)rho]/m. Approximate t; not random-slope or time-interaction power."),
  gee_gaussian=lab_power_spec("GEE Gaussian: marginal group mean", "Longitudinal / mixed models", c("effect","visits","rho"), "Equal groups, complete equal-sized clusters, exchangeable true correlation; design effect [1+(m-1)rho]/m on marginal mean variance. Large-cluster-count Wald approximation."),
  gee_binomial=lab_power_spec("GEE Binomial: marginal odds ratio", "Longitudinal / mixed models", c("p1","p2","visits","rho"), "Two balanced groups, constant marginal risks at all visits, exchangeable true within-subject outcome correlation. Wald log OR using design effect. Check feasible binary correlation."),
  gee_poisson=lab_power_spec("GEE Poisson: marginal count ratio", "Longitudinal / mixed models", c("rate","ratio","exposure","visits","rho","dispersion"), "Balanced complete equal visits, marginal mean constant by group, exchangeable correlation and common dispersion. Wald log rate ratio with repeated-measure design effect."),
  lmm_complex=lab_power_spec("LMM / repeated ANOVA: other scalar contrasts", "Longitudinal / mixed models", c("delta","pilot_n","pilot_se"), "Pilot information scaling for a prespecified scalar contrast, retaining visit design, covariance, random slopes and analysis procedure. Not omnibus F power."),
  glmm=lab_power_spec("GLMM: conditional fixed-effect contrast", "Longitudinal / mixed models", c("delta","pilot_n","pilot_se"), "Pilot/model-based SE on log OR or log rate-ratio scale; preserve random-effects distribution, cluster/visit design and event frequency. Do not substitute marginal GEE effect."),
  gee_other=lab_power_spec("GEE: other correlations / time contrast", "Longitudinal / mixed models", c("delta","pilot_n","pilot_se"), "Pilot robust SE for planned marginal contrast; preserve cluster size, true correlation, and covariate/time design."),
  logrank=lab_power_spec("Log-rank (1:1, proportional hazards)", "Survival / advanced survival", c("hr","event_fraction"), "Schoenfeld event approximation under constant HR, equal allocation, specified event fraction."),
  cox=lab_power_spec("Cox PH (adjusted predictor)", "Survival / advanced survival", c("hr","event_fraction","x_variance","r2_x"), "Local Schoenfeld information: D Var(X)(1-R²); D = expected events, HR per unit; binary Var(X)=q(1-q)."),
  aft=lab_power_spec("Weibull / exponential AFT (time ratio)", "Survival / advanced survival", c("ratio","shape","event_fraction"), "Balanced two-arm common-shape Weibull (shape=1 exponential): HR = TR^(-shape). Event-based PH approximation assuming common shape; other AFT distributions use pilot method."),
  finegray=lab_power_spec("Fine-Gray (local event-information proxy)", "Survival / advanced survival", c("hr","event_fraction","x_variance","r2_x"), "First-order event-information proxy using subdistribution HR and cumulative incidence of interest by study end; assumes approximately constant risk-set predictor variance. Not exact Fine-Gray power; competing-event/censoring distributions matter."),
  stratified=lab_power_spec("Stratified Cox: common HR", "Survival / advanced survival", c("hr","event_fraction","x_variance","r2_x"), "Event-information approximation using event-weighted within-stratum predictor variance and common HR. Enter average event fraction across strata."),
  weighted_logrank=lab_power_spec("Weighted log-rank / Gray test (pilot information)", "Survival / advanced survival", c("delta","pilot_n","pilot_se"), "Pilot standardized scalar contrast or asymptotic test signal and SE; preserve weighting, alternative survival/CIF shape, censoring and accrual. Not ordinary log-rank power."),
  time_cox=lab_power_spec("Time-varying effect Cox (pilot-based)", "Survival / advanced survival", c("delta","pilot_n","pilot_se"), "Pilot SE of planned coefficient or log-HR contrast at a prespecified time; preserve time function and follow-up."),
  ag=lab_power_spec("Andersen-Gill / start-stop Cox (pilot-based)", "Survival / advanced survival", c("delta","pilot_n","pilot_se"), "Use patient-cluster robust SE for the planned log-intensity ratio; N is independent subjects, not recurrent event count."),
  frailty=lab_power_spec("Shared frailty Cox (pilot-based)", "Survival / advanced survival", c("delta","pilot_n","pilot_se"), "Use pilot SE of conditional log HR under the planned frailty model; keep frailty variance, clustering and follow-up fixed. N is independent clusters (patients if patient frailty)."),
  aft_other=lab_power_spec("Other AFT / RMST / parametric contrast (pilot)", "Survival / advanced survival", c("delta","pilot_n","pilot_se"), "Use contrast (e.g., log time ratio or RMST difference) and matching pilot SE. Preserve horizon, distributions, censoring and estimand."),
  mi=lab_power_spec("Multiple imputation: planned scalar contrast", "Missing data", c("delta","pilot_n","pilot_se","fmi","imputations"), "Pilot complete-data SE scaled to N, approximate information loss 1/(1-FMI) and finite-m factor 1+FMI/m. FMI is fraction of missing information, not missing-data percentage. Large-sample MAR/model-correct approximation; dropout separate."),
  precision_prop=lab_power_spec("Proportion / missingness prevalence", "Precision / estimation", c("p1","margin"), "Normal CI half-width z sqrt(p(1-p)/N); use p=.5 for conservative proportion planning. Not hypothesis-test power.", "precision"),
  precision_mean=lab_power_spec("Continuous mean / baseline summary", "Precision / estimation", c("sd_x","margin"), "t confidence-interval half-width based on planned outcome SD; margin in original outcome units.", "precision"),
  precision_diag=lab_power_spec("Diagnostic sensitivity & specificity", "Precision / estimation", c("sensitivity","specificity","prevalence","margin"), "Normal CI half-width for each of sensitivity and specificity; N is total subjects, using expected case/control counts. Both individually meet margin (not simultaneous coverage).", "precision"),
  precision_auc=lab_power_spec("ROC AUC (independent cases and controls)", "Precision / estimation", c("auc","prevalence","margin"), "Hanley-McNeil approximate AUC variance, expected case/control counts. Assumes independent observations; not paired AUC comparison.", "precision"),
  precision_km=lab_power_spec("Survival / CIF at fixed horizon (complete status)", "Precision / estimation", c("p1","margin"), "Binomial approximation for fully observed event status at horizon; no loss before horizon. For censored KM/CIF use pilot-SE precision with Greenwood/appropriate CIF SE.", "precision"),
  precision_rate=lab_power_spec("Exponential survival rate (log scale)", "Precision / estimation", c("event_fraction","margin"), "Expected-event information approximation SE(log rate)=1/sqrt(D). Event fraction for first events; margin on log rate scale.", "precision"),
  precision_pilot=lab_power_spec("Censored KM/CIF, parametric parameter or RMST (pilot)", "Precision / estimation", c("pilot_n","pilot_se","margin"), "Pilot SE scales as sqrt(N0/N); preserve censoring, distribution, horizon, cluster and estimator. Margin on the same scale as pilot SE.", "precision")
)
lab_power_methods <- stats::setNames(names(lab_power_specs)[vapply(lab_power_specs,function(z)z$kind=="power",logical(1))],vapply(Filter(function(z)z$kind=="power",lab_power_specs),function(z)z$label,character(1)))
# Display the actual noncentrality / variance used; the method note states assumptions.
lab_power_equation <- function(m) {
  e<-switch(m,
    one_t="lambda = sqrt(N) d; df = N - 1",paired_t="lambda = sqrt(N) d; df = N - 1",two_t="lambda = sqrt(N/4) d; df = N - 2",welch="lambda = d sqrt[N / (2(1 + SD ratio²))]; Welch df",signed_rank="lambda = d sqrt(3 N / pi)",rank_sum="lambda = d sqrt(3 N / (4 pi))",
    anova="lambda = N f²; df = (k - 1, N - k)",welch_anova="w_j = n_j / SD_j²; lambda = sum[w_j (mean_j - weighted mean)²]",factorial="lambda = N f²; denominator df = N - a*b",kruskal="lambda = 3 N f² / pi",ancova="lambda = d sqrt[N / (4(1 - R²))]",ancova_interaction="lambda = N f²; incremental F",
    prop="Pooled null and unpooled alternative variance for p2 - p1",chi="lambda = N w²",rr="Var(log RR) = 2[(1-p1)/p1 + (1-p2)/p2]/N",or="Var(log OR) = 2[1/{p1(1-p1)} + 1/{p2(1-p2)}]/N",mc="Var(p01 - p10) = [p01 + p10 - (p01 - p10)²]/N",cor="lambda = sqrt(N - 3) atanh(rho)",
    reg="lambda = N f²; f² = incremental R² / (1 - full R²)",simple_reg="lambda = N f²; f² = R²/(1 - R²)",polynomial="lambda = N f²; df = added polynomial terms",
    logistic="p2 = expit(logit(p1) + log OR); variance inflated by 1/(1-R²_X)",logistic_cont="lambda = log(OR) sqrt[N p(1-p) SD_X²(1-R²_X)]",probit="g(p) = Phi^(-1)(p); delta-method variance",cloglog="g(p) = log[-log(1-p)]; delta-method variance",
    poisson="Var(log IRR) = 2(1/mu0 + 1/mu1)/N",quasipoisson="Var(log IRR) = 2 phi (1/mu0 + 1/mu1)/N",negbin="Var(log IRR) = [2(1/mu0 + 1/mu1) + 4/theta]/N",gamma="Var(log mean ratio) = 4 CV²/N",inverse_gaussian="Var(log mean ratio) = 2 phi (mu0 + mu1)/N",
    rm_time="lambda = N m f²/(1-rho); df = (m-1, (N-1)(m-1))",rm_anova="lambda = N m d²/[4(1-rho)]; df = (m-1, (N-2)(m-1))",lmm="DE = [1+(m-1)rho]/m; lambda = d sqrt[N/(4 DE)]",gee_gaussian="DE = [1+(m-1)rho]/m; lambda = d sqrt[N/(4 DE)]",gee_binomial="Var(log OR) = independent variance × [1+(m-1)rho]/m",gee_poisson="Var(log IRR) = independent variance × phi × [1+(m-1)rho]/m",
    logrank="lambda = |log HR| sqrt(D/4); D = N × event fraction",cox="lambda = |log HR| sqrt[D Var(X)(1-R²_X)]",finegray="Local proxy: lambda = |log SHR| sqrt[D Var(X)(1-R²_X)]",stratified="lambda = |log HR| sqrt[D Var_within(X)(1-R²_X)]",aft="log HR = -shape × log TR; lambda = |log HR| sqrt(D/4)",
    mi="Var = SE0² (N0/N) (1+FMI/m)/(1-FMI)",precision_prop="h = z sqrt[p(1-p)/N]",precision_mean="h = t_(1-alpha/2,N-1) SD/sqrt(N)",precision_diag="h = max(z sqrt[Se(1-Se)/(N prev)], z sqrt[Sp(1-Sp)/(N(1-prev))])",precision_auc="h = z × sqrt(Hanley-McNeil variance)",precision_km="h = z sqrt[p(1-p)/N] (complete horizon status)",precision_rate="h = z / sqrt(D)",precision_pilot="h = z SE0 sqrt(N0/N)","lambda = |contrast| / [SE0 sqrt(N0/N)]")
  e
}
lab_power_choices <- function(kind="power") {
  s<-Filter(function(z)z$kind==kind,lab_power_specs)
  groups<-unique(vapply(s,function(z)z$group,character(1)))
  stats::setNames(lapply(groups,function(g){q<-Filter(function(z)z$group==g,s);stats::setNames(names(q),vapply(q,function(z)z$label,character(1)))}),groups)
}
lab_power_defaults <- list(alpha=.05,target=.8,n=100,dropout=0,effect=.3,df=1,groups=3,predictors=4,p1=.2,p2=.35,hr=.7,event_fraction=.5,sd_ratio=1.5,means_text="0, 0.3, 0.6",sds_text="1, 1.3, 1.5",levels_a=2,levels_b=3,term="interaction",r2_outcome=.36,ratio=1.5,allocation=.5,r2_x=.1,sd_x=1,rate=2,exposure=1,dispersion=1.5,theta=2,cv=.5,visits=4,rho=.4,x_variance=.25,shape=1.2,delta=.3,pilot_n=100,pilot_se=.12,fmi=.2,imputations=5,margin=.05,sensitivity=.85,specificity=.9,prevalence=.3,auc=.8)
lab_power_prepare <- function(s) {
  s<-utils::modifyList(lab_power_defaults,s)
  lab_require(length(s$method)==1 && s$method %in% names(lab_power_specs),"Unknown design.")
  sp<-lab_power_specs[[s$method]];m<-s$method
  needed<-unique(c("alpha","target","n","dropout",sp$keys))
  numeric_keys<-setdiff(needed,c("means_text","sds_text","term"))
  lab_require(all(vapply(s[numeric_keys],function(v)is.numeric(v)&&length(v)==1&&is.finite(v),logical(1))),"All visible numeric design inputs must be finite.")
  lab_require(s$alpha>0&&s$alpha<1&&s$target>s$alpha&&s$target<1&&s$dropout>=0&&s$dropout<1&&s$n>=2&&s$n==floor(s$n),"Check alpha, target power, integer N and dropout.")
  ints<-intersect(needed,c("df","groups","predictors","levels_a","levels_b","visits","pilot_n","imputations"))
  lab_require(all(vapply(s[ints],function(v)v>=1&&v==floor(v),logical(1))),"Integer parameters must be positive.")
  probs<-intersect(needed,c("p1","p2","allocation","sensitivity","specificity","prevalence","auc"))
  lab_require(all(vapply(s[probs],function(v)v>0&&v<1,logical(1))),"Probabilities must lie strictly between 0 and 1.")
  pos<-intersect(needed,c("effect","sd_ratio","sd_x","rate","ratio","hr","exposure","dispersion","theta","cv","x_variance","shape","pilot_se","margin"))
  lab_require(all(vapply(s[pos],function(v)v>0,logical(1))),"Effect scales, variance and exposure inputs must be positive.")
  for(k in intersect(needed,c("r2_outcome","r2_x","fmi","rho")))lab_require(s[[k]]>=0&&s[[k]]<1,"Correlation, R² and FMI must be in [0,1).")
  if("delta" %in% needed)lab_require(s$delta!=0,"Target contrast must be nonzero.")
  if("pilot_n" %in% needed)lab_require(s$pilot_n>=2,"Pilot size must be at least two independent units.")
  if("ratio" %in% needed)lab_require(s$ratio!=1,"Target ratio must differ from 1.")
  if("hr" %in% needed)lab_require(s$hr!=1,"HR must differ from 1.")
  if("event_fraction" %in% needed)lab_require(s$event_fraction>0&&s$event_fraction<=1,"Event fraction must be in (0,1].")
  if(all(c("p1","p2") %in% needed))lab_require(s$p1!=s$p2,"Risks must differ.")
  if(m=="mc")lab_require(s$p1+s$p2<=1,"Discordant probabilities must sum to at most one.")
  if(m=="cor")lab_require(s$effect<1,"Correlation must be less than 1 in magnitude.")
  if(m %in% c("reg","polynomial","ancova_interaction"))lab_require(s$df<=s$predictors,"Tested df cannot exceed total predictor df.")
  if("groups" %in% needed)lab_require(s$groups>=2,"Need at least two groups.")
  if("visits" %in% needed)lab_require(s$visits>=2,"Need at least two visits.")
  if(m=="factorial")lab_require(s$levels_a>=2&&s$levels_b>=2&&s$term %in% c("A","B","interaction"),"Specify factorial levels and term.")
  if(m=="precision_auc")lab_require(s$auc>=.5,"Use an AUC of at least .5.")
  if(m=="welch_anova"){
    parse_vec<-function(x)suppressWarnings(as.numeric(trimws(strsplit(x,",",fixed=TRUE)[[1]])))
    s$means<-parse_vec(s$means_text);s$sds<-parse_vec(s$sds_text)
    lab_require(length(s$means)>=2&&length(s$means)<=20&&length(s$means)==length(s$sds)&&all(is.finite(c(s$means,s$sds)))&&all(s$sds>0)&&length(unique(s$means))>1,"Enter 2–20 comma-separated means and positive SDs; at least two means differ.")
  }
  s
}
lab_power_block <- function(s) {
  s<-utils::modifyList(lab_power_defaults,s)
  if(s$method %in% c("two_t","welch","rank_sum","prop","rr","or","ancova","probit","cloglog","poisson","quasipoisson","negbin","gamma","inverse_gaussian","rm_anova","lmm","gee_gaussian","gee_binomial","gee_poisson","logrank","aft"))return(2L)
  if(s$method %in% c("anova","kruskal"))return(as.integer(s$groups))
  if(s$method=="factorial")return(as.integer(s$levels_a*s$levels_b))
  if(s$method=="welch_anova")return(length(strsplit(s$means_text,",",fixed=TRUE)[[1]]))
  1L
}
lab_power_min <- function(s) {
  s<-utils::modifyList(lab_power_defaults,s);b<-lab_power_block(s);m<-s$method
  extra<-if(m %in% c("reg","polynomial","ancova_interaction"))s$predictors+2 else if(m=="ancova")s$predictors+3 else if(m %in% c("logistic","precision_diag","precision_auc"))ceiling(2/min(if(m=="logistic")s$allocation else s$prevalence,1-if(m=="logistic")s$allocation else 1-s$prevalence)) else 4
  ceiling(max(4,extra,2*b)/b)*b
}
lab_power_value <- function(n,s) {
  s<-utils::modifyList(lab_power_defaults,s);m<-s$method;a<-s$alpha;z<-stats::qnorm(1-a/2)
  normal<-function(nc)stats::pnorm(-z-abs(nc))+stats::pnorm(abs(nc)-z)
  tpow<-function(nc,df){if(df<=0)return(NA_real_);c<-stats::qt(1-a/2,df);stats::pt(-c,df,ncp=abs(nc))+stats::pt(c,df,ncp=abs(nc),lower.tail=FALSE)}
  fpow<-function(nc,u,v){if(v<=0)return(NA_real_);stats::pf(stats::qf(1-a,u,v),u,v,ncp=nc,lower.tail=FALSE)}
  chi<-function(nc,u)stats::pchisq(stats::qchisq(1-a,u),u,ncp=nc,lower.tail=FALSE)
  e<-s$effect;p<-s$p1;q<-s$p2;de<-(1+(s$visits-1)*s$rho)/s$visits
  if(m %in% c("one_t","paired_t"))return(tpow(e*sqrt(n),n-1))
  if(m=="two_t")return(tpow(e*sqrt(n/4),n-2))
  if(m=="welch"){v<-s$sd_ratio^2;return(tpow(e*sqrt(n/(2*(1+v))), (n/2-1)*(1+v)^2/(1+v^2)))}
  if(m=="signed_rank")return(normal(e*sqrt(n*3/pi)))
  if(m=="rank_sum")return(normal(e*sqrt(n*3/(4*pi))))
  if(m=="chi")return(chi(n*e^2,s$df))
  if(m=="anova")return(fpow(n*e^2,s$groups-1,n-s$groups))
  if(m=="welch_anova"){
    if(is.null(s$means))s<-lab_power_prepare(s)
    k<-length(s$means);w<-(n/k)/s$sds^2;v<-sum((1-w/sum(w))^2/(n/k-1));u<-k-1;df2<-(k^2-1)/(3*v);lambda<-sum(w*(s$means-sum(w*s$means)/sum(w))^2)
    return(fpow(lambda,u,df2))
  }
  if(m=="factorial"){u<-switch(s$term,A=s$levels_a-1,B=s$levels_b-1,interaction=(s$levels_a-1)*(s$levels_b-1));return(fpow(n*e^2,u,n-s$levels_a*s$levels_b))}
  if(m=="kruskal")return(chi(n*e^2*3/pi,s$groups-1))
  if(m=="ancova")return(tpow(e*sqrt(n/(4*(1-s$r2_outcome))),n-s$predictors-2))
  if(m %in% c("reg","polynomial","ancova_interaction"))return(fpow(n*e,s$df,n-s$predictors-1))
  if(m=="simple_reg")return(fpow(n*e,1,n-2))
  if(m=="prop"){k<-n/2;pp<-mean(c(p,q));sd0<-sqrt(2*pp*(1-pp)/k);sd1<-sqrt((p*(1-p)+q*(1-q))/k);d<-abs(p-q);return(stats::pnorm((-z*sd0-d)/sd1)+stats::pnorm((d-z*sd0)/sd1))}
  if(m=="mc"){v<-p+q;d<-abs(p-q);sd<-sqrt(v-d^2);return(stats::pnorm((-z*sqrt(v)-sqrt(n)*d)/sd)+stats::pnorm((sqrt(n)*d-z*sqrt(v))/sd))}
  if(m=="cor")return(normal(sqrt(n-3)*atanh(e)))
  if(m=="rr")return(normal(log(q/p)*sqrt(n/(2*((1-p)/p+(1-q)/q)))))
  if(m %in% c("or","gee_binomial")){v<-2*(1/(p*(1-p))+1/(q*(1-q)));return(normal((stats::qlogis(q)-stats::qlogis(p))*sqrt(n/(v*(if(m=="gee_binomial")de else 1)))))}
  if(m=="logistic"){q<-stats::plogis(stats::qlogis(p)+log(s$ratio));v<-1/((1-s$allocation)*p*(1-p))+1/(s$allocation*q*(1-q));return(normal(log(s$ratio)*sqrt(n*(1-s$r2_x)/v)))}
  if(m=="logistic_cont")return(normal(log(s$ratio)*sqrt(n*p*(1-p)*s$sd_x^2*(1-s$r2_x))))
  if(m %in% c("probit","cloglog")){
    g<-if(m=="probit")stats::qnorm else function(x)log(-log1p(-x));gp<-if(m=="probit")function(x)1/stats::dnorm(stats::qnorm(x))else function(x)1/((1-x)*(-log1p(-x)))
    v<-2*(gp(p)^2*p*(1-p)+gp(q)^2*q*(1-q));return(normal((g(q)-g(p))*sqrt(n*(1-s$r2_x)/v)))
  }
  if(m %in% c("poisson","quasipoisson","negbin","gee_poisson")){
    mu0<-s$rate*s$exposure;mu1<-mu0*s$ratio;v<-2*(1/mu0+1/mu1)
    if(m=="negbin")v<-v+4/s$theta
    if(m %in% c("quasipoisson","gee_poisson"))v<-v*s$dispersion
    if(m=="gee_poisson")v<-v*de
    return(normal(log(s$ratio)*sqrt(n/v)))
  }
  if(m=="gamma")return(normal(log(s$ratio)*sqrt(n/(4*s$cv^2))))
  if(m=="inverse_gaussian")return(normal(log(s$ratio)*sqrt(n/(2*s$dispersion*s$rate*(1+s$ratio)))))
  if(m=="rm_time")return(fpow(n*s$visits*e^2/(1-s$rho),s$visits-1,(n-1)*(s$visits-1)))
  if(m=="rm_anova")return(fpow(n*s$visits*e^2/(4*(1-s$rho)),s$visits-1,(n-2)*(s$visits-1)))
  if(m=="lmm")return(tpow(e*sqrt(n/(4*de)),n-2))
  if(m=="gee_gaussian")return(normal(e*sqrt(n/(4*de))))
  if(m=="logrank")return(normal(log(s$hr)*sqrt(n*s$event_fraction/4)))
  if(m=="aft")return(normal(s$shape*log(s$ratio)*sqrt(n*s$event_fraction/4)))
  if(m %in% c("cox","finegray","stratified"))return(normal(log(s$hr)*sqrt(n*s$event_fraction*s$x_variance*(1-s$r2_x))))
  if(m %in% c("spearman","glm_other","lmm_complex","glmm","gee_other","weighted_logrank","time_cox","ag","frailty","aft_other","mi")){
    v<-s$pilot_n*s$pilot_se^2
    if(m=="mi")v<-v*(1+s$fmi/s$imputations)/(1-s$fmi)
    return(normal(s$delta*sqrt(n/v)))
  }
  stop("Unknown power method")
}
lab_precision_width <- function(n,s) {
  z<-stats::qnorm(1-s$alpha/2);m<-s$method
  if(m %in% c("precision_prop","precision_km"))return(z*sqrt(s$p1*(1-s$p1)/n))
  if(m=="precision_mean")return(stats::qt(1-s$alpha/2,n-1)*s$sd_x/sqrt(n))
  if(m=="precision_diag")return(max(z*sqrt(s$sensitivity*(1-s$sensitivity)/(n*s$prevalence)),z*sqrt(s$specificity*(1-s$specificity)/(n*(1-s$prevalence)))))
  if(m=="precision_auc"){
    a<-s$auc;k<-n*s$prevalence;l<-n*(1-s$prevalence);q1<-a/(2-a);q2<-2*a^2/(1+a)
    return(z*sqrt((a*(1-a)+(k-1)*(q1-a^2)+(l-1)*(q2-a^2))/(k*l)))
  }
  if(m=="precision_rate")return(z/sqrt(n*s$event_fraction))
  if(m=="precision_pilot")return(z*s$pilot_se*sqrt(s$pilot_n/n))
  stop("Unknown precision method")
}
lab_power_n <- function(s) {
  s<-utils::modifyList(lab_power_defaults,s);b<-lab_power_block(s);lo<-lab_power_min(s)/b;limit<-floor(1e7/b);hi<-lo
  prec<-lab_power_specs[[s$method]]$kind=="precision"
  good<-function(n){v<-if(prec)lab_precision_width(n,s)else lab_power_value(n,s);is.finite(v)&&(if(prec)v<=s$margin else v>=s$target)}
  if(lo>limit)return(NA_real_)
  while(!good(hi*b)&&hi<limit)hi<-min(limit,hi*2)
  if(!good(hi*b))return(NA_real_)
  while(lo<hi){mid<-floor((lo+hi)/2);if(good(mid*b))hi<-mid else lo<-mid+1}
  lo*b
}
#' Sample size, power and precision for prespecified teaching designs.
power_trial <- function(settings) {
  s<-lab_power_prepare(settings);sp<-lab_power_specs[[s$method]];b<-lab_power_block(s);prec<-sp$kind=="precision"
  n<-lab_power_n(s);lab_require(is.finite(n),"Required N exceeds the search range (10 million). Check effect and design assumptions.")
  actual<-max(lab_power_min(s),ceiling(s$n/b)*b);recruit<-ceiling(n/b/(1-s$dropout))*b
  grid<-sort(unique(ceiling(c(seq(lab_power_min(s),max(n*1.5,actual*1.2,lab_power_min(s)+b),length.out=100),n,actual)/b)*b))
  unit<-if(s$method %in% c("paired_t","signed_rank","mc"))"Complete pairs"else if(s$method=="frailty")"Independent clusters"else "Participants / independent subjects"
  common<-data.frame(Design=sp$label,Unit=unit,Required_N=n,N_per_balanced_group_or_cell=if(b>1)n/b else NA_real_,Recruit_N=recruit,Current_N=actual,Alpha=s$alpha,Dropout=s$dropout,check.names=FALSE)
  pars<-data.frame(Parameter=c("method",sp$keys,"calculation"),Value=c(s$method,vapply(s[sp$keys],function(v)paste(v,collapse=", "),character(1)),lab_power_equation(s$method)),row.names=NULL)
  if(prec){
    common$Target_half_width<-s$margin;common$Achieved_half_width<-lab_precision_width(n,s);common$Current_half_width<-lab_precision_width(actual,s)
    if(s$method=="precision_diag"){
      z<-stats::qnorm(1-s$alpha/2);common$Expected_cases<-n*s$prevalence;common$Expected_controls<-n*(1-s$prevalence);common$Sensitivity_half_width<-z*sqrt(s$sensitivity*(1-s$sensitivity)/(n*s$prevalence));common$Specificity_half_width<-z*sqrt(s$specificity*(1-s$specificity)/(n*(1-s$prevalence)))
    }
    curve<-data.frame(N=grid,Half_width=vapply(grid,lab_precision_width,numeric(1),s=s))
    margins<-sort(unique(c(seq(s$margin*.5,s$margin*1.5,length.out=40),s$margin)));size<-data.frame(Target_half_width=margins,N=vapply(margins,function(x){q<-s;q$margin<-x;lab_power_n(q)},numeric(1)));size$Recruit<-ceiling(size$N/b/(1-s$dropout))*b
    p<-ggplot2::ggplot(curve,ggplot2::aes(N,Half_width))+ggplot2::geom_line(colour="#31475E",linewidth=1)+ggplot2::geom_hline(yintercept=s$margin,linetype=2)+ggplot2::geom_vline(xintercept=n,linetype=2,colour="#477EA5")+ggplot2::geom_point(data=data.frame(N=actual,Half_width=common$Current_half_width),colour="#31475E",size=3)+ggplot2::theme_minimal()
    q<-ggplot2::ggplot(size,ggplot2::aes(Target_half_width,N))+ggplot2::geom_line(colour="#477EA5",linewidth=1)+ggplot2::geom_line(ggplot2::aes(y=Recruit),colour="#31475E",linetype=2,linewidth=1)+ggplot2::theme_minimal()+ggplot2::labs(subtitle="Solid: evaluable N; dashed: dropout-adjusted recruitment")
    return(lab_result(list(Design=common,`Design inputs`=pars,`Precision curve`=curve,`Sample size curve`=size),list(`Precision curve`=p,`Required sample size`=q),paste(sp$note,"CI precision is based on expected counts/variance, not guaranteed realized width. Dropout inflation assumes uniform loss.")))
  }
  common$Target_power<-s$target;common$Achieved_power<-lab_power_value(n,s);common$Current_power<-lab_power_value(actual,s)
  # Keep legacy columns for existing callers, with unambiguous unit column above.
  common$N_per_group_or_pair<-if(b>1)n/b else n
  common$Expected_events<-if(s$method %in% c("logrank","cox","stratified","finegray","aft"))n*s$event_fraction else NA_real_
  if(s$method=="logistic") { common$Expected_exposed<-n*s$allocation;common$Expected_unexposed<-n*(1-s$allocation) }
  risk_warning<-""
  if(s$method %in% c("prop","rr","or","logistic","probit","cloglog","gee_binomial")){
    p<-s$p1;q<-if(s$method=="logistic")stats::plogis(stats::qlogis(p)+log(s$ratio))else s$p2
    alloc<-if(s$method=="logistic")s$allocation else .5
    if(min(n*(1-alloc)*c(p,1-p),n*alloc*c(q,1-q))<10)risk_warning<-" Expected cell counts below 10: asymptotic approximation may be unreliable."
  }
  if(s$method %in% c("gee_gaussian","gee_binomial","gee_poisson")&&n<50)risk_warning<-paste(risk_warning,"Few independent clusters: robust Wald approximation may be unreliable.")
  curve<-data.frame(N=grid,Power=vapply(grid,lab_power_value,numeric(1),s=s));targets<-sort(unique(c(seq(max(.50,s$alpha+.001),.99,length.out=40),s$target)))
  size<-data.frame(Target=targets,N=vapply(targets,function(p){q<-s;q$target<-p;lab_power_n(q)},numeric(1)));size$Recruit<-ceiling(size$N/b/(1-s$dropout))*b
  p<-ggplot2::ggplot(curve,ggplot2::aes(N,Power))+ggplot2::geom_line(colour="#31475E",linewidth=1)+ggplot2::geom_hline(yintercept=s$target,linetype=2)+ggplot2::geom_vline(xintercept=n,linetype=2,colour="#477EA5")+ggplot2::geom_point(data=data.frame(N=actual,Power=common$Current_power),colour="#31475E",size=3)+ggplot2::coord_cartesian(ylim=c(0,1))+ggplot2::theme_minimal()
  q<-ggplot2::ggplot(size,ggplot2::aes(Target,N))+ggplot2::geom_line(colour="#477EA5",linewidth=1)+ggplot2::geom_line(ggplot2::aes(y=Recruit),colour="#31475E",linetype=2,linewidth=1)+ggplot2::geom_point(data=data.frame(Target=s$target,N=n),size=3)+ggplot2::labs(subtitle="Solid: evaluable N; dashed: dropout-adjusted recruitment")+ggplot2::theme_minimal()
  lab_result(list(Design=common,`Design inputs`=pars,`Power curve`=curve,`Sample size curve`=size),list(`Power curve`=p,`Required sample size`=q),paste(sp$note,risk_warning,"Two-sided coefficient/contrast tests or upper-tail omnibus tests. Dropout inflation assumes uniform loss; not an accrual model. Complex-design estimates are conditional on supplied assumptions and are not validated trial-design guarantees."))
}
