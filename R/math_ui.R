# Formula panels use local MathJax SVG; plain text is retained as a fallback.
lab_math <- function(tex, display=TRUE) {
  tag<-if(display)shiny::tags$div else shiny::tags$span
  tag(class=if(display) "lab-math lab-math-display" else "lab-math lab-math-inline", `data-display`=if(display) "true" else "false", tex)
}
lab_math_panel <- function(tex=NULL, note=NULL, show_note=FALSE) {
  shiny::div(class="lab-formula", if(length(tex)&&!is.na(tex)&&nzchar(tex))lab_math(tex), if(isTRUE(show_note)&&length(note)&&!is.na(note)&&nzchar(note))shiny::p(class="lab-formula-note",note))
}
lab_inference_tex <- c(
  ttest="t=\\frac{\\widehat{\\theta}-\\theta_0}{\\operatorname{SE}(\\widehat{\\theta})}",
  one_way="Y_{ij}=\\mu+\\alpha_i+\\varepsilon_{ij},\\qquad F=\\frac{MS_{\\mathrm{between}}}{MS_{\\mathrm{within}}}",
  two_way="Y_{ijk}=\\mu+\\alpha_i+\\beta_j+(\\alpha\\beta)_{ij}+\\varepsilon_{ijk}",
  kruskal="H=\\frac{12}{N(N+1)}\\sum_{j=1}^k\\frac{R_j^2}{n_j}-3(N+1)",
  chi="\\chi^2=\\sum_{i,j}\\frac{(O_{ij}-E_{ij})^2}{E_{ij}},\\qquad E_{ij}=\\frac{n_{i\\cdot}n_{\\cdot j}}{N}",
  risk="RD=p_A-p_B,\\qquad RR=\\frac{p_A}{p_B},\\qquad OR=\\frac{ad}{bc}",
  mcnemar="\\chi^2=\\frac{(b-c)^2}{b+c}",
  diagnostic="\\mathrm{Sensitivity}=\\frac{TP}{TP+FN},\\qquad \\mathrm{Specificity}=\\frac{TN}{TN+FP}",
  km="\\widehat S(t)=\\prod_{t_i\\le t}\\left(1-\\frac{d_i}{n_i}\\right)",
  logrank="U_g=\\sum_i w_i(O_{gi}-E_{gi})",
  cox="h(t\\mid\\mathbf X)=h_0(t)\\exp(\\vec{\\beta}^\\top\\mathbf X)",
  parametric="L=\\prod_{i=1}^n f(t_i)^{\\delta_i}S(t_i)^{1-\\delta_i}",
  aft="\\log T=\\beta_0+\\vec{\\beta}^\\top\\mathbf X+\\sigma\\varepsilon,\\qquad TR=e^\\beta"
)
lab_regression_tex <- c(
  correlation="r=\\frac{\\operatorname{Cov}(X,Y)}{s_Xs_Y},\\qquad r_s=\\operatorname{Cor}(\\operatorname{rank}(X),\\operatorname{rank}(Y))",
  simple_linear="Y_i=\\beta_0+\\beta_1X_i+\\varepsilon_i,\\qquad R^2=1-\\frac{SSE}{SST}",
  multiple_linear="Y_i=\\beta_0+\\sum_{j=1}^{p}\\beta_j X_{ij}+\\varepsilon_i,\\qquad R^2=1-\\frac{SSE}{SST}",
  polynomial="Y_i=\\beta_0+\\sum_{j=1}^{d}\\beta_j X_i^j+\\varepsilon_i,\\qquad R^2=1-\\frac{SSE}{SST}",
  simple_logistic="\\log\\frac{p_i}{1-p_i}=\\beta_0+\\beta_1 X_i,\\qquad OR=e^{\\beta_1}",
  multiple_logistic="\\log\\frac{p_i}{1-p_i}=\\beta_0+\\sum_{j=1}^{p}\\beta_j X_{ij}"
)
lab_advanced_tex <- c(
  ancova="Y_{ij}=\\mu+\\alpha_i+\\beta X_{ij}+\\varepsilon_{ij}",
  rm_anova="Y_{ij}=\\mu+\\tau_j+b_i+\\varepsilon_{ij}",
  lmm="Y_{ij}=\\mathbf X_{ij}^\\top\\vec{\\beta}+\\mathbf Z_{ij}^\\top\\mathbf b_i+\\varepsilon_{ij}",
  glmm="g\\bigl(E[Y_{ij}\\mid\\mathbf b_i]\\bigr)=\\mathbf X_{ij}^\\top\\vec{\\beta}+\\mathbf Z_{ij}^\\top\\mathbf b_i",
  gee="g\\bigl(E[Y_{ij}]\\bigr)=\\mathbf X_{ij}^\\top\\vec{\\beta}",
  mi="\\bar Q=\\frac{1}{m}\\sum_{l=1}^m Q_l,\\qquad T=\\bar U+\\left(1+\\frac{1}{m}\\right)B",
  competing="F_k(t)=P(T\\le t,J=k)",
  stratified_cox="h(t\\mid\\mathbf X,s)=h_{0s}(t)\\exp(\\vec{\\beta}^\\top\\mathbf X)",
  time_cox="h(t\\mid X)=h_0(t)\\exp\\left(\\beta X+\\gamma X\\log(1+t)\\right)",
  startstop="\\operatorname{Surv}(t_{\\mathrm{start}},t_{\\mathrm{stop}},\\delta)",
  frailty="h_i(t)=h_0(t)\\exp(\\mathbf X_i^\\top\\vec{\\beta}+b_{\\mathrm{cluster}})"
)
lab_power_tex <- c(
  prop="\\bar p=(p_1+p_2)/2,\\qquad \\sigma_0^2=\\frac{4\\bar p(1-\\bar p)}{N},\\quad \\sigma_1^2=\\frac{2[p_1(1-p_1)+p_2(1-p_2)]}{N}",
  one_t="\\lambda=\\sqrt N\\,d,\\quad df=N-1",
  paired_t="\\lambda=\\sqrt N\\,d,\\quad df=N-1",
  two_t="\\lambda=d\\sqrt{N/4},\\quad df=N-2",
  welch="\\lambda=d\\sqrt{\\frac{N}{2(1+r_{SD}^2)}}",
  signed_rank="\\lambda=d\\sqrt{3N/\\pi}",
  rank_sum="\\lambda=d\\sqrt{3N/(4\\pi)}",
  anova="\\lambda=Nf^2,\\quad (df_1,df_2)=(k-1,N-k)",
  welch_anova="w_j=\\frac{n_j}{s_j^2},\\qquad \\lambda=\\sum_j w_j(\\mu_j-\\bar\\mu_w)^2",
  factorial="\\lambda=Nf^2,\\quad df_2=N-ab",
  kruskal="\\lambda=3Nf^2/\\pi",
  ancova="\\lambda=d\\sqrt{\\frac{N}{4(1-R^2)}}",
  ancova_interaction="\\lambda=Nf^2",
  chi="\\lambda=Nw^2",
  rr="\\operatorname{Var}(\\log RR)=\\frac{2}{N}\\left(\\frac{1-p_1}{p_1}+\\frac{1-p_2}{p_2}\\right)",
  or="\\operatorname{Var}(\\log OR)=\\frac{2}{N}\\left(\\frac{1}{p_1(1-p_1)}+\\frac{1}{p_2(1-p_2)}\\right)",
  mc="\\operatorname{Var}(p_{01}-p_{10})=\\frac{p_{01}+p_{10}-(p_{01}-p_{10})^2}{N}",
  cor="\\lambda=\\sqrt{N-3}\\operatorname{atanh}(\\rho)",
  reg="\\lambda=Nf^2,\\quad f^2=\\frac{R^2_{\\rm full}-R^2_{\\rm reduced}}{1-R^2_{\\rm full}}",
  simple_reg="\\lambda=Nf^2,\\quad f^2=\\frac{R^2}{1-R^2}",
  polynomial="\\lambda=Nf^2",
  logistic="p_2=\\operatorname{expit}(\\operatorname{logit}(p_1)+\\log OR),\\quad \\mathrm{VIF}=\\frac{1}{1-R_X^2}",
  logistic_cont="\\lambda=\\log(OR)\\sqrt{Np(1-p)s_X^2(1-R_X^2)}",
  probit="g(p)=\\Phi^{-1}(p)",
  cloglog="g(p)=\\log[-\\log(1-p)]",
  poisson="\\operatorname{Var}(\\log IRR)=\\frac{2}{N}\\left(\\frac1{\\mu_0}+\\frac1{\\mu_1}\\right)",
  quasipoisson="\\operatorname{Var}(\\log IRR)=\\frac{2\\phi}{N}\\left(\\frac1{\\mu_0}+\\frac1{\\mu_1}\\right)",
  negbin="\\operatorname{Var}(\\log IRR)=\\frac{2(1/\\mu_0+1/\\mu_1)+4/\\theta}{N}",
  gamma="\\operatorname{Var}(\\log MR)=\\frac{4CV^2}{N}",
  inverse_gaussian="\\operatorname{Var}(\\log MR)=\\frac{2\\phi(\\mu_0+\\mu_1)}{N}",
  rm_time="\\lambda=\\frac{Nmf^2}{1-\\rho},\\quad (df_1,df_2)=(m-1,(N-1)(m-1))",
  rm_anova="\\lambda=\\frac{Nmd^2}{4(1-\\rho)},\\quad (df_1,df_2)=(m-1,(N-2)(m-1))",
  lmm="DE=\\frac{1+(m-1)\\rho}{m},\\quad \\lambda=d\\sqrt{\\frac{N}{4DE}}",
  gee_gaussian="DE=\\frac{1+(m-1)\\rho}{m},\\quad \\lambda=d\\sqrt{\\frac{N}{4DE}}",
  gee_binomial="V(\\log OR)=V_{\\mathrm{ind}}\\frac{1+(m-1)\\rho}{m}",
  gee_poisson="V(\\log IRR)=V_{\\mathrm{ind}}\\phi\\frac{1+(m-1)\\rho}{m}",
  logrank="\\lambda=|\\log HR|\\sqrt{D/4},\\quad D=Np_{\\rm event}",
  cox="\\lambda=|\\log HR|\\sqrt{D\\operatorname{Var}(X)(1-R_X^2)}",
  finegray="\\lambda\\approx|\\log SHR|\\sqrt{D\\operatorname{Var}(X)(1-R_X^2)}",
  stratified="\\lambda=|\\log HR|\\sqrt{D\\operatorname{Var}_{\\rm within}(X)(1-R_X^2)}",
  aft="\\log HR=-k\\log TR,\\quad \\lambda=|\\log HR|\\sqrt{D/4}",
  mi="V=SE_0^2\\frac{N_0}{N}\\frac{1+\\gamma/m}{1-\\gamma}",
  precision_prop="h=z\\sqrt{\\frac{p(1-p)}{N}}",
  precision_mean="h=t_{1-\\alpha/2,N-1}\\frac{SD}{\\sqrt N}",
  precision_diag="h=\\max\\left\\{z\\sqrt{\\frac{Se(1-Se)}{N\\,prev}},z\\sqrt{\\frac{Sp(1-Sp)}{N(1-prev)}}\\right\\}",
  precision_auc="h=z\\sqrt{V_{\\rm HM}(AUC)}",
  precision_km="h=z\\sqrt{\\frac{p(1-p)}{N}}",
  precision_rate="h=\\frac{z}{\\sqrt D}",
  precision_pilot="h=z\\,SE_0\\sqrt{\\frac{N_0}{N}}"
)
lab_inference_math <- function(method, model=NULL) {
  tex<-unname(lab_inference_tex[method])
  if(method=="two_way"&&identical(model,"main"))tex<-"Y_{ijk}=\\mu+\\alpha_i+\\beta_j+\\varepsilon_{ijk}"
  note<-switch(method,wilcoxon=unname(lab_analysis_formula[method]),kruskal="Tie correction is applied when ranks are tied.",mcnemar="Uncorrected statistic; continuity-corrected and exact tests are reported separately.",logrank="Weighted observed minus expected events in each group; the selected risk-set weight is used.",NULL)
  lab_math_panel(tex,note)
}
lab_power_math <- function(method) {
  tex<-unname(lab_power_tex[method])
  if(is.na(tex)&&identical(lab_power_equation(method),"lambda = |contrast| / [SE0 sqrt(N0/N)]"))tex<-"\\lambda=\\frac{|\\Delta|}{SE_0\\sqrt{N_0/N}}"
  lab_math_panel(tex, lab_power_specs[[method]]$note)
}

lab_advanced_math <- function(method) {
  note<-switch(method,
    ancova="Common-slope model; the group-by-covariate interaction tests slope homogeneity.",
    rm_anova="Basic within-subject model; optional group and group-by-time effects.",
    lmm="Fixed and random effects; random-intercept or random-slope model.",
    glmm="Conditional mean given random effects.",
    gee="Marginal mean; working correlation and sandwich standard errors.",
    missing=unname(lab_adv_formulas[method]),
    mi="Rubin's rules: within-imputation and between-imputation variance.",
    competing="Cause-specific cumulative incidence; Fine-Gray models subdistribution hazards.",
    startstop="Andersen-Gill uses start-stop intervals and participant-cluster robust SE.",
    NULL)
  lab_math_panel(unname(lab_advanced_tex[method]),note)
}
