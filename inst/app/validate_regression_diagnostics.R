# Run after installation, in an R session with all BioStatLab dependencies.
library(BioStatLab)
set.seed(20261205)
n <- 180L
x <- seq(1, 9, length.out=n)
g <- factor(rep(c("A","B","C"), length.out=n))
y <- 2 + .4*x + .08*x^2 + as.numeric(g)*.3 + rnorm(n, sd=.4+.24*x)
d <- data.frame(x=x,y=y,g=g)
d$y[7L] <- NA_real_
# Global-scope references: car::ncvTest may re-evaluate the lm call.
ref_simple <- lm(y~x, data=d)
ref_multiple <- lm(y~x+g, data=d)
ref_poly <- lm(y~x+I(x^2), data=d)
refs <- list(simple_linear=ref_simple, multiple_linear=ref_multiple, polynomial=ref_poly)
settings <- list(alpha=.05,x="x",y="y",positive="1",covariates="g",interaction="",x_transform="none",y_transform="none",degree=1L,references=list(g="A"),cut=.5)
types <- c(x="continuous",y="continuous",g="category")
for (method in names(refs)) {
  s <- settings
  if(method=="polynomial")s$degree <- 2L
  r <- analyse_trial(d,method,s,types=types,dataset="ACTG175")
  a <- r$tables$Assumptions
  nc <- a[a$Test=="Nonconstant variance",,drop=FALSE]
  ref <- car::ncvTest(refs[[method]])
  stopifnot(nrow(a)==3L, nrow(nc)==1L, nc$df==1, is.finite(nc$Statistic), is.finite(nc$p_value),
    isTRUE(all.equal(nc$Statistic,as.numeric(ref$ChiSquare),tolerance=1e-9)),
    isTRUE(all.equal(nc$p_value,as.numeric(ref$p),tolerance=1e-9)),
    identical(nc$Note,""))
  t <- r$teaching[r$teaching$Section=="Assumptions",,drop=FALSE]
  stopifnot(nrow(t)==3L, isTRUE(all.equal(t$P_value,a$p_value)),
    all(t$Decision[is.finite(t$P_value)] %in% c("귀무가설 기각","귀무가설 기각 못함")))
  mapping <- BioStatLab:::lab_plot_sections(method,r)
  groups <- BioStatLab:::lab_linear_assumption_plots()
  stopifnot(all(unlist(groups,use.names=FALSE)%in%names(r$plots)),
    all(mapping[unlist(groups,use.names=FALSE)]=="Assumptions"),
    all(mapping[BioStatLab:::lab_linear_residual_plots()]=="Residual analysis"),
    mapping[["Cook distance"]]=="Influence",mapping[["Residuals vs leverage"]]=="Influence",
    mapping[["Conditional prediction"]]=="Conditional predictions",mapping[["Overall rejection region"]]=="ANOVA",
    all(nzchar(mapping)), length(r$tables)<=12L, length(r$plots)<=16L)
  for(p in r$plots) invisible(ggplot2::ggplot_build(p))
  html <- as.character(BioStatLab:::lab_teach_results_ui(r,method,shiny::NS("test")))
  at <- function(s) as.integer(regexpr(s,html,fixed=TRUE)[1L])
  stopifnot(at("Residual analysis")>0L,
    at("Residual analysis")<at("Residuals vs fitted"),
    at("Residuals vs fitted")<at("Normal Q-Q"),
    at("Normal Q-Q")<at("Scale-location"),
    at("Scale-location")<at("Residuals vs observation order"),
    at("Residuals vs observation order")<at(">Assumptions</h3>"),
    at(">Assumptions</h3>")<at("정규성 · Shapiro-Wilk"),
    at("정규성 · Shapiro-Wilk")<at("순차 자기상관 · Durbin-Watson"),
    at("순차 자기상관 · Durbin-Watson")<at("등분산성 · Nonconstant variance score test"),
    at("등분산성 · Nonconstant variance score test")<at("Nonconstant variance rejection region"),
    at("Nonconstant variance rejection region")<at("Cook distance"),
    at("Additional graphs")==-1L)
  for (name in BioStatLab:::lab_linear_residual_plots()) {
    id <- paste0('id="test-plot',match(name,names(r$plots)),'"')
    stopifnot(length(gregexpr(id,html,fixed=TRUE)[[1]])==1L,at(id)>0L)
  }
}
# Degenerate fitted-value case: explicitly unavailable, no invented p-value.
a <- BioStatLab:::lab_ncv_score(lm(y~1,data=d))
stopifnot(is.na(a$statistic),is.na(a$p.value),nzchar(a$note))
cat("Regression diagnostic checks passed. Verify actual Shiny layout and downloads interactively.\n")
