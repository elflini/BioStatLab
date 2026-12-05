# Reference checks: overall ANOVA, hierarchy-preserving partial and nested F.
library(BioStatLab)
set.seed(20261205)
n <- 180L
x <- rnorm(n); z <- .8*x + rnorm(n,sd=.6)
g <- factor(rep(c("A","B","C"),length.out=n))
y <- exp(1 + .4*x + .3*z + .2*(g=="B") + .5*(g=="C") + .25*x*z + rnorm(n,sd=.5))
d <- data.frame(y,x,z,g); d$y[4] <- NA; d$z[9] <- NA
s <- list(alpha=.05,x="x",y="y",positive="1",covariates=c("z","g"),interaction="",x_transform="none",y_transform="log",degree=1L,references=list(g="A"),cut=.5)
types <- c(y="continuous",x="continuous",z="continuous",g="category")
eq <- function(a,b) isTRUE(all.equal(unname(a),unname(b),tolerance=1e-8))
check <- function(r, fit, ref) {
  a <- r$tables$ANOVA; p <- r$tables$`Partial F tests`; f <- summary(fit)$fstatistic
  stopifnot(identical(a$Source,c("Regression (Model)","Residuals (Error)","Total")),
    eq(sum(a$SS[1:2]),a$SS[3]),eq(sum(a$df[1:2]),a$df[3]),
    eq(a$F[1],f[1]),eq(a$df[1],f[2]),eq(a$df[2],f[3]),
    eq(a$p_value[1],pf(f[1],f[2],f[3],lower.tail=FALSE)),
    all(is.na(a$F[2:3])),all(is.na(a$p_value[2:3])))
  for(term in ref){
    row <- p[p$Term==term,,drop=FALSE]; stopifnot(nrow(row)==1L,row$Status=="Tested")
    reduced <- drop1(fit,scope=term,test="F")
    stopifnot(eq(row$F,reduced[term,"F value"]),eq(row$p_value,reduced[term,"Pr(>F)"]),
      eq(row$df1,reduced[term,"Df"]),eq(row$SSE_reduced,reduced[term,"RSS"]),
      eq(row$SS,row$SSE_reduced-row$SSE_full))
    if(row$df1==1L && term %in% rownames(summary(fit)$coefficients))stopifnot(eq(row$F,summary(fit)$coefficients[term,"t value"]^2))
  }
  stopifnot(nrow(r$teaching[r$teaching$Section=="ANOVA",])==1L,
    !any(r$teaching$Section=="Fit"),
    all(r$teaching$Test[r$teaching$Section=="Partial F tests"] %in% p$Term[p$Status=="Tested"]),
    BioStatLab:::lab_plot_sections("multiple_linear",r)[["Overall rejection region"]]=="ANOVA")
}
run <- function(s,method) BioStatLab:::lab_teaching_enrich(BioStatLab:::lab_regression(d,s,method,types),method,s)
# Simple regression has identical overall F, partial F and squared t.
r <- run(s,"simple_linear"); f <- lm(log(y)~x,d)
check(r,f,"x");stopifnot(eq(r$tables$ANOVA$F[1],r$tables$`Partial F tests`$F[1]))
# Additive model, correlated predictors, factor with two degrees of freedom.
r <- run(s,"multiple_linear"); f <- lm(log(y)~x+z+g,d)
check(r,f,c("x","z","g"));stopifnot(r$tables$`Partial F tests`$df1[r$tables$`Partial F tests`$Term=="g"]==2)
stopifnot(!eq(anova(f)["x","F value"],r$tables$`Partial F tests`$F[1]))
# Reorder predictors; adjusted F stays invariant.
s2 <- s; s2$x <- "z"; s2$covariates <- c("g","x")
r2 <- run(s2,"multiple_linear"); a <- r$tables$`Partial F tests`; b <- r2$tables$`Partial F tests`
stopifnot(eq(a$F,b$F[match(a$Term,b$Term)]))
# Preserve main effects when their interaction is present.
s$interaction <- "z"; r <- run(s,"multiple_linear"); f <- lm(log(y)~x+z+g+x:z,d)
check(r,f,c("g","x:z")); p <- r$tables$`Partial F tests`
stopifnot(all(p$Status[p$Term %in% c("x","z")]=="Retained (hierarchy)"),
  all(is.na(p$p_value[p$Term %in% c("x","z")])),
  eq(r$tables$`Nested model tests`$F,anova(lm(log(y)~x+z+g,d),f)$F[2]))
# Protect lower powers; nested pair tests use each larger model's MSE.
s$interaction <- "";s$degree<-3L; r <- run(s,"polynomial"); f <- lm(log(y)~x+I(x^2)+I(x^3),d)
check(r,f,"I(x^3)"); p<-r$tables$`Partial F tests`
stopifnot(all(p$Status[p$Term %in% c("x","I(x^2)")]=="Retained (hierarchy)"))
fits <- list(lm(log(y)~x,d),lm(log(y)~x+I(x^2),d),f)
comparisons<-utils::combn(1:3,2,simplify=FALSE)
for(i in seq_along(comparisons)){
  a<-anova(fits[[comparisons[[i]][1]]],fits[[comparisons[[i]][2]]]);z<-r$tables$`Nested model tests`[i,]
  stopifnot(eq(z$F,a$F[2]),eq(z$df2,a$Res.Df[2]),eq(z$p_value,a$`Pr(>F)`[2]))
}
cat("Regression F-test checks passed.\n")
