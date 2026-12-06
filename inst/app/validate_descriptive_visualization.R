library(BioStatLab)
# Use common finite pairs, including after filtering and missingness.
d <- data.frame(x=c(1:20,NA,Inf), y=c((1:20)^1.3,7,8),
                g=rep(c("A","B",NA,"C","A","B","C","A","B","C","A"),2),
                h=rep(c("N","Y"),11))
ty <- c(x="continuous",y="continuous",g="category",h="category")
a <- bivariate_covariance(d,"x","y")
expected <- stats::cov(d[is.finite(d$x)&is.finite(d$y),c("x","y")])
stopifnot(identical(a$Variable,c("x","y")),isTRUE(all.equal(unname(as.matrix(a[-1L])),unname(expected))),
          all(is.na(as.matrix(bivariate_covariance(d[1L,],"x","y")[-1L]))))
# Graph labels must use the same denominator as the frequency table.
for (m in c("exclude","include")) {
  f <- frequency_table(d,"g",missing=m)
  labels <- BioStatLab:::lab_frequency_labels(f)
  for (k in c("bar","pareto","lollipop")) {
    p <- plot_distribution(d,"g",type="category",kind=k,missing=m)
    stopifnot(setequal(p$data$Label,labels))
    invisible(ggplot2::ggplotGrob(p))
  }
  pie <- plot_distribution(d,"g",type="category",kind="pie",missing=m)
  stopifnot(setequal(pie$data$Label,labels))
  invisible(ggplot2::ggplotGrob(pie))
  for (v in c("x","g")) for (k in unname(BioStatLab:::lab_uni_plots(ty[[v]]))) {
    invisible(ggplot2::ggplotGrob(plot_distribution(d,v,type=ty[[v]],kind=k,missing=m)))
  }
  for (pair in list(c("x","y"),c("g","x"),c("x","g"),c("g","h"))) {
    for (k in unname(BioStatLab:::lab_bi_plots(ty[[pair[1]]]=="continuous",ty[[pair[2]]]=="continuous"))) {
      invisible(ggplot2::ggplotGrob(plot_bivariate(d,pair[1],pair[2],types=ty,kind=k,missing=m)))
    }
  }
}
# Sparse group density and zero covariance cases should not abort the result.
d2 <- data.frame(x=c(1,1,1,2),y=c(3,3,3,3),g=c("A","A","A","B"))
stopifnot(bivariate_covariance(d2,"x","y")$y[1L]==0)
for(k in c("violin","density","mean_ci")) invisible(ggplot2::ggplotGrob(plot_bivariate(d2,"g","x",ty,kind=k)))
cat("Descriptive visualization and covariance checks passed.\n")
