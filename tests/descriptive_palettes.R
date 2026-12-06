library(BioStatLab)
palettes <- names(BioStatLab:::lab_plot_palettes())
stopifnot(length(palettes)==6L, all(vapply(palettes,function(p)length(BioStatLab:::lab_palette_colors(p,40))==40L,logical(1))))
d <- data.frame(x=1:24,y=sin(1:24)+1:24,g=rep(c("A","B","C",NA),6),h=rep(c("U","V","W"),8))
ty <- c(x="continuous",y="continuous",g="category",h="category")
for (pal in palettes) {
  for (v in c("x","g")) for (k in unname(BioStatLab:::lab_uni_plots(ty[[v]]))) {
    p <- plot_distribution(d,v,type=ty[[v]],kind=k,palette=pal,missing="include")
    invisible(ggplot2::ggplotGrob(p))
  }
  for (pair in list(c("x","y"),c("g","x"),c("x","g"),c("g","h"))) {
    for(k in unname(BioStatLab:::lab_bi_plots(ty[[pair[1]]]=="continuous",ty[[pair[2]]]=="continuous"))) {
      invisible(ggplot2::ggplotGrob(plot_bivariate(d,pair[1],pair[2],types=ty,kind=k,palette=pal,missing="include")))
    }
  }
  p <- plot_distribution(d,"g",type="category",kind="bar",palette=pal,missing="include")
  stopifnot(identical(unname(p$data$N),unname(frequency_table(d,"g",missing="include")$N)))
  p <- plot_distribution(d,"x",kind="histogram",palette=pal)
  stopifnot(identical(p$layers[[1]]$aes_params$fill,BioStatLab:::lab_palette_colors(pal,1L)[1L]))
}
stopifnot(identical(BioStatLab:::lab_palette_text(c("#000000","#FFFFFF")),c("#FFFFFF","#000000")))
cat("Descriptive palette checks passed.\n")
