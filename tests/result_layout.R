library(BioStatLab)
# Synthetic fixture independent of the clinical dataset packages.
r <- list(tables=list(Test=data.frame(Test="example",Statistic=3,p_value=.001)),
          plots=list(`Rejection region`=ggplot2::ggplot(data.frame(x=1:3,y=1:3),ggplot2::aes(x,y))+ggplot2::geom_point()),
          note="Test fixture",alpha=.05,
          teaching=data.frame(Section="Test",Test="example",H0="null fixture",H1="alternative fixture",Alpha=.05,P_value=.001,P_basis="original",Decision="reject",Interpretation="interpretation fixture"))
ui <- as.character(BioStatLab:::lab_teach_results_ui(r,"ttest",shiny::NS("check")))
at <- function(x) regexpr(x,ui,fixed=TRUE)[1L]
stopifnot(at("check-all_results")>0L,at("check-all_results")<at("null fixture"),at("null fixture")<at("check-tbl1"),at("check-tbl1")<at("interpretation fixture"),at("interpretation fixture")<at("check-plot1"),at("check-csv1")==-1L,at("check-plot1_png")==-1L,at("check-plot1_pdf")==-1L)
f <- tempfile(fileext=".zip")
BioStatLab:::lab_write_result_zip(f,r,"# Reproducible code")
z <- utils::unzip(f,list=TRUE)$Name
stopifnot(all(c("tables/001_Test.csv","tables/002_Hypotheses_and_interpretations.csv","plots/001_Rejection_region.png","plots/all_plots.pdf","analysis_notes.txt","analysis.R") %in% z))
root <- tempfile();dir.create(root);utils::unzip(f,exdir=root)
stopifnot(identical(readBin(file.path(root,"tables/001_Test.csv"),"raw",n=3),as.raw(c(239,187,191))))
unlink(c(f,root),recursive=TRUE)
cat("Result layout and bulk export checks passed.\n")
