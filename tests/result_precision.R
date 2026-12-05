# Display precision is separate from numeric results and export.
library(BioStatLab)
f<-BioStatLab:::lab_display_number
stopifnot(identical(f(c(0.146191,0.143437,282.89515,0.952216)),c("0.146","0.143","282.895","0.952")))
stopifnot(identical(f(c(312,310,1),integer=TRUE),c("312","310","1")))
stopifnot(identical(f(c(.002345,.0001234,2.67e-12),p_value=TRUE),c("0.002","0.00012","<0.00001")))
stopifnot(identical(f(c(.049999,.050001),p_value=TRUE),c("<0.05000",">0.05000")))
stopifnot(identical(f(c(NA,Inf,-Inf)),c("NA","Inf","-Inf")))
stopifnot(all(BioStatLab:::lab_is_p_column(c("p_value","P_value","p_adjusted","p_value_Welch","Pr(>F)","p.adj"))))
stopifnot(!any(BioStatLab:::lab_is_p_column(c("Probability","Power","PPV","Predicted"))))
x<-data.frame(N=312,R_squared=.146191,p_value=2.67e-12)
a<-BioStatLab:::lab_dt(x)
stopifnot(isFALSE(a$x$options$scrollX),isFALSE(a$x$options$paging),isFALSE(a$x$options$searching),identical(x$R_squared,.146191))
stopifnot(identical(BioStatLab:::lab_result_headers(c("R_squared","Adjusted_R_squared","Residual_SE")),c("R\u00b2","Adj. R\u00b2","Res. SE")))
fout<-tempfile(fileext=".csv");BioStatLab:::lab_write_csv(fout,x);z<-read.csv(fout,fileEncoding="UTF-8-BOM",check.names=FALSE);unlink(fout)
stopifnot(isTRUE(all.equal(z,x,check.attributes=FALSE)))
cat("Result precision checks passed.\n")

# Regression test for partially named columnDefs arrays. A widget can be
# constructed successfully but fail later when htmlwidgets serializes JS.
check_widget <- function(dat, page=10L, searching=FALSE) {
  w <- BioStatLab:::lab_dt(dat, page=page, wide=TRUE, searching=searching)
  defs <- w$x$options$columnDefs
  stopifnot(is.list(defs), is.null(names(defs)))
  stopifnot(all(vapply(defs, function(z) {
    is.list(z) && !is.null(names(z)) && all(nzchar(names(z)))
  }, logical(1))))
  # saveWidget uses the htmlwidgets serialization path, including JSEvals.
  # Non-self-contained output does not require pandoc.
  tmp <- tempfile("bsl-widget-")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive=TRUE), add=TRUE)
  path <- file.path(tmp, "table.html")
  htmlwidgets::saveWidget(w, path, selfcontained=FALSE)
  stopifnot(file.exists(path), file.info(path)$size > 0)
  invisible(w)
}
check_widget(data.frame(Model_variable="albumin", Original_variable="albumin", Transformation="none", Reference=""))
check_widget(data.frame(N=312L, R_squared=.146191, p_value=2.67e-12))
check_widget(data.frame(Term=c("albumin", "Residuals"), Df=c(1L,310L), F=c(53.079022,NA), p_value=c(2.67e-12,NA)))
check_widget(data.frame(Row=seq_len(25), Estimate=seq_len(25)/7), page=10L)
check_widget(data.frame(Variable="albumin", Description="Albumin"), searching=TRUE)
cat("DataTables options and widget serialization checks passed.\n")
