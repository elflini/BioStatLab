library(BioStatLab)
# Categorical policies and exact denominator; numeric missing values are excluded.
d <- data.frame(x=c(1,2,3,NA,5,Inf), y=c(2,4,NA,8,10,12),
                g=factor(c("A","B",NA,"A",NA,"B")), h=c("U",NA,"V","U",NA,"V"), z=rep("A",6))
ty <- c(x="continuous",y="continuous",g="category",h="category",z="category")
f <- frequency_table(d,"g",missing="exclude")
stopifnot(sum(f$N)==4,abs(sum(f$Percent)-100)<1e-10,!any(grepl("Missing",f$Level)))
f <- frequency_table(d,"g",missing="include")
stopifnot(sum(f$N)==6,abs(sum(f$Percent)-100)<1e-10,f$N[f$Level=="Missing (NA)"]==2)
stopifnot(nrow(frequency_table(d,"z",missing="include"))==1L)
stopifnot(nrow(frequency_table(d[FALSE,],"g",missing="include"))==0L)
stopifnot(nrow(frequency_table(data.frame(g=c(NA,NA)),"g",missing="exclude"))==0L)
stopifnot(frequency_table(data.frame(g=c(NA,NA)),"g",missing="include")$Percent==100)
for (m in c("exclude","include")) {
  b <- bivariate_summary(d,"x","g",ty,missing=m)
  stopifnot(sum(b$N)==if(m=="include")4 else 2)
  ggplot2::ggplot_build(plot_bivariate(d,"x","g",ty,kind="box",missing=m))
  ggplot2::ggplot_build(plot_distribution(d,"g",type="category",kind="bar",missing=m))
  ct <- cross_table(d,"g","h",mode="count",missing=m)
  stopifnot(as.integer(tail(ct$Total,1))==if(m=="include")6 else 3)
}
pairs <- BioStatLab:::lab_desc_pair_data(d,"x","y",ty,"include")
stopifnot(nrow(pairs)==3,all(describe_data(pairs,c("x","y"))$N==3))
stopifnot(bivariate_summary(d,"x","y",ty)$Value[1]==3)
# Observer-local names must not overwrite module-level reactive functions.
shiny::testServer(function(input,output,session){
  pair <- shiny::reactive(c("x","y"))
  BioStatLab:::lab_observe_active(function()TRUE,input$dataset,{pair <- "temporary"})
  output$value <- shiny::renderText(paste(pair(),collapse=","))
},{session$setInputs(dataset="ACTG175");stopifnot(is.function(pair),identical(output$value,"x,y"));session$setInputs(dataset="PBC");stopifnot(is.function(pair),identical(output$value,"x,y"))})
cat("Descriptive missing policy and observer scope checks passed.\n")
