# Analysis functions are independent of Shiny, so the same functions can be
# called from the console, tests, and future teaching modules.
num_summary <- function(x, conf=0.95) {
  if (!is.numeric(x)) stop("연속형 분석에는 숫자형 변수가 필요합니다.")
  x <- clean_values(x); n0 <- length(x); x <- x[!is.na(x)]; n <- length(x)
  q <- if(n) as.numeric(stats::quantile(x,c(0,.25,.5,.75,1),type=7)) else rep(NA_real_,5)
  mu <- if(n) mean(x) else NA_real_; s <- if(n>1) stats::sd(x) else NA_real_
  se <- if(n>1) s/sqrt(n) else NA_real_; w <- if(n>1) stats::qt((1+conf)/2,n-1)*se else NA_real_
  c(N=n, Missing=n0-n, Mean=mu, SD=s, SE=se, Median=q[3], Q1=q[2], Q3=q[4], IQR=q[4]-q[2], Min=q[1], Max=q[5], CI_lower=mu-w, CI_upper=mu+w)
}

describe_data <- function(data, variables=names(data)[vapply(data,is.numeric,logical(1))], conf=0.95) {
  stopifnot(is.data.frame(data), length(conf)==1, is.finite(conf), conf>0, conf<1, all(variables %in% names(data)))
  if (!length(variables)) return(data.frame())
  out <- lapply(variables,function(v) data.frame(Variable=v,as.list(num_summary(data[[v]],conf)),check.names=FALSE))
  do.call(rbind,out)
}

frequency_table <- function(data, variable, dataset="custom") {
  x <- clean_values(data[[variable]]); stopifnot(!is.null(x))
  t <- table(x,useNA="no"); n <- sum(t)
  data.frame(Level=label_levels(names(t),dataset,variable), N=as.integer(t), Percent=if(n) 100*as.numeric(t)/n else numeric(), row.names=NULL)
}

# One frequency table for several selected categorical variables. Missing
# observations are shown separately and never enter the percentage denominator.
describe_categories <- function(data, variables, dataset="custom") {
  stopifnot(is.data.frame(data), all(variables %in% names(data)))
  if (!length(variables)) return(data.frame(Variable=character(), Level=character(), N=integer(), Percent=numeric()))
  out <- lapply(unique(variables), function(v) {
    x <- clean_values(data[[v]])
    t <- table(droplevels(as.factor(x)), useNA="no")
    n <- sum(t)
    data.frame(Variable=rep(v,length(t)+1L),
      Level=c(label_levels(names(t),dataset,v), "Missing (excluded from %)"),
      N=c(as.integer(t),sum(is.na(x))),
      Percent=c(if(n>0) 100*as.numeric(t)/n else rep(NA_real_,length(t)),NA_real_),
      stringsAsFactors=FALSE)
  })
  do.call(rbind,out)
}

cross_table <- function(data, row, col, mode=c("row","column","total","count"), dataset="custom", digits=1L) {
  mode <- match.arg(mode); x <- clean_values(data[[row]]); y <- clean_values(data[[col]])
  ok <- !is.na(x)&!is.na(y); if(!any(ok)) return(data.frame())
  if(length(unique(x[ok]))*length(unique(y[ok]))>10000) stop("교차표 셀이 10,000개를 초과합니다.")
  m <- table(droplevels(as.factor(x[ok])),droplevels(as.factor(y[ok])))
  if(length(m)>10000) stop("교차표 셀이 10,000개를 초과합니다.")
  rr <- rowSums(m); cc <- colSums(m); n <- sum(m)
  a <- rbind(cbind(m,rr),c(cc,n)); den <- switch(mode, row=matrix(c(rr,n),nrow(a),ncol(a)), column=matrix(rep(c(cc,n),each=nrow(a)),nrow(a)), total=matrix(n,nrow(a),ncol(a)), count=matrix(1,nrow(a),ncol(a)))
  f <- if(mode=="count") as.character(a) else sprintf(paste0("%d (%.",digits,"f%%)"),as.integer(a),100*as.numeric(a/den))
  b <- matrix(f,nrow(a),ncol(a)); out <- data.frame(Level=c(label_levels(rownames(m),dataset,row),"Total"), b,check.names=FALSE,stringsAsFactors=FALSE)
  names(out) <- c(row,label_levels(colnames(m),dataset,col),"Total"); out
}

bivariate_summary <- function(data, x, y, types=NULL, dataset="custom", mode="row") {
  if(is.null(types)) {m <- variable_dictionary(data,dataset); types <- stats::setNames(m$Type,m$Variable)}
  a <- clean_values(data[[x]]); b <- clean_values(data[[y]]); ok <- !is.na(a)&!is.na(b); d <- data[ok,,drop=FALSE]
  if(!nrow(d)) return(data.frame())
  xc <- types[[x]]=="continuous"; yc <- types[[y]]=="continuous"
  if(xc && yc) {
    a <- a[ok]; b <- b[ok]; valid <- length(a)>1 && stats::sd(a)>0 && stats::sd(b)>0
    return(data.frame(Statistic=c("Complete pairs","Pearson r","Spearman rho","Covariance"),Value=c(length(a),if(valid) stats::cor(a,b) else NA_real_,if(valid) stats::cor(a,b,method="spearman") else NA_real_,if(length(a)>1) stats::cov(a,b) else NA_real_)))
  }
  if(!xc && !yc) return(cross_table(d,x,y,mode,dataset))
  g <- if(xc) y else x; v <- if(xc) x else y
  z <- split(d[[v]],as.character(d[[g]]),drop=TRUE)
  out <- lapply(names(z),function(k) data.frame(Group=label_levels(k,dataset,g),as.list(num_summary(z[[k]])),check.names=FALSE))
  do.call(rbind,out)
}

# Descriptive table: continuous summaries always use available values.
# Categorical denominators and missing grouping levels follow the selected policy.
table_one <- function(data, variables, group=NULL, types=NULL, dataset="custom", continuous=c("mean_sd","median_iqr","both"), digits=2L, missing=c("exclude","include")) {
  continuous <- match.arg(continuous); missing <- match.arg(missing)
  include_missing <- missing == "include"
  if(is.null(types)) {m <- variable_dictionary(data,dataset); types <- stats::setNames(m$Type,m$Variable)}
  variables <- setdiff(intersect(variables,names(data)),group)
  if(!length(variables)) return(data.frame())
  if(!is.null(group) && length(group) && nzchar(group)) {
    g <- as.character(clean_values(data[[group]]))
    if(!include_missing) { keep <- !is.na(g); data <- data[keep,,drop=FALSE]; g <- g[keep] }
    lev <- sort(unique(g[!is.na(g)])); has_missing <- include_missing && anyNA(g)
    if(length(lev)+as.integer(has_missing)>20L) stop("그룹은 최대 20개까지 지원합니다.")
    groups <- c(list(data),lapply(lev,function(k) data[!is.na(g) & g==k,,drop=FALSE]))
    labels <- c("Overall",label_levels(lev,dataset,group))
    if(has_missing) { groups <- c(groups,list(data[is.na(g),,drop=FALSE])); labels <- c(labels,"Missing (NA)") }
  } else {groups <- list(data); labels <- "Overall"}
  headers <- paste0(labels," (N=",vapply(groups,nrow,integer(1)),")")
  fmt <- function(x) ifelse(is.na(x),"—",formatC(x,format="f",digits=digits))
  result <- list(); add <- function(v,l,cells) {result[[length(result)+1L]] <<- c(v,l,cells)}
  for(v in variables) {
    if(types[[v]]=="id") next
    vals <- lapply(groups,function(d)clean_values(d[[v]]))
    if(types[[v]]=="continuous") {
      s <- lapply(vals,num_summary)
      mean_sd <- vapply(s,function(a)if(a['N']>0)paste0(fmt(a['Mean'])," (",fmt(a['SD']),")") else "—",character(1))
      median_iqr <- vapply(s,function(a)if(a['N']>0)paste0(fmt(a['Median'])," [",fmt(a['Q1']),", ",fmt(a['Q3']),"]") else "—",character(1))
      if(continuous=="both") add(v,"Mean (SD); Median [Q1, Q3]",ifelse(vapply(s,function(a)a['N']>0,logical(1)),paste(mean_sd,median_iqr,sep="; "),"—")) else if(continuous=="mean_sd") add(v,"Mean (SD)",mean_sd) else add(v,"Median [Q1, Q3]",median_iqr)
    } else {
      levels <- sort(unique(as.character(vals[[1L]][!is.na(vals[[1L]])])))
      if(length(levels)>100L) {add(v,"Too many levels (>100)",rep("—",length(groups))); next}
      cell <- function(a, count) {
        n <- if(include_missing) length(a) else sum(!is.na(a))
        if(n>0L) sprintf("%d (%.1f%%)",count,100*count/n) else "—"
      }
      for(k in levels) add(v,label_levels(k,dataset,v),vapply(vals,function(a)cell(a,sum(as.character(a)==k,na.rm=TRUE)),character(1)))
      if(include_missing && anyNA(vals[[1L]])) {
        add(v,"Missing (NA)",vapply(vals,function(a)cell(a,sum(is.na(a))),character(1)))
      } else if(!length(levels)) {
        add(v,"No observed levels",rep("—",length(groups)))
      }
    }
  }
  if(!length(result)) return(data.frame())
  out <- as.data.frame(do.call(rbind,result),stringsAsFactors=FALSE); names(out) <- c("Variable","Statistic / Level",headers); out
}

lab_plot_theme <- function() ggplot2::theme_minimal(base_size=13) + ggplot2::theme(panel.grid.minor=ggplot2::element_blank(),plot.title=ggplot2::element_text(face="bold"),axis.text=ggplot2::element_text(colour="#253343"),legend.position="bottom",plot.background=ggplot2::element_rect(fill="white",colour=NA))
lab_palette <- c("#E5AA95","#E9CA91","#C1B3D4","#B4C8AD","#E8B7C3","#B7C5D2","#D6B29B","#C7AFCA")

plot_distribution <- function(data, variable, type="continuous", kind="histogram", bins=20L, dataset="custom") {
  x <- clean_values(data[[variable]]); x <- x[!is.na(x)]; if(!length(x)) stop("유효한 관측값이 없습니다.")
  if(type=="continuous") {
    stopifnot(is.numeric(x)); p <- ggplot2::ggplot(data.frame(value=x),ggplot2::aes(x=value))
    p <- switch(kind,
      histogram=p+ggplot2::geom_histogram(bins=bins,fill=lab_palette[1],colour="white")+ggplot2::labs(y="Frequency"),
      boxplot=ggplot2::ggplot(data.frame(value=x),ggplot2::aes(x=value,y=""))+ggplot2::geom_boxplot(fill=lab_palette[1])+ggplot2::labs(y=NULL),
      density={if(length(x)<2 || length(unique(x))<2) stop("밀도곡선에는 서로 다른 관측값이 2개 이상 필요합니다."); p+ggplot2::geom_density(fill=lab_palette[1],alpha=.5,colour="#477EA5")+ggplot2::labs(y="Density")},
      qq={if(length(x)<2) stop("Q-Q plot에는 관측값이 2개 이상 필요합니다."); ggplot2::ggplot(data.frame(value=x),ggplot2::aes(sample=value))+ggplot2::stat_qq(colour="#477EA5")+ggplot2::stat_qq_line(colour="#31475E")+ggplot2::labs(x="Theoretical quantiles",y="Sample quantiles")},
      ecdf=p+ggplot2::stat_ecdf(colour="#477EA5",linewidth=1)+ggplot2::labs(y="Cumulative proportion"),stop("Unknown plot type"))
    if(kind!="qq") p <- p+ggplot2::labs(x=variable)
  } else {
    f <- frequency_table(data,variable,dataset); if(nrow(f)>40) stop("그래프는 최대 40개 범주를 표시합니다.")
    f$Level <- factor(f$Level,levels=f$Level)
    p <- switch(kind,
      bar=ggplot2::ggplot(f,ggplot2::aes(x=Level,y=N))+ggplot2::geom_col(fill=lab_palette[1])+ggplot2::coord_flip()+ggplot2::labs(x=NULL,y="Frequency"),
      pie=ggplot2::ggplot(f,ggplot2::aes(x="",y=N,fill=Level))+ggplot2::geom_col(width=1,colour="white")+ggplot2::coord_polar(theta="y")+ggplot2::scale_fill_manual(values=rep(lab_palette,length.out=nrow(f)))+ggplot2::labs(x=NULL,y=NULL)+ggplot2::theme_void(),
      pareto={f<-f[order(f$N,decreasing=TRUE),]; f$Level<-factor(f$Level,levels=rev(as.character(f$Level))); ggplot2::ggplot(f,ggplot2::aes(x=Level,y=N))+ggplot2::geom_col(fill=lab_palette[2])+ggplot2::coord_flip()+ggplot2::labs(x=NULL,y="Frequency (descending)")},stop("Unknown plot type"))
  }
  if(kind=="pie") p+ggplot2::theme(legend.position="bottom") else p+lab_plot_theme()
}

# Plot menus are shared by the UI and the reproducible code generator.
lab_uni_plots <- function(type) {
  if(type=="continuous") c("Histogram"="histogram","Boxplot"="boxplot","Density plot"="density","Normal Q-Q plot"="qq","ECDF"="ecdf") else c("Bar plot"="bar","Pie chart"="pie","내림차순 빈도"="pareto")
}
lab_bi_plots <- function(xc,yc) {
  if(xc && yc) c("산점도 + 선형 회귀선"="trend","산점도"="scatter") else if(xc || yc) c("집단별 박스플롯"="box","집단별 평균 ± SD"="mean_sd","집단별 ECDF"="ecdf","교차 히스토그램 (집단별 중첩)"="histogram") else c("그룹 막대그래프"="bar","100% 누적 막대그래프"="stack","교차표 히트맵"="heat")
}
plot_bivariate <- function(data,x,y,types=NULL,dataset="custom",percent=FALSE,kind=NULL) {
  if(is.null(types)) {m<-variable_dictionary(data,dataset);types<-stats::setNames(m$Type,m$Variable)}
  a<-clean_values(data[[x]]); b<-clean_values(data[[y]]); ok<-!is.na(a)&!is.na(b); a<-a[ok];b<-b[ok];if(!length(a))stop("유효한 관측 쌍이 없습니다.")
  xc<-types[[x]]=="continuous";yc<-types[[y]]=="continuous"
  choices<-unname(lab_bi_plots(xc,yc))
  if(is.null(kind)) kind<-if(!xc && !yc && isTRUE(percent)) "stack" else choices[1L]
  if(length(kind)!=1L || !kind %in% choices) stop("선택한 변수 조합에 적합한 그래프가 아닙니다.")
  if(xc&&yc) {
    p<-ggplot2::ggplot(data.frame(a=a,b=b),ggplot2::aes(x=a,y=b))+ggplot2::geom_point(alpha=.55,colour="#477EA5")+ggplot2::labs(x=x,y=y)
    if(kind=="trend") {
      if(length(a)>2 && length(unique(a))>1) p<-p+ggplot2::geom_smooth(method="lm",formula=y~x,se=TRUE,colour="#31475E",fill="#DCEEF9") else p<-p+ggplot2::labs(subtitle="Insufficient observations or variation for a regression line")
    }
  } else if(xc||yc) {
    g<-if(xc)y else x;v<-if(xc)x else y; lev<-if(xc)b else a; value<-if(xc)a else b
    lev<-label_levels(lev,dataset,g); if(length(unique(lev))>40)stop("그래프는 최대 40개 범주를 표시합니다.")
    frame<-data.frame(group=factor(lev),value=value)
    if(kind=="box") p<-ggplot2::ggplot(frame,ggplot2::aes(x=group,y=value))+ggplot2::geom_boxplot(fill=lab_palette[1])+ggplot2::labs(x=g,y=v) else if(kind=="mean_sd") {
      groups<-split(frame$value,frame$group,drop=TRUE)
      agg<-data.frame(group=factor(names(groups),levels=levels(frame$group)),mean=vapply(groups,mean,numeric(1)),sd=vapply(groups,stats::sd,numeric(1)))
      p<-ggplot2::ggplot(agg,ggplot2::aes(x=group,y=mean))+ggplot2::geom_point(size=3,colour="#477EA5")+ggplot2::geom_errorbar(ggplot2::aes(ymin=mean-sd,ymax=mean+sd),width=.18,colour="#477EA5",na.rm=TRUE)+ggplot2::labs(x=g,y=v,subtitle="Mean ± sample SD (not a confidence interval)")
    } else if(kind=="histogram") {
      # Shared breakpoints ensure the bars are directly comparable across groups.
      stopifnot(is.numeric(frame$value))
      limits<-range(frame$value)
      if(limits[1L]==limits[2L]) {
        pad<-max(abs(limits[1L])*.01,.5)
        limits<-limits+c(-pad,pad)
      }
      breaks<-unique(seq(limits[1L],limits[2L],length.out=21L))
      cols<-rep(lab_palette,length.out=nlevels(frame$group))
      p<-ggplot2::ggplot(frame,ggplot2::aes(x=value,fill=group))+
        ggplot2::geom_histogram(breaks=breaks,position="identity",alpha=.45,colour="white",linewidth=.25)+
        ggplot2::scale_fill_manual(values=cols)+
        ggplot2::labs(x=v,y="Frequency",fill=g,
          subtitle="공통 구간 · 집단별 관측빈도 (집단 크기가 다르면 빈도 차이에 유의)")
    } else p<-ggplot2::ggplot(frame,ggplot2::aes(x=value,colour=group))+ggplot2::stat_ecdf(linewidth=1)+ggplot2::labs(x=v,y="Cumulative proportion",colour=g)
    if(kind %in% c("box","mean_sd")) p<-p+ggplot2::theme(axis.text.x=ggplot2::element_text(angle=25,hjust=1))
  } else {
    a<-label_levels(a,dataset,x);b<-label_levels(b,dataset,y); if(length(unique(a))>40 || length(unique(b))>40)stop("그래프는 최대 40개 범주를 표시합니다.")
    frame<-data.frame(a=factor(a),b=factor(b))
    if(kind=="heat") {
      counts<-as.data.frame(table(frame$a,frame$b),stringsAsFactors=FALSE);names(counts)<-c("a","b","N")
      p<-ggplot2::ggplot(counts,ggplot2::aes(x=b,y=a,fill=N))+ggplot2::geom_tile(colour="white")+ggplot2::geom_text(ggplot2::aes(label=N),size=3,colour="#253343")+ggplot2::scale_fill_gradient(low="#F1F6FA",high="#6BAED6")+ggplot2::labs(x=y,y=x,fill="Frequency")
    } else {
      p<-ggplot2::ggplot(frame,ggplot2::aes(x=a,fill=b))+ggplot2::geom_bar(position=if(kind=="stack")"fill" else "dodge")+ggplot2::scale_fill_manual(values=rep(lab_palette,length.out=length(unique(b))))+ggplot2::labs(x=x,y=if(kind=="stack")"Proportion" else "Frequency",fill=y)
    }
    p<-p+ggplot2::theme(axis.text.x=ggplot2::element_text(angle=25,hjust=1))
  }
  p+lab_plot_theme()
}
