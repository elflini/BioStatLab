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

# Missing categories are explicit only when requested and actually observed.
lab_desc_category <- function(x, missing="exclude") {
  x <- clean_values(x); f <- droplevels(as.factor(x))
  if (identical(missing,"include") && anyNA(f)) {
    lev <- levels(f); tag <- "Missing (NA)"
    while (tag %in% lev) tag <- paste0(tag," (missing)")
    z <- as.character(f); z[is.na(f)] <- tag
    f <- factor(z,levels=c(lev,tag))
  }
  f
}
frequency_table <- function(data, variable, dataset="custom", missing=c("exclude","include")) {
  missing <- match.arg(missing)
  stopifnot(variable %in% names(data))
  x <- lab_desc_category(data[[variable]],missing)
  t <- table(x,useNA="no"); n <- sum(t)
  data.frame(Level=label_levels(names(t),dataset,variable), N=as.integer(t), Percent=if(n) 100*as.numeric(t)/n else numeric(), row.names=NULL)
}

# Several categorical variables; the denominator follows the selected policy.
describe_categories <- function(data, variables, dataset="custom", missing=c("exclude","include")) {
  missing <- match.arg(missing)
  stopifnot(is.data.frame(data), all(variables %in% names(data)))
  empty <- data.frame(Variable=character(), Level=character(), N=integer(), Percent=numeric())
  if (!length(variables)) return(empty)
  out <- lapply(unique(variables), function(v) {
    f <- frequency_table(data,v,dataset,missing)
    data.frame(Variable=rep(v,nrow(f)),f,stringsAsFactors=FALSE)
  })
  do.call(rbind,out)
}

# Pairwise population: continuous missing values are always excluded; missing
# categorical values become a genuine displayed category only when requested.
lab_desc_pair_data <- function(data,x,y,types,missing="exclude") {
  a <- clean_values(data[[x]]); b <- clean_values(data[[y]])
  if(types[[x]]!="continuous") a <- lab_desc_category(a,missing)
  if(types[[y]]!="continuous") b <- lab_desc_category(b,missing)
  ok <- !is.na(a)&!is.na(b)
  d <- data[ok,,drop=FALSE]; d[[x]] <- a[ok]; d[[y]] <- b[ok]
  d
}

cross_table <- function(data, row, col, mode=c("row","column","total","count"), dataset="custom", digits=1L, missing=c("exclude","include")) {
  mode <- match.arg(mode); missing <- match.arg(missing); x <- lab_desc_category(data[[row]],missing); y <- lab_desc_category(data[[col]],missing)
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

bivariate_summary <- function(data, x, y, types=NULL, dataset="custom", mode="row", missing=c("exclude","include"), conf=0.95) {
  missing <- match.arg(missing)
  if(is.null(types)) {m <- variable_dictionary(data,dataset); types <- stats::setNames(m$Type,m$Variable)}
  d <- lab_desc_pair_data(data,x,y,types,missing); a <- d[[x]]; b <- d[[y]]
  if(!nrow(d)) return(data.frame())
  xc <- types[[x]]=="continuous"; yc <- types[[y]]=="continuous"
  if(xc && yc) {
    valid <- length(a)>1 && stats::sd(a)>0 && stats::sd(b)>0
    return(data.frame(Statistic=c("Complete pairs","Pearson r","Spearman rho","Covariance"),Value=c(length(a),if(valid) stats::cor(a,b) else NA_real_,if(valid) stats::cor(a,b,method="spearman") else NA_real_,if(length(a)>1) stats::cov(a,b) else NA_real_)))
  }
  if(!xc && !yc) return(cross_table(d,x,y,mode,dataset))
  g <- if(xc) y else x; v <- if(xc) x else y
  z <- split(d[[v]],as.character(d[[g]]),drop=TRUE)
  out <- lapply(names(z),function(k) data.frame(Group=label_levels(k,dataset,g),as.list(num_summary(z[[k]],conf)),check.names=FALSE))
  do.call(rbind,out)
}

# Sample covariance matrix from exactly the same complete pairs as the summary.
bivariate_covariance <- function(data,x,y) {
  stopifnot(is.data.frame(data),length(x)==1L,length(y)==1L,x!=y,
            all(c(x,y) %in% names(data)),is.numeric(data[[x]]),is.numeric(data[[y]]))
  vars<-c(x,y)
  d<-lab_desc_pair_data(data,x,y,stats::setNames(rep("continuous",2L),vars))
  m<-if(nrow(d)>=2L) stats::cov(d[vars]) else matrix(NA_real_,2L,2L,dimnames=list(vars,vars))
  out<-data.frame(Variable=vars,m,check.names=FALSE,row.names=NULL)
  names(out)[1L]<-make.unique(c(vars,"Variable"))[3L]
  out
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

# Use the exact frequency table denominator for all categorical plot labels.
lab_frequency_labels <- function(f) sprintf("%s (%.1f%%)",format(f$N,trim=TRUE,scientific=FALSE),f$Percent)
lab_frequency_axis <- function() ggplot2::scale_y_continuous(expand=ggplot2::expansion(mult=c(0,.35)))
lab_density_eligible <- function(x) length(x)>=2L && length(unique(x))>=2L

plot_distribution <- function(data, variable, type="continuous", kind="histogram", bins=20L, dataset="custom", missing=c("exclude","include"), palette="warm") {
  missing <- match.arg(missing)
  pal <- lab_palette_spec(palette)
  x <- if(type=="continuous") clean_values(data[[variable]]) else lab_desc_category(data[[variable]],missing); x <- x[!is.na(x)]; if(!length(x)) stop("유효한 관측값이 없습니다.")
  if(type=="continuous") {
    stopifnot(is.numeric(x)); p <- ggplot2::ggplot(data.frame(value=x),ggplot2::aes(x=value))
    p <- switch(kind,
      histogram=p+ggplot2::geom_histogram(bins=bins,fill=pal$fill,colour="white")+ggplot2::labs(y="Frequency"),
      boxplot=ggplot2::ggplot(data.frame(value=x),ggplot2::aes(x=value,y=""))+ggplot2::geom_boxplot(fill=pal$fill)+ggplot2::labs(y=NULL),
      density={if(!lab_density_eligible(x)) p+ggplot2::geom_blank()+ggplot2::labs(y="Density",subtitle="Insufficient observations or variation for density estimation") else p+ggplot2::geom_density(fill=pal$fill,alpha=.5,colour=pal$ink)+ggplot2::labs(y="Density")},
      qq={if(length(x)<2) p+ggplot2::geom_blank()+ggplot2::labs(subtitle="At least two observations are required for Q-Q plot") else ggplot2::ggplot(data.frame(value=x),ggplot2::aes(sample=value))+ggplot2::stat_qq(colour=pal$ink)+ggplot2::stat_qq_line(colour=pal$dark)+ggplot2::labs(x="Theoretical quantiles",y="Sample quantiles")},
      ecdf=p+ggplot2::stat_ecdf(colour=pal$ink,linewidth=1)+ggplot2::labs(y="Cumulative proportion"),
      freqpoly=p+ggplot2::geom_freqpoly(bins=bins,colour=pal$ink,linewidth=1)+ggplot2::labs(y="Frequency"),
      hist_density={p<-p+ggplot2::geom_histogram(ggplot2::aes(y=ggplot2::after_stat(density)),bins=bins,fill=pal$fill,colour="white");if(lab_density_eligible(x))p<-p+ggplot2::geom_density(colour=pal$dark,linewidth=1);p+ggplot2::labs(y="Density")},
      strip=ggplot2::ggplot(data.frame(value=x,group=""),ggplot2::aes(x=value,y=group))+ggplot2::geom_point(position=ggplot2::position_jitter(width=0,height=.13,seed=1L),colour=pal$ink,alpha=.5)+ggplot2::labs(y=NULL),
      violin={p<-ggplot2::ggplot(data.frame(value=x,group=""),ggplot2::aes(group,value));if(lab_density_eligible(x))p<-p+ggplot2::geom_violin(fill=pal$fill,alpha=.65,trim=TRUE);p+ggplot2::geom_boxplot(width=.12,fill="white",outlier.shape=NA)+ggplot2::coord_flip()+ggplot2::labs(x=NULL,y=variable)},stop("Unknown plot type"))
    if(!kind %in% c("qq","violin")) p <- p+ggplot2::labs(x=variable)
  } else {
    f <- frequency_table(data,variable,dataset,missing); if(nrow(f)>40) stop("그래프는 최대 40개 범주를 표시합니다.")
    f$Level <- factor(f$Level,levels=f$Level)
    f$Label<-lab_frequency_labels(f)
    cols<-stats::setNames(lab_palette_colors(palette,nrow(f)),as.character(f$Level))
    bars<-function(z) ggplot2::ggplot(z,ggplot2::aes(x=Level,y=N,fill=Level))+
      ggplot2::geom_col()+ggplot2::geom_text(ggplot2::aes(label=Label),hjust=-.08,size=3.7,colour="#253343")+
      ggplot2::scale_fill_manual(values=cols,guide="none")+lab_frequency_axis()+ggplot2::coord_flip(clip="off")+
      ggplot2::labs(x=NULL,y="Frequency")
    p <- switch(kind,
      bar=bars(f),
      pie={
        f$SliceLabel<-ifelse(f$Percent>=5,f$Label,"")
        f$LabelColour<-lab_palette_text(unname(cols[as.character(f$Level)]))
        ggplot2::ggplot(f,ggplot2::aes(x="",y=N,fill=Level,group=Level))+
          ggplot2::geom_col(width=1,colour="white")+
          ggplot2::geom_text(ggplot2::aes(label=SliceLabel,colour=LabelColour),position=ggplot2::position_stack(vjust=.5),size=3.5)+ggplot2::scale_colour_identity()+
          ggplot2::coord_polar(theta="y")+
          ggplot2::scale_fill_manual(values=cols,breaks=levels(f$Level),labels=paste0(as.character(f$Level),": ",f$Label))+
          ggplot2::labs(x=NULL,y=NULL,fill=NULL)+ggplot2::theme_void()+ggplot2::guides(fill=ggplot2::guide_legend(ncol=if(nrow(f)>6L) 2L else 1L))
      },
      pareto={f<-f[order(f$N,decreasing=TRUE),];f$Level<-factor(f$Level,levels=rev(as.character(f$Level)));bars(f)+ggplot2::labs(y="Frequency (descending)")},
      lollipop=ggplot2::ggplot(f,ggplot2::aes(x=Level,y=N))+
        ggplot2::geom_segment(ggplot2::aes(xend=Level,y=0,yend=N),colour=pal$heat,linewidth=1)+ggplot2::geom_point(size=4,colour=pal$ink)+
        ggplot2::geom_text(ggplot2::aes(label=Label),hjust=-.08,size=3.7)+lab_frequency_axis()+ggplot2::coord_flip(clip="off")+ggplot2::labs(x=NULL,y="Frequency"),
      cumfreq={
        f<-f[order(f$N,decreasing=TRUE),];f$Level<-factor(f$Level,levels=as.character(f$Level));f$CumPercent<-100*cumsum(f$N)/sum(f$N)
        ggplot2::ggplot(f,ggplot2::aes(x=Level,y=CumPercent,group=1))+ggplot2::geom_line(colour=pal$dark,linewidth=1)+ggplot2::geom_point(colour=pal$ink,size=3)+
          ggplot2::geom_text(ggplot2::aes(label=sprintf("%.1f%%",CumPercent)),vjust=-.6,size=3.3)+ggplot2::scale_y_continuous(limits=c(0,110),breaks=seq(0,100,25))+ggplot2::labs(x=NULL,y="Cumulative percentage",subtitle="Categories ordered by descending frequency")+ggplot2::theme(axis.text.x=ggplot2::element_text(angle=30,hjust=1))
      },stop("Unknown plot type"))
  }
  if(kind=="pie") p+ggplot2::theme(legend.position="bottom",legend.text=ggplot2::element_text(size=10)) else p+lab_plot_theme()
}

# Plot menus are shared by the UI and the reproducible code generator.
lab_uni_plots <- function(type) {
  if(type=="continuous") c("Histogram"="histogram","Boxplot"="boxplot","Density plot"="density","Normal Q-Q plot"="qq","ECDF"="ecdf","Frequency polygon"="freqpoly","Histogram + density"="hist_density","Strip plot"="strip","Violin + boxplot"="violin") else c("Bar plot"="bar","Pie chart"="pie","내림차순 빈도"="pareto","Lollipop plot"="lollipop","누적 비율 (빈도 내림차순)"="cumfreq")
}
lab_bi_plots <- function(xc,yc) {
  if(xc && yc) c("산점도 + 선형 회귀선"="trend","산점도"="scatter","산점도 + LOESS"="loess","2차원 빈도 히트맵"="bin2d","순위 산점도"="rank_scatter") else if(xc || yc) c("집단별 박스플롯"="box","집단별 평균 ± SD"="mean_sd","집단별 ECDF"="ecdf","교차 히스토그램 (집단별 중첩)"="histogram","집단별 바이올린 + 박스플롯"="violin","집단별 점 분포"="jitter","집단별 밀도곡선"="density","집단별 평균 및 신뢰구간"="mean_ci") else c("그룹 막대그래프"="bar","100% 누적 막대그래프"="stack","교차표 히트맵"="heat","빈도 누적 막대그래프"="stack_count","행 백분율 히트맵"="heat_row","Mosaic plot"="mosaic")
}
plot_bivariate <- function(data,x,y,types=NULL,dataset="custom",percent=FALSE,kind=NULL,missing=c("exclude","include"),conf=0.95,palette="warm") {
  missing <- match.arg(missing)
  pal <- lab_palette_spec(palette)
  stopifnot(length(conf)==1L,is.finite(conf),conf>0,conf<1)
  if(is.null(types)) {m<-variable_dictionary(data,dataset);types<-stats::setNames(m$Type,m$Variable)}
  paired<-lab_desc_pair_data(data,x,y,types,missing); a<-paired[[x]]; b<-paired[[y]];if(!length(a))stop("유효한 관측 쌍이 없습니다.")
  xc<-types[[x]]=="continuous";yc<-types[[y]]=="continuous"
  choices<-unname(lab_bi_plots(xc,yc))
  if(is.null(kind)) kind<-if(!xc && !yc && isTRUE(percent)) "stack" else choices[1L]
  if(length(kind)!=1L || !kind %in% choices) stop("선택한 변수 조합에 적합한 그래프가 아닙니다.")
  if(xc&&yc) {
    p<-ggplot2::ggplot(data.frame(a=a,b=b),ggplot2::aes(x=a,y=b))+ggplot2::geom_point(alpha=.55,colour=pal$ink)+ggplot2::labs(x=x,y=y)
    if(kind=="trend") {
      if(length(a)>2 && length(unique(a))>1) p<-p+ggplot2::geom_smooth(method="lm",formula=y~x,se=TRUE,colour=pal$dark,fill=pal$light) else p<-p+ggplot2::labs(subtitle="Insufficient observations or variation for a regression line")
    } else if(kind=="loess") {
      if(length(a)>=10L && length(unique(a))>=5L && length(unique(b))>=2L) p<-p+ggplot2::geom_smooth(method="loess",formula=y~x,se=FALSE,colour=pal$dark) else p<-p+ggplot2::labs(subtitle="Insufficient observations or distinct values for LOESS")
    } else if(kind=="bin2d") {
      if(length(unique(a))<2L || length(unique(b))<2L) p<-p+ggplot2::labs(subtitle="Constant variable: 2D binning unavailable") else p<-ggplot2::ggplot(data.frame(a=a,b=b),ggplot2::aes(a,b))+ggplot2::geom_bin_2d(bins=25)+ggplot2::scale_fill_gradient(low=pal$light,high=pal$dark)+ggplot2::labs(x=x,y=y,fill="Frequency")
    } else if(kind=="rank_scatter") {
      p<-ggplot2::ggplot(data.frame(a=rank(a),b=rank(b)),ggplot2::aes(a,b))+ggplot2::geom_point(alpha=.55,colour=pal$ink)+ggplot2::labs(x=paste("Rank of",x),y=paste("Rank of",y))
    }
  } else if(xc||yc) {
    g<-if(xc)y else x;v<-if(xc)x else y; lev<-if(xc)b else a; value<-if(xc)a else b
    lev<-label_levels(lev,dataset,g); if(length(unique(lev))>40)stop("그래프는 최대 40개 범주를 표시합니다.")
    frame<-data.frame(group=factor(lev),value=value)
    group_cols<-stats::setNames(lab_palette_colors(palette,nlevels(frame$group)),levels(frame$group))
    line_cols<-stats::setNames(lab_palette_colors(palette,nlevels(frame$group),lines=TRUE),levels(frame$group))
    if(kind=="box") p<-ggplot2::ggplot(frame,ggplot2::aes(x=group,y=value,fill=group))+ggplot2::geom_boxplot()+ggplot2::scale_fill_manual(values=group_cols,guide="none")+ggplot2::labs(x=g,y=v) else if(kind %in% c("mean_sd","mean_ci")) {
      groups<-split(frame$value,frame$group,drop=TRUE)
      agg<-data.frame(group=factor(names(groups),levels=levels(frame$group)),mean=vapply(groups,mean,numeric(1)),sd=vapply(groups,stats::sd,numeric(1)))
      n<-lengths(groups);agg$half<-if(kind=="mean_sd")agg$sd else vapply(seq_along(n),function(i) if(n[i]>1L) stats::qt((1+conf)/2,n[i]-1L)*agg$sd[i]/sqrt(n[i]) else NA_real_,numeric(1))
      p<-ggplot2::ggplot(agg,ggplot2::aes(x=group,y=mean,colour=group))+ggplot2::geom_point(size=3)+ggplot2::geom_errorbar(ggplot2::aes(ymin=mean-half,ymax=mean+half),width=.18,na.rm=TRUE)+ggplot2::scale_colour_manual(values=line_cols,guide="none")+ggplot2::labs(x=g,y=v,subtitle=if(kind=="mean_sd")"Mean ± sample SD (not a confidence interval)" else paste0("Mean and ",format(100*conf,trim=TRUE),"% Student t confidence interval"))
    } else if(kind=="histogram") {
      # Shared breakpoints ensure the bars are directly comparable across groups.
      stopifnot(is.numeric(frame$value))
      limits<-range(frame$value)
      if(limits[1L]==limits[2L]) {
        pad<-max(abs(limits[1L])*.01,.5)
        limits<-limits+c(-pad,pad)
      }
      breaks<-unique(seq(limits[1L],limits[2L],length.out=21L))
      cols<-group_cols
      p<-ggplot2::ggplot(frame,ggplot2::aes(x=value,fill=group))+
        ggplot2::geom_histogram(breaks=breaks,position="identity",alpha=.45,colour="white",linewidth=.25)+
        ggplot2::scale_fill_manual(values=cols)+
        ggplot2::labs(x=v,y="Frequency",fill=g,
          subtitle="공통 구간 · 집단별 관측빈도 (집단 크기가 다르면 빈도 차이에 유의)")
    } else if(kind %in% c("violin","density")) {
      eligible<-names(Filter(lab_density_eligible,split(frame$value,frame$group,drop=TRUE)))
      sub<-frame[frame$group %in% eligible,,drop=FALSE]
      omitted<-nlevels(frame$group)-length(eligible)
      hint<-if(omitted) paste(omitted,"group(s) with insufficient variation omitted from density estimation") else NULL
      if(kind=="violin") {
        p<-ggplot2::ggplot(frame,ggplot2::aes(group,value))
        if(nrow(sub))p<-p+ggplot2::geom_violin(data=sub,ggplot2::aes(fill=group),alpha=.65,trim=TRUE)+ggplot2::scale_fill_manual(values=group_cols,guide="none")
        p<-p+ggplot2::geom_boxplot(width=.14,fill="white",outlier.shape=NA)+ggplot2::labs(x=g,y=v,subtitle=hint)
      } else {
        p<-ggplot2::ggplot(frame,ggplot2::aes(value,colour=group))
        if(nrow(sub))p<-p+ggplot2::geom_density(data=sub,linewidth=1) else p<-p+ggplot2::geom_blank()
        p<-p+ggplot2::labs(x=v,y="Density",colour=g,subtitle=hint)
      }
    } else if(kind=="jitter") {
      p<-ggplot2::ggplot(frame,ggplot2::aes(group,value,colour=group))+ggplot2::geom_point(position=ggplot2::position_jitter(width=.17,height=0,seed=1L),alpha=.5)+ggplot2::labs(x=g,y=v)+ggplot2::guides(colour="none")
    } else p<-ggplot2::ggplot(frame,ggplot2::aes(x=value,colour=group))+ggplot2::stat_ecdf(linewidth=1)+ggplot2::labs(x=v,y="Cumulative proportion",colour=g)
    if(kind %in% c("density","ecdf","jitter")) p<-p+ggplot2::scale_colour_manual(values=line_cols)
    if(kind %in% c("box","mean_sd","mean_ci","violin","jitter")) p<-p+ggplot2::theme(axis.text.x=ggplot2::element_text(angle=25,hjust=1))
  } else {
    a<-label_levels(a,dataset,x);b<-label_levels(b,dataset,y); if(length(unique(a))>40 || length(unique(b))>40)stop("그래프는 최대 40개 범주를 표시합니다.")
    frame<-data.frame(a=factor(a),b=factor(b))
    if(kind %in% c("heat","heat_row")) {
      counts<-as.data.frame(table(frame$a,frame$b),stringsAsFactors=FALSE);names(counts)<-c("a","b","N")
      counts$Pct<-100*counts$N/stats::ave(counts$N,counts$a,FUN=sum)
      counts$Cell<-if(kind=="heat")as.character(counts$N) else sprintf("%d (%.1f%%)",counts$N,counts$Pct)
      counts$Fill<-if(kind=="heat")counts$N else counts$Pct
      p<-ggplot2::ggplot(counts,ggplot2::aes(x=b,y=a,fill=Fill))+ggplot2::geom_tile(colour="white")+ggplot2::geom_text(ggplot2::aes(label=Cell),size=3,colour="#253343")+ggplot2::scale_fill_gradient(low="#F1F6FA",high=pal$heat)+ggplot2::labs(x=y,y=x,fill=if(kind=="heat")"Frequency" else "Row %")
    } else if(kind=="mosaic") {
      m<-table(frame$a,frame$b);w<-rowSums(m)/sum(m);right<-cumsum(w);left<-c(0,head(right,-1L))
      z<-do.call(rbind,lapply(seq_len(nrow(m)),function(i){top<-cumsum(m[i,]/sum(m[i,]));data.frame(a=rownames(m)[i],b=colnames(m),xmin=unname(left[i]),xmax=unname(right[i]),ymin=c(0,unname(head(top,-1L))),ymax=unname(top),N=as.numeric(m[i,]),row.names=NULL)}))
      p<-ggplot2::ggplot(z,ggplot2::aes(xmin=xmin,xmax=xmax,ymin=ymin,ymax=ymax,fill=b))+ggplot2::geom_rect(colour="white")+
        ggplot2::scale_x_continuous(breaks=(left+right)/2,labels=rownames(m),expand=c(0,0))+ggplot2::scale_y_continuous(expand=c(0,0))+
        ggplot2::scale_fill_manual(values=lab_palette_colors(palette,ncol(m)))+ggplot2::labs(x=x,y="Within-group proportion",fill=y,subtitle="Column width = marginal proportion; tile area = joint proportion")
    } else {
      p<-ggplot2::ggplot(frame,ggplot2::aes(x=a,fill=b))+ggplot2::geom_bar(position=switch(kind,stack="fill",stack_count="stack","dodge"))+ggplot2::scale_fill_manual(values=lab_palette_colors(palette,nlevels(frame$b)))+ggplot2::labs(x=x,y=if(kind=="stack")"Proportion" else "Frequency",fill=y)
    }
    p<-p+ggplot2::theme(axis.text.x=ggplot2::element_text(angle=25,hjust=1))
  }
  p+lab_plot_theme()
}
