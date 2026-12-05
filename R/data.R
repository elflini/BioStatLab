# Keep numeric codes unchanged; labels are applied only for display.
lab_meta_base <- function(dataset) {
  make <- function(v, desc, type, codes = "") data.frame(Variable=v, Description=desc, Type=type, Codes=codes, stringsAsFactors=FALSE)
  if (dataset == "ACTG175") {
    v <- c("pidnum","age","wtkg","hemo","homo","drugs","karnof","oprior","prior","z30","zprior","preanti","race","gender","str2","strat","symptom","treat","offtrt","cd40","cd420","cd496","r","cd80","cd820","cens","days","arms")
    desc <- c("대상자 식별번호","기저 연령 (세)","기저 체중 (kg)","혈우병 여부","동성 간 성적 활동 여부","정맥주사 약물 사용력","Karnofsky 점수 (0–100)","이전 비-ZDV 항레트로바이러스 치료","이전 비-ZDV 항레트로바이러스 치료","최근 30일 ZDV 사용","이전 ZDV 사용","이전 항레트로바이러스 치료 기간 (일)","인종","성별","항레트로바이러스 치료 경험","이전 치료 기간 층화","증상 여부","치료 지시자","96주 이전 치료 중단","기저 CD4 세포 수","20주 CD4 세포 수","96주 CD4 세포 수","96주 CD4 관측 여부","기저 CD8 세포 수","20주 CD8 세포 수","복합 사건 관측 여부","복합 사건까지 또는 중도절단까지 기간 (일)","무작위배정 치료군")
    type <- rep("category", length(v)); type[v %in% c("age","wtkg","karnof","preanti","cd40","cd420","cd496","cd80","cd820","days")] <- "continuous"; type[v=="pidnum"] <- "id"
    codes <- rep("",length(v)); codes[v %in% c("hemo","homo","drugs","oprior","prior","z30","zprior","offtrt")] <- "0=No; 1=Yes"
    codes[v=="race"] <- "0=White; 1=Non-white"; codes[v=="gender"] <- "0=Female; 1=Male"; codes[v=="str2"] <- "0=Naive; 1=Experienced"; codes[v=="strat"] <- "1=Naive; 2=>1 to 52 weeks; 3=>52 weeks"; codes[v=="symptom"] <- "0=Asymptomatic; 1=Symptomatic"; codes[v=="treat"] <- "0=ZDV only; 1=Other therapy"; codes[v=="r"] <- "0=Missing; 1=Observed"; codes[v=="cens"] <- "0=Censored; 1=Event"; codes[v=="arms"] <- "0=ZDV; 1=ZDV + ddI; 2=ZDV + ddC; 3=ddI"
    make(v,desc,type,codes)
  } else if (dataset %in% c("PBC","pbcseq")) {
    v <- c("id","time","status","trt","age","sex","ascites","hepato","spiders","edema","bili","chol","albumin","copper","alk.phos","ast","trig","platelet","protime","stage")
    desc <- c("대상자 식별번호","추적기간 (일)","추적 종료 상태","무작위배정 치료군","등록 시 연령 (세)","성별","복수 여부","간비대 여부","거미상 혈관종","부종 상태","혈청 빌리루빈 (mg/dL)","혈청 콜레스테롤 (mg/dL)","혈청 알부민 (g/dL)","소변 구리 (µg/day)","알칼리성 인산분해효소 (U/L)","AST (U/mL)","중성지방 (mg/dL)","혈소판 수 (10³/µL)","프로트롬빈 시간 (초)","조직학적 단계")
    type <- rep("continuous",length(v)); type[v %in% c("status","trt","sex","ascites","hepato","spiders","edema","stage")] <- "category"; type[v=="id"] <- "id"
    codes <- rep("",length(v)); codes[v=="status"] <- "0=Censored; 1=Transplant; 2=Death"; codes[v=="trt"] <- "1=D-penicillamine; 2=Placebo"; codes[v=="sex"] <- "m=Male; f=Female"; codes[v %in% c("ascites","hepato","spiders")] <- "0=No; 1=Yes"; codes[v=="edema"] <- "0=None; 0.5=Edema without diuretics or resolved with diuretics; 1=Edema despite diuretics"; codes[v=="stage"] <- "1–4"
    out<-make(v,desc,type,codes)
    if(dataset=="pbcseq") {
      out$Description[out$Variable=="albumin"]<-"혈청 알부민 (방문 시점)"
      out<-rbind(out,make("day","등록 후 방문일까지 기간 (일)","continuous"))
    }
    out
  } else lab_trial_meta(dataset)
}

# Exact dataset/variable keys; separate statistical measurement scale and analytical role.
lab_metadata_registry <- local({
  cache <- NULL
  function() {
    if (is.null(cache)) cache <<- utils::read.delim(system.file("app", "variable_metadata.tsv", package="BioStatLab"), fileEncoding="UTF-8", colClasses="character", quote="\"", na.strings=character(), check.names=FALSE)
    cache
  }
})
lab_meta_uncached <- function(dataset) {
  m <- lab_meta_base(dataset)
  m <- m[!duplicated(m$Variable),,drop=FALSE]
  m$SemanticType <- ifelse(m$Type=="id","id",ifelse(m$Type=="continuous","continuous","nominal"))
  m$Role <- ifelse(m$Type=="id","identifier","measurement")
  m$MetadataSource <- rep("기존 사전 정의",nrow(m))
  a <- lab_metadata_registry(); a <- a[a$Dataset==dataset,,drop=FALSE]
  for (i in seq_len(nrow(a))) {
    j <- match(a$Variable[i],m$Variable)
    if(is.na(j)) {
      if(!nzchar(a$Description[i])) next
      j <- nrow(m)+1L
      m[j,] <- list(a$Variable[i],a$Description[i],a$Type[i],a$Codes[i],a$SemanticType[i],a$Role[i],"확장 사전 정의")
    } else {
      if(nzchar(a$Description[i])) m$Description[j] <- a$Description[i]
      if(nzchar(a$Codes[i])) m$Codes[j] <- a$Codes[i]
      m$Type[j] <- a$Type[i]; m$SemanticType[j] <- a$SemanticType[i]; m$Role[j] <- a$Role[i]
      m$MetadataSource[j] <- "확장 사전 정의"
    }
  }
  m
}
lab_meta <- local({
  cache<-new.env(parent=emptyenv())
  function(dataset) {
    if(!dataset %in% dataset_catalog()$Dataset)return(lab_meta_uncached(dataset))
    if(!exists(dataset,cache,inherits=FALSE))assign(dataset,lab_meta_uncached(dataset),cache)
    get(dataset,cache,inherits=FALSE)
  }
})
lab_semantic_labels <- c(id="ID",text="텍스트",date="날짜",continuous="연속형",count="계수형",binary="이분형",nominal="명목형",ordinal="순서형",time="시간",unknown="미정의")
lab_role_labels <- c(identifier="식별자",description="설명",date="날짜",measurement="측정값",covariate="공변량",treatment="치료군",outcome="결과",followup="추적시간",event="사건",censor="검열",visit="반복측정 시점",interval="위험구간",event_time="사건시간",event_order="사건 순번",event_type="사건 유형",site="연구기관",unknown="미정의")

# Exclude non-finite numeric values consistently throughout all analyses.
clean_values <- function(x) {
  if (is.numeric(x)) x[!is.finite(x)] <- NA
  if (is.character(x)) x[!is.na(x) & !nzchar(trimws(x))] <- NA_character_
  x
}

infer_type <- function(x, name) {
  if (tolower(name) %in% c("id","pid","pidnum","patient_id","subject_id","subject","participant_id","study_id","subjid","seqno")) return("id")
  if(inherits(x,c("Date","POSIXt"))) return("id")
  x <- clean_values(x)
  if (is.numeric(x) && !all(is.na(x))) {
    u <- unique(x[!is.na(x)])
    if (length(u) <= 10L && all(u == floor(u))) "category" else "continuous"
  } else if (is.numeric(x)) "continuous" else "category"
}

variable_dictionary <- function(data, dataset = "custom", overrides = NULL) {
  stopifnot(is.data.frame(data))
  m <- lab_meta(dataset)
  keys <- names(data); ix <- match(keys,m$Variable)
  type <- vapply(seq_along(keys),function(i) if (!is.na(ix[i])) m$Type[ix[i]] else infer_type(data[[i]],keys[i]), character(1))
  desc <- ifelse(is.na(ix), "미등록 변수 (공식 정의 확인 필요)", m$Description[ix]); codes <- ifelse(is.na(ix), "", m$Codes[ix])
  semantic <- ifelse(is.na(ix), "unknown", m$SemanticType[ix]); role <- ifelse(is.na(ix), "unknown", m$Role[ix])
  source <- ifelse(is.na(ix), "미등록 · 임시 분석 유형", m$MetadataSource[ix])
  # For existing dictionary entries only: exact binary coding or an R factor's declared levels.
  # Never infer a measurement scale from the number of observed distinct values.
  for(i in seq_along(keys)) if(!is.na(ix[i]) && semantic[i]=="nominal" && m$MetadataSource[ix[i]]=="기존 사전 정의") {
    x <- data[[i]]
    declared <- if(is.factor(x)) levels(x) else character()
    coded <- if(nzchar(codes[i])) strsplit(codes[i],"; ",fixed=TRUE)[[1L]] else character()
    if(is.ordered(x)) semantic[i]<-"ordinal" else if(length(declared)==2L || (length(coded)==2L && all(grepl("=",coded,fixed=TRUE))) || is.logical(x)) semantic[i]<-"binary"
  }
  if(dataset %in% dataset_catalog()$Dataset) {
    z<-lab_trial(dataset); group<-lab_group(dataset,keys)
    if(nzchar(group)) { j<-match(group,keys); type[j]<-"category"; role[j]<-"treatment" }
    ids<-intersect(lab_words(z$ID),keys); if(length(ids)) {
      # Composite key center+id: center is also a valid categorical covariate.
      ids<-setdiff(ids,"center"); j<-match(ids,keys); type[j]<-"id"; semantic[j]<-"id"; role[j]<-"identifier"
    }
  }
  date_idx<-vapply(data,function(x)inherits(x,c("Date","POSIXt")),logical(1)); type[date_idx]<-"id"; semantic[date_idx]<-"date"; role[date_idx]<-"date"
  if (length(overrides)) for (k in intersect(names(overrides),keys)) {j<-match(k,keys); type[j]<-overrides[[k]]; source[j]<-paste0(source[j]," · 사용자 분석 유형 변경")}
  # Count/time remain numeric for the existing analysis engine; ordered/binary/nominal remain categories.
  data.frame(Variable=keys, Description=desc, Type=type, Codes=codes,
             SemanticType=unname(lab_semantic_labels[semantic]), Role=unname(lab_role_labels[role]), MetadataSource=source,
             N=vapply(data,function(x)sum(!is.na(clean_values(x))),integer(1)),
             Missing=vapply(data,function(x)sum(is.na(clean_values(x))),integer(1)),
             Unique=vapply(data,function(x)length(unique(stats::na.omit(clean_values(x)))),integer(1)),
             check.names=FALSE, row.names=NULL)
}

label_levels <- function(x, dataset, variable) {
  raw <- as.character(x)
  m <- lab_meta(dataset); ix <- match(variable,m$Variable)
  if (!is.na(ix) && nzchar(m$Codes[ix])) {
    items <- strsplit(m$Codes[ix], "; ", fixed=TRUE)[[1L]]
    for (item in items) {
      pos <- regexpr("=",item,fixed=TRUE)[1L]
      if (pos>0) {
        key <- substr(item,1,pos-1); val <- substring(item,pos+1)
        raw[!is.na(raw) & raw==key] <- paste0(key," · ",val)
      }
    }
  }
  raw
}

