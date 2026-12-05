# Run after installing BioStatLab; no new packages required.
library(BioStatLab)
reg <- BioStatLab:::lab_metadata_registry()
stopifnot(!anyDuplicated(paste(reg$Dataset,reg$Variable)),
          all(reg$Dataset %in% dataset_catalog()$Dataset),
          all(reg$Type %in% c("continuous","category","id")))
# Synthetic fixture: no observed-value heuristics may change a curated type.
fixture <- data.frame(subject=1:3, med_duration=c(1,2,3), med_censor=c(0,0,0),
                      vps_rest=c(0,2,10), opioid_total=c(0,5,10), unknown_field=c(1,2,3))
a <- variable_dictionary(fixture,"supraclavicular")
stopifnot(identical(a$Variable,names(fixture)),
          identical(a$Type,c("id","continuous","category","category","continuous","category")),
          identical(a$SemanticType,c("ID","시간","이분형","순서형","연속형","미정의")),
          a$Role[3]=="검열", grepl("미등록",a$MetadataSource[6]))
b <- variable_dictionary(fixture,"supraclavicular",overrides=c(vps_rest="continuous"))
stopifnot(b$Type[4]=="continuous", b$SemanticType[4]=="순서형", grepl("사용자",b$MetadataSource[4]))
stopifnot(identical(unname(BioStatLab:::lab_choices(a,FALSE)),names(fixture)))
# Audit all installed source datasets, report exact coverage and unresolved fields.
catalog <- dataset_catalog()
audit <- lapply(catalog$Dataset,function(ds) tryCatch({
  d <- get_data(ds,pbc_population="all"); m <- variable_dictionary(d,ds)
  stopifnot(identical(m$Variable,names(d)),all(m$Type %in% c("continuous","category","id")))
  unknown <- grepl("미등록",m$MetadataSource,fixed=TRUE)
  data.frame(Dataset=ds,Variables=ncol(d),Registered=sum(!unknown),Unregistered=sum(unknown),
             UnregisteredFields=paste(m$Variable[unknown],collapse="; "),Error="")
},error=function(e)data.frame(Dataset=ds,Variables=NA_integer_,Registered=NA_integer_,Unregistered=NA_integer_,UnregisteredFields="",Error=conditionMessage(e))))
audit <- do.call(rbind,audit)
print(audit,row.names=FALSE)
BioStatLab:::lab_write_csv("BioStatLab_metadata_audit.csv", audit)
if(any(nzchar(audit$Error))) warning("Some datasets could not be audited; see Error column.")
cat("Metadata fixture checks passed; review dataset-level coverage in BioStatLab_metadata_audit.csv.\n")
