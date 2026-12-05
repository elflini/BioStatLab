library(BioStatLab)
ns <- asNamespace("BioStatLab")
tex <- c(ns$lab_inference_tex, ns$lab_regression_tex,
         ns$lab_advanced_tex, ns$lab_power_tex)
stopifnot(!any(grepl("\\boldsymbol", tex, fixed = TRUE)),
          grepl("\\vec{\\beta}", ns$lab_inference_tex[["cox"]], fixed = TRUE),
          grepl("\\vec{\\beta}", ns$lab_advanced_tex[["glmm"]], fixed = TRUE))
