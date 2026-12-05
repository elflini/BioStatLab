\name{analyse_advanced}
\alias{analyse_advanced}
\title{Advanced teaching analyses}
\description{Fit educational ANCOVA, repeated measures, mixed effects, GEE, missing data and advanced survival models. The same function is invoked by the Shiny app.}
\usage{analyse_advanced(data, method, settings, types = NULL, dataset = "ACTG175")}
\arguments{
\item{data}{Data frame from the teaching catalog, optionally filtered.}
\item{method}{One of ancova, rm_anova, lmm, glmm, gee, missing, mi, competing, stratified_cox, time_cox, startstop, frailty.}
\item{settings}{Named settings list. Obtain the current settings from the R code panel of the relevant analysis.}
\item{types}{Named vector of variable types; inferred when omitted.}
\item{dataset}{Dataset key from dataset_catalog().}
}
\value{A list of named data frames, ggplot objects, teaching annotations, and analysis notes.}
\details{ANCOVA uses centered covariates and sum contrasts; repeated measures ANOVA requires complete profiles with unique participant-visit pairs. Mixed models and GEE support long format and selected wide Gaussian measurements. MI is restricted to independent participant-level rows, with PMM, logistic or polytomous regression and Rubin pooling. Competing events are explicitly coded and combined into one competing event category. Time-varying effects use a continuous covariate multiplied by log(1+t); start-stop models use participant-clustered robust standard errors. Intended for teaching; not a validated research pipeline.}
\examples{
\dontrun{
d <- get_data("anorexia")
r <- analyse_advanced(d, "ancova", list(y="Postwt", x="Prewt", group="Treat"), dataset="anorexia")
r$tables
}}
