\name{analyse_trial}
\alias{analyse_trial}
\title{Run a BioStatLab teaching analysis}
\description{Evaluate the same R-based analysis used by the educational Shiny modules and return named tables, ggplot objects, and interpretation notes.}
\usage{analyse_trial(data, method, settings, types = NULL, dataset = "ACTG175")}
\arguments{
\item{data}{A patient-level data frame from the curated dataset registry, optionally filtered in advance.}
\item{method}{One of ttest, wilcoxon, one_way, two_way, kruskal, chi, risk, mcnemar, diagnostic, km, logrank, cox, parametric, aft, correlation, simple_linear, multiple_linear, polynomial, simple_logistic, multiple_logistic, glm_gaussian, glm_binomial, glm_count, glm_positive.}
\item{settings}{Named list of method-specific settings. Obtain the current settings from the app's R code panel. Every method requires alpha. For two_way, optional anova_model is main or interaction (default), subgroup is a_within_b (default), b_within_a, both or none, subgroup_method is pooled (direct API default) or separate (app default), and simple_direction independently selects the same directions for model-based pairwise simple effects (defaults to subgroup).}
\item{types}{Named character vector of analysis variable types; inferred from the registry if omitted.}
\item{dataset}{Dataset key from dataset_catalog().}
}
\value{A list containing tables, plots, note, alpha, teaching (per-test hypotheses, p-values and interpretations), and teaching_notes (estimation and diagnostic guidance).}
\details{Ordinary independent or paired patient-level analyses reject duplicate or missing patient identifiers when the registry supplies an identifier. Survival modules require explicitly selected event and censor codes, and do not silently recode competing events. The parametric module uses flexsurv; other analyses use R stats and survival. Linear regression diagnostics use lmtest and car. Logistic performance is apparent in-sample performance. The result includes the observed-by-predicted confusion matrix with totals, classification metrics, threshold-dependent predicted classes, ROC coordinates and a confusion matrix heatmap. The event is the selected positive outcome and probabilities at or above the cutoff are classified positive. GLM modules use stats::glm and MASS::glm.nb, with optional exposure offset for counts. Quasi-Poisson does not have likelihood-based AIC or BIC. The app records analysis calls and supports downloading the result tables and plots. This function is intended for teaching, not a validated clinical research pipeline.}
\examples{
\dontrun{
d <- get_data("ACTG175")
r <- analyse_trial(d, "ttest", list(alpha=.05, design="independent",
  y="cd420", group="arms", a="0", b="1", mu=0))
r$tables
print(r$plots[[1]])
}}
