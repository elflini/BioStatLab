\name{power_trial}
\alias{power_trial}
\title{Sample size, power and estimation precision for teaching designs}
\description{Calculate evaluable and recruitment sample sizes, achieved power or expected confidence interval precision, and curves.}
\usage{power_trial(settings)}
\arguments{\item{settings}{Named list including method. Defaults are supplied for omitted inputs; use the app or inspect BioStatLab:::lab_power_specs and BioStatLab:::lab_power_defaults for design-specific inputs.}}
\details{All tests are two-sided or upper-tail omnibus tests. N denotes independent evaluable subjects, complete pairs for paired methods, or independent clusters for shared frailty. Balanced designs round up to complete groups or factorial cells. Design-specific assumptions and equations are returned. Conventional methods use noncentral distributions or explicitly labelled asymptotic approximations. Precision methods solve an expected CI half-width, not power. Complex designs use a prespecified scalar contrast and a pilot standard error that scales with the square root of N; they do not simulate model fitting. Missing-information inflation is approximate and distinct from dropout. Methods include ANOVA, regression, GLM, longitudinal, survival and missing-data design scenarios. These teaching approximations do not replace protocol-specific validation.}
\value{A list with named tables, ggplot objects and methodological notes.}
\examples{
power_trial(list(method="two_t", effect=.5))$tables$Design
power_trial(list(method="ancova", effect=.5, r2_outcome=.36))$tables$Design
power_trial(list(method="precision_prop", p1=.5, margin=.05))$tables$Design
}
