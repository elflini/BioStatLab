\name{BioStatLab}
\alias{BioStatLab-package}
\alias{biostat}
\alias{get_data}
\alias{dataset_catalog}
\alias{variable_dictionary}
\alias{describe_data}
\alias{frequency_table}
\alias{describe_categories}
\alias{cross_table}
\alias{table_one}
\alias{bivariate_summary}
\alias{bivariate_covariance}
\alias{plot_distribution}
\alias{plot_bivariate}
\title{BioStatLab: Interactive Biostatistics Teaching}
\description{Launch a local Shiny application or use the underlying data and descriptive analysis functions directly from R.}
\usage{
biostat(launch.browser = interactive(), host = "127.0.0.1", port = NULL, ...)
get_data(dataset = "ACTG175",
  pbc_population = c("randomized", "all"))
dataset_catalog()
variable_dictionary(data, dataset = "custom", overrides = NULL)
describe_data(data,
  variables = names(data)[vapply(data, is.numeric, logical(1))],
  conf = 0.95)
frequency_table(data, variable, dataset = "custom",
  missing = c("exclude", "include"))
describe_categories(data, variables, dataset = "custom",
  missing = c("exclude", "include"))
cross_table(data, row, col,
  mode = c("row", "column", "total", "count"),
  dataset = "custom", digits = 1L, missing = c("exclude", "include"))
bivariate_summary(data, x, y, types = NULL, dataset = "custom", mode = "row",
  missing = c("exclude", "include"), conf = 0.95)
bivariate_covariance(data, x, y)
table_one(data, variables, group = NULL, types = NULL,
  dataset = "custom", continuous = c("mean_sd", "median_iqr", "both"),
  digits = 2L, missing = c("exclude", "include"))
plot_distribution(data, variable, type = "continuous",
  kind = "histogram", bins = 20L, dataset = "custom",
  missing = c("exclude", "include"), palette = "warm")
plot_bivariate(data, x, y, types = NULL, dataset = "custom", percent = FALSE,
  kind = NULL, missing = c("exclude", "include"), conf = 0.95,
  palette = "warm")
}
\arguments{
\item{launch.browser,host,port,...}{Arguments passed to \code{shiny::runApp}. The default host is the local loopback address.}
\item{dataset}{Registered dataset identifier from \code{dataset_catalog()}; custom denotes generic metadata only in standalone analysis functions, not an app data source.}
\item{pbc_population}{Randomized patients only (default) or all public observations.}
\item{data}{A data frame.}
\item{overrides}{Named list or vector of analysis types: continuous, category, or id.}
\item{variables,variable}{Column names.}
\item{conf}{Confidence level for the Student t interval for the mean.}
\item{row,col,x,y}{Column names for bivariate analysis.}
\item{mode}{Cross-tabulation denominator: row, column, total or count only.}
\item{digits}{Number of decimal places.}
\item{types}{Named vector of analysis types, normally from \code{variable_dictionary}.}
\item{group}{Optional grouping column name.}
\item{missing}{Missing-value policy for categorical summaries, tables, and plots. Exclude uses available observations; include adds a missing category only when observed and includes it in the percentage denominator. In bivariate analyses both variables must be usable under the selected policy, and continuous missing values are always excluded. For Table 1, missing groups are excluded or shown as a separate column according to the policy. Continuous summaries always use non-missing values; no imputation is performed.}
\item{continuous}{Continuous variable presentation for Table 1; both combines mean (SD) and median [Q1, Q3] in one cell.}
\item{type}{Analysis type for the distribution plot.}
\item{kind}{For continuous distribution plots: histogram, boxplot, density, qq, ecdf, freqpoly, hist_density, strip, violin. For categorical distributions: bar, pie, pareto (sorted frequencies), lollipop, cumfreq. For two continuous variables: trend, scatter, loess, bin2d, rank_scatter; for mixed types: box, mean_sd, ecdf, histogram, violin, jitter, density, mean_ci (Student t interval at the selected confidence level); for two categorical variables: bar, stack, heat, stack_count, heat_row, mosaic. NULL uses the previous bivariate default.}
\item{palette}{Plot color scheme: warm (default), sky, sage, pastel, okabe_ito, or gray. The scheme changes colors only, not statistical calculations.}
\item{bins}{Histogram bin count.}
\item{percent}{Use proportional stacked bars instead of grouped bars for two categorical variables when kind is NULL.}
}
\details{Built-in data are retrieved from the registered installed source packages; no patient records are duplicated in this package. The app accepts only registered public teaching datasets. Repeated records are summarized at row level; consult the source documentation before interpreting them as patient-level results. Analysis uses available cases for univariate summaries, complete pairs for bivariate summaries, and available-case denominators within Table 1 groups. Non-finite numeric values and blank strings are treated as missing. The variable dictionary includes SemanticType (measurement scale), Role (analytical role), and MetadataSource (curation status); Type remains the three-category analysis engine field. Unregistered variables are explicitly flagged as provisional.}
\value{\code{biostat} runs a Shiny application. Data and summary functions return data frames. The covariance table reports sample variances on the diagonal and covariance off the diagonal, using the same complete finite pairs for every cell; fewer than two pairs give missing entries. Plot functions return ggplot objects.}
\examples{
d <- get_data("PBC")
head(variable_dictionary(d, "PBC"))
describe_data(d, c("age", "albumin", "bili"))
frequency_table(d, "trt", "PBC")
\dontrun{biostat()}
}
