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
frequency_table(data, variable, dataset = "custom")
describe_categories(data, variables, dataset = "custom")
cross_table(data, row, col,
  mode = c("row", "column", "total", "count"),
  dataset = "custom", digits = 1L)
bivariate_summary(data, x, y, types = NULL, dataset = "custom", mode = "row")
table_one(data, variables, group = NULL, types = NULL,
  dataset = "custom", continuous = c("mean_sd", "median_iqr", "both"),
  digits = 2L, missing = c("exclude", "include"))
plot_distribution(data, variable, type = "continuous",
  kind = "histogram", bins = 20L, dataset = "custom")
plot_bivariate(data, x, y, types = NULL, dataset = "custom", percent = FALSE,
  kind = NULL)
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
\item{missing}{Table 1 missing-value policy. Exclude uses available values by variable and removes rows with missing group. Include uses all rows for categorical percentages, adds a missing category only when observed, and displays missing group as a separate column. Continuous summaries always use non-missing values; no imputation is performed.}
\item{continuous}{Continuous variable presentation for Table 1; both combines mean (SD) and median [Q1, Q3] in one cell.}
\item{type}{Analysis type for the distribution plot.}
\item{kind}{For distribution plots: histogram, boxplot, density, qq, ecdf, bar, pie, or pareto. For bivariate plots: trend, scatter, box, mean_sd, ecdf, histogram (overlaid group frequencies with shared bins), bar, stack, or heat, depending on the variable types. NULL uses the previous default.}
\item{bins}{Histogram bin count.}
\item{percent}{Use proportional stacked bars instead of grouped bars for two categorical variables when kind is NULL.}
}
\details{Built-in data are retrieved from the registered installed source packages; no patient records are duplicated in this package. The app accepts only registered public teaching datasets. Repeated records are summarized at row level; consult the source documentation before interpreting them as patient-level results. Analysis uses available cases for univariate summaries, complete pairs for bivariate summaries, and available-case denominators within Table 1 groups. Non-finite numeric values and blank strings are treated as missing. The variable dictionary includes SemanticType (measurement scale), Role (analytical role), and MetadataSource (curation status); Type remains the three-category analysis engine field. Unregistered variables are explicitly flagged as provisional.}
\value{\code{biostat} runs a Shiny application. Data and summary functions return data frames. Plot functions return ggplot objects.}
\examples{
d <- get_data("PBC")
head(variable_dictionary(d, "PBC"))
describe_data(d, c("age", "albumin", "bili"))
frequency_table(d, "trt", "PBC")
\dontrun{biostat()}
}
