# BioStatLab

**Interactive Biostatistics Learning Laboratory · Learning Edition**

Jin Hyun Nam (Bio-Health Big Data Lab)

Current release: **0.7.1**

BioStatLab is an R package for learning applied biostatistics through interactive, browser-based exercises with public clinical trial and related teaching datasets. It connects statistical concepts, R-based analysis, graphical diagnostics and interpretation in a local Shiny application.

The Learning Edition is designed for students, instructors and researchers learning statistical methods. It provides a curated collection of datasets rather than a general-purpose interface for uploading private research data.

> 임상시험 공개자료를 이용하여 통계학적 원리, 분석 결과, 가설검정, 그래프 및 R 재현 코드를 함께 학습할 수 있는 교육용 바이오통계 실습 패키지입니다.

## Installation

### From GitHub

Requires R 4.1 or later (R 4.4 or later recommended), an internet connection for installation, and a recent version of Shiny and bslib. The package itself does not require compilation, although some dependencies may require platform-specific build tools when binary packages are unavailable.

Once the repository is published, replace `YOUR_GITHUB_USERNAME` with the repository owner's actual GitHub username or organization name. The example assumes the repository is named `BioStatLab`.

```r
if (!requireNamespace("remotes", quietly = TRUE)) {
  install.packages("remotes", repos = "https://cloud.r-project.org")
}

remotes::install_github(
  "YOUR_GITHUB_USERNAME/BioStatLab",
  dependencies = NA,
  upgrade = "never",
  repos = "https://cloud.r-project.org"
)
```

### From a local source archive

If you have downloaded a versioned `BioStatLab_*.tar.gz` source package, install it in a fresh R session:

```r
if (!requireNamespace("remotes", quietly = TRUE)) {
  install.packages("remotes", repos = "https://cloud.r-project.org")
}

remotes::install_local(
  file.choose(),
  dependencies = NA,
  upgrade = "never",
  repos = "https://cloud.r-project.org"
)
```

Select the **tar.gz** file, not the development ZIP archive.

## Getting started

```r
library(BioStatLab)
biostat()
```

The app runs on your local computer and opens in a web browser. The default host is `127.0.0.1`; no separate web server or cloud account is required. After installing the package and its data dependencies, the app can run offline, including mathematical typesetting. The R console is occupied while Shiny is running; use Stop in RStudio or interrupt R to exit.

Typical workflow:

1. Open **Home** and click a dataset name in the clinical trial data catalog.
2. Review the dataset, variable dictionary, measurement scales and analysis population in **데이터 (Data)**.
3. Select an analysis method from the navigation menu and specify the outcome, predictors, groups or model settings.
4. Run the analysis and review the hypotheses, numerical results, interpretation and associated plots. Estimation-only analyses do not require a hypothesis test.
5. Where supported, explore predictions or power by adjusting interactive controls; use the bulk export buttons and the R reproduction code to save or reproduce your work.

## Analysis modules

| Menu | Main learning topics |
| --- | --- |
| Descriptive statistics | Numeric and categorical summaries, univariate and bivariate visualization, baseline characteristics (Table 1) |
| Sample size & Power | Sample size, power and precision-based design planning (59 registered design options) |
| t-test | One-sample, independent-samples and paired tests; Wilcoxon tests |
| ANOVA | One-way and two-way ANOVA, interactions, subgroup comparisons, Kruskal–Wallis |
| Categorical Analysis | Contingency tables, chi-square and Fisher tests, risk and odds measures, McNemar test, diagnostic accuracy |
| Regression | Correlation, simple and multiple linear regression, polynomial regression, overall and partial F tests, residual and influence diagnostics |
| Logistic Regression | Simple and multiple logistic regression, odds ratios, interactive prediction, ROC, confusion matrix and classification metrics |
| GLM | Gaussian, binomial, count and positive continuous outcomes; link functions, offsets, dispersion, prediction and diagnostics |
| Survival Analysis | Kaplan–Meier, log-rank, Cox PH, parametric survival, AFT, RMST, competing risks, stratified and time-varying Cox, start–stop/recurrent events and frailty models |
| ANCOVA | Covariate-adjusted comparisons and slope interaction |
| Longitudinal Analysis | Repeated measures ANOVA, linear and generalized linear mixed models, GEE |
| Missing Data & MI | Missing-data exploration and multiple imputation with pooled estimates |

Key learning features include interactive graphs and fitted-model prediction, model assumptions and diagnostics, mathematical notation rendered locally with MathJax, hypothesis-first result presentation, conditional coefficient interpretations in supported regression modules, and reproducible R code. Analysis settings and available controls vary by method.

Results and figures can be exported using the analysis-level ZIP/PDF controls. CSV files use UTF-8 with a byte-order mark for Excel compatibility. Display rounding is separate from numerical computation; numeric result exports retain underlying precision.

## Teaching datasets

BioStatLab's catalog registers 35 dataset entries from six existing R packages. Some entries are alternative representations of the same trial, related clinical datasets, reconstructed historical data or trial-based simulations; this is **not** a collection of 35 independent randomized trials.

| Source package | Entries | Registered objects |
| --- | ---: | --- |
| [survival](https://cran.r-project.org/package=survival) | 21 | `pbc`, `pbcseq`, `aml`, `bladder1`, `bladder`, `bladder2`, `cgd`, `cgd0`, `colon`, `diabetic`, `retinopathy`, `gbsg`, `ovarian`, `veteran`, `rhDNase`, `udca`, `udca1`, `udca2`, `lung`, `nwtco`, `myeloid` |
| [speff2trial](https://cran.r-project.org/package=speff2trial) | 1 | `ACTG175` |
| [TH.data](https://cran.r-project.org/package=TH.data) | 1 | `GBSG2` |
| [geepack](https://cran.r-project.org/package=geepack) | 2 | `respiratory`, `respdis` |
| [MASS](https://cran.r-project.org/package=MASS) | 2 | `epil`, `anorexia` |
| [medicaldata](https://cran.r-project.org/package=medicaldata) | 8 | `indo_rct`, `polyps`, `licorice_gargle`, `opt`, `laryngoscope`, `supraclavicular`, `scurvy`, `strep_tb` |

The data are loaded from their original installed packages rather than redistributed as patient records in BioStatLab. Each catalog entry identifies its source, study context, data structure and suggested learning uses. PBC defaults to the 312 randomized patients; the full 418-row dataset is also available.

Variable dictionaries distinguish measurement scale, analysis type and analytical role. Provisional or unregistered metadata should be verified against the source documentation. Repeated records and patient-level observations are not interchangeable: ordinary descriptive summaries use rows as the observational unit. Users are responsible for observing original data-use conditions and citing the source studies and packages.

## Using the R functions directly

The Shiny interface is optional. For example:

```r
library(BioStatLab)

# View the registered dataset identifiers and sources.
head(dataset_catalog())

# Load the randomized PBC population and inspect variable metadata.
d <- get_data("PBC")
head(variable_dictionary(d, "PBC"))

# Descriptive summaries and a histogram.
describe_data(d, c("age", "albumin", "bili"))
plot_distribution(d, "albumin", type = "continuous", kind = "histogram",
                  dataset = "PBC")
```

For supported direct analysis interfaces, see `?analyse_trial`, `?analyse_advanced`, and `?power_trial`. Analysis tabs also provide R code reflecting their executed settings.

## Design and performance

The application uses modular Shiny components, on-demand initialization of analysis tabs, per-session dataset and metadata caches, active-tab variable selection updates, and dynamic registration of result outputs. Mathematical typesetting uses a bundled MathJax engine; no external CDN is required at runtime. Interactive prediction and power controls use debounced updates. These design choices aim to reduce unnecessary work while retaining statistical calculations and analysis settings.

For optional R-side timing messages:

```r
options(BioStatLab.performance = TRUE)
BioStatLab::biostat()
```

## Validation and limitations

This is an educational package under active development, not a validated clinical decision-making system or a substitute for a protocol-specific statistical analysis plan. Users should check model assumptions, outcome definitions, censoring, clustering, missingness, and appropriate denominators before interpreting results. Classification metrics are apparent in-sample measures unless otherwise specified. Some complex sample-size methods use approximations or pilot-information scaling rather than simulation-based power; these assumptions are described in the app. Availability of a source dataset depends on the installed version of its source package.

The repository includes R validation scripts and tests. After installation, run the following in R and inspect any failures:

```r
source(system.file("app", "validate_install.R", package = "BioStatLab"),
       encoding = "UTF-8")
source(system.file("app", "validate_performance.R", package = "BioStatLab"),
       encoding = "UTF-8")
```

Additional tests cover regression, prediction, data metadata, design planning and result formatting. The v0.7.1 release has been checked with offline browser formula fixtures; full R/Shiny integration and performance benchmarks still require local execution. No measured speedup or complete statistical validation is claimed.

## Citation

If BioStatLab contributes to teaching or a publication, cite the package version you used and the original data sources and statistical methods. An R-generated software citation is available through:

```r
citation("BioStatLab")
packageVersion("BioStatLab")
```

Suggested acknowledgement: *BioStatLab: Interactive Biostatistics Learning Laboratory, Learning Edition, Bio-Health Big Data Lab.* No DOI or publication citation is currently specified in the package.

## License and contributions

BioStatLab package code is distributed under the MIT license as declared in [DESCRIPTION](DESCRIPTION) and [LICENSE](LICENSE). The bundled MathJax engine is separately distributed under the Apache 2.0 license; see [its license](inst/app/mathjax/LICENSE.txt) and [notice](inst/app/mathjax/NOTICE.txt). Upstream R packages and datasets remain subject to their own terms.

Bug reports and suggestions are welcome through the GitHub repository's Issues page after publication. Please include the BioStatLab version, R version, operating system, selected dataset and method, reproducible steps, and any relevant error message. Do not submit identifiable patient data or other sensitive information.

See [NEWS.md](NEWS.md) for release history.
