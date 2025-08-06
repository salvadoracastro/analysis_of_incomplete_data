ANALYSIS OF INCOMPLETE DATA
================
SALVADOR CASTRO



































**Project History and Acknowledgments**

This project began in 2013 as the computational backbone of my advanced
doctoral research at Ohio University, rooted in psychometrics and
educational measurement theory. What started as a structured academic
endeavor gradually transformed into an ongoing journal of my learning
journey —documenting not just solutions, but the iterative process of
discovery, setbacks, and breakthroughs in statistical methodology.

The initial framework was built meticulously from the ground up,
prioritizing foundational rigor over convenience. Early implementations
balanced theoretical precision with practical execution, often
revisiting core assumptions as my understanding deepened. Over time, the
work evolved through multiple phases of refinement, each reflecting new
insights from applied research and computational experimentation.

In recent years, the original R codebase and documentation have been
systematically modernized using AI-assisted tools. These enhancements
optimized clarity and computational efficiency while scrupulously
preserving the analytical intent of the original work. The AI
collaboration served not as a replacement for human reasoning, but as an
accelerator—helping bridge gaps between legacy implementations and
contemporary best practices without obscuring the learning process that
remains central to this project.

More than a technical archive, this project stands as a testament to the
nonlinear nature of mastery in statistical computing. Annotations
explicitly trace the evolution of my thinking, from early approximations
to mature implementations, making it a resource for others navigating
similar learning curves.

# Introduction to Missing Data Methodology

Modern missing data analysis, rooted in seminal 1970s work, employs
principled approaches such as **maximum likelihood estimation** (e.g.,
the EM algorithm) and **Bayesian methods** (e.g., MCMC) (Dempster, A. P.
et al., 1977; Rubin, 1976). These approaches offer distinct advantages
over traditional methods:

- **Statistical Superiority**: Less biased estimates and greater power
  under weaker assumptions about the missingness mechanism (Enders,
  2010).
- **Generalizability**: Unified solutions for a wide range of missing
  data patterns (Schafer, 1997).
- **Proper Uncertainty Accounting**: Maintain valid standard errors and
  Type I error rates (Rubin, 1987).

However, practical challenges remain. These methods were initially
hindered by computational demands and limited software accessibility
until the late 1990s (Enders, 2010). Implementation also requires
non-trivial statistical expertise (Bodner, 2006; Peugh, J. L. & Enders,
C. K., 2004).

------------------------------------------------------------------------

## Limitations of Traditional Missing Data Methods

Conventional approaches suffer from methodological flaws that can
compromise inference:

| Method | Preserved Characteristics | Compromised Aspects | Key Reference |
|----|----|----|----|
| Mean Imputation | Sample means | Underestimates variance, distorts covariances and p-values | Schafer (1997) |
| Regression Imputation | Linear relationships | Inflates correlations, reduces residual variance | Schafer (1997) |
| Complete-Case Analysis | Model assumptions | Loss of power, biased estimates if data not MCAR | Enders (2010) |

These methods treat imputed values as known, failing to account for
uncertainty, and thus often underestimate standard errors (Schafer,
1997). This is especially problematic in multivariate analysis, where
maintaining the joint distribution $P(X_1, X_2, ..., X_n)$ is critical
(Buuren, 2018, p. 42).

------------------------------------------------------------------------

## Missing Data in Research Practice

Even with optimal study design, missing data is common. Principled
methods are needed for:

- **Survey Nonresponse** – e.g., item non-compliance (Rubin, 1976)  
- **Experimental Attrition** – e.g., longitudinal dropout (Enders,
  2010)  
- **Planned Missingness** – e.g., matrix sampling for cost efficiency
  (Graham, 2009)

------------------------------------------------------------------------

## Missing Data Mechanisms

Understanding the missingness mechanism is essential to choosing an
appropriate method:

### MCAR – Missing Completely at Random

The probability of missingness is unrelated to any data (observed or
unobserved) (Rubin, 1976).

**Example:** A participant skips a question randomly.  
**Detection:** Compare means/variances between complete and incomplete
cases.  
**Impact:** Valid results under complete-case analysis (Little & Rubin,
2019; Rubin, 1976).

### MAR – Missing at Random

The probability of missing data depends only on observed variables — not
on the missing values themselves (Rubin, 1976).

**Example:** Younger participants (observed) are more likely to skip
income questions.

- Age is known, and explains the missingness in income.
- If you control for the observed variables (like age), the missingness
  is essentially random.

**Detection:** Logistic regression of missingness on observed variables
(Little, 1988).

**Modeling:** Can be handled well using methods like multiple imputation
or EM, assuming you include the observed predictors (Enders, 2010;
Rubin, 1976).

### MNAR – Missing Not at Random

The probability of missingness depends on unobserved data or the missing
value itself (Rubin, 1976).

- Income is missing because it is high, and that value is not observed.
- You cannot explain or predict the missingness without knowing the
  missing value — which you don’t have.

**Example:** High earners omit income questions.

**Detection:** Rarely testable; requires assumptions or sensitivity
analyses.

**Modeling:** Much harder; requires explicit modeling of the
missing-data mechanism or sensitivity analysis. (Schafer, J. L. &
Graham, J. W., 2002).

------------------------------------------------------------------------

This code simulates two datasets — one MAR and one MNAR — and create
side-by-side scatterplots showing how missingness in income is
distributed depending on either observed age (MAR) or unobserved income
(MNAR), with color-coded points.

``` r
# Load libraries
library(ggplot2)
library(dplyr)
library(patchwork)

set.seed(123)

# Simulate base data
n <- 20
age <- round(runif(n, 18, 65))
income <- round(rnorm(n, mean = 50000, sd = 15000))

# ---- MAR: Missingness depends on Age (observed) ----
mar_data <- data.frame(
  Age = age,
  Income = income
) %>%
  mutate(
    Missing = ifelse(Age < 40, rbinom(n, 1, 0.9), rbinom(n, 1, 0.1)),
    Observed = ifelse(Missing == 1, NA, Income),
    Status = ifelse(Missing == 1, "Missing", "Observed")
  )

# ---- MNAR: Missingness depends on Income (unobserved) ----
mnar_data <- data.frame(
  Age = age,
  Income = income
) %>%
  mutate(
    Missing = ifelse(Income > 60000, rbinom(n, 1, 0.9), rbinom(n, 1, 0.1)),
    Observed = ifelse(Missing == 1, NA, Income),
    Status = ifelse(Missing == 1, "Missing", "Observed")
  )

# ---- Plotting function with custom x-axis label ----
plot_missing <- function(df, title, fill_color, xlab) {
  ggplot(df, aes(x = Age, y = Income)) +
    geom_point(aes(fill = Status), color = "black", shape = 21, size = 5, stroke = 1.2) +
    scale_fill_manual(values = c("Observed" = fill_color, "Missing" = "white")) +
    theme_minimal(base_size = 14) +
    labs(title = title, x = xlab, y = "Income") +
    theme(legend.position = "none")
}

# Create the two plots with custom x-axis labels
p1 <- plot_missing(
  mar_data,
  title = "MAR — Missing at Random",
  fill_color = "#1f77b4",
  xlab = "Younger participants (observed) \nare more likely to skip \nincome questions"
)

p2 <- plot_missing(
  mnar_data,
  title = "MNAR — Missing Not at Random",
  fill_color = "#d62728",
  xlab = "High earners omit \nincome questions"
)

# Combine side-by-side
p1 + p2
```

![](Analysis_of_Incomplete_Data_files/figure-gfm/unnamed-chunk-1-1.png)<!-- -->

------------------------------------------------------------------------

| Mechanism | Definition | Example | Impact |
|----|----|----|----|
| MCAR | Missingness is unrelated to any data | Random data loss | Estimates remain unbiased |
| MAR | Missingness depends on observed data | Men less likely to report income | Needs MI or FIML |
| MNAR | Missingness depends on unobserved data | High earners omit income | Requires modeling or sensitivity checks |

------------------------------------------------------------------------

## Critical Assumptions

Modern approaches like **MI** and **FIML** typically assume:

- **Missing at Random (MAR)** (Rubin, 1976)
- **\< 5% Missingness** for minimal bias (Schafer, 1997)

Violations of MAR (i.e., MNAR) require more advanced techniques (Enders,
2010). When missingness exceeds 5%, assumptions must be justified, and
**sensitivity analyses** are recommended.

### Missingness Thresholds

| % Missing | Bias Potential | Recommended Approach      |
|-----------|----------------|---------------------------|
| \< 5%     | Negligible     | Direct maximum likelihood |
| 5–15%     | Moderate       | Multiple imputation       |
| \> 15%    | Substantial    | Sensitivity analyses      |

*Adapted from (Schafer, 1997) and (Graham, 2012)*

------------------------------------------------------------------------

## Missing Data Handling Strategies

### Based on Missingness Proportion

- **\< 5% Missingness**
  - Often tolerable; bias is low  
  - *Options*:
    - Listwise deletion  
    - Simple imputation
- **5–15% Missingness**
  - Requires more rigorous handling  
  - *Preferred methods*:
    - Multiple Imputation (Rubin, 1987)  
    - Full Information Maximum Likelihood (FIML) (Enders, 2010)  
  - *Key checks*:
    - Missingness mechanism (MCAR/MAR/MNAR)  
    - Sensitivity of estimates
- **\> 15% Missingness**
  - Risk of bias is high  
  - *Advanced options*:
    - Multivariate MI  
    - Pattern-mixture or selection models (Little & Rubin, 1993)  
  - *If using listwise deletion*:
    - Must confirm MCAR assumption  
    - Justify analytically  
    - Include sensitivity analysis (Graham, 2009)

### Based on Variable Type (`mice` Methods)

| Variable Type | `mice` Method | Description                     |
|---------------|---------------|---------------------------------|
| Continuous    | `"norm"`      | Linear regression               |
| Binary        | `"logreg"`    | Logistic regression             |
| Ordinal       | `"polr"`      | Proportional odds model         |
| Nominal       | `"polyreg"`   | Multinomial logistic regression |

------------------------------------------------------------------------

**The Data: **

Source: (Enders, 2010). Applied Missing Data Analysis.

``` r
# Create data matrix (from Enders, 2010)
A <- data.matrix(
  cbind(
    X = c(78, 84, 84, 85, 87, 91, 92, 94, 94, 96, 99, 105, 105, 106, 
          108, 112, 113, 115, 118, 134, NA),
    Y = c(13, 9, 10, 10, NA, 3, 12, 3, 13, NA, 6, 12, 14, 10, NA, 10, 
          14, 14, 12, 11, NA),
    Z = c(NA, NA, NA, NA, NA, NA, NA, NA, NA, NA, 7, 10, 11, 15, 10, 
          10, 12, 14, 16, 12, NA)
  )
)

# Save data
save(A, file = "A.Rdata")

# Display as formatted table
knitr::kable(
  A,
  format = "html",
  align = "r",
  table.attr = 'style="width: 30%;"',  # Adjust width as needed
  caption = "Data matrix from Enders (2010):"
)
```

<table style="width: 30%;">

<caption>

Data matrix from Enders (2010):
</caption>

<thead>

<tr>

<th style="text-align:right;">

X
</th>

<th style="text-align:right;">

Y
</th>

<th style="text-align:right;">

Z
</th>

</tr>

</thead>

<tbody>

<tr>

<td style="text-align:right;">

78
</td>

<td style="text-align:right;">

13
</td>

<td style="text-align:right;">

NA
</td>

</tr>

<tr>

<td style="text-align:right;">

84
</td>

<td style="text-align:right;">

9
</td>

<td style="text-align:right;">

NA
</td>

</tr>

<tr>

<td style="text-align:right;">

84
</td>

<td style="text-align:right;">

10
</td>

<td style="text-align:right;">

NA
</td>

</tr>

<tr>

<td style="text-align:right;">

85
</td>

<td style="text-align:right;">

10
</td>

<td style="text-align:right;">

NA
</td>

</tr>

<tr>

<td style="text-align:right;">

87
</td>

<td style="text-align:right;">

NA
</td>

<td style="text-align:right;">

NA
</td>

</tr>

<tr>

<td style="text-align:right;">

91
</td>

<td style="text-align:right;">

3
</td>

<td style="text-align:right;">

NA
</td>

</tr>

<tr>

<td style="text-align:right;">

92
</td>

<td style="text-align:right;">

12
</td>

<td style="text-align:right;">

NA
</td>

</tr>

<tr>

<td style="text-align:right;">

94
</td>

<td style="text-align:right;">

3
</td>

<td style="text-align:right;">

NA
</td>

</tr>

<tr>

<td style="text-align:right;">

94
</td>

<td style="text-align:right;">

13
</td>

<td style="text-align:right;">

NA
</td>

</tr>

<tr>

<td style="text-align:right;">

96
</td>

<td style="text-align:right;">

NA
</td>

<td style="text-align:right;">

NA
</td>

</tr>

<tr>

<td style="text-align:right;">

99
</td>

<td style="text-align:right;">

6
</td>

<td style="text-align:right;">

7
</td>

</tr>

<tr>

<td style="text-align:right;">

105
</td>

<td style="text-align:right;">

12
</td>

<td style="text-align:right;">

10
</td>

</tr>

<tr>

<td style="text-align:right;">

105
</td>

<td style="text-align:right;">

14
</td>

<td style="text-align:right;">

11
</td>

</tr>

<tr>

<td style="text-align:right;">

106
</td>

<td style="text-align:right;">

10
</td>

<td style="text-align:right;">

15
</td>

</tr>

<tr>

<td style="text-align:right;">

108
</td>

<td style="text-align:right;">

NA
</td>

<td style="text-align:right;">

10
</td>

</tr>

<tr>

<td style="text-align:right;">

112
</td>

<td style="text-align:right;">

10
</td>

<td style="text-align:right;">

10
</td>

</tr>

<tr>

<td style="text-align:right;">

113
</td>

<td style="text-align:right;">

14
</td>

<td style="text-align:right;">

12
</td>

</tr>

<tr>

<td style="text-align:right;">

115
</td>

<td style="text-align:right;">

14
</td>

<td style="text-align:right;">

14
</td>

</tr>

<tr>

<td style="text-align:right;">

118
</td>

<td style="text-align:right;">

12
</td>

<td style="text-align:right;">

16
</td>

</tr>

<tr>

<td style="text-align:right;">

134
</td>

<td style="text-align:right;">

11
</td>

<td style="text-align:right;">

12
</td>

</tr>

<tr>

<td style="text-align:right;">

NA
</td>

<td style="text-align:right;">

NA
</td>

<td style="text-align:right;">

NA
</td>

</tr>

</tbody>

</table>

------------------------------------------------------------------------

**Data Cleaning Steps:**

1.  Remove Trivial Cases (All Values Missing)

``` r
# Remove rows where all values are NA (non-informative cases)
A1 <- A[!apply(A, 1, function(x) all(is.na(x))), ]

# Display cleaned data with caption as footnote
knitr::kable(
  A1,
  format = "html",
  align = "r",
  table.attr = 'style="width: 30%;"',
  caption = "Trivial cases removed:"
) 
```

<table style="width: 30%;">

<caption>

Trivial cases removed:
</caption>

<thead>

<tr>

<th style="text-align:right;">

X
</th>

<th style="text-align:right;">

Y
</th>

<th style="text-align:right;">

Z
</th>

</tr>

</thead>

<tbody>

<tr>

<td style="text-align:right;">

78
</td>

<td style="text-align:right;">

13
</td>

<td style="text-align:right;">

NA
</td>

</tr>

<tr>

<td style="text-align:right;">

84
</td>

<td style="text-align:right;">

9
</td>

<td style="text-align:right;">

NA
</td>

</tr>

<tr>

<td style="text-align:right;">

84
</td>

<td style="text-align:right;">

10
</td>

<td style="text-align:right;">

NA
</td>

</tr>

<tr>

<td style="text-align:right;">

85
</td>

<td style="text-align:right;">

10
</td>

<td style="text-align:right;">

NA
</td>

</tr>

<tr>

<td style="text-align:right;">

87
</td>

<td style="text-align:right;">

NA
</td>

<td style="text-align:right;">

NA
</td>

</tr>

<tr>

<td style="text-align:right;">

91
</td>

<td style="text-align:right;">

3
</td>

<td style="text-align:right;">

NA
</td>

</tr>

<tr>

<td style="text-align:right;">

92
</td>

<td style="text-align:right;">

12
</td>

<td style="text-align:right;">

NA
</td>

</tr>

<tr>

<td style="text-align:right;">

94
</td>

<td style="text-align:right;">

3
</td>

<td style="text-align:right;">

NA
</td>

</tr>

<tr>

<td style="text-align:right;">

94
</td>

<td style="text-align:right;">

13
</td>

<td style="text-align:right;">

NA
</td>

</tr>

<tr>

<td style="text-align:right;">

96
</td>

<td style="text-align:right;">

NA
</td>

<td style="text-align:right;">

NA
</td>

</tr>

<tr>

<td style="text-align:right;">

99
</td>

<td style="text-align:right;">

6
</td>

<td style="text-align:right;">

7
</td>

</tr>

<tr>

<td style="text-align:right;">

105
</td>

<td style="text-align:right;">

12
</td>

<td style="text-align:right;">

10
</td>

</tr>

<tr>

<td style="text-align:right;">

105
</td>

<td style="text-align:right;">

14
</td>

<td style="text-align:right;">

11
</td>

</tr>

<tr>

<td style="text-align:right;">

106
</td>

<td style="text-align:right;">

10
</td>

<td style="text-align:right;">

15
</td>

</tr>

<tr>

<td style="text-align:right;">

108
</td>

<td style="text-align:right;">

NA
</td>

<td style="text-align:right;">

10
</td>

</tr>

<tr>

<td style="text-align:right;">

112
</td>

<td style="text-align:right;">

10
</td>

<td style="text-align:right;">

10
</td>

</tr>

<tr>

<td style="text-align:right;">

113
</td>

<td style="text-align:right;">

14
</td>

<td style="text-align:right;">

12
</td>

</tr>

<tr>

<td style="text-align:right;">

115
</td>

<td style="text-align:right;">

14
</td>

<td style="text-align:right;">

14
</td>

</tr>

<tr>

<td style="text-align:right;">

118
</td>

<td style="text-align:right;">

12
</td>

<td style="text-align:right;">

16
</td>

</tr>

<tr>

<td style="text-align:right;">

134
</td>

<td style="text-align:right;">

11
</td>

<td style="text-align:right;">

12
</td>

</tr>

</tbody>

</table>

*Note: Data after removing completely missing cases. These cases
contribute nothing to the observed-data likelihood and would only slow
EM convergence by increasing missing information fractions.*

------------------------------------------------------------------------

2.  Listwise Deletion (Any Value Missing)

``` r
# Remove rows with any missing values (complete-case analysis)
A2 <- A[complete.cases(A), , drop = FALSE]

# Alternative implementation:
# A2 <- A[!apply(A, 1, function(x) any(is.na(x))), ]

# Display complete cases
knitr::kable(
  A2,
  format = "html", 
  align = "r",
  table.attr = 'style="width: 30%;"',  # Adjust width as needed
  caption = "Data after listwise deletion."
)
```

<table style="width: 30%;">

<caption>

Data after listwise deletion.
</caption>

<thead>

<tr>

<th style="text-align:right;">

X
</th>

<th style="text-align:right;">

Y
</th>

<th style="text-align:right;">

Z
</th>

</tr>

</thead>

<tbody>

<tr>

<td style="text-align:right;">

99
</td>

<td style="text-align:right;">

6
</td>

<td style="text-align:right;">

7
</td>

</tr>

<tr>

<td style="text-align:right;">

105
</td>

<td style="text-align:right;">

12
</td>

<td style="text-align:right;">

10
</td>

</tr>

<tr>

<td style="text-align:right;">

105
</td>

<td style="text-align:right;">

14
</td>

<td style="text-align:right;">

11
</td>

</tr>

<tr>

<td style="text-align:right;">

106
</td>

<td style="text-align:right;">

10
</td>

<td style="text-align:right;">

15
</td>

</tr>

<tr>

<td style="text-align:right;">

112
</td>

<td style="text-align:right;">

10
</td>

<td style="text-align:right;">

10
</td>

</tr>

<tr>

<td style="text-align:right;">

113
</td>

<td style="text-align:right;">

14
</td>

<td style="text-align:right;">

12
</td>

</tr>

<tr>

<td style="text-align:right;">

115
</td>

<td style="text-align:right;">

14
</td>

<td style="text-align:right;">

14
</td>

</tr>

<tr>

<td style="text-align:right;">

118
</td>

<td style="text-align:right;">

12
</td>

<td style="text-align:right;">

16
</td>

</tr>

<tr>

<td style="text-align:right;">

134
</td>

<td style="text-align:right;">

11
</td>

<td style="text-align:right;">

12
</td>

</tr>

</tbody>

</table>

*Note: This traditional method excludes entire records if any value is
missing, potentially reducing sample size and statistical power.*

------------------------------------------------------------------------

## Missing Data Patterns

Missing data patterns describe the systematic arrangement of observed
and missing values within a dataset (Enders, 2010, p. 3). These patterns
have important implications for both the mechanism of missingness and
the appropriate analytic approach. The six fundamental patterns are:

- **Univariate Pattern**: Missing values are confined to a single
  variable (Enders, 2010, p. 3).
  - **Example**: Income non-response in a demographic survey.
- **General Pattern**: Missing values are dispersed irregularly across
  the dataset, though relationships may exist between observed values
  and missingness propensity (Enders, 2010, p. 5).
  - **Example**: Medical study with sporadic missing lab values.
- **Unit Nonresponse**:Entire units (e.g., survey respondents) are
  missing due to:
  - Failure to contact sampled units  
  - Refusal to participate  
  - Accidental data loss (Enders, 2010, p. 3).
- **Monotone Pattern**: Common in longitudinal studies, where attrition
  leads to cumulative dropout (e.g., participants missing all subsequent
  measurements after a certain time point) (Enders, 2010, p. 4).
- **Planned Missingness**: Arises from intentional designs, such as:
  - Split-questionnaire surveys with shared and unique items across
    forms  
  - Procedures to assess instrument reliability (Enders, 2010, p. 5).
  - Multistage Adaptive Testing
- **Latent Variable Pattern**: Unique to structural equation modeling,
  where latent variables are inherently unobserved for the entire sample
  (Enders, 2010, p. 5).

Historically, methodological approaches were pattern-specific, but
modern missing data techniques (e.g., multiple imputation, full
information maximum likelihood) handle all patterns uniformly without
requiring distinct solutions (Enders, 2010, p. 5).

``` r
# Calculate missing data statistics
missing_stats <- list(
  incomplete_cases = sum(!complete.cases(A)),
  total_missing = sum(is.na(A)),
  incomplete_rows = which(!complete.cases(A))
)

# Display results
# Prepare summary as a named data frame
missing_summary <- data.frame(
  Metric = c(
    "Number of incomplete cases:",
    "Total missing values:",
    "Rows with missing data:"
  ),
  Value = c(
    missing_stats$incomplete_cases,
    missing_stats$total_missing,
    paste(missing_stats$incomplete_rows, collapse = ", ")
  )
)

# Display results in a clean HTML table
knitr::kable(missing_summary, format = "html", caption = "Missing Data Summary")
```

<table>

<caption>

Missing Data Summary
</caption>

<thead>

<tr>

<th style="text-align:left;">

Metric
</th>

<th style="text-align:left;">

Value
</th>

</tr>

</thead>

<tbody>

<tr>

<td style="text-align:left;">

Number of incomplete cases:
</td>

<td style="text-align:left;">

12
</td>

</tr>

<tr>

<td style="text-align:left;">

Total missing values:
</td>

<td style="text-align:left;">

16
</td>

</tr>

<tr>

<td style="text-align:left;">

Rows with missing data:
</td>

<td style="text-align:left;">

1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 15, 21
</td>

</tr>

</tbody>

</table>

------------------------------------------------------------------------

**Missingness Pattern**

This function returns the unique missingness patterns in a given matrix
or data frame. Each element is coded as 1 (observed) or NA (missing),
and unique row patterns are extracted.

``` r
#' Identify Unique Missingness Patterns
#'
#' This function returns the unique missingness patterns in a given matrix or data frame.
#' Each element is coded as 1 (observed) or NA (missing), and unique row patterns are extracted.
#'
#' @param data A matrix or data frame to analyze for missing data patterns.
#'
#' @return A matrix containing only the unique rows representing distinct missingness patterns.
#'         Values are 1 for observed and NA for missing entries.
#'
#' @examples
#' # Example with a small data frame
#' df <- data.frame(
#'   A = c(1, 2, NA, 4),
#'   B = c(NA, 2, 3, 4),
#'   C = c(1, NA, 3, 4)
#' )
#' get_missingness_pattern(df)
#'
#' @export


# Function to identify unique missingness patterns in a matrix/dataframe
get_missingness_pattern <- function(data) {
  if (!exists("data") || !is.matrix(data) && !is.data.frame(data)) {
    stop("Input must be a matrix or data frame")
  }
  
  # Convert to binary matrix (1 = observed, NA = missing)
  pattern_matrix <- ifelse(!is.na(data), 1, NA)
  
  # Return unique patterns only
  unique_patterns <- unique(pattern_matrix)
  
  return(unique_patterns)
}

# Save function to file
dump("get_missingness_pattern", file = "get_missingness_pattern.R")
```

``` r
# Calculate missingness patterns
if (exists("A")) {
  (missing_patterns <- get_missingness_pattern(A))
} else {
  warning("Data object 'A' not found. Please ensure the data is loaded.")
}
```

    ##       X  Y  Z
    ## [1,]  1  1 NA
    ## [2,]  1 NA NA
    ## [3,]  1  1  1
    ## [4,]  1 NA  1
    ## [5,] NA NA NA

------------------------------------------------------------------------

**Extract Data From a Matrix Matching a Particular Missingness
Pattern:**

Given a specific missingness pattern, this function extracts all rows
from a data matrix or data frame that match the pattern. A pattern is
defined as a logical vector where`TRUE` indicates a missing value and
`FALSE` indicates an observed value.

``` r
#' Extract Rows by Missingness Pattern
#'
#' Given a specific missingness pattern, this function extracts all rows from a data matrix or data frame
#' that match the pattern. A pattern is defined as a logical vector where \code{TRUE} indicates a missing value
#' and \code{FALSE} indicates an observed value.
#'
#' @param data A matrix or data frame to filter.
#' @param pattern A logical vector indicating the desired missingness pattern.
#'        Can also be a numeric or character vector containing \code{NA} and non-\code{NA} values,
#'        which will be internally converted to a logical missingness pattern.
#'
#' @return A data frame containing only the rows from \code{data} that exactly match the given missingness pattern.
#'
#' @examples
#' # Example data
#' df <- data.frame(
#'   A = c(1, NA, 3, NA),
#'   B = c(2, 2, NA, NA),
#'   C = c(3, 3, 3, NA)
#' )
#'
#' # Define a pattern (TRUE = NA, FALSE = not NA)
#' pat <- c(TRUE, FALSE, FALSE)
#'
#' # Extract rows matching the pattern
#' extract_by_pattern(df, pat)
#'
#' @export

extract_by_pattern <- function(data, pattern) {
  # Validate inputs
  if (!is.matrix(data) && !is.data.frame(data)) {
    stop("Input data must be a matrix or data frame")
  }
  if (length(pattern) != ncol(data)) {
    stop("Pattern length must match number of columns in data")
  }
  
  # Convert to matrix for consistent row operations
  data_mat <- as.matrix(data)
  
  # Ensure pattern is logical (TRUE = NA, FALSE = not NA)
  if (!is.logical(pattern)) {
    pattern <- is.na(pattern)
  }
  
  # Identify rows where missingness matches the pattern
  matches <- apply(data_mat, 1, function(row) {
    all(is.na(row) == pattern)
  })
  
  # Extract matching rows
  result <- data_mat[matches, , drop = FALSE]
  
  # Convert to data frame without removing columns by default
  result <- as.data.frame(result)
  
  return(result)
}

# Save function to file
dump("extract_by_pattern", file = "extract_by_pattern.R")
```

``` r
# Get missingness patterns
if (exists("A")) {
  (missing_patterns <- get_missingness_pattern(A))
} else {
  warning("Data object 'A' not found. Please ensure the data is loaded.")
}
```

    ##       X  Y  Z
    ## [1,]  1  1 NA
    ## [2,]  1 NA NA
    ## [3,]  1  1  1
    ## [4,]  1 NA  1
    ## [5,] NA NA NA

This code iterates through all unique missingness patterns in a dataset
A, and for each pattern:

- Prints the pattern itself (as a row of missing_patterns).
- Extracts all rows from A that match that missingness pattern using
  your extract_by_pattern() function.

``` r
# Display data partitioned by missingness pattern
if (exists("missing_patterns") && exists("A")) {
  for (i in 1:nrow(missing_patterns)) {
    cat("\n--- Pattern", i, "---\n")
    
    # Keep as NA/non-NA pattern
    pattern_i <- missing_patterns[i, , drop = TRUE]
    print(pattern_i)
    
    extracted_data <- extract_by_pattern(A, pattern_i)
    
    if (nrow(extracted_data) > 0) {
      print(knitr::kable(
        extracted_data,
        align = 'c',
        caption = paste("Cases matching pattern", i)
      ))
    } else {
      cat("No cases match this pattern\n")
    }
    cat("\n")
  }
} else {
  warning("Required objects not available for pattern extraction")
}
```

    ## 
    ## --- Pattern 1 ---
    ##  X  Y  Z 
    ##  1  1 NA 
    ## 
    ## 
    ## Table: Cases matching pattern 1
    ## 
    ## | X  | Y  | Z  |
    ## |:--:|:--:|:--:|
    ## | 78 | 13 | NA |
    ## | 84 | 9  | NA |
    ## | 84 | 10 | NA |
    ## | 85 | 10 | NA |
    ## | 91 | 3  | NA |
    ## | 92 | 12 | NA |
    ## | 94 | 3  | NA |
    ## | 94 | 13 | NA |
    ## 
    ## 
    ## --- Pattern 2 ---
    ##  X  Y  Z 
    ##  1 NA NA 
    ## 
    ## 
    ## Table: Cases matching pattern 2
    ## 
    ## | X  | Y  | Z  |
    ## |:--:|:--:|:--:|
    ## | 87 | NA | NA |
    ## | 96 | NA | NA |
    ## 
    ## 
    ## --- Pattern 3 ---
    ## X Y Z 
    ## 1 1 1 
    ## 
    ## 
    ## Table: Cases matching pattern 3
    ## 
    ## |  X  | Y  | Z  |
    ## |:---:|:--:|:--:|
    ## | 99  | 6  | 7  |
    ## | 105 | 12 | 10 |
    ## | 105 | 14 | 11 |
    ## | 106 | 10 | 15 |
    ## | 112 | 10 | 10 |
    ## | 113 | 14 | 12 |
    ## | 115 | 14 | 14 |
    ## | 118 | 12 | 16 |
    ## | 134 | 11 | 12 |
    ## 
    ## 
    ## --- Pattern 4 ---
    ##  X  Y  Z 
    ##  1 NA  1 
    ## 
    ## 
    ## Table: Cases matching pattern 4
    ## 
    ## |  X  | Y  | Z  |
    ## |:---:|:--:|:--:|
    ## | 108 | NA | 10 |
    ## 
    ## 
    ## --- Pattern 5 ---
    ##  X  Y  Z 
    ## NA NA NA 
    ## 
    ## 
    ## Table: Cases matching pattern 5
    ## 
    ## | X  | Y  | Z  |
    ## |:--:|:--:|:--:|
    ## | NA | NA | NA |

------------------------------------------------------------------------

## Missing Data Mechanisms

(Rubin, 1976) established a foundational classification system for
missing data mechanisms that has become the standard framework for
analyzing incomplete data. These mechanisms describe the probabilistic
relationship between observed variables and missingness patterns,
without implying causal explanations for why data are missing (Enders,
2010, p. 3). For instance, survey nonresponse might systematically vary
with income level without this relationship being explicitly modeled.

### Missing Completely at Random (MCAR)

A variable $X$ satisfies the MCAR condition when the probability of
missingness is independent of both:

- The observed values of other variables ($X_{obs}$)
- The missing values of $X$ itself ($X_{mis}$)

In simpler terms, the missingness in $X$ is completely random and
doesn’t depend on any other observed or unobserved data.

Formally, the missingness indicator $R$ follows:

$$
P(R \mid X_{obs}, X_{mis}, \phi) = P(R \mid \phi)
$$

where:

- $R$ is the missingness indicator matrix
- $\phi$ represents parameters governing the missingness process

**Key Implications**:

- **No Systematic Pattern:** The missingness is like flipping a fair
  coin for each data point—whether it’s missing or not is purely by
  chance.
- **Ignorable Missingness:** Under MCAR, the complete cases (rows with
  no missing data) are essentially a random sample of the full dataset.
  This means analyses using only complete cases aren’t systematically
  biased (though you may lose power due to reduced sample size).
- MCAR is the most restrictive and often unrealistic assumption in
  practice

### Missing at Random (MAR)

A variable $X$ satisfies the MAR condition when the probability of
missingness depends only on **observed data** (either $X_{obs}$ or other
fully observed variables), but not on the missing values themselves
($X_{mis}$). For example, Income is more likely to be missing for
younger people (Age is observed), but not based on the actual (missing)
Income values.

Formally:

$$
P(R = 1 \mid X_{obs}, X_{mis}, \phi) = P(R = 1 \mid X_{obs}, \phi)
$$

where:

- $R$ is the missingness indicator (1 = missing, 0 = observed)
- $X_{obs}$ represents observed values of $X$
- $X_{mis}$ represents missing values of $X$
- $\phi$ denotes parameters governing the missingness process

**Key Properties**:

- The missingness mechanism is *ignorable* for likelihood-based
  inference
- Valid inference can be obtained using:
  - Full information maximum likelihood (FIML)
  - Multiple imputation methods
  - Other modern missing data techniques

**Practical Example**: In a clinical study where missingness in
depression scores ($X$) depends on observed age groups but not on
unobserved depression levels, the data would be MAR. This allows
unbiased estimation if age is included in the analysis model.

### Missing Not at Random (MNAR)

A variable $X$ is MNAR (also called “non-ignorable missingness”) when
the probability of missingness depends on:

- The **unobserved values** of $X$ itself ($X_{mis}$), and/or
- **Unmeasured variables** related to both $X$ and the missingness
  process

In simpler terms, the missingness depends on the missing values
themselves. For example, people with higher Income are less likely to
report it, even after accounting for observed variables like Age.

The formal probability model is:

$$
P(R = 0 \mid X_{obs}, X_{mis}, \phi) = f(X_{mis}, \phi)
$$ where:

- $R = 0$ indicates missing values (consistent with Rubin’s notation)
- $X_{obs}$ = observed values of $X$
- $X_{mis}$ = missing values of $X$
- $\phi$ = parameters governing the missingness mechanism
- $f(\cdot)$ represents a functional relationship (often logistic in
  practice)

------------------------------------------------------------------------

**Key Characteristics:**

- **Non-ignorable**: The missingness mechanism must be explicitly
  modeled
- **Identifiability Challenges**: Requires untestable assumptions about
  $X_{mis}$
- **Analysis Approaches**:
  - Selection models (e.g., Heckman’s model)
  - Pattern mixture models
  - Shared parameter models
  - Sensitivity analyses

**Example Cases:**

- **Income Reporting**: Higher-income individuals may systematically
  refuse to report earnings
- **Clinical Trials**: Patients with worse symptoms may drop out more
  frequently
- **Educational Testing**: Students performing poorly may skip difficult
  questions

**Mathematical Implications:**

The joint distribution factors as:

$$
P(X, R \mid \theta, \phi) = P(X \mid \theta) \cdot P(R \mid X, \phi)
$$

requiring simultaneous estimation of both the data model ($\theta$) and
missingness model ($\phi$).

------------------------------------------------------------------------

## Little’s MCAR Test

Many statistical analyses require the missing completely at random
(MCAR) assumption, where missingness is independent of both observed and
unobserved data (Little, 1988). While maximum likelihood estimation
(MLE) only requires the weaker missing at random (MAR) assumption under
multivariate normality (Orchard, T. & Woodbury, M. A., 1972), verifying
MCAR remains crucial for complete-case analyses and certain modeling
approaches.

**Test Statistic**

Little’s test evaluates MCAR by comparing subgroup means across missing
data patterns. The test statistic is:

$$
d^2 = \sum_{j=1}^J n_j \left( \hat{\mu}_j - \hat{\mu}_j^{(ML)} \right)^T \hat{\Sigma}_j^{-1} \left( \hat{\mu}_j - \hat{\mu}_j^{(ML)} \right)
$$ where:

- $J$ = number of distinct missing data patterns
- $n_j$ = sample size for pattern $j$
- $\hat{\mu}_j$ = observed mean vector for pattern $j$
- $\hat{\mu}_j^{(ML)}$ = ML estimate of grand mean vector
- $\hat{\Sigma}_j$ = ML estimate of covariance matrix for pattern $j$

------------------------------------------------------------------------

**Distributional Properties**

Under the null hypothesis (MCAR holds):

- $d^2 \sim \chi^2(\text{df})$
- Degrees of freedom: $\text{df} = \sum_{j=1}^J k_j - k$
  - $k_j$ = number of observed variables in pattern $j$
  - $k$ = total number of variables

------------------------------------------------------------------------

**Interpretation**

- **Significant result** ($p < \alpha$): Evidence against MCAR
- **Non-significant result**: Fails to reject MCAR (but doesn’t prove
  it)

------------------------------------------------------------------------

**Practical Considerations**

- **Power**: Requires adequate sample size in each missingness pattern
- **Normality**: Assumes multivariate normal data
- **Implementation**: Available in most statistical software (e.g.,
  `BaylorEdPsych` in R, `PROC MI` in SAS)
- **Limitations**:
  - Cannot distinguish MAR from MNAR
  - May lack power with many variables or small samples

**Example Application**: When testing MCAR in a longitudinal study with
dropout, significant results would suggest dropout relates to measured
variables, violating MCAR but potentially satisfying MAR.

``` r
#' Little's MCAR Test with Robust Visualization
#'
#' Performs Little's test with comprehensive missing pattern analysis
#' and error-resistant plotting.
#'
#' @param x A numeric matrix or data frame with missing values
#' @param alpha Significance level (default: 0.05)
#' @param plot Logical for chi-square distribution plot (default: TRUE)
#' @param verbose Logical for detailed output (default: TRUE)
#' @param use_EM Logical for EM-based ML estimation (default: FALSE)
#' @param bartlett Logical for small-sample correction (default: TRUE)
#' @param max_patterns Maximum number of missing patterns to report (default: 5)
#'
#' @return A list with test results and missing pattern diagnostics
#' @export
# --- S3 Print Method for MCAR Test ---
print.mcar_test <- function(x, ...) {
  # Calculate effect size (χ²/df ratio)
  effect_size <- ifelse(x$df > 0, x$statistic / x$df, NA_real_)
  
  base_decision <- ifelse(grepl("Reject", x$decision),
                          "Reject MCAR",
                          "Fail to reject MCAR")
  
  # Decision incorporating effect size
  if (!is.na(effect_size)) {
    if (base_decision == "Reject MCAR" && effect_size >= 2) {
      decision_text <- "Strong evidence against MCAR (large effect)"
    } else if (base_decision == "Reject MCAR") {
      decision_text <- "Statistically significant deviation from MCAR"
    } else if (effect_size >= 2) {
      decision_text <- "Substantial effect despite non-significant p-value"
    } else if (effect_size >= 1.5) {
      decision_text <- "Moderate effect size - MCAR may not hold"
    } else {
      decision_text <- "No substantial evidence against MCAR"
    }
  } else {
    decision_text <- base_decision
  }
  
  cat("\nLittle's MCAR Test with Missing Pattern Analysis\n")
  cat(strrep("=", 69), "\n")
  cat(sprintf("%-25s %s\n", "Estimation method:", x$estimation_method))
  cat(sprintf("%-25s %s\n", "Small-sample correction:", x$correction))
  cat(strrep("-", 69), "\n")
  cat(sprintf("%-25s %.3f (df = %d)\n", "Test statistic:", x$statistic, x$df))
  cat(sprintf("%-25s %.4f\n", "P-value:", x$p.value))
  cat(sprintf("%-25s %s\n", "Decision:", decision_text))
  cat(strrep("-", 69), "\n")
  
  # Effect size
  if (!is.na(effect_size)) {
    cat(sprintf("%-25s %.3f\n", "Effect size (χ²/df):", effect_size))
  } else {
    cat("- Effect size undefined (df = 0)\n")
  }
  
  # Missing data diagnostics
  cat(strrep("-", 69), "\n")
  cat("Missing Data Diagnostics:\n")
  cat(sprintf(" - Total missing values: %d (%.1f%%)\n", 
              x$diagnostics$total_missing, x$diagnostics$pct_missing))
  cat(sprintf(" - Variable with most NAs: %s (%d missing)\n",
              x$diagnostics$worst_variable,
              sum(is.na(x$data[, x$diagnostics$worst_variable]))))
  
  cat("\nTop Missing Patterns:\n")
  for (i in seq_along(x$diagnostics$top_patterns)) {
    patt <- names(x$diagnostics$top_patterns)[i]
    vars <- if (patt == "") {
      "Complete cases"
    } else {
      colnames(x$data)[as.numeric(strsplit(patt, ",")[[1]])]
    }
    patt_desc <- if (length(vars) > 0) paste(vars, collapse = ", ") else "Complete cases"
    cat(sprintf("%2d. %-20s (n = %d)\n", i, patt_desc, x$diagnostics$top_patterns[i]))
  }
  cat(strrep("=", 69), "\n")
}

# --- Plotting Helper ---
.plot_mcar_test <- function(obj) {
  old_par <- par(mar = c(5, 5, 4, 2) + 0.1)
  on.exit(par(old_par))
  
  critical <- qchisq(1 - obj$alpha, obj$df)
  x_max <- max(critical, obj$statistic, qchisq(0.999, obj$df)) * 1.1
  x_vals <- seq(0, x_max, length.out = 500)
  y_vals <- dchisq(x_vals, obj$df)
  y_max <- max(y_vals) * 1.3
  
  plot(x_vals, y_vals, type = "n",
       xlab = bquote(chi[.(obj$df)]^2), 
       ylab = "Density",
       main = bquote("Little's MCAR Test ("*chi[.(obj$df)]^2*" Distribution)"),
       cex.lab = 1.2, cex.main = 1.3, ylim = c(0, y_max))
  
  lines(x_vals, y_vals, lwd = 2)
  
  # Shade fail-to-reject (green) and reject (red)
  x_accept <- seq(0, critical, length.out = 100)
  polygon(c(0, x_accept, critical), 
          c(0, dchisq(x_accept, obj$df), 0), 
          col = adjustcolor("lightgreen", alpha.f = 0.4), border = NA)
  
  x_reject <- seq(critical, x_max, length.out = 100)
  polygon(c(critical, x_reject, x_max), 
          c(0, dchisq(x_reject, obj$df), 0), 
          col = adjustcolor("red", alpha.f = 0.4), border = NA)
  
  # Lines
  abline(v = critical, col = "red", lty = 2, lwd = 2)
  abline(v = obj$statistic, col = "blue", lwd = 2)
  
  # Annotation
  text_y <- y_max * 0.65
  text_x <- min(obj$statistic, x_max * 0.9)
  text1 <- bquote(chi^2 == .(round(obj$statistic, 2)) ~ "," ~ p == .(round(obj$p.value, 4)))
  text2 <- paste0("Critical value = ", round(critical, 3), " (α=", obj$alpha, ")")
  text3 <- paste0("Decision: ", obj$decision)
  
  box_col <- ifelse(grepl("Reject", obj$decision), "lightpink", "lightgreen")
  rect(text_x - strwidth(text2) * 0.6, text_y - 0.05*y_max,
       text_x + strwidth(text2) * 0.6, text_y + 0.07*y_max,
       col = box_col, border = NA)
  
  text(text_x, text_y + 0.03*y_max, text1, col = "darkred", cex = 1, font = 2)
  text(text_x, text_y, text2, col = "darkblue", cex = 0.9, font = 2)
  text(text_x, text_y - 0.03*y_max, text3, col = "black", cex = 0.9, font = 2)
  
  legend("topright",
         legend = c("Fail-to-reject", "Reject region", "Test statistic", "Critical value"),
         fill = c(adjustcolor("lightgreen", alpha.f = 0.4),
                  adjustcolor("red", alpha.f = 0.4),
                  NA, NA),
         border = NA,
         col = c(NA, NA, "blue", "red"),
         lty = c(NA, NA, 1, 2), lwd = c(NA, NA, 2, 2),
         bty = "n", cex = 0.85)
}

# --- Main MCAR Test ---
MCAR_Test <- function(x, alpha = 0.05, plot = TRUE, verbose = TRUE,
                      use_EM = FALSE, bartlett = TRUE, max_patterns = 10) {
  
  # Validate and preprocess
  if (!is.matrix(x) && !is.data.frame(x)) stop("Input must be a matrix or data frame")
  x_df <- as.data.frame(x)
  x_df[] <- lapply(x_df, function(col) if(is.numeric(col)) col else as.numeric(as.factor(col)))
  x_df <- x_df[rowSums(!is.na(x_df)) > 0, , drop = FALSE]
  if (nrow(x_df) == 0) stop("No non-missing rows found")
  
  # Missingness patterns
  na_patterns <- is.na(x_df)
  pattern_strings <- apply(na_patterns, 1, function(r) paste(which(r), collapse = ","))
  pattern_counts <- table(pattern_strings)
  top_patterns <- head(sort(pattern_counts, decreasing = TRUE), max_patterns)
  unique_patterns <- unique(na_patterns, MARGIN = 1)
  n_patterns <- nrow(unique_patterns)
  
  # Estimation method
  if (use_EM && requireNamespace("norm", quietly = TRUE)) {
    s <- norm::prelim.norm(as.matrix(x_df))
    ml_est <- norm::em.norm(s, showits = FALSE)
    grand_means <- norm::getparam.norm(s, ml_est)$mu
    grand_cov <- norm::getparam.norm(s, ml_est)$sigma
    estimation_method <- "EM-based ML"
  } else {
    grand_means <- colMeans(x_df, na.rm = TRUE)
    grand_cov <- cov(x_df, use = "pairwise.complete.obs")
    estimation_method <- "Pairwise-complete"
  }
  
  # Test statistic
  d2_total <- 0
  sum_k <- 0
  for (i in seq_len(n_patterns)) {
    pattern <- unique_patterns[i, ]
    pattern_data <- x_df[apply(na_patterns, 1, function(r) all(r == pattern)), , drop = FALSE]
    observed_vars <- which(!pattern)
    n_j <- nrow(pattern_data)
    
    if (length(observed_vars) > 0 && n_j > 0) {
      pattern_means <- colMeans(pattern_data[, observed_vars, drop = FALSE], na.rm = TRUE)
      pattern_cov <- grand_cov[observed_vars, observed_vars, drop = FALSE]
      if (bartlett && n_j > 1) pattern_cov <- ((n_j - 1)/n_j) * pattern_cov
      inv_cov <- tryCatch(solve(pattern_cov), error = function(e) MASS::ginv(pattern_cov))
      mean_diff <- pattern_means - grand_means[observed_vars]
      d2_total <- d2_total + n_j * t(mean_diff) %*% inv_cov %*% mean_diff
      sum_k <- sum_k + length(observed_vars)
    }
  }
  
  df <- sum_k - ncol(x_df)
  p_value <- if (df > 0) pchisq(d2_total, df, lower.tail = FALSE) else NA_real_
  decision <- ifelse(!is.na(p_value) && p_value < alpha, "Reject MCAR", "Fail to reject MCAR")
  
  # Diagnostics
  missing_summary <- list(
    total_missing = sum(is.na(x_df)),
    pct_missing = mean(is.na(x_df)) * 100,
    worst_variable = names(which.max(colSums(is.na(x_df)))),
    top_patterns = top_patterns,
    pattern_matrix = unique_patterns
  )
  
  result <- structure(
    list(
      statistic = as.numeric(d2_total),
      df = df,
      p.value = p_value,
      alpha = alpha,
      decision = decision,
      missing_patterns = n_patterns,
      estimation_method = estimation_method,
      correction = ifelse(bartlett, "Bartlett", "None"),
      diagnostics = missing_summary,
      data = x_df
    ),
    class = "mcar_test"
  )
  
  if (plot && df > 0) .plot_mcar_test(result)
  if (verbose) print(result)
  
  invisible(result)
}

# Optional: Save to R file
dump(c("MCAR_Test", ".plot_mcar_test", "print.mcar_test"), file = "MCAR_Test.R")
```

------------------------------------------------------------------------

**Little’s MCAR Test Interpretation Guide**

- The visual output shows a **chi-square distribution** with key
  elements:
- **Degrees of freedom (df)** are shown in the title (e.g., *χ²₅* for
  df=5).

**Critical Lines Legend:**

| Line Style | Meaning |
|----|----|
| <span style="color:red; border-bottom:2px dashed red; display:inline-block; width:100px;"></span> | Critical value (default α = 0.05 threshold) |
| <span style="color:blue; border-bottom:2px solid blue; display:inline-block; width:100px;"></span> | Observed test statistic, χ² |

**Color-Coded Regions:**

| Region | Interpretation |
|----|----|
| <span style="background-color:#90EE90; display:inline-block; width:15px; height:15px;"></span> Fail-to-reject | Data may be MCAR if observed test statistic (<span style="color:blue; border-bottom:2px solid blue; display:inline-block; width:10px;"></span>) falls here |
| <span style="background-color:#FF9999; display:inline-block; width:15px; height:15px;"></span> Rejection | Data likely not MCAR if observed test statistic (<span style="color:blue; border-bottom:2px solid blue; display:inline-block; width:10px;"></span>) falls here |

------------------------------------------------------------------------

``` r
# Example usage
MCAR_Test(A, alpha = 0.05, plot = TRUE)
```

![](Analysis_of_Incomplete_Data_files/figure-gfm/unnamed-chunk-13-1.png)<!-- -->

    ## 
    ## Little's MCAR Test with Missing Pattern Analysis
    ## ===================================================================== 
    ## Estimation method:        Pairwise-complete
    ## Small-sample correction:  Bartlett
    ## --------------------------------------------------------------------- 
    ## Test statistic:           17.189 (df = 5)
    ## P-value:                  0.0042
    ## Decision:                 Strong evidence against MCAR (large effect)
    ## --------------------------------------------------------------------- 
    ## Effect size (χ²/df):    3.438
    ## --------------------------------------------------------------------- 
    ## Missing Data Diagnostics:
    ##  - Total missing values: 13 (21.7%)
    ##  - Variable with most NAs: Z (10 missing)
    ## 
    ## Top Missing Patterns:
    ##  1. Complete cases       (n = 9)
    ##  2. Z                    (n = 8)
    ##  3. Y, Z                 (n = 2)
    ##  4. Y                    (n = 1)
    ## =====================================================================

<div style="background-color: #f0f0f0; padding: 15px; border-radius: 5px; margin-bottom: 20px;">

The results of Little’s test for Missing Completely at Random (MCAR)
revealed statistically significant evidence against the MCAR assumption
(`χ²(5) = 17.189`, `p = .0042`). This significant finding, coupled with
a substantial effect size (`χ²/df = 3.44`), strongly indicates that the
missing data pattern deviates meaningfully from randomness. The nature
of the test cannot distinguish whether this non-random missingness
depends on observed variables (consistent with Missing at Random, MAR)
or unobserved variables (consistent with Missing Not at Random, MNAR),
but clearly demonstrates the data violate the MCAR assumption.

The dataset contains considerable missingness, with `21.7%` of values
missing overall (`13` out of `60` potential values). This exceeds the
`15%` threshold where missing data typically becomes problematic for
analysis. Examination of the missingness patterns reveals that variable
Z is the primary source of missing data, accounting for `77%` of all
missing values (`10` out of `13`). The most common missingness pattern
involves only Z being absent (occurring in `8` cases), followed by both
Y and Z missing (`2` cases). Notably, only `45%` of observations (`9`
out of `20`) represent complete cases with no missing values.

These findings collectively suggest that standard complete-case analysis
would be inappropriate and potentially biased. The concentration of
missingness in variable Z warrants particular investigation into
potential measurement or data collection issues specific to this
variable. Researchers should employ appropriate missing data techniques
such as multiple imputation or full information maximum likelihood
estimation that can properly account for this non-random missingness
pattern. The substantial effect size (`3.44`) reinforces that this is
not merely a statistically significant but trivial finding, but rather
indicates meaningful deviations from MCAR that could substantively
impact analysis results if not properly addressed.

</div>

------------------------------------------------------------------------

**Second Example:** (Little, R. J. A. & Rubin, D. B., 2002). Statistical
Analysis with Missing Data.

``` r
B1 <- matrix(c(7, 26, 6, 60, 78.5,
               1, 29, 15, 52, 74.3,
               11, 56, 8, 20, 104.3,
               11, 31, 8, 47, 87.6, 
               7, 52, 6, 33, 95.9,
               11, 55, 9, 22, 109.2,
               3, 71, 17, 6, 102.7,
               1, 31, 22, 44, 72.5,
               2, 54, 18, 22, 93.1,
               21, 47, 4, 26, 115.9,
               1, 40, 23, 34, 83.8,
               11, 66, 9, 12, 113.3,
               10, 68, 8, 12, 109.4), 
            13, 5, byrow = TRUE)

B1
```

    ##       [,1] [,2] [,3] [,4]  [,5]
    ##  [1,]    7   26    6   60  78.5
    ##  [2,]    1   29   15   52  74.3
    ##  [3,]   11   56    8   20 104.3
    ##  [4,]   11   31    8   47  87.6
    ##  [5,]    7   52    6   33  95.9
    ##  [6,]   11   55    9   22 109.2
    ##  [7,]    3   71   17    6 102.7
    ##  [8,]    1   31   22   44  72.5
    ##  [9,]    2   54   18   22  93.1
    ## [10,]   21   47    4   26 115.9
    ## [11,]    1   40   23   34  83.8
    ## [12,]   11   66    9   12 113.3
    ## [13,]   10   68    8   12 109.4

``` r
# save data
save("B1", file = "B1.Rdata")
```

``` r
B2 <- matrix(c(7, 26, 6, 60, 78.5,
               1, 29, 15, 52, 74.3,
               11, 56, 8, 20, 104.3,
               11, 31, 8, 47, 87.6, 
               7, 52, 6, 33, 95.9,
               11, 55, 9, 22, 109.2,
               3, 71, 17, NA, 102.7,
               1, 31, 22, NA, 72.5,
               2, 54, 18, NA, 93.1,
               NA, NA, 4, NA, 115.9,
               NA, NA, 23, NA, 83.8,
               NA, NA, 9, NA, 113.3,
               NA, NA, 8, NA, 109.4,
               NA, NA, NA, NA, NA), 
            14, 5, byrow = TRUE)

B2
```

    ##       [,1] [,2] [,3] [,4]  [,5]
    ##  [1,]    7   26    6   60  78.5
    ##  [2,]    1   29   15   52  74.3
    ##  [3,]   11   56    8   20 104.3
    ##  [4,]   11   31    8   47  87.6
    ##  [5,]    7   52    6   33  95.9
    ##  [6,]   11   55    9   22 109.2
    ##  [7,]    3   71   17   NA 102.7
    ##  [8,]    1   31   22   NA  72.5
    ##  [9,]    2   54   18   NA  93.1
    ## [10,]   NA   NA    4   NA 115.9
    ## [11,]   NA   NA   23   NA  83.8
    ## [12,]   NA   NA    9   NA 113.3
    ## [13,]   NA   NA    8   NA 109.4
    ## [14,]   NA   NA   NA   NA    NA

``` r
# save data
save("B2", file = "B2.Rdata")
```

------------------------------------------------------------------------

**Remove trivial cases that have no observed values**

The trivial patern with all variables missing ommited from consideration
because it contributes nothing to the observed-data likelihood and would
only slow the convergence of EM by increasing the fractions of missing
information

``` r
B3 <- data.matrix(B2[apply(B2, 1, function(x){!all(is.na(x))}),]); B3
```

    ##       [,1] [,2] [,3] [,4]  [,5]
    ##  [1,]    7   26    6   60  78.5
    ##  [2,]    1   29   15   52  74.3
    ##  [3,]   11   56    8   20 104.3
    ##  [4,]   11   31    8   47  87.6
    ##  [5,]    7   52    6   33  95.9
    ##  [6,]   11   55    9   22 109.2
    ##  [7,]    3   71   17   NA 102.7
    ##  [8,]    1   31   22   NA  72.5
    ##  [9,]    2   54   18   NA  93.1
    ## [10,]   NA   NA    4   NA 115.9
    ## [11,]   NA   NA   23   NA  83.8
    ## [12,]   NA   NA    9   NA 113.3
    ## [13,]   NA   NA    8   NA 109.4

This correctly removes the completely empty row 14.

------------------------------------------------------------------------

**Listwise deletion**

Omit cases with any missing values

``` r
B4 <- B2[apply(B2, 1, function(x)!any(is.na(x))), , drop = FALSE]; B4
```

    ##      [,1] [,2] [,3] [,4]  [,5]
    ## [1,]    7   26    6   60  78.5
    ## [2,]    1   29   15   52  74.3
    ## [3,]   11   56    8   20 104.3
    ## [4,]   11   31    8   47  87.6
    ## [5,]    7   52    6   33  95.9
    ## [6,]   11   55    9   22 109.2

This creates a complete-case dataset (only rows with no missing values),
leaving just 6 complete cases.

``` r
MCAR_Test(B2[ , 1:4], plot = TRUE)
```

![](Analysis_of_Incomplete_Data_files/figure-gfm/unnamed-chunk-18-1.png)<!-- -->

    ## 
    ## Little's MCAR Test with Missing Pattern Analysis
    ## ===================================================================== 
    ## Estimation method:        Pairwise-complete
    ## Small-sample correction:  Bartlett
    ## --------------------------------------------------------------------- 
    ## Test statistic:           8.672 (df = 4)
    ## P-value:                  0.0698
    ## Decision:                 Substantial effect despite non-significant p-value
    ## --------------------------------------------------------------------- 
    ## Effect size (χ²/df):    2.168
    ## --------------------------------------------------------------------- 
    ## Missing Data Diagnostics:
    ##  - Total missing values: 15 (28.8%)
    ##  - Variable with most NAs: V4 (7 missing)
    ## 
    ## Top Missing Patterns:
    ##  1. Complete cases       (n = 6)
    ##  2. V1, V2, V4           (n = 4)
    ##  3. V4                   (n = 3)
    ## =====================================================================

<div style="background-color: #f0f0f0; padding: 15px; border-radius: 5px; margin-bottom: 20px;">

The results (`χ²(4) = 8.672`, `p = 0.0698`) show borderline
non-significance at `α = 0.05`, technically failing to reject the MCAR
hypothesis. However, the substantial effect size (`χ²/df = 2.168`)
suggests meaningful deviation from completely random missingness
patterns. This apparent contradiction likely reflects limited
statistical power rather than true MCAR compliance, particularly given
the considerable proportion of missing data (`28.8%` overall, with
variable V4 accounting for nearly half of all missing values).

The missingness pattern analysis reveals potentially systematic
behavior, with `40%` of missing cases showing concurrent absence of V1,
V2 and V4 values. While the p-value doesn’t reach conventional
significance thresholds, the combination of substantial effect size and
these observable patterns strongly suggests the missingness mechanism
should be treated as Missing at Random (MAR) rather than MCAR for
analytical purposes.

</div>

In practice, these results warrant using multiple imputation or other
appropriate missing data methods rather than complete-case analysis. The
concentration of missingness in V4 particularly merits investigation
into possible data collection or measurement issues. Researchers should
document this borderline MCAR test outcome and justify their chosen
approach for handling missing data in light of both the statistical
results and the observable patterns of missingness.

## Single Imputation Techniques

Single imputation refers to methods that replace missing values with
**one** estimated value per missing observation. These techniques create
a single complete dataset by filling in missing values.

### Mean Imputation: Properties and Limitations

Mean imputation replaces missing values (`NA`) with the arithmetic mean
of observed values for each variable.

**Effects on Data Structure**

**Preserved Properties**

- Maintains the sample mean of each variable  
- Retains the overall sample size

**Distortions Introduced**

- Variance and Covariance:
  - Artificially reduces variable variances (deflates dispersion)  
  - Systematically underestimates covariances between variables  
  - Biases correlation coefficients toward zero  
- Distributional Shape:
  - Creates unnatural spikes at mean values  
  - Flattens the overall distribution (reduced kurtosis)

**Mathematical Consequences**

For a variable *X* with missing values:

- *E*\[*X*\] remains unchanged  
- *Var*(*X*) becomes (n<sub>obs</sub>/n<sub>total</sub>) × original
  *Var*(*X*)  
- *Cov*(*X*,*Y*) becomes (n<sub>obs</sub>/n<sub>total</sub>) × original
  *Cov*(*X*,*Y*)

**When Justified**

- Preliminary exploratory analysis only  
- When `< 3%` of values are missing completely at random (MCAR)  
- When only means (not relationships) are of interest

``` r
#' Mean Imputation for Missing Data
#' 
#' Replaces missing values with variable means
#' 
#' @param Y A matrix or data frame with missing values (NA)
#' @return A completed matrix/data frame with same dimensions as input
#' @examples
#' data <- data.frame(x = c(1, 2, NA), y = c(NA, 5, 6))
#' mean_imputation(data)
mean_imputation <- function(Y) {
  # Convert to data frame if not already
  Y <- as.data.frame(Y)
  
  # Perform mean imputation
  imputed <- Y
  for(col in colnames(Y)) {
    imputed[[col]][is.na(Y[[col]])] <- mean(Y[[col]], na.rm = TRUE)
  }
  
  # Return same type as input
  if (is.matrix(Y)) {
    return(as.matrix(imputed))
  }
  return(imputed)
}

# Save function to file for reuse
dump("mean_imputation", file = "mean_imputation.R")
```

``` r
# Example usage:

# Apply mean imputation
B2_imputed <- mean_imputation(B2)
round(B2_imputed, 2)
```

    ##    V1 V2    V3 V4     V5
    ## 1   7 26  6.00 60  78.50
    ## 2   1 29 15.00 52  74.30
    ## 3  11 56  8.00 20 104.30
    ## 4  11 31  8.00 47  87.60
    ## 5   7 52  6.00 33  95.90
    ## 6  11 55  9.00 22 109.20
    ## 7   3 71 17.00 39 102.70
    ## 8   1 31 22.00 39  72.50
    ## 9   2 54 18.00 39  93.10
    ## 10  6 45  4.00 39 115.90
    ## 11  6 45 23.00 39  83.80
    ## 12  6 45  9.00 39 113.30
    ## 13  6 45  8.00 39 109.40
    ## 14  6 45 11.77 39  95.42

------------------------------------------------------------------------

### Random Hot-deck Imputation from the Sample of Respondents Using Bootstrapping

Hot-deck imputation addresses missing data by replacing each missing
value with an observed response from a demographically or statistically
similar unit in the dataset (Andridge, R. R. & Little, R. J. A., 2010).
While this method sees widespread application across survey research,
its theoretical foundations remain less developed compared to
alternative imputation approaches.

#### Approach 1: Random sampling from respondents

``` r
#' Hot-Deck Imputation Methods
#' 
#' Implementation of two hot-deck imputation approaches:
#' 1. Random sampling from observed values
#' 2. Sampling from estimated normal distribution
#' 
#' @references Andridge, R. R., & Little, R. J. (2010). A review of hot deck imputation for survey non-response.
#' International Statistical Review, 78(1), 40-64.

# Approach 1: Random sampling from respondents

#' Random Hot-deck Imputation
#' 
#' Replaces missing values with random draws from observed cases
#' 
#' @param x A matrix or data frame with missing values
#' @return A completed matrix of same dimensions
#' @examples 
#' data <- matrix(c(1,2,NA,4,NA,6), ncol=2)
#' hot_deck_random(data)
hot_deck_random <- function(x) {
  # Input validation
  if (!is.matrix(x) && !is.data.frame(x)) {
    stop("Input must be matrix or data frame")
  }
  
  imputed <- as.matrix(x)
  
  for (i in 1:ncol(x)) {
    missing <- is.na(x[, i])
    x_obs <- na.omit(x[, i])
    imputed[missing, i] <- sample(x_obs, sum(missing), replace = TRUE)
  }
  
  return(imputed)
}

# Save function to file for reuse
dump("hot_deck_random", file = "hot_deck_random.R")
```

------------------------------------------------------------------------

#### Approach 2: Predictive distribution sampling

``` r
# Approach 2: Predictive distribution sampling

#' Normal Distribution Hot-deck Imputation
#' 
#' Replaces missing values with draws from estimated normal distribution
#' 
#' @param x A matrix or data frame with missing values
#' @param n_samples Number of samples for distribution estimation (default=1000)
#' @return A completed matrix of same dimensions
#' @examples 
#' data <- matrix(c(1,2,NA,4,NA,6), ncol=2)
#' hot_deck_normal(data)
hot_deck_normal <- function(x, n_samples = 1000) {
  # Input validation
  if (!is.matrix(x) && !is.data.frame(x)) {
    stop("Input must be matrix or data frame")
  }
  
  imputed <- as.matrix(x)
  
  for (i in 1:ncol(x)) {
    missing <- is.na(x[, i])
    if (sum(missing) > 0) {
      x_obs <- na.omit(x[, i])
      dist <- rnorm(n_samples, 
                   mean = mean(x_obs),
                   sd = sd(x_obs))
      imputed[missing, i] <- sample(dist, sum(missing), replace = TRUE)
    }
  }
  
  return(imputed)
}

# Save function to file for reuse
dump("hot_deck_normal", file = "hot_deck_normal.R")
```

``` r
# Example usage

# Create sample data with missing values
set.seed(123)

# Apply both methods
imputed_random <- hot_deck_random(B2)
imputed_normal <- hot_deck_normal(B2)

# Compare results
list(
  original = B2,
  random_imputation = imputed_random,
  normal_imputation = round(imputed_normal, 1)
)
```

    ## $original
    ##       [,1] [,2] [,3] [,4]  [,5]
    ##  [1,]    7   26    6   60  78.5
    ##  [2,]    1   29   15   52  74.3
    ##  [3,]   11   56    8   20 104.3
    ##  [4,]   11   31    8   47  87.6
    ##  [5,]    7   52    6   33  95.9
    ##  [6,]   11   55    9   22 109.2
    ##  [7,]    3   71   17   NA 102.7
    ##  [8,]    1   31   22   NA  72.5
    ##  [9,]    2   54   18   NA  93.1
    ## [10,]   NA   NA    4   NA 115.9
    ## [11,]   NA   NA   23   NA  83.8
    ## [12,]   NA   NA    9   NA 113.3
    ## [13,]   NA   NA    8   NA 109.4
    ## [14,]   NA   NA   NA   NA    NA
    ## 
    ## $random_imputation
    ##       [,1] [,2] [,3] [,4]  [,5]
    ##  [1,]    7   26    6   60  78.5
    ##  [2,]    1   29   15   52  74.3
    ##  [3,]   11   56    8   20 104.3
    ##  [4,]   11   31    8   47  87.6
    ##  [5,]    7   52    6   33  95.9
    ##  [6,]   11   55    9   22 109.2
    ##  [7,]    3   71   17   60 102.7
    ##  [8,]    1   31   22   47  72.5
    ##  [9,]    2   54   18   60  93.1
    ## [10,]   11   31    4   60 115.9
    ## [11,]   11   55   23   33  83.8
    ## [12,]    1   54    9   20 113.3
    ## [13,]   11   52    8   52 109.4
    ## [14,]    7   56   23   52  93.1
    ## 
    ## $normal_imputation
    ##       [,1] [,2] [,3] [,4]  [,5]
    ##  [1,]  7.0 26.0  6.0 60.0  78.5
    ##  [2,]  1.0 29.0 15.0 52.0  74.3
    ##  [3,] 11.0 56.0  8.0 20.0 104.3
    ##  [4,] 11.0 31.0  8.0 47.0  87.6
    ##  [5,]  7.0 52.0  6.0 33.0  95.9
    ##  [6,] 11.0 55.0  9.0 22.0 109.2
    ##  [7,]  3.0 71.0 17.0 29.7 102.7
    ##  [8,]  1.0 31.0 22.0 46.7  72.5
    ##  [9,]  2.0 54.0 18.0 49.4  93.1
    ## [10,]  7.2 57.5  4.0 28.5 115.9
    ## [11,]  4.8 46.7 23.0 63.4  83.8
    ## [12,] -3.1 36.2  9.0 47.2 113.3
    ## [13,]  1.2 50.7  8.0 24.9 109.4
    ## [14,]  5.9 15.3 15.2 22.1  88.5

``` r
#' Compare Descriptive Statistics Before/After Imputation
#'
#' @param original Original data with NAs (matrix/data.frame)
#' @param imputed Imputed dataset
#' @return Data frame comparing statistics
compare_stats <- function(original, imputed) {
  # Ensure input is properly formatted
  original <- as.matrix(original)
  imputed <- as.matrix(imputed)
  
  # Create default column names if none exist
  if(is.null(colnames(original))) {
    colnames(original) <- paste0("V", 1:ncol(original))
  }
  
  # Calculate statistics
  stats <- data.frame(
    Variable = colnames(original),
    Original_Mean = apply(original, 2, mean, na.rm = TRUE),
    Imputed_Mean = apply(imputed, 2, mean, na.rm = TRUE),
    Original_SD = apply(original, 2, sd, na.rm = TRUE),
    Imputed_SD = apply(imputed, 2, sd, na.rm = TRUE),
    Original_Median = apply(original, 2, median, na.rm = TRUE),
    Imputed_Median = apply(imputed, 2, median, na.rm = TRUE),
    N_Missing = colSums(is.na(original)),
    row.names = NULL
  )
  
  stats$Mean_Diff <- stats$Imputed_Mean - stats$Original_Mean
  stats$SD_Diff <- stats$Imputed_SD - stats$Original_SD
  
  return(stats)
}

# Save function to file for reuse
dump("compare_stats", file = "compare_stats.R")
```

``` r
library(knitr)

# --- Apply Imputation ---
imputed_random <- hot_deck_random(B2)
imputed_normal <- hot_deck_normal(B2)

# --- Compare Statistics ---
random_stats <- compare_stats(B2, imputed_random)
normal_stats <- compare_stats(B2, imputed_normal)

# --- Round numeric columns while keeping variable names ---
round_stats <- function(df, digits = 3) {
  cbind(
    Variable = df$Variable,
    round(df[ , sapply(df, is.numeric)], digits)
  )
}

random_stats_rounded <- round_stats(random_stats, 3)
normal_stats_rounded <- round_stats(normal_stats, 3)

# --- Function to transpose stats table ---
transpose_table <- function(df) {
  vars <- df[, 1]         # First column (Variable names)
  nums <- t(df[, -1])     # Transpose numeric columns
  colnames(nums) <- vars  # Set variables as column names
  nums
}

# --- Print nicely with knitr::kable ---
kable(
  transpose_table(random_stats_rounded),
  caption = "Random Hot-Deck Imputation Results (Transposed)",
  digits = 3
)
```

|                 |     V1 |     V2 |     V3 |     V4 |     V5 |
|:----------------|-------:|-------:|-------:|-------:|-------:|
| Original_Mean   |  6.000 | 45.000 | 11.769 | 39.000 | 95.423 |
| Imputed_Mean    |  5.643 | 44.071 | 11.500 | 36.214 | 93.914 |
| Original_SD     |  4.359 | 15.953 |  6.405 | 16.492 | 15.044 |
| Imputed_SD      |  4.601 | 16.671 |  6.236 | 15.141 | 15.517 |
| Original_Median |  7.000 | 52.000 |  9.000 | 40.000 | 95.900 |
| Imputed_Median  |  5.000 | 41.500 |  8.500 | 33.000 | 94.500 |
| N_Missing       |  5.000 |  5.000 |  1.000 |  8.000 |  1.000 |
| Mean_Diff       | -0.357 | -0.929 | -0.269 | -2.786 | -1.509 |
| SD_Diff         |  0.242 |  0.718 | -0.169 | -1.351 |  0.473 |

Random Hot-Deck Imputation Results (Transposed)

``` r
kable(
  transpose_table(normal_stats_rounded),
  caption = "Normal Distribution Imputation Results (Transposed)",
  digits = 3
)
```

|                 |     V1 |     V2 |     V3 |     V4 |     V5 |
|:----------------|-------:|-------:|-------:|-------:|-------:|
| Original_Mean   |  6.000 | 45.000 | 11.769 | 39.000 | 95.423 |
| Imputed_Mean    |  5.420 | 42.315 | 11.803 | 39.510 | 95.485 |
| Original_SD     |  4.359 | 15.953 |  6.405 | 16.492 | 15.044 |
| Imputed_SD      |  3.921 | 14.529 |  6.155 | 16.051 | 14.455 |
| Original_Median |  7.000 | 52.000 |  9.000 | 40.000 | 95.900 |
| Imputed_Median  |  5.240 | 43.251 |  9.000 | 47.047 | 96.093 |
| N_Missing       |  5.000 |  5.000 |  1.000 |  8.000 |  1.000 |
| Mean_Diff       | -0.580 | -2.685 |  0.034 |  0.510 |  0.062 |
| SD_Diff         | -0.438 | -1.424 | -0.250 | -0.441 | -0.588 |

Normal Distribution Imputation Results (Transposed)

``` r
# --- Visual Comparison ---
par(mfrow = c(2, 2))
for (i in 1:ncol(B2)) {
  boxplot(
    list(
      Original = B2[, i],
      Random_Imputation = imputed_random[, i],
      Normal_Imputation = imputed_normal[, i]
    ),
    main = colnames(B2)[i],
    col = c("lightblue", "lightgreen", "lightpink")
  )
}
```

![](Analysis_of_Incomplete_Data_files/figure-gfm/unnamed-chunk-25-1.png)<!-- -->![](Analysis_of_Incomplete_Data_files/figure-gfm/unnamed-chunk-25-2.png)<!-- -->

------------------------------------------------------------------------

Boxplot Components to Examine

- Central Tendency (Median Line)
  - The horizontal line in each box shows the median
  - Compare positions across Original, Random, and Normal methods
    - Similar median lines → Central tendency preserved
    - Raised/lowered medians → Potential bias introduced
- Spread (Box & Whiskers)
  - Box shows IQR (25th-75th percentile)
    - Matching box heights → Variability maintained
    - Shrunk boxes → Variance underestimated
  - Whiskers show range (excluding outliers)
    - Equal whisker lengths → Tails unaffected by imputation
  - Dots indicate outliers
    - Missing outliers → Extreme values smoothed out
- Distribution Shape
  - Box symmetry indicates skewness
  - Whisker length shows tail behavior

``` r
#' Regression Imputation for Missing Values in a Specified Column
#'
#' @param data A data frame or matrix with at least two columns
#' @param target The column name or index to impute (default is last column)
#' @param method Regression method ("lm" or "glm")
#' @param family For GLM (e.g., "binomial")
#' @param return_imputed_only Logical - return only imputed values or full dataset?
#' @param original_data (Optional) Original data matrix or data frame for computing RMSE
#' @return Either the full imputed data frame (or vector if return_imputed_only = TRUE), invisibly prints RMSE if original_data is supplied
#' @examples
#' imputed_data <- regression_imputation(B2, target = 4, original_data = B1)
regression_imputation <- function(data, target = NULL, method = "lm", family = NULL, 
                                  return_imputed_only = FALSE, original_data = NULL) {
  if (is.matrix(data)) data <- as.data.frame(data)
  if (ncol(data) < 2) stop("Data must contain at least two columns for regression.")
  if (is.null(colnames(data))) colnames(data) <- paste0("V", seq_len(ncol(data)))
  if (!is.null(original_data) && is.matrix(original_data)) original_data <- as.data.frame(original_data)
  if (!is.null(original_data) && is.null(colnames(original_data))) colnames(original_data) <- paste0("V", seq_len(ncol(original_data)))

  # Identify target column
  if (is.null(target)) {
    target_col <- colnames(data)[ncol(data)]
  } else if (is.numeric(target)) {
    if (target < 1 || target > ncol(data)) stop("Target column index out of bounds.")
    target_col <- colnames(data)[target]
  } else if (is.character(target)) {
    if (!target %in% colnames(data)) stop("Target column not found in data.")
    target_col <- target
  } else {
    stop("Invalid 'target' value.")
  }

  if (!any(is.na(data[[target_col]]))) {
    warning("No missing values found in the target column.")
    return(if (return_imputed_only) numeric(0) else data)
  }

  imputed_values <- rep(NA, sum(is.na(data[[target_col]])))
  missing_rows <- which(is.na(data[[target_col]]))
  valid_rows <- integer(0)

  for (i in seq_along(missing_rows)) {
    row_idx <- missing_rows[i]
    row_data <- data[row_idx, , drop = FALSE]

    predictors <- setdiff(colnames(data), target_col)
    available_predictors <- predictors[!is.na(row_data[predictors])]

    if (length(available_predictors) == 0) next

    formula <- as.formula(paste(target_col, "~", paste(available_predictors, collapse = " + ")))
    subset_complete <- complete.cases(data[, c(available_predictors, target_col)])

    if (sum(subset_complete) < 2) next

    model_data <- data[subset_complete, ]
    model <- switch(method,
                    "lm" = lm(formula, data = model_data),
                    "glm" = {
                      if (is.null(family)) stop("Specify 'family' for GLM.")
                      glm(formula, data = model_data, family = family)
                    },
                    stop("Unsupported method: use 'lm' or 'glm'")
    )

    prediction <- predict(model, newdata = row_data[, available_predictors, drop = FALSE])
    imputed_values[i] <- prediction
    data[row_idx, target_col] <- prediction
    valid_rows <- c(valid_rows, row_idx)
  }

  if (return_imputed_only) {
    return(imputed_values)
  } else {
    return(data)
  }
}

# Save function to file for reuse
dump("regression_imputation", file = "regression_imputation.R")
```

``` r
B1 # for comparison
```

    ##       [,1] [,2] [,3] [,4]  [,5]
    ##  [1,]    7   26    6   60  78.5
    ##  [2,]    1   29   15   52  74.3
    ##  [3,]   11   56    8   20 104.3
    ##  [4,]   11   31    8   47  87.6
    ##  [5,]    7   52    6   33  95.9
    ##  [6,]   11   55    9   22 109.2
    ##  [7,]    3   71   17    6 102.7
    ##  [8,]    1   31   22   44  72.5
    ##  [9,]    2   54   18   22  93.1
    ## [10,]   21   47    4   26 115.9
    ## [11,]    1   40   23   34  83.8
    ## [12,]   11   66    9   12 113.3
    ## [13,]   10   68    8   12 109.4

``` r
(imputed <- regression_imputation(B2, target = 4))
```

    ##    V1 V2 V3         V4    V5
    ## 1   7 26  6 60.0000000  78.5
    ## 2   1 29 15 52.0000000  74.3
    ## 3  11 56  8 20.0000000 104.3
    ## 4  11 31  8 47.0000000  87.6
    ## 5   7 52  6 33.0000000  95.9
    ## 6  11 55  9 22.0000000 109.2
    ## 7   3 71 17  0.8798104 102.7
    ## 8   1 31 22 37.9079879  72.5
    ## 9   2 54 18 19.9047579  93.1
    ## 10 NA NA  4 14.4537015 115.9
    ## 11 NA NA 23 20.8310570  83.8
    ## 12 NA NA  9  8.1888654 113.3
    ## 13 NA NA  8 15.4459775 109.4
    ## 14 NA NA NA         NA    NA

------------------------------------------------------------------------

**Root Mean Square Error (RMSE)**

*RMSE* quantifies how far the imputed values deviate from the actual
(true) values.  
It is expressed in the same units as the target variable (e.g., dollars,
test scores, etc.).  
A *lower RMSE* indicates more accurate imputation.

- **RMSE** quantifies imputation error in absolute terms.
- **% of Range** shows how big the error is compared to the data spread.
- **% of SD** shows whether the imputation error is within typical
  variability.

**Interpreting RMSE**

*1. As a Percentage of the Target Range*

To assess the magnitude of the error relative to the overall spread of
the target variable:

$$
\text{Percentage Error} = \frac{\text{RMSE}}{\text{Range}} \times 100\%
$$

- A lower percentage (e.g., under 10%) indicates the imputed values are
  relatively close to the true range.
- A higher percentage (e.g., over 20%) suggests more substantial
  deviation.

*2. In Relation to the Standard Deviation (SD)*

- If RMSE is **less than 10–20% of the standard deviation**, the
  imputation is generally considered **accurate**.
- If RMSE is **close to or exceeds the SD**, the imputation error is as
  large as the natural variability in the data — a sign of **poor
  imputation quality**.

``` r
# Step 1: Identify rows with missing target values
missing_rows <- which(is.na(B2[, 4]))

# Step 2: Filter rows where imputation succeeded
valid_rows <- missing_rows[!is.na(imputed[missing_rows, 4])]

# Step 3: Extract true and imputed values for valid rows only
true_values <- B1[valid_rows, 4]
imputed_values <- imputed[valid_rows, 4]

# Step 4: Compute RMSE
rmse <- sqrt(mean((true_values - imputed_values)^2))

# Step 5: Calculate range of the true target values (column 4)
range_val <- max(B1[, 4], na.rm = TRUE) - min(B1[, 4], na.rm = TRUE)

# Step 6: RMSE Comparisons
percent_error_range <- (rmse / range_val) * 100
sd_true <- sd(B1[valid_rows, 4])
percent_error_sd <- (rmse / sd_true) * 100

# Output results
cat(sprintf("RMSE: %.4f\n", rmse))
```

    ## RMSE: 7.5674

``` r
cat(sprintf("RMSE as percentage of target range (%.2f): %.2f%%\n", range_val, percent_error_range))
```

    ## RMSE as percentage of target range (54.00): 14.01%

``` r
cat(sprintf("RMSE as percentage of SD (%.4f): %.2f%%\n", sd_true, percent_error_sd))
```

    ## RMSE as percentage of SD (13.5365): 55.90%

``` r
# Report skipped rows
skipped_rows <- missing_rows[is.na(imputed[missing_rows, 4])]
cat("Imputation skipped for rows:", if(length(skipped_rows) > 0) paste(skipped_rows, collapse = " ") else "None", "\n")
```

    ## Imputation skipped for rows: 14

------------------------------------------------------------------------

**Imputation Error Summary:**

- **RMSE:** `7.57`  
  The average difference between imputed and true values is about 7.57
  units.

- **Target Range:** `54.00`  
  The RMSE corresponds to approximately `14.0%` of the total range of
  the target variable, indicating a moderate imputation error relative
  to the full spread of the data.

- **Standard Deviation of True Values:** `13.54`  
  The RMSE is about `56%` of the standard deviation, meaning the
  imputation error is a bit more than half the natural variability in
  the true data.

- **Imputation skipped for rows:** `14`  
  Some rows could not be imputed due to insufficient predictor
  information.

**Interpretation**

The imputation performs reasonably well, capturing much of the data’s
underlying structure, but there remains room for improvement. Consider
adding more predictors or applying advanced imputation methods to reduce
error further.

``` r
library(ggplot2)

B2 <- as.data.frame(B2)

# Step 1: Mean (for comparison) and regression imputations
B2_mean <- B2
B2_mean$V4[is.na(B2_mean$V4)] <- mean(B2_mean$V4, na.rm = TRUE)
B2_reg <- regression_imputation(B2, target = "V4", method = "lm")

# Step 2: Combine data into long format for ggplot
plot_df <- rbind(
  data.frame(V4 = B1[,4], method = "Original (without NAs)"),
  data.frame(V4 = B2_mean$V4, method = "Mean Imputed"),
  data.frame(V4 = B2_reg$V4, method = "Regression Imputed")
)

# Step 3: Plot density comparison
ggplot(plot_df, aes(x = V4, color = method)) +
  geom_density(na.rm = TRUE, size = 1.2) +
  labs(
    title = "Comparison of Imputation Methods for Column V4",
    x = "V4 Values",
    y = "Density",
    color = "Method"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")
```

![](Analysis_of_Incomplete_Data_files/figure-gfm/unnamed-chunk-29-1.png)<!-- -->

The plot compares the distributions side-by-side to see how imputation
changes data shape.

------------------------------------------------------------------------

### Estimating Parameters by Bootstrapping

Implements hot deck imputation to estimate unbiased parameters from
incomplete data using stochastic resampling.

**Key Features**

**Preserves**:

- Original distribution shape
- Natural variance-covariance structure
- Variable relationships

**Statistical Estimation**

| Output | Formula | Interpretation |
|----|----|----|
| Mean | $\bar{x} = \frac{1}{m}\sum_{j=1}^m \bar{x}_j$ | Average of imputed means |
| SD | $\sqrt{\frac{1}{m}\sum_{j=1}^m s_j^2}$ | Pooled standard deviation |

Where $m$ = number of iterations (default=1000)

**Missing Data Handling**

**Mechanism Support**:

- MCAR (Missing Completely at Random)
- MAR (Missing at Random)
- MNAR (Requires caution)

**Technical Notes**

- Each iteration performs independent sampling
- Final estimates are averages across all imputations -️ Progress bar
  shows real-time execution status

**Core algorithm pseudocode**

for each iteration: for each variable: 1. Identify missing cases 2.
Sample from observed values (with replacement) 3. Impute missing values
Calculate statistics on completed dataset Average results across all
iterations

``` r
#' Hot Deck Imputation Parameter Estimation
#'
#' Estimates means and standard deviations through multiple hot deck imputations.
#' This resampling approach handles missing data by randomly sampling from observed values,
#' preserving the original distributional properties of the data.
#'
#' @param x A numeric matrix or data frame containing missing values (NA)
#' @param iterations Number of imputation replicates (default: 1000)
#' @return A matrix with two rows (mean, sd) and columns matching input variables,
#'         showing the averaged parameters across all imputations
#'
#' @examples
#' # Create dataset with missing values
#' set.seed(123)
#' dat <- data.frame(
#'   age = c(25, 30, NA, 40, NA, 50),
#'   income = c(50, NA, 75, NA, 100, 120)
#' )
#' 
#' # Estimate parameters with 200 imputations
#' hot_deck_parameters(dat, iterations = 200)
#'
#' @export
#' @importFrom stats sd
hot_deck_parameters <- function(x, iterations = 1000) {
  
  # --- Input Validation ---
  # Ensure input is either matrix or data frame
  if (!is.matrix(x) && !is.data.frame(x)) {
    stop("Input must be a matrix or data frame")
  }
  
  # Check for completely missing columns
  if (any(apply(x, 2, function(col) all(is.na(col))))) {
    warning("Some variables contain only missing values - results may be unreliable")
  }
  
  # Convert to matrix for consistent handling
  x <- as.matrix(x)
  n_vars <- ncol(x)
  
  # --- Initialize Storage ---
  # Matrices to store results from each iteration
  standard_deviations <- matrix(NA, nrow = iterations, ncol = n_vars)
  means <- matrix(NA, nrow = iterations, ncol = n_vars)
  
  # --- Imputation Process ---
  
  for (j in 1:iterations) {
    imputed <- x  # Create fresh copy for each iteration
    
    # --- Variable-wise Imputation ---
    for (i in 1:n_vars) {
      missing <- is.na(x[, i])  # Identify missing cases
      
      if (any(missing)) {
        x_obs <- x[!missing, i]  # Extract observed values
        n_missing <- sum(missing)
        
        # Hot deck imputation by random sampling
        imputed[missing, i] <- sample(
          x_obs, 
          size = n_missing, 
          replace = TRUE  # Allows resampling of same value
        )
      }
    }
    
    # --- Calculate Statistics ---
    means[j, ] <- colMeans(imputed)  # Column means
    standard_deviations[j, ] <- apply(imputed, 2, sd)  # Column SDs
  }

  
  # --- Aggregate Results ---
  # Average across all iterations
  parameters <- rbind(
    mean = colMeans(means),
    sd = colMeans(standard_deviations)
  )
  
  # Preserve original column names
  colnames(parameters) <- colnames(x)
  
  return(parameters)
}

# Save function to file for reuse
dump("hot_deck_parameters", file = "hot_deck_parameters.R")
```

``` r
hot_deck_parameters(B2, 1e3)
```

    ##            V1       V2        V3       V4       V5
    ## mean 5.993286 45.15164 11.781000 38.97636 95.46047
    ## sd   4.212390 15.37272  6.370978 15.22875 14.96338

------------------------------------------------------------------------

## Multiple Imputation Techniques

Rubin (Rubin, 1987) developed a framework for combining results from $m$
imputed datasets. For correlation analysis between variables $X$ and $Y$

To combine results from $m$ imputed datasets, we proceed through these
steps:

1.  **Compute Individual Estimates**  
    For each imputed dataset $k = 1,...,m$:
    - Calculate the Pearson correlation $r_{XY}^{(k)}$ between $X$ and
      $Y$
    - Compute its associated standard error $SE_{XY}^{(k)}$
2.  **Pool the Correlation Estimates**  
    The overall correlation estimate is the arithmetic mean:

$$ 
\displaystyle{\mathbf{ \bar{r}_{XY} = \frac{1}{m} \sum\limits^{m}_{i=1}{r_{X_{i}Y_{i}} }}} 
$$

where the within-imputation variance is

$$ 
\bar{U} = 
\displaystyle{\mathbf{\frac{1}{m} \sum\limits^{m}_{i=1}{se_{X_{i}Y_{i}}}}} 
$$

and the between-imputation varianceis

$$ 
B = 
\displaystyle{\mathbf{\frac{1}{m-1} \sum\limits^{m}_{i=1}{(\bar{r}_{X_{i}Y_{i}}} - r_{X_{i}Y_{i}})^2}} 
$$

The total variance is defined as

$$ 
T =
\displaystyle{\mathbf{\bar{U}+(1+m^{-1})B}} 
$$

------------------------------------------------------------------------

### Maximum Likelihood Estimation

Maximum Likelihood Estimation (MLE) provides statistically efficient
parameter estimation under Missing at Random (MAR) conditions, yielding
unbiased estimates while maximizing information usage from incomplete
datasets. The method demonstrates superior properties compared to
traditional approaches: under MAR and Missing Completely at Random
(MCAR) conditions, MLE produces unbiased estimates with minimum
variance, as quantified by the Cramér-Rao lower bound, while under
Missing Not at Random (MNAR) scenarios, the bias is typically
constrained to parameters directly involved in the missingness
mechanism. The theoretical foundation derives from the likelihood
function

$$
L\left(θ|x\right) = \prod_{i=1}^n f\left(x_i|θ\right)^{1-o_i}\left[P(x_i \text{ missing})\right]^{o_i}
$$

where $o_i$ indicates missingness. For normal data $X \sim N(μ,σ^2)$,
the observed-data log-likelihood simplifies to

$$
\ell(μ,σ^2) = -\frac{n_o}{2}\log\left(2πσ^2\right) - \frac{1}{2σ^2}\sum_{i \in \text{obs}}\left(x_i-μ\right)^2
$$ under MAR, with the EM algorithm providing iterative solutions
through its E-step (computing $\mathbb{E}[T(x)|x_{obs}]$) and M-step
(updating $θ^{(t+1)} = \arg\max_θ Q(θ|θ^{(t)})$).

#### Maximum Likelihood Estimation with Univariate Data

For a continuous random variable X following a normal distribution, the
probability density function characterizes the likelihood of observing a
particular value x given parameters $\theta = (\mu,\: \sigma^2)$:

$$ 
f\left(x \mid \mu, \sigma^2 \right) = \frac{1}{\sqrt{2\pi\sigma^2}} \exp\left(-\frac{(x-\mu)^2}{2\sigma^2}\right)
$$

When dealing with incomplete univariate data containing missing values,
the observed-data likelihood function combines:

- **Observed Components:** Product of density evaluations for observed
  cases
- **Missing Components:** Integral over possible values for missing
  cases (under MAR)

The complete observed-data likelihood takes the form:

$$
L\left(\mu,\sigma^2 \mid X_{\text{obs}}\right) = \prod_{i=1}^{n_o} f\left(x_i \mid \mu,\sigma^2 \right) \times \prod_{j=1}^{n_m} \int_{-\infty}^{\infty} f\left(x_j \mid \mu,\sigma^2 \right) \, dx_j
$$ where:

- $x_i$ is a score value,
- $\mu$ is the population mean,
- $\sigma^2$ s the population variance, and
- $L_i$ is a likelihood value that describes the height of the normal
  curve at a particular score value.

``` r
#' Calculate Univariate Normal Likelihood
#'
#' Computes the likelihood values for a vector of observations under a normal distribution.
#'
#' @param x Numeric vector or matrix of observations (NAs allowed)
#' @return Matrix of likelihood values (non-missing cases only)
#' @details 
#' For each observation x_i, computes:
#' \deqn{L(x_i|\mu,\sigma^2) = \frac{1}{\sqrt{2\pi\sigma^2}} \exp\left(-\frac{(x_i-\mu)^2}{2\sigma^2}\right)}
#' where \eqn{\mu} and \eqn{\sigma^2} are estimated from the data.
#' @examples
#' data <- c(1.2, 2.5, NA, 3.8, 4.1)
#' likelihood_values <- univariate_likelihood(data)
#' @export
univariate_likelihood <- function(x) {
  # Convert to matrix and remove completely NA rows
  x <- as.matrix(x)
  x <- x[apply(x, 1, function(row) !all(is.na(row))), , drop = FALSE]
  n <- nrow(x)
  
  # Parameter estimation
  mu <- mean(x, na.rm = TRUE)
  sigma <- sd(x, na.rm = TRUE)  # Using sd() instead of var() for consistency with dnorm()
  
  # Vectorized likelihood calculation
  # Fixed by using sigma^2 and proper vectorization
  L <- (1/sqrt(2 * pi * sigma^2)) * exp(-0.5 * (x[, 1] - mu)^2 / sigma^2)
  
  return(matrix(L, ncol = 1))
}

# save to the working directory getwd(), ls()
dump("univariate_likelihood", file = "univariate_likelihood.R")
```

``` r
# Verification example
if (FALSE) {
  test_data <- as.matrix(na.omit(A[, 1]))
  results <- data.frame(
    X = test_data,
    Custom_Likelihood = round(univariate_likelihood(test_data), 5),
    DNorm = round(dnorm(test_data, mean(test_data), sd(test_data)), 5),
    Log_Likelihood = round(log(univariate_likelihood(test_data)), 5)
  )
  print(results)
}

# compare
X1 <- as.matrix(A[,1][!is.na(A[,1])])

data.frame("X" = X1, 
           "L1" = round(univariate_likelihood(X1), 5), 
           "L2" = round(dnorm(X1, mean(X1), sd(X1)), 5),
           "logL" = round(log(univariate_likelihood(X1)), 5))
```

    ##      X      L1      L2     logL
    ## 1   78 0.00840 0.00840 -4.77960
    ## 2   84 0.01487 0.01487 -4.20839
    ## 3   84 0.01487 0.01487 -4.20839
    ## 4   85 0.01607 0.01607 -4.13073
    ## 5   87 0.01849 0.01849 -3.99043
    ## 6   91 0.02305 0.02305 -3.76997
    ## 7   92 0.02406 0.02406 -3.72738
    ## 8   94 0.02580 0.02580 -3.65723
    ## 9   94 0.02580 0.02580 -3.65723
    ## 10  96 0.02713 0.02713 -3.60713
    ## 11  99 0.02817 0.02817 -3.56955
    ## 12 105 0.02652 0.02652 -3.62968
    ## 13 105 0.02652 0.02652 -3.62968
    ## 14 106 0.02580 0.02580 -3.65723
    ## 15 108 0.02406 0.02406 -3.72738
    ## 16 112 0.01969 0.01969 -3.92780
    ## 17 113 0.01849 0.01849 -3.99043
    ## 18 115 0.01607 0.01607 -4.13073
    ## 19 118 0.01254 0.01254 -4.37875
    ## 20 134 0.00156 0.00156 -6.46314

------------------------------------------------------------------------

#### Probability Density Function (pdf): Normal Distribution

``` r
#' @title Plot Likelihood Function for Normal Distribution
#' @description Visualizes the likelihood function of a normal distribution with robust error handling.
#' @param y Numeric vector of observed data (NAs allowed)
#' @param var.name Optional character string for x-axis label (default: "X")
#' @param FUN Optional custom likelihood function (default: normal density)
#' @param title Optional custom plot title (default: shows parameters)
#' @return Produces a plot (no return value)
#' @details
#' Creates a likelihood plot showing the normal density curve with key parameters.
#' Handles missing data automatically and includes proper error checking.
#' @examples
#' # Basic usage
#' likelihood_plot(rnorm(100))
#' 
#' # Customized plot
#' likelihood_plot(rnorm(100, mean=5, sd=2), 
#'                var.name="Test Scores",
#'                title="Exam Score Distribution")
#' @export
#' @importFrom graphics plot axis mtext segments title box par points
#' @importFrom stats dnorm var
likelihood_plot <- function(y, var.name = "X", FUN = NULL, title = NULL) {
  
  # Install shape package if not already installed
  if (!requireNamespace("shape", quietly = TRUE)) {
    install.packages("shape")
  }
  library(shape)
  
  # Error checking for input
  if (!is.numeric(y)) stop("Input must be numeric")
  if (all(is.na(y))) stop("All values are NA")
  
  # Calculate distribution parameters (removing NAs)
  y_clean <- y[!is.na(y)]
  mu <- mean(y_clean)
  var <- var(y_clean)
  sd <- sqrt(var)
  
  # Set plot range (μ ± 3.5σ)
  x <- seq(from = mu - 3.5*sd, to = mu + 3.5*sd, length.out = 1000)
  
  # Default to normal likelihood if no function provided
  if (is.null(FUN)) {
    FUN <- function(x, mu, var) {
      # Fully vectorized calculation
      (1/sqrt(2 * pi * var)) * exp(-(x - mu)^2 / (2 * var))
    }
  }
  
  # Set plot margins and orientation
  old_par <- par(no.readonly = TRUE)
  on.exit(par(old_par))
  par(mar = c(5, 4, 4, 2) + 0.1,
      mgp = c(3, 1, 0),
      las = 1)
  
  # Create base plot
  plot(x, FUN(x, mu, var),
       axes = FALSE, 
       type = "l", 
       lwd = 2, 
       col = "darkblue",
       xlab = "", 
       ylab = "",
       main = if (is.null(title)) {
         bquote(N(.(round(mu, 2)) ~ "," ~ .(round(sd, 2))))
       } else {
         title
       })
  
  box()
  
  # Calculate key points
  key_x <- c(mu, mu - 2*sd, mu + 2*sd)
  key_y <- FUN(key_x, mu, var)
  
  # Add axes
  axis(1, at = key_x, labels = format(key_x, digits = 3))
  mtext(var.name, side = 1, line = 2.5, cex = 1.2)
  
  axis(2, at = pretty(range(key_y)))
  mtext("Likelihood", side = 2, line = 3, las = 0, cex = 1.2)
  
  # Add reference lines
  abline(v = key_x, lty = 2, col = "gray50")
  segments(x0 = key_x, y0 = 0, y1 = key_y, lty = 3, col = "gray50")
  
  # Add points at key locations
  points(key_x, key_y, pch = 21, bg = "red", cex = 1.5)
  
  # Add parameter annotations
  text(x = key_x, y = key_y * 1.1,
       labels = c(expression(mu), 
                 expression(mu-2*sigma), 
                 expression(mu+2*sigma)),
       cex = 1.2)
}

# Save to file
dump("likelihood_plot", file = "likelihood_plot.R")
```

#### Likelihood of Standard Normal Distribution

``` r
# Standard normal
likelihood_plot(rnorm(1000)) 
```

![](Analysis_of_Incomplete_Data_files/figure-gfm/unnamed-chunk-35-1.png)<!-- -->

``` r
# Custom distribution
likelihood_plot(rnorm(1000, 5, 2), 
               var.name = "Values",
               title = "Custom Distribution")
```

![](Analysis_of_Incomplete_Data_files/figure-gfm/unnamed-chunk-35-2.png)<!-- -->

------------------------------------------------------------------------

#### The Sample Likelihood

The goal of **maximum likelihood estimation (MLE)** is to identify the
population parameter values that have the highest probability of
producing a particular sample of data. Identifying the most likely
parameter values requires a summary fit measure for the entire sample,
not just a single score.

In probability theory, the **joint probability** for a set of
independent events is the product of $N$ individual probabilities. The
**sample likelihood** quantifies the joint probability of drawing this
collection of $N$ scores from a normal distribution with a mean $\mu$
and a variance $\sigma^2$.

The **sample likelihood** for a normal distribution is given by:

$$
L = \prod_{i=1}^{N} \left\{ \frac{1}{\sqrt{2\pi\sigma^2}} \times\exp \left( -\frac{(x_i - \mu)^2}{2\sigma^2} \right) \right\}
$$ where:

- $L$ is the sample likelihood,
- $x_i$ is the $i$-th observed value,
- $\mu$ is the population mean,
- $\sigma^2$ is the population variance,
- $N$ is the number of observations in the sample.

This likelihood function represents the probability of observing the
entire sample, given specific values of $\mu$ and $\sigma^2$. Maximizing
this likelihood function allows us to estimate the most likely values
for these parameters, which is the core of MLE.

``` r
prod(univariate_likelihood(X1))
```

    ## [1] 7.784961e-36

#### The Log Likelihood

Because the sample likelihood is such a small number, it is difficult to
work with and is prone to rounding error. Computing the natural
logarithm of the individual likelihood values solves this problem and
converts the likelihood to a more tractable metric. The **sample
log-likelihood** is the sum of the individual log-likelihood values.

The **sample log-likelihood** is given by:

$$
\log(L) = \sum_{i=1}^{N} \log \left\{ \frac{1}{\sqrt{2\pi\sigma^2}} \times \exp \left( -\frac{(x_i - \mu)^2}{2\sigma^2} \right) \right\}
$$ where:

- $\log(L)$ is the log-likelihood,
- $x_i$ is the $i$-th observed value,
- $\mu$ is the population mean,
- $\sigma^2$ is the population variance,
- $N$ is the number of observations in the sample.

Taking the logarithm transforms the product of likelihoods into a sum of
log-likelihoods, which makes the computation easier and numerically
stable.

``` r
# method 1:
sum(log(univariate_likelihood(X1)))
```

    ## [1] -80.84087

------------------------------------------------------------------------

**Log Identity:**

The logarithmic identity is:

$$
\log_b (xy) = \log_b (x) + \log_b (y)
$$

This identity is derived from the property that:

$$
b^c \times b^d = b^{c+d}
$$ This means that the logarithm of a product is equal to the sum of the
logarithms of the factors, which is a useful property when working with
log-likelihoods.

------------------------------------------------------------------------

``` r
# method 2:
log(prod(univariate_likelihood(X1)))
```

    ## [1] -80.84087

------------------------------------------------------------------------

#### Estimating Unknown Parameters

The estimation process is iterative, repeatedly calculating the
log-likelihood with different values of the population parameters. This
continues until it identifies the estimates that maximize the
log-likelihood—those that best fit the data by minimizing the
standardized distances between the observed scores and the mean (Enders,
2010).

``` r
#' Plot Log-Likelihood Function for the Mean
#'
#' This function computes and plots the log-likelihood of the population mean 
#' for a univariate numeric vector under the assumption of a known variance 
#' (estimated from the data). It visually illustrates the maximum likelihood 
#' estimate (MLE) of the mean.
#'
#' @param x A numeric vector of observed data.
#' @param title Optional character string. Custom title for the plot. 
#'   Defaults to "Log-Likelihood of the Mean".
#'
#' @return A plot showing the log-likelihood values over a range of candidate means.
#'   The function invisibly returns a data frame with candidate means and corresponding log-likelihoods.
#'
#' @examples
#' x <- rnorm(100, mean = 5, sd = 2)
#' logLiM(x)
#'
#' @importFrom graphics plot segments points text
#' @importFrom shape Arrowhead
#' @export
logLiM <- function(x, title = NULL) {
  require(graphics, quietly = TRUE)
  require(shape, quietly = TRUE)

  # Estimate sample mean and variance
  mu_hat <- mean(x, na.rm = TRUE)
  var_hat <- as.numeric(var(x, na.rm = TRUE))  # Ensures scalar


  # Define a sequence of candidate means around MLE (±6 SD)
  mu_seq <- seq(mu_hat - 6 * sqrt(var_hat), mu_hat + 6 * sqrt(var_hat), by = 0.01)

  # Compute log-likelihoods for each candidate mean
  log_lik <- sapply(mu_seq, function(mu_i) {
    sum(dnorm(x, mean = mu_i, sd = sqrt(var_hat), log = TRUE))
  })

  # Plot the log-likelihood curve
  plot(mu_seq, log_lik,
       type = "l", lwd = 4, col = "darkgreen",
       xlab = "Mean", ylab = "Log-Likelihood",
       ylim = c(min(log_lik), max(log_lik) + 0.2 * diff(range(log_lik))),
       main = ifelse(is.null(title), "Log-Likelihood of the Mean", title))

  # Find the maximum log-likelihood and corresponding mean
  max_idx <- which.max(log_lik)
  max_mu <- mu_seq[max_idx]
  max_ll <- log_lik[max_idx]

  # Draw vertical line from x-axis to max point
  segments(x0 = max_mu, y0 = min(log_lik), x1 = max_mu, y1 = max_ll, col = "black", lty = 2)

  # Draw horizontal line from left to max point
  segments(x0 = min(mu_seq), y0 = max_ll, x1 = max_mu, y1 = max_ll, col = "black", lty = 2)

  # Arrow to highlight vertical MLE line
  Arrowhead(x0 = max_mu, y0 = min(log_lik),
            angle = 270, arr.lwd = 0.3, arr.length = 0.4,
            arr.col = "black", arr.type = "curved")

  # Highlight the MLE point
  points(max_mu, max_ll, pch = 21, bg = "darkgreen", col = "white", cex = 0.9)

  # Annotate with the estimated mean
  text(max_mu, max_ll, labels = round(max_mu, 4), pos = 3)

  # Return invisible data for further inspection or reuse
  invisible(data.frame(mu = mu_seq, logLik = log_lik))
}

# Save to file
dump("logLiM", file = "logLiM.R")
```

``` r
logLiM(X1)
```

![](Analysis_of_Incomplete_Data_files/figure-gfm/unnamed-chunk-40-1.png)<!-- -->

------------------------------------------------------------------------

**The sample mean is an unbiased estimator of the population mean.**

``` r
#' Plot Log-Likelihood Function for the Variance
#'
#' This function computes and plots the log-likelihood of the variance parameter 
#' for a univariate normal distribution, assuming a fixed mean (MLE from the data). 
#' It visually illustrates the maximum likelihood estimate (MLE) of the variance.
#'
#' @param x A numeric vector of observed data.
#' @param title Optional character string. Custom title for the plot.
#'
#' @return A plot showing log-likelihood values over a range of candidate variances.
#'   Invisibly returns a data frame of variance values and corresponding log-likelihoods.
#'
#' @examples
#' x <- rnorm(100, mean = 0, sd = 1)
#' logLiV(x)
#'
#' @importFrom graphics plot segments points text
#' @importFrom shape Arrowhead
#' @export
logLiV <- function(x, title = NULL) {
  require(graphics, quietly = TRUE)
  require(shape, quietly = TRUE)
  
  # Sample mean and variance
  mu_hat <- mean(x, na.rm = TRUE)
  var_hat <- as.numeric(var(x, na.rm = TRUE))  # Ensure scalar
  
  # Create a range of candidate variance values around estimated variance
  var_seq <- seq(var_hat * 0.5, var_hat * 1.5, by = 0.1)
  
  # Compute log-likelihood for each variance candidate
  log_lik <- sapply(var_seq, function(v) {
    sum(dnorm(x, mean = mu_hat, sd = sqrt(v), log = TRUE))
  })
  
  # Plot log-likelihood
  plot(var_seq, log_lik,
       type = "l", lwd = 5, col = "darkgreen",
       xlab = "Variance", ylab = "Log-Likelihood",
       ylim = c(min(log_lik), max(log_lik) + 0.2 * diff(range(log_lik))),
       main = ifelse(is.null(title), "Log-Likelihood of the Variance", title))
  
  # Locate maximum
  max_idx <- which.max(log_lik)
  max_var <- var_seq[max_idx]
  max_ll <- log_lik[max_idx]
  
  # Reference lines
  segments(x0 = max_var, y0 = min(log_lik), x1 = max_var, y1 = max_ll, col = "black", lty = 2)
  segments(x0 = min(var_seq), y0 = max_ll, x1 = max_var, y1 = max_ll, col = "black", lty = 2)
  
  # Arrowhead to highlight vertical line
  Arrowhead(x0 = max_var, y0 = min(log_lik),
            angle = 270, arr.lwd = 0.3, arr.length = 0.4,
            arr.col = "black", arr.type = "curved")
  
  # Highlight MLE point
  points(max_var, max_ll, pch = 21, bg = "darkgreen", col = "white", cex = 0.9)
  text(max_var, max_ll, labels = round(max_var, 4), pos = 3)
  
  # Return invisible data for reproducibility or inspection
  invisible(data.frame(variance = var_seq, logLik = log_lik))
}

# Save to file
dump("logLiV", file = "logLiV.R")
```

``` r
logLiV(X1, title = "Log-likelihood of the variance")
```

![](Analysis_of_Incomplete_Data_files/figure-gfm/unnamed-chunk-42-1.png)<!-- -->

------------------------------------------------------------------------

**Likelihood Estimation of Means**

``` r
# 2 x 2 pictures on one plot
op <- par(mfrow = c(2, 2), oma = c(0, 0, 2, 0))

# variable names / plot titles
names <- colnames(A)

# produce likelihood plots for each variable in the data frame
for (i in 1:ncol(A)) {
  logLiM(A[,i][!is.na(A[,i])], names[i])
  title(main = names[i], col.main = "black")
}

## At end of plotting, reset to previous settings:
par(op)
```

![](Analysis_of_Incomplete_Data_files/figure-gfm/unnamed-chunk-43-1.png)<!-- -->

``` r
# check:
# The sample mean is an unbiased estimator of the population mean.
round(colMeans(A, na.rm = TRUE), 2)
```

    ##      X      Y      Z 
    ## 100.00  10.35  11.70

------------------------------------------------------------------------

**Likelihood Estimation of Variances**

``` r
# 2 x 2 pictures on one plot
op <- par(mfrow = c(2, 2), oma = c(0, 0, 2, 0))

# variable names / plot titles
names <- colnames(A)

# produce likelihood plots for each variable in the data frame
for (i in 1:ncol(A)) {
  logLiV(A[,i][!is.na(A[,i])], names[i])
  title(main = names[i], col.main = "black")
}

## At end of plotting, reset to previous settings:
par(op)
```

![](Analysis_of_Incomplete_Data_files/figure-gfm/unnamed-chunk-44-1.png)<!-- -->

``` r
# check:
# method 1 denominator (N-1) is used:
round(apply(A2, 2, FUN = function(x){x <- na.omit(x); sum((x - mean(x))^2)/(length(x))}), 2)
```

    ##     X     Y     Z 
    ## 92.54  6.02  6.99

------------------------------------------------------------------------

#### Maximum Likelihood Estimation with Multivariate Data

The probability density function (PDF) of the multivariate normal
distribution defines the shape of the likelihood surface for
multivariate data. For an observation $x_i$, the likelihood is given by:

$$
L_i = \left(2\pi \right)^{-\frac{k}{2}} \, \left|\Sigma \right|^{-\frac{1}{2}} \, \exp\left[-\frac{1}{2} \left(x_i - \mu \right)^{\top} \Sigma^{-1} \left(x_i - \mu \right)\right]
$$

where:

- $k$ is the number of variables (i.e., the dimensionality of $X$); each
  individual has a vector of $k$ scores,  
- $\mu$ is the mean vector (length $k$),  
- $\Sigma$ is the $k \times k$ covariance matrix, and  
- $|\Sigma|$ is the determinant of the covariance matrix $\Sigma$.

This expression shows how the likelihood for a single multivariate
observation depends on the distance between that observation and the
mean, scaled by the covariance structure of the data.

``` r
#' Compute Log-Likelihood for Multivariate Normal Data
#'
#' This function computes the log-likelihood for each observation in a multivariate 
#' data matrix under the assumption of a multivariate normal distribution.
#'
#' It assumes that custom utility functions `MEANS`, `COV`, `INV`, and `DET` are 
#' sourced from local R scripts.
#'
#' @param A A numeric matrix or data frame with rows as cases and columns as variables.
#'
#' @return A numeric matrix of log-likelihood values (one per row of `A`).
#'
#' @examples
#' # Assuming MEANS.R, COV.R, INV.R, DET.R are in your working directory:
#' data <- matrix(rnorm(300), nrow = 100, ncol = 3)
#' multivariate_likelihood(data)
#'
#' @export
multivariate_likelihood <- function(A) {
  # Source custom matrix operations
  source("MEANS.R")  
  source("COV.R")  
  source("INV.R") 
  source("DET.R")   
  source("CSSCP.R")    
  
  A <- as.matrix(A)
  n <- nrow(A)  # number of observations
  k <- ncol(A)  # number of variables
  
  S <- COV(A)         # sample covariance matrix
  mu <- MEANS(A)      # mean vector
  R <- sweep(A, 2, mu)  # residual matrix (X - mu), vectorized
  
  # Precompute constants
  S_inv <- INV(S)
  log_det_S <- log(DET(S))
  
  # Compute log-likelihood for each observation
  L <- numeric(n)
  for (i in 1:n) {
    # Mahalanobis distance term
    dist <- t(R[i, ]) %*% S_inv %*% R[i, ]
    
    # Full log-likelihood formula
    L[i] <- -0.5 * (k * log(2 * pi) + log_det_S + dist)
  }
  
  return(matrix(L, ncol = 1))
}

# Save function to a script file for later sourcing
dump("multivariate_likelihood", file = "multivariate_likelihood.R")
```

``` r
Q <- data.frame(apply(mean_imputation(A2), 
                      2, 
                      function(x){replace(x, is.na(x), mean(x, na.rm = TRUE))}), 
                round(multivariate_likelihood(mean_imputation(A2)), 6))
colnames(Q) <- c("X", "Y", "Z", "log.likelihood"); Q
```

    ##     X  Y  Z log.likelihood
    ## 1  99  6  7      -9.418153
    ## 2 105 12 10      -7.367563
    ## 3 105 14 11      -8.001498
    ## 4 106 10 15      -8.811174
    ## 5 112 10 10      -7.136462
    ## 6 113 14 12      -7.435978
    ## 7 115 14 14      -7.345204
    ## 8 118 12 16      -8.075981
    ## 9 134 11 12      -9.744640

------------------------------------------------------------------------

**The Missing Data Log-Likelihood**

When data are missing, the log-likelihood for observation $i$ is given
by:

$$
\log L_i = - \frac{k_i}{2} \log \left(2\pi \right) - \frac{1}{2} \log \left| \Sigma_i \right| - \frac{1}{2} \left(Y_i - \mu_i \right)^\top \Sigma_i^{-1}(Y_i - \mu_i)
$$

where:

- $k_i$ is the number of observed (non-missing) variables for case
  $i$,  
- $Y_i$ is the observed portion of the score vector for case $i$,  
- $\mu_i$ is the corresponding subset of the population mean vector,
  and  
- $\Sigma_i$ is the submatrix of the population covariance matrix
  corresponding to the observed variables.

The final term,
$\left(Y_i - \mu_i \right)^\top \Sigma_i^{-1}(Y_i - \mu_i)$, in the
expression is the **Mahalanobis distance**, which quantifies the
standardized distance between $Y_i$ and the center of the multivariate
distribution. Smaller Mahalanobis distances correspond to higher
log-likelihood values, while larger distances indicate a poorer fit and
thus lower likelihood values (Enders, 2010).

------------------------------------------------------------------------

**Example 1:**

$$
\small
\begin{aligned}
     \log L_{1} &= -\frac{k_1}{2} \log(2 \pi) - \frac{1}{2} \log 
     \begin{vmatrix} 
          \hat{\sigma}^2_1   & \hat{\sigma}_{1,2}  \\
          \hat{\sigma}_{2,1} & \hat{\sigma}^2_2
     \end{vmatrix} 
     -\frac{1}{2} \left(
     \begin{bmatrix}
          y_{(1, 1)} \\
          y_{(1, 2)}
     \end{bmatrix} 
     - 
     \begin{bmatrix}
          \hat{\mu}_1 \\
          \hat{\mu}_2
     \end{bmatrix} \right)^T 
     \begin{bmatrix}
          \hat{\sigma}^2_1 & \hat{\sigma}_{1,2} \\
          \hat{\sigma}_{2,1} & \hat{\sigma}^2_2
     \end{bmatrix}^{-1} \left(
     \begin{bmatrix}
          y_{(1, 1)} \\
          y_{(1, 2)}
     \end{bmatrix} 
     - 
     \begin{bmatrix}
          \hat{\mu}_1 \\
          \hat{\mu}_2
     \end{bmatrix}\right)
     \\
     \\
     &= -\frac{2}{2} \log(2 \pi) -\frac{1}{2} \log 
     \begin{vmatrix}
          189.60 & 11.69 \\
          11.69 & 9.59
     \end{vmatrix} -\frac{1}{2} \left(
     \begin{bmatrix}
          78 \\
          13
     \end{bmatrix} 
     - 
     \begin{bmatrix}
          100.00 \\
          10.35
     \end{bmatrix} \right)^T 
     \begin{bmatrix}
          189.60 & 11.69 \\
          11.69 & 9.59
     \end{bmatrix}^{-1} \left(
     \begin{bmatrix}
          78 \\
          13
     \end{bmatrix} 
     - 
     \begin{bmatrix}
          100.00 \\
          10.35
     \end{bmatrix}\right)
     \\
     \\
     &= -6.64
\end{aligned}
$$

------------------------------------------------------------------------

**Example 2:**

$$
\begin{aligned}
     \log(L_5) &= -\frac{k_5}{2} \log(2\pi) - \frac{1}{2} \log \begin{vmatrix}\hat{\sigma}^2_1\end{vmatrix} - \frac{1}{2} (y_{(5, 1)}-\hat{\mu}_1)^T (\hat{\sigma}^2_1)^{-1} (y_{(5, 1)}-\hat{\mu}_1) \\
     \\
     &= -\frac{1}{2} \log(2\pi) - \frac{1}{2} \log \begin{vmatrix}189.6\end{vmatrix} - \frac{1}{2} (87.0-100.0)^T (189.6)^{-1} (87.0-100) \\
     \\
     &=  -3.99
\end{aligned}
$$

``` r
#' Calculate Log-Likelihood for Multivariate Normal Data with Missing Values
#'
#' This function computes the log-likelihood contribution of each observation 
#' under the assumption of a multivariate normal distribution, handling 
#' missing values by using available data per case. The Mahalanobis distance 
#' is used to quantify the deviation of each observed case from the mean.
#'
#' @param x A data matrix or data frame with numeric values. Missing values (NA) 
#'   are allowed and will be handled by pairwise deletion 
#'   for each observation.
#'
#' @return A column matrix (n x 1) of log-likelihood values,
#'  one per row of `x`.
#'
#' @details
#' For each case `i`, the log-likelihood is computed using
#'  only the observed values. The mean vector and
#'  covariance matrix are computed from available data on 
#'  the same set of variables across cases. The function 
#'  uses helper functions 
#' \code{MEANS()}, \code{SIGMA()}, \code{INV()}, and
#'  \code{DET()}, which must be available in the working 
#'  directory as separate R scripts.
#'
#' @references
#' Enders, C. K. (2010). *Applied Missing Data Analysis*. 
#' New York: Guilford Press.
#'
#' @examples
#' # Assume A is a data frame with missing values
#' log_liks <- observed.likelihood(A)
#' head(log_liks)
#'
#' @export
observed_likelihood <- function(x){
  # Load required helper functions from external files
  source("MEANS.R")   # Calculates column means
  source("COV.R")   # Calculates covariance matrix
  source("INV.R")     # Calculates matrix inverse
  source("DET.R")     # Calculates matrix determinant
  
  # Remove rows that are entirely NA
  x <- as.matrix(x[apply(x, 1, function(x) {!all(is.na(x))}), ])
  n <- nrow(x)
  
  # Initialize log-likelihood vector
  L <- matrix(NA, n, 1)
  index <- 1
  
  for (i in 1:n) {
    # Extract non-missing values for the i-th case
    y <- as.matrix(x[i, ][!is.na(x[i, ])])  # observed vector
    z <- subset(x, select = !is.na(x[i, ])) # cases with same observed variables
    k <- nrow(y)  # number of variables observed for this case
    p <- ncol(y)  # number of cases for those variables
    
    # Compute population parameters from available data
    M <- MEANS(z)     # mean vector
    S <- COV(z)     # covariance matrix
    D <- log(DET(S))  # log determinant
    L2P <- log(2 * pi) # constant term
    I <- INV(S)       # inverse of covariance matrix
    
    for (j in 1:p) {
      R <- as.matrix(y[, j] - M)  # residual vector
      # Log-likelihood for this case and variable pattern
      L[index] <- -(k / 2) * L2P - (1 / 2) * D - (1 / 2) * t(R) %*% I %*% R
      index <- index + 1
    }
  }
  
  return(L)
}

# save to the working directory getwd(), ls()
dump("observed_likelihood", file = "observed_likelihood.R")
```

``` r
W <- data.frame(A1, round(observed_likelihood(A), 5))
colnames(W) <- c("X", "Y", "Z", "log.likelihood"); W
```

    ##      X  Y  Z log.likelihood
    ## 1   78 13 NA       -7.76868
    ## 2   84  9 NA       -6.25750
    ## 3   84 10 NA       -6.27936
    ## 4   85 10 NA       -6.19147
    ## 5   87 NA NA       -3.99043
    ## 6   91  3 NA       -8.24310
    ## 7   92 12 NA       -5.99263
    ## 8   94  3 NA       -8.26864
    ## 9   94 13 NA       -6.16141
    ## 10  96 NA NA       -3.60713
    ## 11  99  6  7      -11.11839
    ## 12 105 12 10       -7.70290
    ## 13 105 14 11       -9.25640
    ## 14 106 10 15       -8.57485
    ## 15 108 NA 10       -5.74732
    ## 16 112 10 10       -7.69780
    ## 17 113 14 12       -8.50977
    ## 18 115 14 14       -8.18226
    ## 19 118 12 16       -9.61316
    ## 20 134 11 12      -12.30276

------------------------------------------------------------------------

Smaller **Mahalanobis distance** values — that is, smaller squared
*z*-scores — correspond to **larger log-likelihood values**. This is
because the Mahalanobis distance quantifies how far an observed vector
lies from the population mean, taking into account the
variance-covariance structure of the data:

$$
D^2 = (x - \mu)^T \Sigma^{-1} (x - \mu)
$$

As this distance increases, the exponent in the multivariate normal
density function becomes more negative, thereby decreasing the
likelihood:

$$
\log L = -\frac{k}{2} \log(2\pi) - \frac{1}{2} \log |\Sigma| - \frac{1}{2} D^2
$$

Thus, a **high likelihood value** implies that the observation lies
**close to the mean**, given the shape of the distribution, and is
considered a **better fit** under the assumed multivariate normal model.

Conversely, observations far from the mean (larger $D^2$) result in
lower likelihoods, signaling potential outliers or poor fit.

------------------------------------------------------------------------

## The Expectation Maximization (EM) Algorithm

The **EM algorithm** is an iterative procedure for finding **maximum
likelihood estimates** of parameters in statistical models that depend
on **unobserved latent variables**. Each iteration consists of two main
steps:

- **E-step (Expectation):** Compute the expected value of the
  log-likelihood, with respect to the current estimate of the
  distribution of the latent variables.
- **M-step (Maximization):** Maximize the expected log-likelihood found
  in the E-step to update parameter estimates.

The process begins with initial estimates for the **sufficient
statistics** (mean vector and covariance matrix). These estimates are
refined by regressing the incomplete variables on the observed
variables, then iteratively updating the parameters.

------------------------------------------------------------------------

### Bivariate EM

In a **bivariate case** with missing values in variable $Y$, the
**E-step** fills in the missing components of:

- $\sum Y$
- $\sum Y^2$
- $\sum XY$

The predicted values fill in $\sum Y$ and $\sum XY$, while missing parts
of $\sum Y^2$ are replaced using:

$$
\hat{Y}_i^2 + \hat{\sigma}^2_{Y|X}
$$

This allows the **M-step** to update the estimates using:

$$
\hat{\mu}_Y = \frac{1}{N} \sum Y
$$

$$
\hat{\sigma}^2_Y = \frac{1}{N} \left( \sum Y^2 - \frac{(\sum Y)^2}{N} \right)
$$

$$
\hat{\sigma}_{XY} = \frac{1}{N} \left( \sum XY - \frac{\sum X \sum Y}{N} \right)
$$

------------------------------------------------------------------------

More precisely, the **E-step** computes each case’s expected
contribution to the sufficient statistics (Dempster, A. P. et al.,
1977). It uses the current estimates of the **mean vector** and
**covariance matrix** to construct regression equations that predict the
**missing values**.

For a bivariate dataset with $Y$ missing, the regression equations are:

#### Regression Coefficients and Variance

$$
\hat{\beta}_1 = \frac{\hat{\sigma}_{X, Y}}{\hat{\sigma}^2_X}
$$

$$
\hat{\beta}_0 = \hat{\mu}_Y - \hat{\beta}_1 \hat{\mu}_X
$$

$$
\hat{\sigma}^2_{Y|X} = \hat{\sigma}^2_Y - \hat{\beta}_1^2 \hat{\sigma}^2_X
$$

#### Predicted Value for Missing Y

$$
\hat{Y}_i = \hat{\beta}_0 + \hat{\beta}_1 X_i
$$

------------------------------------------------------------------------

**Function:** Given the missing values are isolated to a single
variable, computes bivariate EM.

``` r
#' Bivariate Expectation-Maximization (EM) Algorithm for Missing Data Imputation
#'
#' Performs EM imputation for bivariate data where missing values occur only in the second variable (Y).
#' Uses regression-based imputation in the E-step and updates parameters (mean, variance, covariance) in the M-step.
#' 
#' @param x A two-column matrix or data frame. Missing values (`NA`) must occur only in the second column (Y).
#' @param max_iter Maximum number of iterations (default: 500).
#' @param sig_digits Number of significant digits for convergence check (default: 4).
#' @param tol Tolerance level for convergence (if `cov_diff < tol`, stop early).
#' 
#' @return A list containing:
#' \describe{
#'   \item{convergence}{Number of iterations and convergence status.}
#'   \item{imputations}{Imputed dataset (rounded to 3 decimal places).}
#'   \item{means}{Final mean estimates.}
#'   \item{covariance}{Final covariance matrix.}
#' }
#'
#' @details 
#' - **Initialization**: Mean imputation for missing Y values.
#' - **E-step**: Regression of Y on X to predict missing values.
#' - **M-step**: Recompute means, variances, and covariance.
#' - **Convergence**: Stops when the covariance matrix stabilizes (to `sig_digits`) or `max_iter` is reached.
#'
#' @references Dempster, A. P., Laird, N. M., & Rubin, D. B. (1977). 
#' *Maximum likelihood from incomplete data via the EM algorithm.*
#' 
#' @export
EM <- function(x, max_iter = 500, sig_digits = 4, tol = 1e-6) {
  # Input validation
  if (ncol(x) != 2) stop("x must have exactly 2 columns.")
  if (any(is.na(x[, 1]))) stop("Missing values are only allowed in the second column (Y).")
  
  # Remove rows where both columns are NA
  x <- data.matrix(na.omit(x))
  
  # Initialize missing Y with column means
  data <- x
  na_mask <- is.na(data[, 2])
  data[na_mask, 2] <- mean(data[, 2], na.rm = TRUE)
  
  # Track convergence
  Sigma_prev <- matrix(0, 2, 2)
  Sigma_current <- round(cov(data), sig_digits)
  iter <- 0
  converged <- FALSE
  
  while (iter < max_iter && !converged) {
    iter <- iter + 1
    
    # Sufficient statistics
    sumX <- sum(data[, 1])
    sumY <- sum(data[, 2])
    sumX2 <- sum(data[, 1]^2)
    sumY2 <- sum(data[, 2]^2)
    sumXY <- sum(data[, 1] * data[, 2])
    n <- nrow(data)
    
    # M-step: Update parameters
    meanX <- sumX / n
    meanY <- sumY / n
    varX <- (sumX2 - sumX^2 / n) / n
    varY <- (sumY2 - sumY^2 / n) / n
    covXY <- (sumXY - sumX * sumY / n) / n
    
    # E-step: Impute missing Y
    B1 <- covXY / varX
    B0 <- meanY - B1 * meanX
    SigmaYX <- varY - B1^2 * varX
    
    # Update missing Y and Y²
    data[na_mask, 2] <- B0 + B1 * data[na_mask, 1]
    Y2_imputed <- data[na_mask, 2]^2 + SigmaYX
    
    # Check convergence
    Sigma_prev <- Sigma_current
    Sigma_current <- round(cov(data), sig_digits)
    cov_diff <- max(abs(Sigma_current - Sigma_prev))
    converged <- cov_diff < tol
  }
  
  # Prepare output
  list(
    convergence = paste("Converged in", iter, "iterations (tol =", tol, ")"),
    imputations = round(data, 3),
    means = round(c(meanX, meanY), 3),
    covariance = round(Sigma_current, 3)
  )
}

# save to the working directory getwd(), ls()
dump("EM", file = "EM.R")
```

``` r
# Example usage
EM1 <- EM(A1[, 1:2])
EM2 <- EM(A1[, c(1, 3)])

# Nicely formatted output with better structure
print_EM_results <- function(EM_result, cols) {
  cat("\n", rep("=", 40), "\n", sep = "")
  cat("EM RESULTS FOR COLUMNS", paste(cols, collapse = " & "), "\n")
  cat(rep("=", 40), "\n\n", sep = "")
  
  cat("Convergence:\n")
  cat(EM_result$convergence, "\n\n")
  
  cat("Estimated Means:\n")
  print(matrix(EM_result$means, nrow = 1, 
              dimnames = list("", paste0("X", cols))))
  
  cat("\nEstimated Covariance Matrix:\n")
  print(EM_result$covariance)
}

# Print results
print_EM_results(EM1, c(1, 2))
```

    ## 
    ## ========================================
    ## EM RESULTS FOR COLUMNS 1 & 2 
    ## ========================================
    ## 
    ## Convergence:
    ## Converged in 1 iterations (tol = 1e-06 ) 
    ## 
    ## Estimated Means:
    ##       X1     X2
    ##  100.529 10.353
    ## 
    ## Estimated Covariance Matrix:
    ##         X      Y
    ## X 221.140 14.614
    ## Y  14.614 11.993

``` r
print_EM_results(EM2, c(1, 3))
```

    ## 
    ## ========================================
    ## EM RESULTS FOR COLUMNS 1 & 3 
    ## ========================================
    ## 
    ## Convergence:
    ## Converged in 1 iterations (tol = 1e-06 ) 
    ## 
    ## Estimated Means:
    ##     X1   X3
    ##  111.5 11.7
    ## 
    ## Estimated Covariance Matrix:
    ##        X      Z
    ## X 94.056 11.611
    ## Z 11.611  7.344

------------------------------------------------------------------------

### Applying EM to Multivariate Data

**Complete-data Sufficient Statistics**

A sufficient statistic with respect to the parameter $\Theta$ is a
statistic

$$
T(X_1, X_2, X_3, \dots, X_n)
$$

that contains all the information useful for estimating $\Theta$.
Formally, a statistic $T$ is sufficient for $\Theta$ if the conditional
probability

$$
p(x_1, x_2, x_3, \dots, x_n \mid T(x_1, x_2, x_3, \dots, x_n))
$$

does not depend on $\Theta$.

------------------------------------------------------------------------

The complete-data sufficient statistic matrix can be written as:

$$ 
T = 
\begin{bmatrix}
     n & X^T \\
     \\
     X & X^T X
\end{bmatrix}
=
\begin{bmatrix}
     n & \sum{x_{i1}} & \sum{x_{i2}} & \dots &  \sum{x_{ip}} \\
     \\
     & \sum{x^{2}_{i1}} & \sum{x_{i1} x_{i2}} & \dots &  \sum{x_{i1} x_{ip}} \\
     \\
     & & \sum{x^{2}_{i2}} & \dots &  \sum{x_{i2} x_{ip}} \\
     \\
     & & & \ddots & \vdots \\
     \\
     & & & & \sum{x^{2}_{ip}}
\end{bmatrix}
$$

``` r
#' Compute Complete-Data Sufficient Statistics Matrix
#'
#' Calculates the sufficient statistics matrix T for a dataset, which contains all
#' information needed to estimate parameters in multivariate normal models.
#' Missing values are handled via mean imputation.
#'
#' @param A A numeric matrix or data frame (rows: observations, columns: variables)
#' @param na_action How to handle NAs ("mean" for mean imputation, "omit" to remove rows)
#' @return A symmetric (p+1)×(p+1) matrix structured as:
#' \deqn{
#' T = \begin{bmatrix}
#' n & \sum X_i \\
#' \sum X_i & \sum X_i X_i^T
#' \end{bmatrix}
#' }
#' where the first row/column corresponds to the intercept term.
#'
#' @examples
#' # With missing data
#' dat <- matrix(c(1, 2, NA, 4, 5, 6), ncol=2)
#' sufficient_stats <- T(dat)
#' print(sufficient_stats)
#'
#' @export
sufficient_statistics_matrix <- function(A, na_action = c("mean", "omit")) {
  # Input validation
  if (!is.matrix(A) && !is.data.frame(A)) {
    stop("Input must be a matrix or data frame")
  }
  na_action <- match.arg(na_action)
  
  # Convert to matrix and handle NAs
  X <- data.matrix(A)
  
  if (na_action == "omit") {
    X <- X[complete.cases(X), , drop = FALSE]
    if (nrow(X) == 0) stop("No complete cases after NA removal")
  } else {
    # Mean imputation with warning if NAs exist
    na_count <- colSums(is.na(X))
    if (any(na_count > 0)) {
      warning(paste("Imputed NAs in columns:", 
                   paste(which(na_count > 0), collapse=", ")))
      X <- apply(X, 2, function(x) {
        x[is.na(x)] <- mean(x, na.rm = TRUE)
        x
      })
    }
  }
  
  # Add intercept and compute cross-product
  ONE_X <- cbind(1, X)
  stats_matrix <- t(ONE_X) %*% ONE_X
  
  # Add informative dimnames
  varnames <- if (!is.null(colnames(A))) colnames(A) else paste0("X", 1:ncol(A))
  dimnames(stats_matrix) <- list(
    c("Intercept", varnames),
    c("Intercept", varnames)
  )
  
  return(stats_matrix)
}

# Save function
dump("sufficient_statistics_matrix", file = "sufficient_statistics_matrix.R")
```

``` r
sufficient_statistics <- sufficient_statistics_matrix(B1)
print(sufficient_statistics)
```

    ##           Intercept    X1      X2      X3      X4       X5
    ## Intercept      13.0    97   626.0   153.0   390.0   1240.5
    ## X1             97.0  1139  4922.0   769.0  2620.0  10032.0
    ## X2            626.0  4922 33050.0  7201.0 15739.0  62027.8
    ## X3            153.0   769  7201.0  2293.0  4628.0  13981.5
    ## X4            390.0  2620 15739.0  4628.0 15062.0  34733.3
    ## X5           1240.5 10032 62027.8 13981.5 34733.3 121088.1

------------------------------------------------------------------------

**Components of Sufficient Statistics Matrix:**

``` r
## Sufficient Statistics Matrix Components (HTML Knit Ready)

# 1. Sample size
cat("1. Sample Size (n): ", sufficient_statistics[1,1], "\n\n")
```

    ## 1. Sample Size (n):  13

``` r
# 2. Variable sums
cat("2. Variable (column) Sums: ", colSums(B1), "\n\n")
```

    ## 2. Variable (column) Sums:  97 626 153 390 1240.5

``` r
# 3. Sums of Squares and Cross Products
cat("3. Sums of Squares and Cross Products (SSCP): \n")
```

    ## 3. Sums of Squares and Cross Products (SSCP):

``` r
print(crossprod(B1))
```

    ##       [,1]    [,2]    [,3]    [,4]     [,5]
    ## [1,]  1139  4922.0   769.0  2620.0  10032.0
    ## [2,]  4922 33050.0  7201.0 15739.0  62027.8
    ## [3,]   769  7201.0  2293.0  4628.0  13981.5
    ## [4,]  2620 15739.0  4628.0 15062.0  34733.3
    ## [5,] 10032 62027.8 13981.5 34733.3 121088.1

``` r
cat("\n\n")
```

------------------------------------------------------------------------

#### The Expectation Step, $\Theta$

Calculate the expected value of the log-likelihood function with respect
to the conditional distribution of the missing values given the observed
values, under the current estimate of the parameters, $\Theta$.

$$
\Theta = 
\begin{bmatrix}
     -1 & \mu^T \\
     \\
     \mu & \Sigma
\end{bmatrix}
=
\begin{bmatrix}
     -1 & \mu_1^T & \mu_2^T & \dots & \mu_p^T \\
     \\
     \mu_1 & \Sigma_{11} & \Sigma_{12} & \dots & \Sigma_{1p} \\
     \\
     \mu_2 & \Sigma_{21} & \Sigma_{22} & \dots & \Sigma_{2p} \\
     \\
     \vdots & \vdots & \vdots & \ddots & \vdots \\
     \\
     \mu_p & \Sigma_{p1} & \Sigma_{p2} & \dots & \Sigma_{pp} \\
\end{bmatrix}
$$

The SWEEP operator, implemented internally for numerical stability and
encapsulation, transforms the normalized sufficient statistics matrix
into the parameter matrix $\theta$.

``` r
# Define SWEEP operator
SWEEP <- function(M, indices) {
  B <- M
  for (k in indices) {
    d <- B[k, k]
    if (abs(d) < .Machine$double.eps) next
    B[k, -k] <- B[k, -k] / d
    B[-k, k] <- B[-k, k] / d
    B[-k, -k] <- B[-k, -k] - outer(B[-k, k], B[k, -k]) * d
    B[k, k] <- -1 / d
  }
  B
}
```

------------------------------------------------------------------------

This function computes the augmented parameter matrix $\theta$, which
encapsulates both the mean vector and the variance-covariance matrix of
a multivariate dataset in a unified form. This structure is especially
useful in multivariate statistical modeling, such as the EM algorithm.

``` r
# Main function to build augmented matrix and apply SWEEP
augmented_parameter_matrix <- function(data, scaled = TRUE) {
  # Clean all-NA rows
  data <- as.matrix(data)
  data <- data[rowSums(!is.na(data)) > 0, ]
  
  # Mean imputation
  for (j in seq_len(ncol(data))) {
    data[is.na(data[, j]), j] <- mean(data[, j], na.rm = TRUE)
  }
  
  # Add intercept and compute SSCP
  X <- cbind(1, data)
  XtX <- t(X) %*% X
  
  # SWEEP on intercept to get parameter matrix (means and covariance)
  swept <- SWEEP(XtX, 1)
  
  # Optional scaling (i.e., divide SSCP part by n to get covariance)
  if (scaled) {
    n <- nrow(data)
    swept[-1, -1] <- swept[-1, -1] / n
    swept[1, 1] <- -1 / n
  }
  
  # Label
  labels <- c("(Intercept)", colnames(data))
  dimnames(swept) <- list(labels, labels)
  
  return(swept)
}

# Save to file
dump("augmented_parameter_matrix", file = "augmented_parameter_matrix.R")
```

``` r
# Define B2 as before
B2 <- matrix(c(
  7, 26, 6, 60, 78.5,
  1, 29, 15, 52, 74.3,
  11, 56, 8, 20, 104.3,
  11, 31, 8, 47, 87.6,
  7, 52, 6, 33, 95.9,
  11, 55, 9, 22, 109.2,
  3, 71, 17, NA, 102.7,
  1, 31, 22, NA, 72.5,
  2, 54, 18, NA, 93.1,
  NA, NA, 4, NA, 115.9,
  NA, NA, 23, NA, 83.8,
  NA, NA, 9, NA, 113.3,
  NA, NA, 8, NA, 109.4,
  NA, NA, NA, NA, NA
), ncol = 5, byrow = TRUE)
colnames(B2) <- paste0("V", 1:5)

# Compute augmented matrix (scaled = TRUE for covariance)
aug_matrix <- augmented_parameter_matrix(B2, scaled = TRUE)

# Print result (rounded for readability)
print(round(aug_matrix, 2))
```

    ##             (Intercept)     V1     V2     V3     V4     V5
    ## (Intercept)       -0.08   6.00  45.00  11.77  39.00  95.42
    ## V1                 6.00  11.69   4.54 -13.15 -14.62  20.42
    ## V2                45.00   4.54 156.62   3.85 -87.69 115.15
    ## V3                11.77 -13.15   3.85  37.87   3.38 -47.56
    ## V4                39.00 -14.62 -87.69   3.38 104.62 -84.48
    ## V5                95.42  20.42 115.15 -47.56 -84.48 208.90

------------------------------------------------------------------------

#### Maximization Step (M-step)

Update the parameter estimates Θ (means μ, covariance matrix Σ, etc.) to
maximize the expected log-likelihood computed in the E-step. Expected
sufficient statistics (filled in or “completed” data from the E-step)
are used to compute new parameter estimates. In practice, this means
calculating updated estimates such as:

The updated mean vector is given by: $$
\hat{\mu} = \frac{1}{n} \sum_{i=1}^{n} \hat{x}^{(i)}
$$

where $\hat{x}^{(i)}$ are the observed or imputed data points.

------------------------------------------------------------------------

The updated covariance matrix is: $$
\hat{\Sigma} = \frac{1}{n} \sum_{i=1}^{n} \left( \hat{x}^{(i)} - \hat{\mu} \right) \left( \hat{x}^{(i)} - \hat{\mu} \right)^T
$$

These updated parameters are then fed back into the next E-step to
recompute the expected values based on improved parameter estimates.

------------------------------------------------------------------------

**EM algorithm cycles:**

**1. E-step:** Calculate expected values of missing data and sufficient
statistics using current parameter estimates: $$
\Theta = 
\begin{bmatrix}
-1 & \hat{\mu}^T \\
\hat{\mu} & \hat{\Sigma}
\end{bmatrix}
$$ **2. M-step:** Maximize expected log-likelihood to update parameter
estimates, the mean vector $\hat{\mu}$ and the covariance matrix
$\hat{\Sigma}$. **3.** Repeat until convergence.

------------------------------------------------------------------------

This function implements the Expectation-Maximization algorithm to
estimate mean and covariance for incomplete multivariate normal data
with arbitrary missing patterns.

``` r
#' EM Algorithm for Multivariate Normal Data with Missing Values
#'
#' Estimates mean vector and covariance matrix using the 
#'     Expectation-Maximization (EM) algorithm.
#'     
#' Uses the user-defined `augmented_parameter_matrix()` function for parameter estimation in the M-step.
#'
#' @param data A numeric matrix or data frame with missing values (NA).
#' @param tol Convergence threshold for change in parameters (default: 1e-6).
#' @param max_iter Maximum number of EM iterations (default: 500).
#' @param verbose Whether to print iteration info and log-likelihood (default: TRUE).
#' @param init_method Initialization strategy: "mean" (default) or "random".
#'
#' @return A list with class "em_result" containing:
#' \describe{
#'   \item{mu}{Estimated mean vector}
#'   \item{sigma}{Estimated covariance matrix}
#'   \item{iterations}{Number of iterations performed}
#'   \item{converged}{Logical; whether the algorithm converged}
#'   \item{loglik}{Log-likelihood values across iterations}
#'   \item{imputed_data}{Final imputed dataset}
#' }
#' @export
EM_algorithm <- function(data, tol = 1e-6, max_iter = 500, verbose = TRUE, init_method = "mean") {
  # Ensure matrix format
  if (!is.matrix(data)) data <- as.matrix(data)
  n <- nrow(data)
  p <- ncol(data)

  # Remove rows that are entirely missing
  all_na_rows <- apply(data, 1, function(x) all(is.na(x)))
  data <- data[!all_na_rows, , drop = FALSE]

  # ---- Initialization ----
  if (init_method == "mean") {
    # Impute each variable with its observed mean
    X_imp <- apply(data, 2, function(x) {
      x[is.na(x)] <- mean(x, na.rm = TRUE)
      x
    })

    # Use augmented_param_matrix to estimate mean and covariance
    aug <- augmented_parameter_matrix(X_imp, scaled = TRUE)
    mu <- aug[1, -1]         # First row (excluding intercept column) = mean vector
    sigma <- aug[-1, -1]     # Lower-right block = covariance matrix

  } else if (init_method == "random") {
    # Random initialization of parameters
    mu <- rnorm(p)
    sigma <- diag(p)

    # Random normal imputation for missing values
    X_imp <- apply(data, 2, function(x) {
      x[is.na(x)] <- rnorm(sum(is.na(x)), mean = 0, sd = 1)
      x
    })

  } else {
    stop("init_method must be either 'mean' or 'random'")
  }

  # Store log-likelihood values across iterations
  loglik_trace <- numeric(max_iter)
  converged <- FALSE

  # ---- EM Iterations ----
  for (iter in 1:max_iter) {
    # --- E-step: Impute missing values ---
    for (i in 1:nrow(data)) {
      missing <- is.na(data[i, ])
      if (any(missing)) {
        obs <- !missing
        # Extract submatrices for observed/missing partitions
        sigma_oo <- sigma[obs, obs, drop = FALSE]
        sigma_mo <- sigma[missing, obs, drop = FALSE]

        # Conditional expectation for missing values
        X_imp[i, missing] <- mu[missing] +
          sigma_mo %*% solve(sigma_oo) %*% (X_imp[i, obs] - mu[obs])
      }
    }

    # --- M-step: Update parameters using imputed data ---
    aug <- augmented_parameter_matrix(X_imp, scaled = TRUE)
    mu_new <- aug[1, -1]       # Updated mean vector
    sigma_new <- aug[-1, -1]   # Updated covariance matrix

    # Compute maximum absolute parameter changes
    mu_diff <- max(abs(mu_new - mu))
    sigma_diff <- max(abs(sigma_new - sigma))

    # Warn if covariance matrix becomes ill-conditioned
    if (any(eigen(sigma_new, only.values = TRUE)$values <= 0)) {
      warning("Covariance matrix not positive-definite at iteration ", iter)
    }

    # Optional: Print progress and log-likelihood
    if (verbose) {
      loglik_trace[iter] <- sum(mvtnorm::dmvnorm(X_imp, mean = mu_new, sigma = sigma_new, log = TRUE))
      cat(sprintf("Iter %4d | μ_diff = %8.2e | Σ_diff = %8.2e | LogLik = %10.4f\n",
                  iter, mu_diff, sigma_diff, loglik_trace[iter]))
    }

    # Update parameters for next iteration
    mu <- mu_new
    sigma <- sigma_new

    # Check convergence
    if (mu_diff < tol && sigma_diff < tol) {
      converged <- TRUE
      break
    }
  }

  # ---- Return results ----
  structure(
    list(
      mu = mu,
      sigma = sigma,
      iterations = iter,
      converged = converged,
      loglik = if (verbose) loglik_trace[1:iter] else NULL,
      imputed_data = round(X_imp, 2)
    ),
    class = "em_result"
  )
}

# Save to file
dump("EM_algorithm", file = "EM_algorithm.R")
```

``` r
imputed_B2 <- EM_algorithm(B2, verbose = FALSE)
imputed_B2
```

    ## $mu
    ##        V1        V2        V3        V4        V5 
    ##  6.655166 49.965259 11.769231 27.047090 95.423077 
    ## 
    ## $sigma
    ##           V1         V2        V3         V4         V5
    ## V1  20.65507   23.32937 -24.90039  -12.55636   46.95303
    ## V2  23.32937  230.51013 -15.81738 -246.73226  195.60363
    ## V3 -24.90039  -15.81738  37.86982   -9.59920  -47.55621
    ## V4 -12.55636 -246.73226  -9.59920  289.10627 -190.59850
    ## V5  46.95303  195.60363 -47.55621 -190.59850  208.90485
    ## 
    ## $iterations
    ## [1] 332
    ## 
    ## $converged
    ## [1] TRUE
    ## 
    ## $loglik
    ## NULL
    ## 
    ## $imputed_data
    ##          V1    V2 V3    V4    V5
    ##  [1,]  7.00 26.00  6 60.00  78.5
    ##  [2,]  1.00 29.00 15 52.00  74.3
    ##  [3,] 11.00 56.00  8 20.00 104.3
    ##  [4,] 11.00 31.00  8 47.00  87.6
    ##  [5,]  7.00 52.00  6 33.00  95.9
    ##  [6,] 11.00 55.00  9 22.00 109.2
    ##  [7,]  3.00 71.00 17  0.88 102.7
    ##  [8,]  1.00 31.00 22 37.91  72.5
    ##  [9,]  2.00 54.00 18 19.90  93.1
    ## [10,] 12.89 65.84  4 14.45 115.9
    ## [11,] -0.47 48.20 23 20.83  83.8
    ## [12,]  9.99 68.08  9  8.19 113.3
    ## [13,] 10.11 62.43  8 15.45 109.4
    ## 
    ## attr(,"class")
    ## [1] "em_result"

------------------------------------------------------------------------

**Second Example**

Source: (Enders, 2022) Applied Missing Data Analysis (2nd ed.).

``` r
# DATA

# Source: Enders, C. K. (2022). Applied Missing Data Analysis (2nd ed.).

employee <- read.table("employee.dat", header = FALSE) 
employeecomplete <- read.table("employeecomplete.dat", header = FALSE) 

# Add meaningful column names (adapt to your variables)
# V1 = Case ID
# V2 = Department (1-5)
# V3 = Gender (0=male, 1=female)
# V4 = Married (0=no, 1=yes)
# V5 = Age in years
# V6 = Job tenure in months
# V7 = Job level (1-7)
# V8 = Salary in thousands
# V9 = Job satisfaction (1-7 scale)

colnames(employee) <- c("ID", "Dept", "Gender", "Married", "Age", 
                        "Tenure", "JobLevel", "Salary", "Satisfaction")

# Add meaningful column names (adapt to your variables)
colnames(employeecomplete) <- c("ID", "Dept", "Gender", "Married", "Age", 
                                "Tenure", "JobLevel", "Salary", "Satisfaction")
```

``` r
MCAR_Test(employee)
```

![](Analysis_of_Incomplete_Data_files/figure-gfm/unnamed-chunk-60-1.png)<!-- -->

    ## 
    ## Little's MCAR Test with Missing Pattern Analysis
    ## ===================================================================== 
    ## Estimation method:        Pairwise-complete
    ## Small-sample correction:  Bartlett
    ## --------------------------------------------------------------------- 
    ## Test statistic:           340.493 (df = 106)
    ## P-value:                  0.0000
    ## Decision:                 Strong evidence against MCAR (large effect)
    ## --------------------------------------------------------------------- 
    ## Effect size (χ²/df):    3.212
    ## --------------------------------------------------------------------- 
    ## Missing Data Diagnostics:
    ##  - Total missing values: 286 (5.0%)
    ##  - Variable with most NAs: Age (102 missing)
    ## 
    ## Top Missing Patterns:
    ##  1. Complete cases       (n = 432)
    ##  2. Age                  (n = 66)
    ##  3. Salary               (n = 39)
    ##  4. Tenure               (n = 22)
    ##  5. Gender, Age, JobLevel (n = 19)
    ##  6. Satisfaction         (n = 17)
    ##  7. Salary, Satisfaction (n = 9)
    ##  8. Age, Satisfaction    (n = 6)
    ##  9. Gender, JobLevel     (n = 5)
    ## 10. Gender, Age, JobLevel, Salary (n = 4)
    ## =====================================================================

<div style="background-color: #f0f0f0; padding: 15px; border-radius: 5px; margin-bottom: 20px;">

To evaluate the nature of the missing data, Little’s MCAR test was
performed using pairwise-complete estimation along with Bartlett’s
small-sample correction. The test yielded a chi-square statistic of
340.49 with 106 degrees of freedom, resulting in a p-value less than
0.0001. This provides strong evidence against the assumption that the
data are missing completely at random (MCAR). The effect size,
calculated as the ratio of the test statistic to its degrees of freedom
(χ²/df = 3.21), indicates a substantial deviation from MCAR. While large
sample sizes can make the test sensitive to small deviations, the
observed effect size suggests that the violation is meaningful rather
than trivial.

The analysis also revealed 17 distinct patterns of missing data across
the dataset, with a total of 286 missing values, corresponding to 5.0%
of all data points. The variable with the highest number of missing
values was Age, which had 102 missing entries. These findings suggest
that the missingness is not random and should be addressed using methods
that assume a less restrictive missing data mechanism, such as Missing
at Random (MAR).

Given the strong evidence against MCAR and the presence of structured
missingness, single imputation methods would be inappropriate, as they
tend to underestimate variability and distort relationships among
variables. Instead, multiple imputation (MI) is recommended. MI accounts
for uncertainty in the imputed values by generating several plausible
datasets and combining results across them, leading to more accurate
estimates and valid statistical inference under the MAR assumption. This
approach is particularly well-suited to the current dataset, given the
moderate amount of missing data and the identifiable patterns of
missingness.

</div>

------------------------------------------------------------------------

``` r
imputed_employee <- EM_algorithm(employee, verbose = FALSE)


# Columns to force as integers (adjust based on your dataset)
integer_cols <- c("Gender", "Married",  "Age", "JobLevel", "Dept", "Salary")  

for (col in integer_cols) {
  if (col %in% colnames(imputed_employee$imputed_data)) {
    # For binary variables (e.g., Gender, Married), threshold at 0.5
    if (col %in% c("Gender", "Married")) {
      imputed_employee$imputed_data[, col] <- as.integer(imputed_employee$imputed_data[, col] > 0.5)
    } 
    # For ordinal/numeric integers (e.g., JobLevel, Dept), round and convert
    else {
      imputed_employee$imputed_data[, col] <- as.integer(round(imputed_employee$imputed_data[, col]))
    }
  }
}
```

------------------------------------------------------------------------

This function computes RMSE, MAE, bias, normalized errors, and
correlation for imputed missing values compared to true values, for each
variable.

``` r
#' Compare Imputation Quality on Missing Data
#'
#' Computes RMSE, MAE, bias, normalized errors, and correlation for imputed missing values
#' compared to true values, for each variable.
#'
#' @param original Dataset with missing values (NA).
#' @param imputed Completed dataset after imputation.
#' @param true_data (Optional) True complete dataset with no missing values.
#'
#' @return A data frame summarizing imputation quality statistics for each variable.
#' @export
compare_stats_imputation <- function(original, imputed, true_data = NULL) {
  if (!identical(dim(original), dim(imputed))) stop("Datasets must have identical dimensions")
  
  original <- as.matrix(original)
  imputed <- as.matrix(imputed)
  if (!is.null(true_data)) {
    true_data <- as.matrix(true_data)
    if (!identical(dim(original), dim(true_data))) stop("true_data must match dimensions")
  }
  
  colnames(original) <- colnames(original) %||% paste0("V", seq_len(ncol(original)))
  colnames(imputed) <- colnames(imputed) %||% colnames(original)
  if (!is.null(true_data)) colnames(true_data) <- colnames(true_data) %||% colnames(original)
  
  stats <- lapply(seq_len(ncol(original)), function(i) {
    orig <- original[, i]
    imp <- imputed[, i]
    missing_mask <- is.na(orig)
    n_missing <- sum(missing_mask)
    
    if (!is.null(true_data) && n_missing > 0) {
      true_vals <- true_data[missing_mask, i]
      imp_vals <- imp[missing_mask]
      sd_true <- sd(true_vals)
      
      rmse_miss <- sqrt(mean((imp_vals - true_vals)^2))
      mae_miss <- mean(abs(imp_vals - true_vals))
      bias_miss <- mean(imp_vals - true_vals)
      corr_miss <- if (length(true_vals) > 1) cor(imp_vals, true_vals) else NA
      rmse_miss_norm <- if (sd_true > 0) rmse_miss / sd_true else NA
      mae_miss_norm <- if (sd_true > 0) mae_miss / sd_true else NA
    } else {
      rmse_miss <- mae_miss <- bias_miss <- corr_miss <- rmse_miss_norm <- mae_miss_norm <- NA
    }
    
    data.frame(
      Variable = colnames(original)[i],
      N_Missing = n_missing,
      RMSE_Missing = rmse_miss,
      MAE_Missing = mae_miss,
      Bias_Missing = bias_miss,
      RMSE_Missing_Norm = rmse_miss_norm,
      MAE_Missing_Norm = mae_miss_norm,
      Correlation_Missing = corr_miss,
      stringsAsFactors = FALSE
    )
  })
  
  do.call(rbind, stats)
}
```

------------------------------------------------------------------------

This function runs the EM algorithm on data with missing values, fills
imputed values back, and computes imputation diagnostics.

``` r
#' Analyze EM Algorithm on Dataset
#'
#' Runs the EM algorithm on data with missing values, fills imputed values back,
#' and computes imputation diagnostics.
#'
#' @param data Dataset with missing values (NA).
#' @param true_data (Optional) True complete dataset (no missing values).
#' @param verbose Logical to show EM progress messages.
#'
#' @return A list with convergence info, estimated parameters, diagnostics, and completed data.
#' @export
analyze_em_results <- function(data, true_data = NULL, verbose = FALSE) {
  if (!is.matrix(data)) data <- as.matrix(data)
  all_na_rows <- apply(data, 1, function(x) all(is.na(x)))
  data_clean <- data[!all_na_rows, , drop = FALSE]
  
  if (verbose) {
    cat("Removed", sum(all_na_rows), "completely empty rows\n")
    cat("Processing", nrow(data_clean), "rows with partial data\n")
  }
  
  result <- tryCatch({
    EM_algorithm(data_clean, verbose = verbose)
  }, error = function(e) {
    message("EM Algorithm failed: ", e$message)
    return(NULL)
  })
  
  if (is.null(result)) return(NULL)
  
  full_imputed <- data
  missing_in_clean <- apply(data_clean, 1, function(row) any(is.na(row)))
  valid_rows <- which(!all_na_rows)
  rows_to_impute <- valid_rows[missing_in_clean]
  
  full_imputed[rows_to_impute, ] <- result$imputed_data[missing_in_clean, ]
  
  diagnostics <- compare_stats_imputation(data, full_imputed, true_data)
  
  list(
    convergence = list(
      converged = result$converged,
      iterations = result$iterations
    ),
    parameters = list(
      means = result$mu,
      covariance = result$sigma
    ),
    diagnostics = diagnostics,
    imputed_data = full_imputed
  )
}
```

``` r
library(knitr)
library(kableExtra)
library(dplyr)

present_imputation_results <- function(analysis) {

  # 1. Display basic convergence info
  cat("========== EM Algorithm Summary ==========\n\n")
  status <- if (isTRUE(analysis$convergence$converged)) "Converged" else "Not Converged"
  cat(">> Convergence:\n")
  cat(sprintf("  Status:     %s\n", status))
  cat(sprintf("  Iterations: %d\n\n", analysis$convergence$iterations))
  
  # 2. Display parameter estimates
  if (!is.null(analysis$parameters$means)) {
    cat(">> Estimated Means:\n")
    print(round(analysis$parameters$means, 2))
    cat("\n")
  }
  
  if (!is.null(analysis$parameters$covariance)) {
    cat(">> Estimated Covariance Matrix:\n")
    print(round(analysis$parameters$covariance, 2))
    cat("\n")
  }
  
  # 3. Display diagnostics with color-coding
  
  
  # 4. Display first/last rows of imputed data
  if (!is.null(analysis$imputed_data)) {
    cat("\n>> Imputed Data Preview:\n")
    cat("First 6 rows:\n")
    print(head(analysis$imputed_data))
    cat("\nLast 6 rows:\n")
    print(tail(analysis$imputed_data))
  }
}


analysis <- analyze_em_results(employee[, -1], true_data = employeecomplete[, -1])
present_imputation_results(analysis)
```

    ## ========== EM Algorithm Summary ==========
    ## 
    ## >> Convergence:
    ##   Status:     Converged
    ##   Iterations: 16
    ## 
    ## >> Estimated Means:
    ##         Dept       Gender      Married          Age       Tenure     JobLevel 
    ##        53.00         0.32         0.48        28.60         9.61         3.98 
    ##       Salary Satisfaction 
    ##        20.15         4.92 
    ## 
    ## >> Estimated Covariance Matrix:
    ##                Dept Gender Married   Age Tenure JobLevel Salary Satisfaction
    ## Dept         918.67   0.40   -0.42 -2.45  -0.14    -1.14  11.89         1.43
    ## Gender         0.40   0.21   -0.01 -0.34  -0.28    -0.18  -0.46        -0.10
    ## Married       -0.42  -0.01    0.25  0.57   0.11     0.09   0.20         0.04
    ## Age           -2.45  -0.34    0.57 17.32   5.74     1.71   3.84         0.95
    ## Tenure        -0.14  -0.28    0.11  5.74   8.86     1.60   0.30        -0.10
    ## JobLevel      -1.14  -0.18    0.09  1.71   1.60     1.54   1.32         0.11
    ## Salary        11.89  -0.46    0.20  3.84   0.30     1.32  15.23         2.33
    ## Satisfaction   1.43  -0.10    0.04  0.95  -0.10     0.11   2.33         1.74
    ## 
    ## 
    ## >> Imputed Data Preview:
    ## First 6 rows:
    ##      Dept Gender Married   Age Tenure JobLevel Salary Satisfaction
    ## [1,]    1   0.00       1 32.00     11     3.00     18          3.5
    ## [2,]    1   1.00       1 30.86     13     4.00     18          3.5
    ## [3,]    1   1.00       1 30.00      9     4.00     18          3.5
    ## [4,]    1   1.00       1 29.00      8     3.00     18          3.5
    ## [5,]    1   1.00       0 26.00      7     4.00     18          3.5
    ## [6,]    1   0.36       0 27.39     10     3.95     18          3.5
    ## 
    ## Last 6 rows:
    ##        Dept Gender Married   Age Tenure JobLevel Salary Satisfaction
    ## [625,]  105      1       0 29.01     11        6     21            5
    ## [626,]  105      1       0 28.00      5        4     21            5
    ## [627,]  105      1       0 17.00      5        3     21            5
    ## [628,]  105      1       1 28.00     10        4     21            5
    ## [629,]  105      0       0 27.37      9        4     21            5
    ## [630,]  105      1       1 32.00      5        3     21            5

``` r
# Prepare data - exclude first 4 columns
imputed_df <- as.data.frame(analysis$imputed_data)[, -(1:4)]
complete_df <- as.data.frame(employeecomplete)[, -(1:4)]
variables <- names(complete_df)

# Function to safely convert to numeric and check validity
get_plottable_vars <- function(df) {
  plottable <- character(0)
  for (var in names(df)) {
    vals <- tryCatch({
      x <- as.numeric(as.character(df[[var]]))
      if (sum(!is.na(x)) >= 2) var else NULL
    }, error = function(e) NULL)
    if (!is.null(vals)) plottable <- c(plottable, var)
  }
  plottable
}

# Identify plottable variables in both datasets
plottable_vars <- intersect(
  get_plottable_vars(complete_df),
  get_plottable_vars(imputed_df)
)

# Only proceed if we have plottable variables
if (length(plottable_vars) > 0) {
  # Set up grid layout
  n_cols <- 2
  n_rows <- ceiling(length(plottable_vars) / n_cols)
  
  # Set graphical parameters with larger fonts
  par(mfrow = c(n_rows, n_cols),
      mar = c(5, 6, 4, 2),  # Increased margins for larger text
      oma = c(4, 4, 5, 2),
      cex.main = 1.8,  # Larger variable names
      cex.lab = 1.5)   # Larger axis labels
  
  # Create density plots
  for (var in plottable_vars) {
    # Convert to numeric
    true_vals <- as.numeric(as.character(complete_df[[var]]))
    imp_vals <- as.numeric(as.character(imputed_df[[var]]))
    
    # Calculate densities
    d_true <- density(true_vals[!is.na(true_vals)], adjust = 1.5)
    d_imp <- density(imp_vals[!is.na(imp_vals)], adjust = 1.5)
    
    # Create plot with larger text
    plot(range(c(d_true$x, d_imp$x)), range(c(d_true$y, d_imp$y)),
         type = "n", 
         main = var, 
         xlab = "", 
         ylab = "",
         cex.axis = 1.3)  # Larger axis numbers
    
    # Add grid
    grid(col = "gray90", lty = "dotted")
    
    # Add densities with transparency
    polygon(d_true, col = adjustcolor("#1E88E5", alpha.f = 0.1), border = NA)
    polygon(d_imp, col = adjustcolor("#FF0D57", alpha.f = 0.1), border = NA)
    
    # Add thicker density lines
    lines(d_true, col = adjustcolor("#1E88E5", alpha.f = 0.5), lwd = 4)
    lines(d_imp, col = adjustcolor("#FF0D57", alpha.f = 0.5), lwd = 4)
  }
  
  # Add global titles with larger fonts
  mtext("Variable Value", side = 1, outer = TRUE, line = 2, cex = 1.8)
  mtext("Density", side = 2, outer = TRUE, line = 2, cex = 1.8)
  mtext("Comparison of True (Blue) vs Imputed (Red) Distributions", 
        side = 3, outer = TRUE, line = 1, font = 2, cex = 2.2)
  
  # Reset parameters
  par(mfrow = c(1, 1))
  
} else {
  message("No variables with sufficient numeric data for density plots.")
  message("Variables attempted: ", paste(variables, collapse = ", "))
}
```

<img src="Analysis_of_Incomplete_Data_files/figure-gfm/unnamed-chunk-65-1.png" width="100%" />

``` r
# Prepare data - exclude first 4 columns
true_data <- as.data.frame(employeecomplete)[, -(1:4)]
imputed_data <- as.data.frame(analysis$imputed_data)[, -(1:4)]
variables <- names(true_data)

# Identify numeric variables with sufficient data
numeric_vars <- variables[sapply(variables, function(var) {
  is.numeric(true_data[[var]]) && 
    sum(!is.na(true_data[[var]])) >= 2 &&
    sum(!is.na(imputed_data[[var]])) >= 2
})]

# Only proceed if we have numeric variables
if (length(numeric_vars) > 0) {
  # Calculate layout
  n_cols <- 2
  n_rows <- ceiling(length(numeric_vars)/n_cols)
  
  # Adjusted graphical parameters
  par(mfrow = c(n_rows, n_cols),
      mar = c(4, 4.5, 3, 2),    # Margins for individual plots
      oma = c(4, 0, 5, 0))      # Outer margins
  
  # Create plots with lighter colors
  for (var in numeric_vars) {
    # Prepare data
    true_vals <- true_data[[var]]
    imp_vals <- imputed_data[[var]]
    
    # Create boxplot with pastel colors
    boxplot(list(True = true_vals, Imputed = imp_vals),
            main = "",
            col = c("#A6CEE3", "#FDBF6F"),  # Light blue and light orange
            border = c("#1F78B4", "#FF7F00"),  # Slightly darker borders
            boxwex = 0.6,
            las = 1,
            ylab = "",
            cex.axis = 0.9,
            outline = FALSE)
    
    # Add variable title as y-axis label
    mtext(var, side = 2, line = 3, cex = 0.9, font = 2, col = "gray30")
    
    # Add light grid
    grid(nx = NA, ny = NULL, col = "gray95", lty = "solid")
    
    # Add mean points with soft green
    points(1:2, 
           c(mean(true_vals, na.rm = TRUE),
           mean(imp_vals, na.rm = TRUE)),
           pch = 18, col = "#B2DF8A", cex = 2, lwd = 2)  # Soft green
    
    # Add subtle border
    box("plot", col = "gray80", lwd = 0.5)
  }
  
  # Add global titles with softer colors
  mtext("Comparison of True vs. Imputed Values", 
        outer = TRUE, side = 3, line = 1.5, cex = 1.4, font = 2, col = "gray20")
  mtext("Boxes show median/IQR | Green diamonds show means",
        outer = TRUE, side = 3, line = -0.5, cex = 1, col = "gray40")
  mtext("Variable Values", outer = TRUE, side = 1, line = 2, cex = 1.1, col = "gray20")
  
} else {
  cat("<div class='alert alert-warning'>No numeric variables with sufficient data for comparison.</div>")
  cat(paste("<div>Variables attempted:", paste(variables, collapse = ", "), "</div>"))
}
```

<img src="Analysis_of_Incomplete_Data_files/figure-gfm/boxplot-comparison-1.png" width="100%" />

``` r
# Reset graphical parameters
par(mfrow = c(1, 1))
```

``` r
library(formattable)
library(dplyr)

# Prepare the diagnostics data
diagnostics_table <- analysis$diagnostics %>%
  mutate(
    Missing = paste0(N_Missing, " (", round(N_Missing/nrow(analysis$imputed_data)*100, 1), "%)"),
    Bias = Bias_Missing,
    RMSE_Std = ifelse(is.na(RMSE_Missing), NA, RMSE_Missing/sd(analysis$imputed_data[,Variable], na.rm=TRUE)),
    MAE_Std = ifelse(is.na(MAE_Missing), NA, MAE_Missing/sd(analysis$imputed_data[,Variable], na.rm=TRUE)),
    Correlation = Correlation_Missing
  ) %>%
  select(Variable, Missing, Bias, RMSE_Std, MAE_Std, Correlation)

# Color coding functions
missing_color <- function(x) {
  pct <- as.numeric(gsub(".*\\((.*)%\\)", "\\1", x))
  ifelse(is.na(pct), "grey",
         ifelse(pct < 5, "#4dac26",  # Green
                ifelse(pct <= 15, "#fdae61",  # Orange
                       "#d7191c")))  # Red
}

bias_color <- function(x) {
  ifelse(is.na(x), "grey",
         ifelse(abs(x) < 0.1, "#4dac26",  # Green (near zero)
                ifelse(abs(x) < 0.3, "#fdae61",  # Orange
                       "#d7191c")))  # Red (large bias)
}

error_color <- function(x) {
  ifelse(is.na(x), "grey",
         ifelse(x < 0.1, "#4dac26",  # Green
                ifelse(x <= 0.3, "#fdae61",  # Orange
                       "#d7191c")))  # Red
}

corr_color <- function(x) {
  ifelse(is.na(x), "grey",
         ifelse(x > 0.6, "#4dac26",  # Green (excellent)
                ifelse(x > 0.3, "#fdae61",  # Orange (good)
                       "#d7191c")))  # Red (poor)
}

# Create the formatted table
formattable(
  diagnostics_table,
  align = c("l", rep("c", ncol(diagnostics_table)-1)),
  list(
    Variable = formatter("span", style = ~ style(font.weight = "bold")),
    Missing = formatter("span", 
                      style = x ~ style(display = "block",
                                      padding = "0 4px",
                                      `border-radius` = "4px",
                                      `background-color` = missing_color(x))),
    Bias = formatter("span",
                   style = x ~ style(display = "block",
                                   padding = "0 4px",
                                   `border-radius` = "4px",
                                   `background-color` = bias_color(x)),
                   x ~ sprintf("%.3f", x)),
    RMSE_Std = formatter("span",
                        style = x ~ style(display = "block",
                                        padding = "0 4px",
                                        `border-radius` = "4px",
                                        `background-color` = error_color(x)),
                        x ~ sprintf("%.3f", x)),
    MAE_Std = formatter("span",
                       style = x ~ style(display = "block",
                                       padding = "0 4px",
                                       `border-radius` = "4px",
                                       `background-color` = error_color(x)),
                       x ~ sprintf("%.3f", x)),
    Correlation = formatter("span",
                          style = x ~ style(display = "block",
                                          padding = "0 4px",
                                          `border-radius` = "4px",
                                          `background-color` = corr_color(x)),
                          x ~ ifelse(is.na(x), "N/A", sprintf("%.3f", x)))
  )
) %>%
  as.htmlwidget() %>%
  htmltools::tagList() %>%
  htmltools::browsable()
```

<div id="htmlwidget-05da248abfa2af52b743" class="formattable_widget html-widget" style="width:100%;height:500px;" width="100%" height="500"></div>
<script type="application/json" data-for="htmlwidget-05da248abfa2af52b743">{"x":{"html":"<table class=\"table table-condensed\">\n <thead>\n  <tr>\n   <th style=\"text-align:left;\"> Variable <\/th>\n   <th style=\"text-align:center;\"> Missing <\/th>\n   <th style=\"text-align:center;\"> Bias <\/th>\n   <th style=\"text-align:center;\"> RMSE_Std <\/th>\n   <th style=\"text-align:center;\"> MAE_Std <\/th>\n   <th style=\"text-align:center;\"> Correlation <\/th>\n  <\/tr>\n <\/thead>\n<tbody>\n  <tr>\n   <td style=\"text-align:left;\"> <span style=\"font-weight: bold\">Dept        <\/span> <\/td>\n   <td style=\"text-align:center;\"> <span style=\"display: block; padding: 0 4px; border-radius: 4px; background-color: #4dac26\">0 (0%)     <\/span> <\/td>\n   <td style=\"text-align:center;\"> <span style=\"display: block; padding: 0 4px; border-radius: 4px; background-color: grey\">NA<\/span> <\/td>\n   <td style=\"text-align:center;\"> <span style=\"display: block; padding: 0 4px; border-radius: 4px; background-color: grey\">NA<\/span> <\/td>\n   <td style=\"text-align:center;\"> <span style=\"display: block; padding: 0 4px; border-radius: 4px; background-color: grey\">NA<\/span> <\/td>\n   <td style=\"text-align:center;\"> <span style=\"display: block; padding: 0 4px; border-radius: 4px; background-color: grey\">N/A<\/span> <\/td>\n  <\/tr>\n  <tr>\n   <td style=\"text-align:left;\"> <span style=\"font-weight: bold\">Gender      <\/span> <\/td>\n   <td style=\"text-align:center;\"> <span style=\"display: block; padding: 0 4px; border-radius: 4px; background-color: #fdae61\">32 (5.1%)  <\/span> <\/td>\n   <td style=\"text-align:center;\"> <span style=\"display: block; padding: 0 4px; border-radius: 4px; background-color: #fdae61\">0.139<\/span> <\/td>\n   <td style=\"text-align:center;\"> <span style=\"display: block; padding: 0 4px; border-radius: 4px; background-color: #4dac26\">0.022<\/span> <\/td>\n   <td style=\"text-align:center;\"> <span style=\"display: block; padding: 0 4px; border-radius: 4px; background-color: #4dac26\">0.020<\/span> <\/td>\n   <td style=\"text-align:center;\"> <span style=\"display: block; padding: 0 4px; border-radius: 4px; background-color: #d7191c\">0.159<\/span> <\/td>\n  <\/tr>\n  <tr>\n   <td style=\"text-align:left;\"> <span style=\"font-weight: bold\">Married     <\/span> <\/td>\n   <td style=\"text-align:center;\"> <span style=\"display: block; padding: 0 4px; border-radius: 4px; background-color: #4dac26\">0 (0%)     <\/span> <\/td>\n   <td style=\"text-align:center;\"> <span style=\"display: block; padding: 0 4px; border-radius: 4px; background-color: grey\">NA<\/span> <\/td>\n   <td style=\"text-align:center;\"> <span style=\"display: block; padding: 0 4px; border-radius: 4px; background-color: grey\">NA<\/span> <\/td>\n   <td style=\"text-align:center;\"> <span style=\"display: block; padding: 0 4px; border-radius: 4px; background-color: grey\">NA<\/span> <\/td>\n   <td style=\"text-align:center;\"> <span style=\"display: block; padding: 0 4px; border-radius: 4px; background-color: grey\">N/A<\/span> <\/td>\n  <\/tr>\n  <tr>\n   <td style=\"text-align:left;\"> <span style=\"font-weight: bold\">Age         <\/span> <\/td>\n   <td style=\"text-align:center;\"> <span style=\"display: block; padding: 0 4px; border-radius: 4px; background-color: #d7191c\">102 (16.2%)<\/span> <\/td>\n   <td style=\"text-align:center;\"> <span style=\"display: block; padding: 0 4px; border-radius: 4px; background-color: #4dac26\">-0.064<\/span> <\/td>\n   <td style=\"text-align:center;\"> <span style=\"display: block; padding: 0 4px; border-radius: 4px; background-color: #fdae61\">0.216<\/span> <\/td>\n   <td style=\"text-align:center;\"> <span style=\"display: block; padding: 0 4px; border-radius: 4px; background-color: #fdae61\">0.165<\/span> <\/td>\n   <td style=\"text-align:center;\"> <span style=\"display: block; padding: 0 4px; border-radius: 4px; background-color: #fdae61\">0.434<\/span> <\/td>\n  <\/tr>\n  <tr>\n   <td style=\"text-align:left;\"> <span style=\"font-weight: bold\">Tenure      <\/span> <\/td>\n   <td style=\"text-align:center;\"> <span style=\"display: block; padding: 0 4px; border-radius: 4px; background-color: #4dac26\">26 (4.1%)  <\/span> <\/td>\n   <td style=\"text-align:center;\"> <span style=\"display: block; padding: 0 4px; border-radius: 4px; background-color: #d7191c\">0.575<\/span> <\/td>\n   <td style=\"text-align:center;\"> <span style=\"display: block; padding: 0 4px; border-radius: 4px; background-color: #fdae61\">0.138<\/span> <\/td>\n   <td style=\"text-align:center;\"> <span style=\"display: block; padding: 0 4px; border-radius: 4px; background-color: #fdae61\">0.110<\/span> <\/td>\n   <td style=\"text-align:center;\"> <span style=\"display: block; padding: 0 4px; border-radius: 4px; background-color: #d7191c\">0.232<\/span> <\/td>\n  <\/tr>\n  <tr>\n   <td style=\"text-align:left;\"> <span style=\"font-weight: bold\">JobLevel    <\/span> <\/td>\n   <td style=\"text-align:center;\"> <span style=\"display: block; padding: 0 4px; border-radius: 4px; background-color: #4dac26\">30 (4.8%)  <\/span> <\/td>\n   <td style=\"text-align:center;\"> <span style=\"display: block; padding: 0 4px; border-radius: 4px; background-color: #fdae61\">-0.213<\/span> <\/td>\n   <td style=\"text-align:center;\"> <span style=\"display: block; padding: 0 4px; border-radius: 4px; background-color: #4dac26\">0.043<\/span> <\/td>\n   <td style=\"text-align:center;\"> <span style=\"display: block; padding: 0 4px; border-radius: 4px; background-color: #4dac26\">0.037<\/span> <\/td>\n   <td style=\"text-align:center;\"> <span style=\"display: block; padding: 0 4px; border-radius: 4px; background-color: #4dac26\">0.655<\/span> <\/td>\n  <\/tr>\n  <tr>\n   <td style=\"text-align:left;\"> <span style=\"font-weight: bold\">Salary      <\/span> <\/td>\n   <td style=\"text-align:center;\"> <span style=\"display: block; padding: 0 4px; border-radius: 4px; background-color: #fdae61\">60 (9.5%)  <\/span> <\/td>\n   <td style=\"text-align:center;\"> <span style=\"display: block; padding: 0 4px; border-radius: 4px; background-color: #d7191c\">1.223<\/span> <\/td>\n   <td style=\"text-align:center;\"> <span style=\"display: block; padding: 0 4px; border-radius: 4px; background-color: #fdae61\">0.166<\/span> <\/td>\n   <td style=\"text-align:center;\"> <span style=\"display: block; padding: 0 4px; border-radius: 4px; background-color: #fdae61\">0.129<\/span> <\/td>\n   <td style=\"text-align:center;\"> <span style=\"display: block; padding: 0 4px; border-radius: 4px; background-color: #fdae61\">0.561<\/span> <\/td>\n  <\/tr>\n  <tr>\n   <td style=\"text-align:left;\"> <span style=\"font-weight: bold\">Satisfaction<\/span> <\/td>\n   <td style=\"text-align:center;\"> <span style=\"display: block; padding: 0 4px; border-radius: 4px; background-color: #fdae61\">36 (5.7%)  <\/span> <\/td>\n   <td style=\"text-align:center;\"> <span style=\"display: block; padding: 0 4px; border-radius: 4px; background-color: #d7191c\">-1.038<\/span> <\/td>\n   <td style=\"text-align:center;\"> <span style=\"display: block; padding: 0 4px; border-radius: 4px; background-color: #4dac26\">0.076<\/span> <\/td>\n   <td style=\"text-align:center;\"> <span style=\"display: block; padding: 0 4px; border-radius: 4px; background-color: #4dac26\">0.065<\/span> <\/td>\n   <td style=\"text-align:center;\"> <span style=\"display: block; padding: 0 4px; border-radius: 4px; background-color: #d7191c\">-0.577<\/span> <\/td>\n  <\/tr>\n<\/tbody>\n<\/table>"},"evals":[],"jsHooks":[]}</script>

**Imputation Quality Metrics for Each Variable**

- **`N_Missing`**:  
  The count and percentage of missing values in the variable before
  imputation.
  - **Color coding:**
    - **Green**: Missingness less than 5% — indicates very little
      missing data, so imputation is typically easier and more
      reliable.  
    - **Orange**: Missingness between 5% and 15% — moderate missing
      data, imputation quality may vary and should be checked
      carefully.  
    - **Red**: Missingness above 15% — high missingness; imputation may
      be less reliable and should be interpreted with caution.
- **`Bias_Missing`**:  
  The average difference between the imputed values and the true
  (observed) values, calculated only on the originally missing entries.
  - Computed as: **imputed value − true value**.  
  - **Interpretation:**
    - Values close to **0** indicate little systematic error (no
      consistent over- or under-estimation).  
    - Large positive or negative bias signals systematic over- or
      under-imputation, respectively, which can distort subsequent
      analyses.
- **`RMSE (standardized)`** (Root Mean Squared Error, standardized):  
  Measures the average magnitude of the imputation errors on missing
  values, accounting for variability in the variable by dividing RMSE by
  the standard deviation of the true values.
  - **Color coding:**
    - **Green**: RMSE \< 0.1
    - **Orange**: 0.1 \< RMSE \< 0.3
    - **Red**: RMSE \> 0.3
  - **Why standardize?** Different variables can have different scales
    and ranges; standardizing by the variable’s true standard deviation
    makes errors comparable across variables.  
  - Lower values indicate more accurate imputation.  
  - For example, a standardized RMSE of 0.2 means the average imputation
    error is about 20% of the natural variability of that variable.
- **`MAE (standardized)`** (Mean Absolute Error, standardized):  
  Similar to RMSE but uses the average absolute error instead of squared
  error, also standardized by the variable’s true standard deviation.
  - Less sensitive to large outliers compared to RMSE.  
  - Like standardized RMSE, smaller values indicate better imputation
    accuracy.
  - **Color coding:**
    - **Green**: RMSE \< 0.1
    - **Orange**: 0.1 \< RMSE \< 0.3
    - **Red**: RMSE \> 0.3
- **`Correlation_Missing`**:  
  Pearson correlation between imputed and true values for the missing
  entries only.
  - Reflects how well the imputed values preserve the relative ordering
    and relationships in the original data.  
  - **Color coding:**
    - **Green**: RMSE \< 0.3 (Near zero or negative correlations
      indicate poor or even inverse relationships, which is a red flag
      for imputation quality.)
    - **Orange**: 0.3 \< RMSE \< 0.6 (indicates **good recovery**, but
      imputation quality may be moderate. )
    - **Red**: RMSE \> 0.6 (typically considered **excellent
      recovery**.)

------------------------------------------------------------------------

**RMSE vs MAE**

| Case | What it Means |
|----|----|
| RMSE ≈ MAE | Errors are generally consistent and small. No large outliers. |
| RMSE \> MAE (by a lot) | Some **large errors** are inflating RMSE. Imputation might be good overall but bad for some cases. |
| Both RMSE and MAE are large | Imputation is **generally poor** — revisit your model or assumptions. |
| Both are small (near 0) | Imputation is **high quality** — close to true values on average. |

------------------------------------------------------------------------

**How to Interpret Standardized RMSE / MAE**

| Value         | Interpretation                                           |
|---------------|----------------------------------------------------------|
| **\< 0.1**    | Excellent (errors are \< 10% of the variable’s SD)       |
| **0.1 – 0.3** | Acceptable                                               |
| **\> 0.5**    | Poor — errors are large relative to the variable’s scale |

These metrics allow cross-variable comparison, even if variables are on
different scales.

------------------------------------------------------------------------

<div style="background-color: #f0f0f0; padding: 15px; border-radius: 5px; margin-bottom: 20px;">

To evaluate the quality of the multiple imputation results, several
metrics were examined for each variable with missing values, including
bias (difference between imputed and true values), standardized RMSE and
MAE, and the correlation between imputed and true values (when
available, typically in simulation settings).

For **Gender**, which had 5.1% missingness, the bias was modest at
0.139, with very small standardized errors (RMSE = 0.022, MAE = 0.020).
However, the correlation between true and imputed values was relatively
low (r = 0.159), suggesting the imputations captured general trends but
not fine-grained individual accuracy.

**Age** had the highest proportion of missingness (16.2%). The bias was
small (-0.064), and while the RMSE and MAE were higher than other
variables (0.216 and 0.165, respectively), they remain reasonable given
the level of missingness. The correlation of 0.434 indicates moderate
accuracy of the imputed values and suggests that imputation preserved
some, but not all, of the true variance in Age.

**Tenure**, with 4.1% missingness, showed higher bias (0.575) and a
moderate RMSE of 0.138. The correlation (r = 0.232) was low, which may
reflect instability in the imputation model for this variable or high
individual-level variability not well captured by the predictors.

For **Job Level**, which had 4.8% missingness, the bias was relatively
small (-0.213), and error metrics were low (RMSE = 0.043, MAE = 0.037).
The correlation was fairly strong (r = 0.655), indicating that the
imputation model performed well in preserving the true values’
structure.

**Salary**, missing 9.5% of values, showed the highest absolute bias
(1.223) among all variables. While standardized errors (RMSE = 0.166,
MAE = 0.129) were moderate, the correlation was decent (r = 0.561). This
suggests that while overall patterns in Salary were reasonably well
captured, there may have been some systematic overestimation or skew.

**Satisfaction**, with 5.7% missingness, had the most concerning result.
The bias was substantial (-1.038), and though error metrics were low
(RMSE = 0.076, MAE = 0.065), the negative correlation (r = –0.577)
indicates that the imputed values may be systematically misaligned with
the actual values, possibly reversing trends. This warrants closer
examination of model assumptions, potential nonlinearity, or
unaccounted-for predictors affecting Satisfaction.

For variables like **Department** and **Marrital Status**, which had no
missing values, diagnostics were not applicable.

**Summary**

The multiple imputation performed reasonably well for most variables,
with low-to-moderate bias and acceptable error metrics. However, the
imputation quality varied across variables:

- Strong performance: Job Level, Age (moderate)
- Moderate concerns: Gender, Tenure, Salary
- Red flag: Satisfaction, due to high bias and inverse correlation

</div>

These results suggest that while MI is appropriate, model refinement
(e.g., adding interactions, transforming variables, or checking
predictive relationships) may be necessary—especially for variables like
Satisfaction—to improve accuracy and reduce bias.

# References

<div id="refs" class="references csl-bib-body hanging-indent"
entry-spacing="0" line-spacing="2">

<div id="ref-Andridge:Little:2010" class="csl-entry">

Andridge, R. R., & Little, R. J. A. (2010). A review of hot deck
imputation for survey non-response. *International Statistical Review*,
*78*(1), 40–64.

</div>

<div id="ref-Bodner:2006" class="csl-entry">

Bodner, T. E. (2006). Missing data: Prevalence and reporting practices.
*Psychological Reports*, *99*(3), 675–680.

</div>

<div id="ref-vanBuuren:2018" class="csl-entry">

Buuren, S. van. (2018). *Flexible imputation of missing data* (2nd ed.).
Chapman & Hall/CRC. <https://doi.org/10.1201/9780429492259>

</div>

<div id="ref-Dempster:Laird:Rubin:1977" class="csl-entry">

Dempster, A. P., Laird, N. M., & Rubin, D. B. (1977). Maximum likelihood
from incomplete data via the EM algorithm. *Journal of the Royal
Statistical Society. Series B (Methodological)*, *39*(1), 1–38.

</div>

<div id="ref-Enders:2010" class="csl-entry">

Enders, C. K. (2010). *Applied missing data analysis*. The Guilford
Press.

</div>

<div id="ref-Enders:2022" class="csl-entry">

Enders, C. K. (2022). *Applied missing data analysis* (2nd ed.). The
Guilford Press.

</div>

<div id="ref-Graham:2009" class="csl-entry">

Graham, J. W. (2009). Missing data analysis: Making it work in the real
world. *Annual Review of Psychology*, *60*, 549–576.
<https://doi.org/10.1146/annurev.psych.58.110405.085530>

</div>

<div id="ref-Graham:2012" class="csl-entry">

Graham, J. W. (2012). Missing data: Analysis and design. *Annual Review
of Psychology*, *63*, 539–560.
<https://doi.org/10.1146/annurev-psych-120710-100433>

</div>

<div id="ref-Little:1988" class="csl-entry">

Little, R. J. A. (1988). A test of missing completely at random for
multivariate data with missing values. *Journal of the American
Statistical Association*, *83*(404), 1198–1202.

</div>

<div id="ref-Little:1993" class="csl-entry">

Little, R. J. A., & Rubin, D. B. (1993). *Statistical analysis with
missing data*. Wiley.

</div>

<div id="ref-Little:Rubin:2002" class="csl-entry">

Little, R. J. A., & Rubin, D. B. (2002). *Statistical analysis with
missing data*. Wiley.

</div>

<div id="ref-Little:2019" class="csl-entry">

Little, R. J. A., & Rubin, D. B. (2019). *Statistical analysis with
missing data* (3rd ed.). Wiley.

</div>

<div id="ref-Orchard:Woodbury:1972" class="csl-entry">

Orchard, T., & Woodbury, M. A. (1972). A missing information principle:
Theory and applications. In *Theory of Statistics: Vols. Volume 1* (pp.
697–715). University of California Press; Proceedings of the Sixth
Berkeley Symposium on Mathematical Statistics; Probability.

</div>

<div id="ref-Peugh:Enders:2004" class="csl-entry">

Peugh, J. L., & Enders, C. K. (2004). Missing data in educational
research: A review of reporting practices and suggestions for
improvement. *Review of Educational Research*, *74*(4), 525–556.

</div>

<div id="ref-Rubin:1976" class="csl-entry">

Rubin, D. B. (1976). Inference and missing data. *Biometrika*, *63*(3),
581–592.

</div>

<div id="ref-Rubin:1987" class="csl-entry">

Rubin, D. B. (1987). *Multiple imputation for nonresponse in surveys*.
Wiley.

</div>

<div id="ref-Schafer:1997" class="csl-entry">

Schafer, J. L. (1997). *Analysis of incomplete multivariate data*.
Chapman; Hall/CRC.

</div>

<div id="ref-Schafer:Graham:2002" class="csl-entry">

Schafer, J. L., & Graham, J. W. (2002). Missing data: Our view of the
state of the art. *Psychological Methods*, *7*(2), 147–177.

</div>

</div>
