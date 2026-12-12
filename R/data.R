#' Synthetic labelled cohort data
#'
#' A small, entirely simulated dataset in the style of a cohort or panel
#' survey, used in examples and the vignette. Several variables use negative
#' missing-value codes (-9 Refused, -8 Don't know, -1 Not applicable), as
#' many survey datasets do, and `income` has tagged missing values
#' ([haven::tagged_na()], Stata's `.a`). The same data are available as a
#' `.dta` file: `system.file("extdata", "cohort_example.dta", package =
#' "peekr")`.
#'
#' @format A tibble with 1,000 rows and 10 variables:
#' \describe{
#'   \item{id}{Person identifier.}
#'   \item{sex}{Sex (labelled: 1 Male, 2 Female, plus missing codes).}
#'   \item{age}{Age at interview in years (labelled missing codes only).}
#'   \item{bmi}{Body mass index (kg/m2).}
#'   \item{income}{Net weekly household income; `.a` = not asked.}
#'   \item{wellbeing}{Wellbeing score, 0-12, higher = more distress.}
#'   \item{smoking}{Smoking status (1 Never to 4 Daily).}
#'   \item{zscore}{Standardised cognitive score: genuine negative values,
#'     no codes.}
#'   \item{region}{Region of residence (factor).}
#'   \item{interview}{Interview mode (character).}
#' }
#' @source Simulated; see `data-raw/cohort_example.R` in the package source.
#' @examples
#' labelled::look_for(cohort_example, "income|smok")
#' table(haven::as_factor(cohort_example$smoking))
"cohort_example"
