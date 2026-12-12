# Builds the synthetic example dataset shipped with the package:
#   data/cohort_example.rda and inst/extdata/cohort_example.dta
# Entirely simulated: no real survey or cohort data are used.
library(haven)
library(labelled)
set.seed(2026)
n <- 1000
codes <- c(Refused = -9, "Don't know" = -8, "Not applicable" = -1)
# Replace a share of values with negative missing-value codes
add_codes <- function(x, p) {
  i <- stats::runif(n) < p
  x[i] <- sample(unname(codes), sum(i), replace = TRUE, prob = c(.2, .3, .5))
  x
}
cohort_example <- data.frame(
  id = 1:n,
  sex = labelled(add_codes(sample(1:2, n, TRUE), .01), c(Male = 1, Female = 2, codes)),
  age = labelled(add_codes(sample(40:55, n, TRUE), .02), codes),
  bmi = labelled(add_codes(round(stats::rnorm(n, 27, 4.5), 1), .05), codes),
  income = labelled(add_codes(round(stats::rlnorm(n, 6.6, .5)), .08), codes),
  wellbeing = labelled(add_codes(sample(0:12, n, TRUE, prob = 13:1), .04), codes),
  smoking = labelled(add_codes(sample(1:4, n, TRUE, prob = c(5, 3, 1, 2)), .03),
                     c(Never = 1, Former = 2, Occasional = 3, Daily = 4, codes)),
  zscore = round(stats::rnorm(n), 2),
  region = factor(sample(c("North", "Midlands", "South", "Wales", "Scotland"), n, TRUE)),
  interview = sample(c("Face to face", "Web", "Telephone"), n, TRUE, prob = c(5, 4, 1)),
  stringsAsFactors = FALSE
)
# A few tagged missing values (Stata's .a, .b): "not asked" by design
na_a <- sample(which(cohort_example$income > 0), 15)
cohort_example$income[na_a] <- tagged_na("a")
val_label(cohort_example$income, tagged_na("a")) <- "Not asked"
cohort_example <- set_variable_labels(cohort_example,
  id = "Person identifier",
  sex = "Sex",
  age = "Age at interview (years)",
  bmi = "Body mass index (kg/m2)",
  income = "Net weekly household income",
  wellbeing = "Wellbeing score (0-12, higher = more distress)",
  smoking = "Smoking status",
  zscore = "Cognitive test score (standardised)",
  region = "Region of residence",
  interview = "Interview mode")
cohort_example <- tibble::as_tibble(cohort_example)

usethis::use_data(cohort_example, overwrite = TRUE, compress = "xz")
write_dta(cohort_example, "inst/extdata/cohort_example.dta")
