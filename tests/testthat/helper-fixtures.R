# Shared fixtures for the tests. All data are synthetic.
# haven/labelled helpers used to build test data
labelled <- haven::labelled; labelled_spss <- haven::labelled_spss
tagged_na <- haven::tagged_na; write_dta <- haven::write_dta
`val_labels<-` <- labelled::`val_labels<-`; set_variable_labels <- labelled::set_variable_labels
var_label <- labelled::var_label; val_labels <- labelled::val_labels
testServer <- shiny::testServer
# Never write the remembered-folder file into the user's real config.
Sys.setenv(R_USER_CONFIG_DIR = file.path(tempdir(), "peekr-test-config"))
ok <- function(cond, msg) testthat::expect_true(isTRUE(cond), label = msg)

set.seed(1)
n <- 200
df <- data.frame(
  id = 100000001 + 0:(n-1),
  sex = labelled(sample(c(1,2), n, TRUE), c(Male = 1, Female = 2)),
  age = labelled(c(-9, round(runif(n-1, 18, 80))), c(Refused = -9)),
  score = c(NA, rnorm(n-1)),
  town = sample(c("Leeds","York","Hull<&>"), n, TRUE),
  grp = factor(sample(c("a","b"), n, TRUE)))
df$age[5] <- tagged_na("a"); val_labels(df$age) <- c(Refused = -9, "Not asked" = tagged_na("a"))
df <- set_variable_labels(df, sex = "Sex of cohort member", age = "Age at interview", town = "Town of residence")
df_copy <- df                       # to check the browser never modifies data
plain <- data.frame(x = 1:10, y = letters[1:10])
params <- function(start=0, length=5, order=NULL) list(draw="1", start=as.character(start), length=as.character(length), order=order)

good <- file.path(tempdir(), "good.dta"); write_dta(df, good)

bad <- file.path(tempdir(), "bad.dta"); writeLines("this is not a stata file", bad)

set.seed(7)
cls <- data.frame(
  income = labelled(c(-9, -8, -1, -1, round(runif(95, 100, 900)), NA),
                    c(Refused = -9, "Don't know" = -8, "Not applicable" = -1)),
  sex = labelled(c(rep(1, 40), rep(2, 50), -9, -9, -1, rep(NA, 7)),
                 c(Male = 1, Female = 2, Refused = -9, "N/A" = -1)),
  z = c(-2.1, -0.5, rnorm(98)),
  grp = factor(c(rep("a", 60), rep("b", 35), rep(NA, 5))))

pct_of <- function(d, val) d$freq$table$Percent[d$freq$table$Value == val]

sp <- data.frame(q = labelled_spss(c(1, 2, 2, -9, -8, 99, NA), c(Refused = -9, DK = -8),
                                   na_values = -9, na_range = c(90, Inf)),
                 t = labelled(c(1, 2, tagged_na("a"), -1, 1, 2, 1), c(Yes = 1, No = 2, "Not asked" = tagged_na("a"), "N/A" = -1)))
