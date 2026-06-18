# =============================================================
# icarm v0.1.0 — Setup and Test Script
# Run each section ONE AT A TIME in the RStudio Console
# =============================================================

# ── SECTION 1: Set working directory ─────────────────────────
setwd("C:/Users/olawa/OneDrive/Desktop/icarm")
getwd()

# ── SECTION 2: Install required packages ─────────────────────
pkgs <- c("devtools","roxygen2","testthat","rcmdcheck",
          "rpart","ggplot2","dplyr","tidyr","tibble",
          "purrr","rlang","jsonlite","digest",
          "randomForest","xgboost","e1071",
          "mgcv","glmnet","nnet","DALEX","pROC")
new  <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(new) > 0) install.packages(new)
message("All packages ready")

# ── SECTION 3: Generate datasets ─────────────────────────────
source("data-raw/generate_datasets.R")
message("Datasets: ", paste(list.files("data/"), collapse=", "))

# ── SECTION 4: Document and load ─────────────────────────────
devtools::document()
devtools::load_all()
message("Load OK")

# ── SECTION 5: Quick smoke test ───────────────────────────────
library(icarm)

# Test 1: Multiclass (iris)
m1 <- icarm_fit(Species ~ ., iris)
print(m1)
ex1 <- icarm_explain(m1)
icarm_plot_importance(ex1)

# Test 2: Regression (mtcars)
m2 <- icarm_fit(mpg ~ cyl + wt + hp, mtcars, model = "linear")
yhat2 <- predict(m2, mtcars)
print(icarm_metrics(mtcars$mpg, yhat2))

# Test 3: Binary (medical dataset)
data(icarm_medical)
sp   <- icarm_split(icarm_medical, stratify = "readmitted")
m3   <- icarm_fit(readmitted ~ ., sp$train,
                  model = "logistic", positive = "Yes")
print(m3)
yhat3  <- predict(m3, sp$test, type = "class")
yprob3 <- predict(m3, sp$test, type = "prob")[, "Yes"]
print(icarm_metrics(sp$test$readmitted, yhat3,
                    y_prob = yprob3, positive = "Yes"))

# Test 4: Fairness audit
fair3 <- icarm_fairness(m3, sp$test,
                         outcome   = "readmitted",
                         protected = "gender",
                         positive  = "Yes")
print(fair3)
icarm_plot_fairness(fair3, metric = "dp_ratio", ref_line = 0.8)

# Test 5: Calibration
cal3 <- icarm_calibrate(m3, sp$test, "readmitted", "Yes")
print(cal3)
icarm_plot_calibration(cal3)

# Test 6: Random Forest
data(icarm_financial)
m4 <- icarm_fit(default ~ credit_score + income +
                loan_amount + debt_ratio,
                icarm_financial,
                model    = "random_forest",
                positive = "Yes")
print(m4)

# Test 7: Model comparison
sp2 <- icarm_split(icarm_financial, stratify = "default")
m_log <- icarm_fit(default ~ credit_score + income +
                   loan_amount + debt_ratio,
                   sp2$train, model = "logistic",
                   positive = "Yes")
m_rf  <- icarm_fit(default ~ credit_score + income +
                   loan_amount + debt_ratio,
                   sp2$train, model = "random_forest",
                   positive = "Yes")
cmp <- icarm_compare(
  models    = list(Logistic = m_log, RF = m_rf),
  test_data = sp2$test,
  outcome   = "default",
  protected = "gender",
  positive  = "Yes"
)
print(cmp)
icarm_plot_comparison(cmp,
  metrics = c("accuracy","f1","max_tpr_gap","min_dp_ratio"))

# Test 8: Scorecard
icarm_scorecard(m_log, sp2$test,
                outcome   = "default",
                protected = "ethnicity",
                positive  = "Yes",
                analyst   = "O. O. Awe",
                project   = "Financial Default Study")

# ── SECTION 6: Full test suite ───────────────────────────────
devtools::test()
# Target: [ FAIL 0 | WARN 0 | SKIP 0 | PASS 30+ ]

# ── SECTION 7: R CMD CHECK ───────────────────────────────────
devtools::check(
  build_args = "--no-build-vignettes",
  args       = c("--no-examples", "--no-tests",
                 "--no-manual", "--no-vignettes"),
  vignettes  = FALSE, manual = FALSE, cran = FALSE
)
# Target: 0 errors | 0 warnings | 0 notes

# ── SECTION 8: Build for CRAN ────────────────────────────────
devtools::build()
# Then submit to https://cran.r-project.org/submit.html
