## data-raw/generate_datasets.R
## Run once: source("data-raw/generate_datasets.R")

set.seed(2025)

# ── 1. icarm_racism_survey ───────────────────────────────────
n <- 150L
age       <- sample(18L:75L, n, replace=TRUE)
gender    <- factor(sample(c("male","female","diverse"), n,
               replace=TRUE, prob=c(0.45,0.45,0.10)))
hair_color <- factor(sample(c("blonde","brown","black","other"),
               n, replace=TRUE, prob=c(0.25,0.40,0.25,0.10)))
skin_color <- factor(sample(c("light","medium","dark"), n,
               replace=TRUE, prob=c(0.55,0.30,0.15)))
rel_status <- factor(sample(c("single","engaged","married"), n,
               replace=TRUE, prob=c(0.40,0.40,0.20)))
racism_impact <- pmax(0, pmin(10,
  round(3 + 0.5*(skin_color=="dark") + 0.3*(skin_color=="medium") +
        0.2*(gender=="diverse") - 0.1*(age-40)/10 +
        rnorm(n, 0, 2))))
police_stop <- factor(sample(c("0 times","1 time","2 or more"),
  n, replace=TRUE,
  prob=c(0.60 - 0.15*(skin_color=="dark"),
         0.25, 0.15 + 0.15*(skin_color=="dark"))[1:3]))
migrant_status <- factor(sample(c("Yes","No"), n,
  replace=TRUE, prob=c(0.30,0.70)))
income <- round(pmax(500, rnorm(n, 2800, 1200)))
education <- factor(sample(
  c("No qualification","High school","Bachelor","Master","Doctorate"),
  n, replace=TRUE, prob=c(0.05,0.30,0.35,0.25,0.05)),
  levels=c("No qualification","High school","Bachelor",
            "Master","Doctorate"), ordered=TRUE)
employment <- factor(sample(
  c("Employed","Unemployed","Student","Retired"), n,
  replace=TRUE, prob=c(0.55,0.20,0.15,0.10)))
area_type <- factor(sample(c("Urban","Rural"), n,
  replace=TRUE, prob=c(0.70,0.30)))
religion  <- factor(sample(
  c("Christian","Muslim","Other","Not Religious"), n,
  replace=TRUE, prob=c(0.40,0.25,0.20,0.15)))
lang_prof <- factor(sample(
  c("None","Basic","Intermediate","Fluent"), n,
  replace=TRUE, prob=c(0.05,0.20,0.40,0.35)),
  levels=c("None","Basic","Intermediate","Fluent"), ordered=TRUE)
n_friends <- sample(0L:10L, n, replace=TRUE)
pol_orient <- sample(0L:3L, n, replace=TRUE)

icarm_racism_survey <- tibble::tibble(
  age, gender, hair_color, skin_color,
  relationship_status  = rel_status,
  racism_impact, police_stop, migrant_status,
  income, education_level = education,
  employment_status    = employment,
  area_type, religion,
  language_proficiency = lang_prof,
  number_of_friends    = n_friends,
  political_orientation = pol_orient
)

# ── 2. icarm_medical ─────────────────────────────────────────
set.seed(2025)
n2 <- 500L
age2      <- sample(18L:90L, n2, replace=TRUE)
gender2   <- factor(sample(c("male","female"), n2, TRUE, prob=c(0.45,0.55)))
bmi       <- round(pmax(15, rnorm(n2, 26, 5)), 1)
systolic  <- round(pmax(90, rnorm(n2, 125, 20)))
diastolic <- round(pmax(60, rnorm(n2, 80, 12)))
glucose   <- round(pmax(60, rnorm(n2, 100, 25)))
smoker    <- factor(sample(c("Yes","No"), n2, TRUE, prob=c(0.25,0.75)))
diabetes  <- factor(sample(c("Yes","No"), n2, TRUE,
               prob=c(0.12 + 0.08*(bmi>30), 1-(0.12+0.08*(bmi>30)))[1:2]))
insurance <- factor(sample(c("Public","Private","None"), n2, TRUE,
               prob=c(0.45,0.40,0.15)))
num_visits <- pmax(0L, rpois(n2, 3))
length_stay <- pmax(1L, rpois(n2, 4))

logit_read <- -3 + 0.03*(age2-50) + 0.05*(bmi-25) +
              0.01*(systolic-120) + 0.02*(glucose-100) +
              0.4*(smoker=="Yes") + 0.6*(diabetes=="Yes") -
              0.3*(insurance=="Private") +
              0.1*num_visits + rnorm(n2, 0, 0.5)
p_read     <- 1/(1+exp(-logit_read))
readmitted <- factor(ifelse(rbinom(n2,1,p_read)==1,"Yes","No"))

icarm_medical <- tibble::tibble(
  age=age2, gender=gender2, bmi,
  systolic_bp=systolic, diastolic_bp=diastolic,
  glucose_level=glucose, smoker, diabetes, insurance,
  num_prior_visits=num_visits, length_of_stay=length_stay,
  readmitted
)

# ── 3. icarm_financial ───────────────────────────────────────
set.seed(2025)
n3 <- 1000L
age3        <- sample(20L:75L, n3, replace=TRUE)
income3     <- round(pmax(1000, rlnorm(n3, log(30000), 0.7)))
credit_score <- round(pmax(300, pmin(850,
  rnorm(n3, 650, 80))))
loan_amount <- round(pmax(1000, rlnorm(n3, log(15000), 0.8)))
loan_term   <- sample(c(12L,24L,36L,48L,60L), n3, TRUE)
employment3 <- factor(sample(
  c("Employed","Self-employed","Unemployed","Retired"), n3, TRUE,
  prob=c(0.55,0.15,0.15,0.15)))
home_owner  <- factor(sample(c("Yes","No"), n3, TRUE,
  prob=c(0.60,0.40)))
num_accounts <- sample(1L:8L, n3, replace=TRUE)
debt_ratio  <- round(pmax(0, pmin(1, rnorm(n3, 0.35, 0.15))), 2)
gender3     <- factor(sample(c("male","female"), n3, TRUE,
  prob=c(0.52,0.48)))
ethnicity   <- factor(sample(
  c("White","Black","Hispanic","Asian","Other"), n3, TRUE,
  prob=c(0.60,0.13,0.18,0.06,0.03)))

logit_def <- -4 + 0.002*loan_amount/1000 -
             0.003*credit_score/100 +
             0.005*(debt_ratio*100) -
             0.01*income3/10000 +
             0.3*(employment3=="Unemployed") +
             0.2*(home_owner=="No") +
             rnorm(n3, 0, 0.5)
p_def     <- 1/(1+exp(-logit_def))
default   <- factor(ifelse(rbinom(n3,1,p_def)==1,"Yes","No"))

icarm_financial <- tibble::tibble(
  age=age3, income=income3, credit_score,
  loan_amount, loan_term,
  employment_status=employment3, home_owner,
  num_accounts, debt_ratio, gender=gender3,
  ethnicity, default
)

# ── Save ─────────────────────────────────────────────────────
dir.create("data", showWarnings=FALSE)
save(icarm_racism_survey, file="data/icarm_racism_survey.rda",
     compress="bzip2")
save(icarm_medical, file="data/icarm_medical.rda", compress="bzip2")
save(icarm_financial, file="data/icarm_financial.rda",
     compress="bzip2")

message("Datasets saved:")
message("  icarm_racism_survey : ", nrow(icarm_racism_survey), " rows")
message("  icarm_medical       : ", nrow(icarm_medical), " rows")
message("  icarm_financial     : ", nrow(icarm_financial), " rows")
