############################################################
## 0. Setup: load data and basic preprocessing
############################################################
## load dataset
dat <- read.csv("data/social_media_vs_productivity.csv", header = TRUE, stringsAsFactors = FALSE)
head(dat)
str(dat)
## transform data type
# categorical
dat$gender <- factor(dat$gender)
dat$job_type <- factor(dat$job_type)
dat$social_platform_preference <- factor(dat$social_platform_preference)
# logical true or false
dat$uses_focus_apps <- dat$uses_focus_apps == "True"
dat$has_digital_wellbeing_enabled <- dat$has_digital_wellbeing_enabled == "True"

############################################################
## 1. Missing values, duplicates, and range checks
############################################################
## checking missing values, then delete or impute (mean/median or model-based/mice package) 
library(naniar)
colSums(is.na(dat))
vis_miss(dat)
# using mean to impute missing values 
impute_median <- function(x) {
  x[is.na(x)] <- median(x, na.rm = TRUE); return(x)
}
num_vars <- c("daily_social_media_time",
              "perceived_productivity_score",
              "actual_productivity_score",
              "stress_level",
              "sleep_hours",
              "screen_time_before_sleep",
              "job_satisfaction_score")
dat[num_vars] <- lapply(dat[num_vars], impute_median)
# or delete rows having missing values
# dat_complete <- na.omit(dat)
# nrow(dat_complete) # 17,000 records kept

## remove duplicates
# dat <- dat[!duplicated(dat), ] # no duplicates

## checking out of range values
summary(dat$daily_social_media_time)
summary(dat$work_hours_per_day)
summary(dat$sleep_hours)
summary(dat$days_feeling_burnout_per_month)
# no wired records like over 24 hrs/31 days or <0...

############################################################
## 2. Univariate EDA: numeric & categorical
############################################################
## Understand the distribution of key predictors
library(ggplot2)
library(tidyr)
library(tidyverse)
# numeric variables
numeric_vars <- c(
  "age",
  "daily_social_media_time",
  "number_of_notifications",
  "work_hours_per_day",
  "stress_level",
  "sleep_hours",
  "screen_time_before_sleep",
  "breaks_during_work",
  "coffee_consumption_per_day",
  "days_feeling_burnout_per_month",
  "weekly_offline_hours",
  "job_satisfaction_score")
# 1). summary
for (v in numeric_vars) {
  cat("\n====================================\n")
  cat("Variable:", v, "\n")
  print(summary(dat[[v]]))
}
dat_numeric <- dat %>%
  select(all_of(numeric_vars)) %>%
  pivot_longer(cols = everything(), names_to = "variable", values_to = "value")
# 2). Histograms for all numeric variables
ggplot(dat_numeric, aes(x = value)) +
  geom_histogram(fill="lightcyan2", color="slategray2", bins=40) +
  facet_wrap(~ variable, scales = "free") +
  theme_bw() +
  labs(title="Univariate Distribution of Numeric Variables")
# 3). Boxplots
ggplot(dat_numeric, aes(x = variable, y = value)) +
  geom_boxplot(fill="lightsteelblue1") +
  theme_bw() +
  theme(axis.text.x = element_text(angle=45, hjust=1)) +
  labs(title="Boxplots of Numeric Variables")

# categorical variables
cat_vars <- c("gender", "job_type", "social_platform_preference",
              "uses_focus_apps", "has_digital_wellbeing_enabled")
for (v in cat_vars) {
  cat("\n====================================\n")
  cat("Categorical Variable:", v, "\n")
  print(table(dat[[v]]))
  print(prop.table(table(dat[[v]])))
}

# outcome variables
outcome_vars <- c(
  "actual_productivity_score",
  "perceived_productivity_score",
  "stress_level" )
for (v in outcome_vars) {
  cat("\n====================================\n")
  cat("Variable:", v, "\n")
  print(summary(dat[[v]])) }
dat_outcome <- dat %>%
  select(all_of(outcome_vars)) %>%
  pivot_longer(cols = everything(),
               names_to = "variable",
               values_to = "value")
ggplot(dat_outcome, aes(x = value)) +
  geom_histogram(fill = "lightcyan3", color = "slategray2", bins = 40) +
  facet_wrap(~ variable, scales = "free") +
  theme_bw() +
  labs(title = "Univariate Distribution of Outcome Variables",
       x = "Value",
       y = "Count")
ggplot(dat_outcome, aes(x = variable, y = value)) +
  geom_boxplot(fill = "lightsteelblue") +
  theme_bw() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1)) +
  labs(title = "Boxplots of Outcome Variables",
       x = "Outcome",
       y = "Value")

############################################################
## 3. Bivariate EDA: predictors vs outcomes
############################################################
## Inspect relationships between predictors and outcomes (productivity, stress, well-being).
# actual productivity
cont_predictors <- c("daily_social_media_time", "number_of_notifications","work_hours_per_day",
                     "sleep_hours", "screen_time_before_sleep",
                     "breaks_during_work", "coffee_consumption_per_day",
                     "days_feeling_burnout_per_month", "weekly_offline_hours","job_satisfaction_score")
for (v in cont_predictors) {
  p <- ggplot(dat, aes_string(x = v, y = "actual_productivity_score")) +
    geom_point(alpha = 0.3, color = "lightskyblue1") +
    geom_smooth(method = "lm", se = FALSE, color = "red") +
    theme_bw() +
    labs(title = paste("Actual Productivity vs", v))
  print(p)
}
for (v in cat_vars) {
  p <- ggplot(dat, aes_string(x = v, y = "actual_productivity_score")) +
    geom_boxplot(fill = "lightsteelblue1") +
    theme_bw() +
    labs(title = paste("Actual Productivity by", v))
  print(p)
}

# perceived productivity
for (v in cont_predictors) {
  p <- ggplot(dat, aes_string(x = v, y = "perceived_productivity_score")) +
    geom_point(alpha = 0.3, color = "skyblue1") +
    geom_smooth(method = "lm", se = FALSE, color = "red") +
    theme_bw() +
    labs(title = paste("Perceived Productivity vs", v))
  print(p)
}
for (v in cat_vars) {
  p <- ggplot(dat, aes_string(x = v, y = "perceived_productivity_score")) +
    geom_boxplot(fill = "lightsteelblue1") +
    theme_bw() +
    labs(title = paste("Perceived Productivity by", v))
  print(p)
}


############################################################
## 4. Multicollinearity: correlations & VIF
############################################################
## Evaluate multicollinearity (important for Bayesian linear regression).
library(corrplot)
cor_mat <- dat %>%
  select(all_of(numeric_vars),
         all_of(c("perceived_productivity_score", "actual_productivity_score"))) %>% cor(use = "pairwise.complete.obs")
corrplot(cor_mat, method = "color", type = "upper", tl.cex = 0.7, number.cex = 0.7)
cor(dat$actual_productivity_score, dat$perceived_productivity_score, use="pairwise")
# job_satisfaction_score shows a strong positive correlation with both: actual productivity score; perceived productivity score
# check Variance Inflation Factor (VIF) evaluates multicollinearity among predictors.
library(car)
predictors <- c(
  "age",
  "gender",
  "job_type",
  "daily_social_media_time",
  "social_platform_preference",
  "number_of_notifications",
  "work_hours_per_day",
  "stress_level",
  "sleep_hours",
  "screen_time_before_sleep",
  "breaks_during_work",
  "uses_focus_apps",
  "has_digital_wellbeing_enabled",
  "coffee_consumption_per_day",
  "days_feeling_burnout_per_month",
  "weekly_offline_hours",
  "job_satisfaction_score"
)
form_actual <- as.formula(paste("actual_productivity_score ~", paste(predictors, collapse = " + ")))
form_perceived <- as.formula(paste("perceived_productivity_score ~", paste(predictors, collapse = " + ")))
# Model actual VIF
vif(lm(form_actual, data = dat))
# Model perceived VIF
vif(lm(form_perceived, data = dat))
# all <5 => using in bayesian linear model

############################################################
## 5. Linearity checks with GAM & simple transformations
############################################################
## Assess linearity assumptions between predictors and outcome.
library(mgcv)
for (v in cont_predictors) {
  f1 <- as.formula(paste("actual_productivity_score ~ s(", v, ")", sep=""))
  gam1 <- gam(f1, data = dat)
  plot(gam1, main = paste("GAM Smooth:", v, "→ actual productivity"))
}
for (v in cont_predictors) {
  f2 <- as.formula(paste("perceived_productivity_score ~ s(", v, ")", sep=""))
  gam2 <- gam(f2, data = dat)
  plot(gam2, main = paste("GAM Smooth:", v, "→ perceived productivity"))
}

dat$log_social_media_time <- log1p(dat$daily_social_media_time)
dat$log_screen_time_before_sleep <- log1p(dat$screen_time_before_sleep)
# Include polynomial term for I(work_hours_per_day^2)
# Include quadratic term for I(sleep_hours^2)

## Decide which variables to include or exclude before modeling.
# We could discuss which variables we want to keep in model, right now I will use all for reference. 
# Based on the previous analysis and checking, I think all variables could use in our model.

############################################################
## 6. Bayesian linear regression (conjugate Normal–InvGamma)
############################################################
##  Goal:
##  - Use weakly informative conjugate priors
##  - Compute posterior means & 95% credible intervals
##  - Compute posterior predictive distribution for a new case
############################################################
library(MCMCpack)
dat$work_hours_sq <- dat$work_hours_per_day^2
dat$sleep_hours_sq <- dat$sleep_hours^2
# actual productivity
model_actual <- MCMCregress(
  actual_productivity_score ~
    log_social_media_time +
    number_of_notifications +
    work_hours_per_day + work_hours_sq +
    sleep_hours + sleep_hours_sq +
    log_screen_time_before_sleep +
    weekly_offline_hours +
    stress_level +
    job_satisfaction_score +
    days_feeling_burnout_per_month +
    breaks_during_work +
    coffee_consumption_per_day +
    age + gender + job_type +
    uses_focus_apps + has_digital_wellbeing_enabled,
  data = dat,
  burnin = 1000,
  mcmc   = 5000,
  thin   = 5,
  b0     = 0,      # prior mean for betas
  B0     = 1e-6,   # weak prior precision (large variance 1/B0)
  c0     = 0.001,  # IG prior
  d0     = 0.001
)
summary(model_actual)

# perceived 
model_perceived <- MCMCregress(
  perceived_productivity_score ~
    log_social_media_time +
    number_of_notifications +
    work_hours_per_day + work_hours_sq +
    sleep_hours + sleep_hours_sq +
    log_screen_time_before_sleep +
    weekly_offline_hours +
    stress_level +
    job_satisfaction_score +
    days_feeling_burnout_per_month +
    breaks_during_work +
    coffee_consumption_per_day +
    age + gender + job_type +
    uses_focus_apps + has_digital_wellbeing_enabled,
  data = dat,
  burnin = 1000,
  mcmc   = 5000,
  thin   = 5,
  b0     = 0,
  B0     = 1e-6,
  c0     = 0.001,
  d0     = 0.001
)
summary(model_perceived)

# predict
new_case <- data.frame(
  log_social_media_time        = log1p(mean(dat$daily_social_media_time)),
  number_of_notifications      = mean(dat$number_of_notifications),
  work_hours_per_day           = mean(dat$work_hours_per_day),
  work_hours_sq                = mean(dat$work_hours_per_day)^2,
  sleep_hours                  = mean(dat$sleep_hours),
  sleep_hours_sq               = mean(dat$sleep_hours)^2,
  log_screen_time_before_sleep = log1p(mean(dat$screen_time_before_sleep)),
  weekly_offline_hours         = mean(dat$weekly_offline_hours),
  stress_level                 = mean(dat$stress_level),
  job_satisfaction_score       = mean(dat$job_satisfaction_score),
  days_feeling_burnout_per_month = mean(dat$days_feeling_burnout_per_month),
  breaks_during_work           = mean(dat$breaks_during_work),
  coffee_consumption_per_day   = mean(dat$coffee_consumption_per_day),
  age                          = mean(dat$age),
  # categorical predictors — use the modal category
  gender = factor(names(sort(table(dat$gender), decreasing=TRUE))[1],
                  levels = levels(dat$gender)),
  job_type = factor(names(sort(table(dat$job_type), decreasing=TRUE))[1],
                    levels = levels(dat$job_type)),
  uses_focus_apps = FALSE,
  has_digital_wellbeing_enabled = FALSE
)

X_new <- model.matrix(
  ~ log_social_media_time +
    number_of_notifications +
    work_hours_per_day + work_hours_sq +
    sleep_hours + sleep_hours_sq +
    log_screen_time_before_sleep +
    weekly_offline_hours +
    stress_level +
    job_satisfaction_score +
    days_feeling_burnout_per_month +
    breaks_during_work +
    coffee_consumption_per_day +
    age + gender + job_type +
    uses_focus_apps + has_digital_wellbeing_enabled,
  data = new_case
)
post <- as.data.frame(model_actual)
coef_names <- setdiff(names(post), "sigma2")
beta_draws   <- as.matrix(post[, coef_names, drop = FALSE])
sigma2_draws <- post$sigma2
# linear predictor
mu_pred <- beta_draws %*% t(X_new)
# draw error term
eps <- rnorm(n = length(sigma2_draws), mean = 0, sd = sqrt(sigma2_draws))
# posterior predictive draws
y_pred <- as.numeric(mu_pred) + eps
pred_mean <- mean(y_pred)
pred_CI   <- quantile(y_pred, c(0.025, 0.975))
pred_mean
pred_CI

# Graphs
library(ggplot2)

ppd_df <- data.frame(y_pred = y_pred)

pred_mean <- mean(y_pred)
pred_CI   <- quantile(y_pred, c(0.025, 0.975))

gg_ppd_hist_perceived <- ggplot(ppd_df, aes(x = y_pred)) +
  geom_histogram(aes(y = ..density..), bins = 40, alpha = 0.5) +
  geom_density(linewidth = 1) +
  geom_vline(xintercept = pred_mean, linetype = "solid") +
  geom_vline(xintercept = pred_CI[1], linetype = "dashed") +
  geom_vline(xintercept = pred_CI[2], linetype = "dashed") +
  labs(
    x = "Posterior Predictive Draws for Perceived Productivity",
    y = "Density",
    title = "Posterior Predictive Distribution",
    subtitle = paste0(
      "Mean = ", round(pred_mean, 2),
      ", 95% PI = [", round(pred_CI[1], 2), ", ",
      round(pred_CI[2], 2), "]"
    )
  ) +
  theme_bw(base_size = 12)


gg_ppd_hist_perceived
combined_gg_ppd_hist <- gg_ppd_hist_actual| gg_ppd_hist_perceived # patchwork side-by-side
combined_gg_ppd_hist #Fig4


# Interaction terms- exploratory only

############################################################
## 0. Setup & Data Loading
############################################################
library(tidyverse)
library(naniar)
library(MCMCpack)
library(car)
library(mgcv)

# Load data
dat <- read.csv("data/social_media_vs_productivity.csv",
                header = TRUE, stringsAsFactors = FALSE)

## Convert types
dat$gender <- factor(dat$gender)
dat$job_type <- factor(dat$job_type)
dat$social_platform_preference <- factor(dat$social_platform_preference)

dat$uses_focus_apps <- dat$uses_focus_apps == "True"
dat$has_digital_wellbeing_enabled <- dat$has_digital_wellbeing_enabled == "True"


############################################################
## 1. Missing data handling
############################################################

impute_median <- function(x) {
  x[is.na(x)] <- median(x, na.rm = TRUE); return(x)
}

num_vars <- c(
  "daily_social_media_time",
  "perceived_productivity_score",
  "actual_productivity_score",
  "stress_level",
  "sleep_hours",
  "screen_time_before_sleep",
  "job_satisfaction_score"
)

dat[num_vars] <- lapply(dat[num_vars], impute_median)


############################################################
## 2. Create transformed variables
############################################################

dat <- dat %>%
  mutate(
    log_social_media_time        = log1p(daily_social_media_time),
    log_screen_time_before_sleep = log1p(screen_time_before_sleep),
    work_hours_sq                = work_hours_per_day^2,
    sleep_hours_sq               = sleep_hours^2
  )


############################################################
## 3. Standardize continuous predictors (IMPORTANT!)
############################################################

cont_vars <- c(
  "log_social_media_time", "number_of_notifications",
  "work_hours_per_day", "work_hours_sq",
  "sleep_hours", "sleep_hours_sq",
  "log_screen_time_before_sleep",
  "weekly_offline_hours", "stress_level",
  "job_satisfaction_score",
  "days_feeling_burnout_per_month",
  "breaks_during_work", "coffee_consumption_per_day",
  "age"
)

dat[cont_vars] <- lapply(dat[cont_vars], scale)


############################################################
## 4. Add Interaction Terms (Key Improvement)
############################################################

dat <- dat %>%
  mutate(
    # Theoretically meaningful interactions
    int_socialmedia_jobsat = log_social_media_time * job_satisfaction_score,
    int_stress_sleep       = stress_level * sleep_hours
  )


############################################################
## 5. Bayesian Linear Regression (with interactions)
############################################################

formula_actual <- actual_productivity_score ~
  log_social_media_time +
  number_of_notifications +
  work_hours_per_day + work_hours_sq +
  sleep_hours + sleep_hours_sq +
  log_screen_time_before_sleep +
  weekly_offline_hours +
  stress_level +
  job_satisfaction_score +
  days_feeling_burnout_per_month +
  breaks_during_work +
  coffee_consumption_per_day +
  age +
  gender + job_type +
  uses_focus_apps + has_digital_wellbeing_enabled +
  int_socialmedia_jobsat +   # INTERACTION 1
  int_stress_sleep           # INTERACTION 2

formula_perceived <- perceived_productivity_score ~
  log_social_media_time +
  number_of_notifications +
  work_hours_per_day + work_hours_sq +
  sleep_hours + sleep_hours_sq +
  log_screen_time_before_sleep +
  weekly_offline_hours +
  stress_level +
  job_satisfaction_score +
  days_feeling_burnout_per_month +
  breaks_during_work +
  coffee_consumption_per_day +
  age +
  gender + job_type +
  uses_focus_apps + has_digital_wellbeing_enabled +
  int_socialmedia_jobsat +
  int_stress_sleep


# Fit Bayesian model with weak priors
model_actual <- MCMCregress(
  formula_actual,
  data = dat,
  burnin = 2000, mcmc = 8000, thin = 5,
  b0 = 0,
  B0 = 0.01,   # BETTER PRIOR: not too vague
  c0 = 0.001,
  d0 = 0.001
)

model_perceived <- MCMCregress(
  formula_perceived,
  data = dat,
  burnin = 2000, mcmc = 8000, thin = 5,
  b0 = 0,
  B0 = 0.01,   # same prior
  c0 = 0.001,
  d0 = 0.001
)

summary(model_actual)
summary(model_perceived)


############################################################
## 6. Posterior Predictive Distribution
############################################################

# Build representative new case
new_case <- data.frame(
  log_social_media_time        = 0,  # because scaled
  number_of_notifications      = 0,
  work_hours_per_day           = 0,
  work_hours_sq                = 0,
  sleep_hours                  = 0,
  sleep_hours_sq               = 0,
  log_screen_time_before_sleep = 0,
  weekly_offline_hours         = 0,
  stress_level                 = 0,
  job_satisfaction_score       = 0,
  days_feeling_burnout_per_month = 0,
  breaks_during_work           = 0,
  coffee_consumption_per_day   = 0,
  age                          = 0,
  gender = factor(names(sort(table(dat$gender), decreasing = TRUE))[1],
                  levels = levels(dat$gender)),
  job_type = factor(names(sort(table(dat$job_type), decreasing = TRUE))[1],
                    levels = levels(dat$job_type)),
  uses_focus_apps = FALSE,
  has_digital_wellbeing_enabled = FALSE,
  int_socialmedia_jobsat = 0,
  int_stress_sleep = 0
)

# Matrix for new case
X_new <- model.matrix(formula_actual, data = new_case)

# Extract posterior draws
post <- as.data.frame(model_actual)
beta_draws   <- as.matrix(post[, colnames(post) != "sigma2"])
sigma2_draws <- post$sigma2

# Linear predictor
mu_pred <- beta_draws %*% t(X_new)

# Add error term
eps <- rnorm(n = length(sigma2_draws), mean = 0, sd = sqrt(sigma2_draws))

y_pred <- as.numeric(mu_pred) + eps

pred_mean <- mean(y_pred)
pred_CI   <- quantile(y_pred, c(0.025, 0.975))

pred_mean
pred_CI

