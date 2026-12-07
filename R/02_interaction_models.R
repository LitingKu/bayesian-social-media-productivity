# Exploratory analysis: Bayesian models with interaction terms
# (social media time x job satisfaction, stress x sleep), using standardized predictors.
# Run from the repository's top-level folder.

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

