# Main analysis: data cleaning, EDA, Bayesian linear regression (conjugate Normal-Inverse-Gamma
# priors, fit with MCMCpack::MCMCregress), and report Figures 2-4.
# Run from the repository's top-level folder.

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
  dplyr::select(all_of(numeric_vars)) %>%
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
  dplyr::select(all_of(outcome_vars)) %>%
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
  dplyr::select(all_of(numeric_vars),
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
# Extract summary from MCMCregress object
sum_actual <- summary(model_actual)

# Convert coefficient table to data frame
coef_table_actual <- as.data.frame(sum_actual$statistics)
ci_table_actual   <- as.data.frame(sum_actual$quantiles)

# Combine statistics + CI
posterior_table_actual <- cbind(
  Parameter = rownames(coef_table_actual),
  coef_table_actual,
  LCI = ci_table_actual[, "2.5%"],
  UCI = ci_table_actual[, "97.5%"]
)
posterior_table_actual <- posterior_table_actual %>%
  mutate(
    Significant = ifelse(LCI > 0 | UCI < 0, "YES", "NO")
  )

posterior_table_actual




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
sum_perceived <- summary(model_perceived)

# Convert coefficient table to data frame
coef_table_perceived <- as.data.frame(sum_perceived$statistics)
ci_table_perceived   <- as.data.frame(sum_perceived$quantiles)

# Combine statistics + CI
posterior_table_perceived <- cbind(
  Parameter = rownames(coef_table_perceived),
  coef_table_perceived,
  LCI = ci_table_perceived[, "2.5%"],
  UCI = ci_table_perceived[, "97.5%"]
)
posterior_table_perceived <- posterior_table_perceived %>%
  mutate(
    Significant = ifelse(LCI > 0 | UCI < 0, "YES", "NO")
  )

posterior_table_perceived

library(dplyr)
library(ggplot2)
library(patchwork)

# ---- Actual model ----
sum_a <- summary(model_actual)

stats_a  <- sum_a$statistics
quants_a <- sum_a$quantiles

post_actual <- data.frame(
  Parameter = rownames(stats_a),
  Mean      = stats_a[, "Mean"],
  SD        = stats_a[, "SD"],
  CI_lower  = quants_a[, "2.5%"],
  CI_upper  = quants_a[, "97.5%"],
  row.names = NULL
)

post_actual <- post_actual %>%
  filter(!(Parameter %in% c("(Intercept)", "sigma2"))) %>%
  mutate(
    sign_dir = case_when(
      CI_lower > 0 ~ "Positive (not include 0)",
      CI_upper < 0 ~ "Negative (not include 0)",
      TRUE         ~ "Neutral (include 0)"
    )
  )

# ---- Perceived model ----
sum_p <- summary(model_perceived)

stats_p  <- sum_p$statistics
quants_p <- sum_p$quantiles

post_perceived <- data.frame(
  Parameter = rownames(stats_p),
  Mean      = stats_p[, "Mean"],
  SD        = stats_p[, "SD"],
  CI_lower  = quants_p[, "2.5%"],
  CI_upper  = quants_p[, "97.5%"],
  row.names = NULL
)

post_perceived <- post_perceived %>%
  filter(!(Parameter %in% c("(Intercept)", "sigma2"))) %>%
  mutate(
    sign_dir = case_when(
      CI_lower > 0 ~ "Positive (not include 0)",
      CI_upper < 0 ~ "Negative (not include 0)",
      TRUE         ~ "Neutral (include 0)"
    )
  )
# Order based on absolute Actual effect
var_order <- post_actual %>%
  arrange(abs(Mean)) %>%
  pull(Parameter)

# Apply same ordering to both tables
post_actual$Parameter    <- factor(post_actual$Parameter, levels = var_order)
post_perceived$Parameter <- factor(post_perceived$Parameter, levels = var_order)

p_actual <- ggplot(post_actual,
                   aes(x = Mean, y = Parameter,
                       xmin = CI_lower, xmax = CI_upper,
                       color = sign_dir)) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  geom_pointrange() +
  scale_color_manual(values = c(
    "Positive (not include 0)" = "#1b9e77",
    "Negative (not include 0)" = "#d95f02",
    "Neutral (include 0)"  = "gray40"
  )) +
  labs(
    title = "Actual Productivity Score",
    x = "Posterior Mean (95% CI)", y = NULL, color = "Effect"
  ) +
  theme_bw(base_size = 12)
p_perceived <- ggplot(post_perceived,
                      aes(x = Mean, y = Parameter,
                          xmin = CI_lower, xmax = CI_upper,
                          color = sign_dir)) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  geom_pointrange() +
  scale_color_manual(values = c(
    "Positive (not include 0)" = "#1b9e77",
    "Negative (not include 0)" = "#d95f02",
    "Neutral (include 0)"  = "gray40"
  )) +
  labs(
    title = "Perceived Productivity Score",
    x = "Posterior Mean (95% CI)", y = NULL, color = "Effect"
  ) +
  theme_bw(base_size = 12)
combined_plot <- p_actual | p_perceived  # patchwork side-by-side
combined_plot #Fig2


# Density Plot
library(tidyr)

# Convert draws to long format
draws_df_actual <- as.data.frame(model_actual) %>%
  mutate(iter = row_number()) %>%
  pivot_longer(
    cols = -iter,
    names_to = "Parameter",
    values_to = "value"
  )

# choose a subset to plot (edit this list as you like)
params_to_show <- c("job_satisfaction_score",
                    "job_typeUnemployed",
                    "log_social_media_time",
                    "genderMale")

gg_dens_actual <- draws_df_actual %>%
  filter(Parameter %in% params_to_show) %>%
  ggplot(aes(x = value)) +
  geom_density() +
  facet_wrap(~ Parameter, scales = "free", ncol = 2) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  labs(
    x = "Posterior Draw",
    y = "Density",
    title = "Posterior Distributions for Selected Coefficients (Actual)"
  ) +
  theme_bw(base_size = 12)

gg_dens_actual


# Convert draws to long format
draws_df_perceived <- as.data.frame(model_perceived) %>%
  mutate(iter = row_number()) %>%
  pivot_longer(
    cols = -iter,
    names_to = "Parameter",
    values_to = "value"
  )


gg_dens_perceived <- draws_df_perceived %>%
  filter(Parameter %in% params_to_show) %>%
  ggplot(aes(x = value)) +
  geom_density() +
  facet_wrap(~ Parameter, scales = "free", ncol = 2) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  labs(
    x = "Posterior Draw",
    y = "Density",
    title = "Posterior Distributions for Selected Coefficients (Perceived)"
  ) +
  theme_bw(base_size = 12)

gg_dens_perceived

combined_gg_dens_plot <- gg_dens_actual| gg_dens_perceived # patchwork side-by-side
combined_gg_dens_plot #Fig3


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


ppd_df <- data.frame(y_pred = y_pred)

pred_mean <- mean(y_pred)
pred_CI   <- quantile(y_pred, c(0.025, 0.975))

gg_ppd_hist_actual <- ggplot(ppd_df, aes(x = y_pred)) +
  geom_histogram(aes(y = ..density..), bins = 40, alpha = 0.5) +
  geom_density(linewidth = 1) +
  geom_vline(xintercept = pred_mean, linetype = "solid") +
  geom_vline(xintercept = pred_CI[1], linetype = "dashed") +
  geom_vline(xintercept = pred_CI[2], linetype = "dashed") +
  labs(
    x = "Posterior Predictive Draws for Actual Productivity",
    y = "Density",
    title = "Posterior Predictive Distribution",
    subtitle = paste0(
      "Mean = ", round(pred_mean, 2),
      ", 95% PI = [", round(pred_CI[1], 2), ", ",
      round(pred_CI[2], 2), "]"
    )
  ) +
  theme_bw(base_size = 12)

gg_ppd_hist_actual



post <- as.data.frame(model_perceived)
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
