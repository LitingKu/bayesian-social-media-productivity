# Bayesian Modeling of Social Media Use and Productivity

Course project for STAT 525 (Bayesian Statistics), Rice University, Fall 2025.

**Team:** Yung-Han Chang, Li-Ting Ku, Tianyi Chu, Yifan Yi

## Question

How do social media use, sleep, stress and job satisfaction relate to people's actual and
perceived productivity, and do these factors differ across demographic groups?

## Data

[Social Media vs Productivity](https://www.kaggle.com/datasets/mahdimashayekhi/social-media-vs-productivity)
(Kaggle, 2025): 30,000 simulated records designed to mimic behavioral, occupational and
lifestyle patterns. The CSV is included in [`data/`](data/).

## Methods

- **Preprocessing:** type conversion, median imputation of missing numeric values, range checks
- **Exploratory analysis:** distributions, correlations and group comparisons by gender and job type
- **Model:** Bayesian linear regression with conjugate Normal–Inverse-Gamma priors
  (weakly informative hyperparameters), fit by MCMC with `MCMCpack::MCMCregress`,
  separately for actual and perceived productivity
- **Inference:** posterior means and 95% credible intervals for each predictor, and the
  posterior predictive distribution for a new case
- **Sensitivity:** exploratory models with interaction terms (social media time × job
  satisfaction, stress × sleep), which were not significant

## Findings

Job satisfaction was by far the strongest predictor of both actual and perceived productivity,
while digital behavior such as social media time and notifications had comparatively limited
influence. For perceived productivity, gender and social media use showed modest negative
effects, suggesting that people's sense of their own productivity can differ from measured output.
Full results are in the [report](report/Bayesian_Final_Report.pdf).

## Repository

```
R/01_bayesian_models.R      data cleaning, exploratory analysis, Bayesian models, Figures 2-4
R/02_interaction_models.R   exploratory models with interaction terms
R/fig1_group_comparisons.R  Figure 1: distributions by gender and job type
figures/                    figures used in the report
report/                     final report (PDF)
data/                       Kaggle dataset (CSV)
```

## How to run

1. Install the R packages: `tidyverse`, `naniar`, `MCMCpack`, `car`, `mgcv`, `corrplot`, `patchwork`.
2. From the repository's top-level folder, run `R/01_bayesian_models.R`; optionally run
   `R/02_interaction_models.R` and `R/fig1_group_comparisons.R`.

## References

The published studies cited for background are listed in the report's reference section.
