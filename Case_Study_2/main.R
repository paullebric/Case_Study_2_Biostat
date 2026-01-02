# ============================================================
# Case Study 2  IL-6 Modelling (R Skeleton)
# Replace all ??? and justify your choices in your report.
# ============================================================
# ----------------------------
# 0) Packages
# ----------------------------

library(ggplot2)
library(tidyverse)
library(car) # diagnostics such as leveneTest(), vif() library(lmtest) # diagnostics such as bptest() library(GGally) # correlation visualisation (ggpairs) library(glmnet) # LASSO (only if justified) library(broom)

# ----------------------------
# 1) Import and preparation
# ----------------------------
df <- read.csv("inflammation_study_100.csv")
df$ActivityLevel <- factor(df$ActivityLevel,
                           levels = c("Low","Moderate","High"))
str(df) 
summary(df)
# ----------------------------
# 2) Define variables (YOU decide)
# ----------------------------

dv <- "???" # dependent variable (DV)
ivs_continuous <- c("???") 
# your chosen continuous predictors 
ivs_categorical <- c("???") 
# your chosen categorical predictors (or none)

# ----------------------------
# 3) Exploratory analysis
# ----------------------------
# Distribution of DV
ggplot(df, aes(x = .data[[dv]])) +
  geom_histogram(bins = ???) +
  labs(x = dv, title = "Distribution of the dependent variable")
qqnorm(df[[dv]]); qqline(df[[dv]])
# DV vs continuous IVs
for (x in ivs_continuous) { print(
  ggplot(df, aes(x = .data[[x]], y = .data[[dv]])) + geom_point() +
    geom_smooth(method = "lm", se = FALSE) + labs(title = paste(dv, "vs", x))
) }
# DV vs categorical IVs (visual only)
for (g in ivs_categorical) { print(
  ggplot(df, aes(x = .data[[g]], y = .data[[dv]])) + geom_boxplot() +
    labs(title = paste(dv, "across", g))
) }
# Correlation structure (continuous variables only)
df_cont <- df %>% select(all_of(c(dv, ivs_continuous))) GGally::ggpairs(df_cont)
# ----------------------------
# 4) Model choice (YOU decide)
# ----------------------------
# Decide and justify:
# - one-way ANOVA (if relevant),
# - two-way ANOVA (if relevant),
# - simple linear regression,
# - multiple linear regression,
# - regularised regression (LASSO),
# or another strategy consistent with course content.
# ----------------------------
# 5) Model fitting
# ---------------------------- model_1 <- lm( ??? , data = df ) summary(model_1)
# OPTIONAL: Fit a second model if justified # model_2 <- lm( ??? , data = df )
# summary(model_2)
# ----------------------------
# 6) Diagnostics and validation (YOU decide)
# ----------------------------
# Add and justify diagnostics relevant to your chosen model(s). # Examples (do not use automatically):
# - Residual plots / QQ-plot
# - Homoscedasticity checks
# - Multicollinearity checks (VIF)
# - Influence diagnostics
# - Any other checks needed for your conclusions
# ----------------------------
# 7) LASSO (ONLY if justified)
# ----------------------------
# Use only if you argue that variable selection or collinearity is a concern.
X <- model.matrix( ??? , data = df)[, -1] y <- df[[dv]]
set.seed(2025)
lasso_cv <- cv.glmnet(X, y, alpha = 1, nfolds = ???)
# Examine lambda choices and selected variables # plot(lasso_cv)
# lasso_cv$lambda.min
# lasso_cv$lambda.1se
# coef(lasso_cv, s = "lambda.min")
# If LASSO is used:
# - identify selected predictors,
# - refit an interpretable lm() using selected variables,
# - re-check assumptions relevant to your inferential conclusions.
# ============================================================
# 1) EXPLORATION PLOTS (DV + IV relationships)
# ============================================================
# DV distribution
ggplot(df, aes(x = .data[[dv]])) +
  geom_histogram(bins = ???) +
  labs(title = paste("Distribution of", dv), x = dv, y = "Count")
# DV QQ-plot (visual normality check)
ggplot(df, aes(sample = .data[[dv]])) + stat_qq() +
  stat_qq_line() +
  labs(title = paste("QQ-plot of", dv))
# DV vs continuous predictor (choose one)
ggplot(df, aes(x = .data[["???"]], y = .data[[dv]])) + geom_point() +
  geom_smooth(method = "lm", se = FALSE) +
  8

labs(title = paste(dv, "vs", "???"), x = "???", y = dv)
# DV across a categorical predictor (choose one)
ggplot(df, aes(x = .data[["???"]], y = .data[[dv]])) + geom_boxplot() +
  labs(title = paste(dv, "across", "???"), x = "???", y = dv)
# ============================================================ # 2) MODEL PLOTS LINEAR MODEL / ANOVA VIA lm()
# (Note: ANOVA uses the same fitted object form)
# ============================================================
model_1 <- lm( ??? , data = df ) # YOUR formula here
# Fitted vs residuals
augment(model_1) %>%
  ggplot(aes(x = .fitted, y = .resid)) +
  geom_point() +
  geom_hline(yintercept = 0, linetype = 2) +
  labs(title = "Residuals vs Fitted", x = "Fitted values", y = "Residuals")
# QQ-plot of residuals
augment(model_1) %>%
  ggplot(aes(sample = .resid)) + stat_qq() +
  stat_qq_line() +
  labs(title = "QQ-plot of residuals")
# Scale-Location (spread vs fitted)
augment(model_1) %>%
  mutate(sqrt_abs_resid = sqrt(abs(.resid))) %>%
  ggplot(aes(x = .fitted, y = sqrt_abs_resid)) +
  geom_point() +
  geom_smooth(se = FALSE) +
  labs(title = "Scale-Location", x = "Fitted values", y = "sqrt(|residuals|)")
# Observed vs Predicted
augment(model_1) %>%
  ggplot(aes(x = .fitted, y = .data[[dv]])) +
  geom_point() +
  geom_abline(intercept = 0, slope = 1, linetype = 2) +
  labs(title = "Observed vs Predicted", x = "Predicted", y = "Observed")
# ------------------------------------------------------------ # If you chose ANOVA:
# Pairwise group display (DV across factor) + fitted means
# ------------------------------------------------------------ # (Complete ??? with your grouping factor used in the model) ggplot(df, aes(x = .data[["???"]], y = .data[[dv]])) +
geom_boxplot() +
  stat_summary(fun = mean, geom = "point", size = 3) + labs(title = paste("Group comparison:", dv, "by", "???"),
                                                            x = "???", y = dv)
# ============================================================
# 3) LASSO PLOTS (glmnet)
# ============================================================
# Build design matrix for chosen formula (must match your modelling intention)
X <- model.matrix( ??? , data = df)[, -1] y <- df[[dv]]
set.seed(2025)
lasso_cv <- cv.glmnet(X, y, alpha = 1, nfolds = ???)
# CV curve: error vs log(lambda)
plot(lasso_cv) # base R plot: cross-validation curve
# Coefficient path plot (how coefficients shrink with lambda)
lasso_fit <- glmnet(X, y, alpha = 1)
plot(lasso_fit, xvar = "lambda") # base R plot: coefficient paths
# Extract coefficients at chosen lambda and plot non-zero coefficients
coef_min <- coef(lasso_cv, s = "lambda.min") coef_df <- data.frame(
  term = rownames(as.matrix(coef_min)),
  estimate = as.numeric(as.matrix(coef_min)) ) %>%
  filter(term != "(Intercept)", estimate != 0) %>% arrange(abs(estimate))
ggplot(coef_df, aes(x = estimate, y = reorder(term, estimate))) + geom_point() +
  labs(title = "Selected predictors by LASSO (non-zero coefficients)",
       x = "Coefficient estimate", y = "Predictor")
# Predicted vs Observed (LASSO) at lambda.min
pred_lasso <- as.numeric(predict(lasso_cv, newx = X, s = "lambda.min")) plot_df <- tibble(observed = y, predicted = pred_lasso)
ggplot(plot_df, aes(x = predicted, y = observed)) + geom_point() +
  geom_abline(intercept = 0, slope = 1, linetype = 2) + labs(title = "Observed vs Predicted (LASSO, lambda.min)",
                                                             x = "Predicted", y = "Observed")
# ----------------------------
# 8) Reporting
# ----------------------------
# In your report:
# - justify DV and IVs
# - define H0/H1 for each model
# - justify model choice
# - interpret effect direction and meaning # - discuss limitations