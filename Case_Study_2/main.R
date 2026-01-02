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
library(rstatix)
library(broom)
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

dv <- "IL6_level" # dependent variable (DV)
ivs_continuous <- c("Age","BMI","CRP","WBC_count","HDL","Triglycerides","IL6R_expression") 
# your chosen continuous predictors 
ivs_categorical <- c("ActivityLevel") 
# your chosen categorical predictors (or none)

# ----------------------------
# 3) Exploratory analysis
# ----------------------------
# Distribution of DV
ggplot(df, aes(x = .data[[dv]])) +
  geom_histogram(bins = 15) +
  labs(x = dv, title = "Distribution of the dependent variable")
qqnorm(df[[dv]]); qqline(df[[dv]])
shapiro.test(df$IL6_level) #p-value = 0.06926 > 0.05 => dv is normaly distributed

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
df_cont <- df %>% select(all_of(c(dv, ivs_continuous))) 
GGally::ggpairs(df_cont)
#=============================================================
# Hypothesis A — Effect of Physical Activity Level
# H0_A: Mean IL-6 does not differ across activity groups
# H1_A: Mean IL-6 differs across activity groups
# ============================================================

# (A1) One-way ANOVA via linear model (global group effect)
#One-way ANOVA using lm()
model_A <- lm(IL6_level ~ ActivityLevel, data = df)
anova(model_A)

# (A2) Assumption check: equality of variances across groups
#Levene's test for homogeneity of variances
car::leveneTest(IL6_level ~ ActivityLevel, data = df)

# (A3) Robust alternative when variances are unequal
#Welch one-way ANOVA (does not assume equal variances)
oneway.test(IL6_level ~ ActivityLevel, data = df)

# (A4) Post-hoc comparisons adapted to unequal variances
#Games–Howell post-hoc test (pairwise comparisons)
df %>%
  games_howell_test(IL6_level ~ ActivityLevel)

# ============================================================
# Hypothesis B — Effect of Metabolic and Inflammatory Biomarkers
# H0_B: After adjustment, IL-6 is not associated with biomarkers
# H1_B: After adjustment, IL-6 is associated with biomarkers
# ============================================================

# Multiple linear regression (adjusted associations)
model_B <- lm(
  IL6_level ~ BMI + CRP + WBC_count + HDL + Triglycerides + Age,
  data = df
)
summary(model_B)

# Diagnostic: multicollinearity
# Metric: Variance Inflation Factor
car::vif(model_B)

# Model visualisation
augment(model_B) %>%
  ggplot(aes(x = .fitted, y = IL6_level)) +
  geom_point() +
  geom_abline(intercept = 0, slope = 1, linetype = 2) +
  labs(
    title = "Observed vs Predicted IL-6 (Model B: Biomarkers)",
    x = "Predicted IL-6",
    y = "Observed IL-6"
  )

# ============================================================
# Hypothesis C — Effect of IL-6 Receptor Expression
# H0_C: IL-6 is not associated with IL6R expression
# H1_C: Higher IL6R expression is associated with higher IL-6
# ============================================================

# (C1) Simple adjusted model (age-adjusted association)
# Test name: Linear regression (IL6R_expression effect, adjusted for age)
model_C1 <- lm(IL6_level ~ IL6R_expression + Age, data = df)
summary(model_C1)

# (C2) Fully adjusted model (independent association)
# Test name: Multiple linear regression with IL6R_expression + biomarkers
model_C2 <- lm(
  IL6_level ~ IL6R_expression + BMI + CRP + WBC_count + HDL + Triglycerides + Age,
  data = df
)
summary(model_C2)

# Diagnostic: multicollinearity
car::vif(model_C2)

# Model visualization
augment(model_C2) %>%
  ggplot(aes(x = .fitted, y = IL6_level)) +
  geom_point() +
  geom_abline(intercept = 0, slope = 1, linetype = 2) +
  labs(
    title = "Observed vs Predicted IL-6 (Model C: IL6R + Biomarkers)",
    x = "Predicted IL-6",
    y = "Observed IL-6"
  )


# ============================================================
# Hypothesis D — Independent Effect of Physical Activity (Adjusted)
# H0_D: ActivityLevel effect is fully explained by biomarkers
# H1_D: ActivityLevel remains associated with IL-6 after adjustment
# ============================================================

# Test name: Multiple linear regression (final adjusted model)
model_D <- lm(
  IL6_level ~ ActivityLevel + BMI + CRP + WBC_count +
    HDL + Triglycerides + IL6R_expression + Age,
  data = df
)
summary(model_D)

# Diagnostic: multicollinearity (GVIF for factor with >2 levels)
car::vif(model_D)

# Model Visualization
augment(model_D) %>%
  ggplot(aes(x = .fitted, y = IL6_level)) +
  geom_point() +
  geom_abline(intercept = 0, slope = 1, linetype = 2) +
  labs(
    title = "Observed vs Predicted IL-6 (Final Model D)",
    x = "Predicted IL-6",
    y = "Observed IL-6"
  )

