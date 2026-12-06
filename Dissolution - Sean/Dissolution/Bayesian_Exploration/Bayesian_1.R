library(brms)      # Bayesian modeling and posterior predictive sampling
library(tidyverse) # For data wrangling/plotting
library(readxl)    # For Excel import
library(tidybayes) # For posterior summaries (optional)
library(ggplot2)
library(loo)

#install.packages("tidybayes")

# Load and format data - adjust file paths as needed
bottle <- read_excel("/mnt/New_Mezi/all_data_combined_21_ct_Bottle_2560.xlsx") %>%
  mutate(Packaging = "21-ct Bottle") %>%
  select(-TestArticle, -Column3, -Column4)

blister <- read_excel("/mnt/New_Mezi/all_data.xlsx") %>%
  mutate(Packaging = "7-ct Blister")

df_raw <- bind_rows(bottle, blister)

colnames(df_raw) <- c("Analysis", "Tests",
                      "Batch","Strength", "Condition", "Time", "Dissolution", "Packaging")

df_raw <- df_raw %>%
  filter(Analysis == "Dissolution") %>%
  mutate(
    Vessel    = sub("30-min-", "", Tests),
    Strength  = sub("^([0-9\\.]+-mg).*", "\\1", Strength)
  ) %>%
  select(-Tests)

df <- df_raw %>% filter(Strength != "0.8-mg")

# Subset to a scenario, e.g. 21-ct Bottle, 0.3-mg
df_sub <- df %>%
  filter(Packaging == "21-ct Bottle", Strength == "0.3-mg")

# Set Stan options if needed
options(mc.cores = parallel::detectCores())
set.seed(101)


summary(bayes_mod_1)

bayes_mod_1$fit
bayes_mod_1$rhats
bayesplot::mcmc_trace(bayes_mod_1)
pairs(bayes_mod_1)



# Model: dissolution as function of time, with random intercept and slope for batch
bayes_mod_1 <- brm(Dissolution ~ Time + (Time | Batch),
                 data = df_sub,
                 family = gaussian(),
                 prior = c(
                   prior(normal(97,2), class = "Intercept"),
                   prior(normal(0, 3), class = "b"), # Slope
                   prior(exponential(1), class = "sd"), # Random effect SD
                   prior(exponential(1), class = "sigma") # Error SD
                 ),
                 iter = 2700, chains = 2, cores = 4, seed = 101,
                 control = list(adapt_delta = 0.98))



###### 


# Update the existing model to use alternative distributions
fit_gaussian   <- bayes_mod_1                         # Original (assumed Gaussian)
fit_t          <- update(bayes_mod_1, family = student())
fit_lognormal  <- update(bayes_mod_1, family = lognormal())



library(loo)

# Compute LOO statistics
loo_gaussian   <- loo(fit_gaussian)
loo_t          <- loo(fit_t)
loo_lognormal  <- loo(fit_lognormal)

# Compare fits
model_comparison <- loo_compare(loo_gaussian, loo_t, loo_lognormal)
print(model_comparison)

library(bayesplot)
pp_check(fit_gaussian, type = "dens_overlay")
pp_check(fit_t, type = "dens_overlay")
pp_check(fit_lognormal, type = "dens_overlay")

df_sub$

library(bayesplot)
library(patchwork)    # For combining plots
library(ggplot2)

# Extract estimates
pred_gaussian <- fitted(fit_gaussian)[, "Estimate"]
resid_gaussian <- residuals(fit_gaussian)[, "Estimate"]

pred_t <- fitted(fit_t)[, "Estimate"]
resid_t <- residuals(fit_t)[, "Estimate"]

pred_lognormal <- fitted(fit_lognormal)[, "Estimate"]
resid_lognormal <- residuals(fit_lognormal)[, "Estimate"]

# Combine for axis limits
all_pred <- c(pred_gaussian, pred_t, pred_lognormal)
all_resid <- c(resid_gaussian, resid_t, resid_lognormal)
xlim <- range(all_pred, na.rm = TRUE)
ylim <- range(all_resid, na.rm = TRUE)


# Combine all predictions and residuals to find shared axis limits
all_pred <- c(preds_gaussian[, "Estimate"], preds_t[, "Estimate"], preds_lognormal[, "Estimate"])
all_resid <- c(resids_gaussian[, "Estimate"], resids_t[, "Estimate"], resids_lognormal[, "Estimate"])

# Choose axis limits (expand range slightly for margins)
xlim <- range(all_pred, na.rm = T)
ylim <- range(all_resid,  na.rm = T)


df_gaussian <- data.frame(Predicted = pred_gaussian, Residual = resid_gaussian)
df_t <- data.frame(Predicted = pred_t, Residual = resid_t)
df_lognormal <- data.frame(Predicted = pred_lognormal, Residual = resid_lognormal)




p1 <- ggplot(df_gaussian, aes(x = Predicted, y = Residual)) +
  geom_point(alpha = 0.9) +
  ggtitle("Gaussian") +
  xlim(xlim) + ylim(ylim) +
  theme_bw()

p2 <- ggplot(df_t, aes(x = Predicted, y = Residual)) +
  geom_point(alpha = 0.9) +
  ggtitle("Student's t") +
  xlim(xlim) + ylim(ylim) +
  theme_bw()

p3 <- ggplot(df_lognormal, aes(x = Predicted, y = Residual)) +
  geom_point(alpha = 0.9) +
  ggtitle("Lognormal") +
  xlim(xlim) + ylim(ylim) +
  theme_bw()
p1

(p1 | p2 | p3)

##### QQ plots #######################################################
# Load necessary libraries

qqnorm(df_gaussian$resid, main = "QQ Plot: Gaussian Residuals")
qqline(df_gaussian$resid)

df_t$Residual

qqnorm(df_t$Residual, main = "QQ Plot: t Residuals")
qqline(df_t$Residual)


qqnorm(df_lognormal$Residual, main = "QQ Plot: Logn Residuals")
qqline(df_lognormal$Residual)





##### still not great, left skew to residuals, last try, skew-normal dist ######


# Model 4: Skew-Normal
fit_skewnorm <- update(
  bayes_mod_1,
  family = skew_normal(),
  prior = c(
    prior(normal(97,2), class = "Intercept"),
    prior(normal(0, 3), class = "b"),
    prior(exponential(1), class = "sd"),
    prior(exponential(1), class = "sigma"),
    prior(normal(0, 1), class = "alpha")
  )
)

summary(fit_skewnorm)
fit_skewnorm$fit

### compare to previous models ####################


# Compare model fits (using LOO)
loo_results <- loo_compare(
  loo(fit_gaussian),
  loo(fit_t),
  loo(fit_lognormal),
  loo(fit_skewnorm)
)
print(loo_results)

#Visual diagnostics for best-fitting model (e.g., fit_skewnorm)
pp_check(fit_skewnorm, type = 'qq')
pp_check(fit_skewnorm, type = 'hist')


### qq plot ####

# Extract estimates
pred_skewnorm <- fitted(fit_skewnorm)[, "Estimate"]
resid_skewnorm <- residuals(fit_skewnorm)[, "Estimate"]

# df skew norm: 

df_skewnorm <- data.frame(Predicted = pred_skewnorm, Residual = resid_skewnorm)



qqnorm(df_skewnorm$Residual, main = "QQ Plot: Skew Norm Residuals")
qqline(df_skewnorm$Residual)








