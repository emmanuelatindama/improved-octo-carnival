#### fitting a weibull GLM to my dissolution data.

needed_cols <- c("Analysis", "Vessel", "Batch", "Strength", "Condition", "Time", "Dissolution", "Packaging")
df <- load_and_prepare_data("/mnt/Bottle_&amp;_Blister_Dissolution_SO (2).xlsx", needed_cols)

df_sub = df %>% filter(Packaging == "Bottle" & Condition == "40C75RH")

# Fit
mod_gamlss <- gamlss(Dissolution ~ Time * Batch, data = df_sub, family = WEI)
mod_fe_slope <- lm(Dissolution ~ Time * Batch, data = df_sub)

predict(mod_gamlss, type = "response", what = "mu")
predict(mod_gamlss, type = "response", what = "sigma")[1]

coef(mod_gamlss, what="sigma")

# AIC
cat("AIC (gamlss-Weibull):", AIC(mod_gamlss), "\n")
cat("AIC (lm-Gaussian):", AIC(mod_fe_slope), "\n")

# Residual diagnostic plots for lm
par(mfrow=c(2,2))
resid_lm <- residuals(mod_fe_slope)
qqnorm(resid_lm, main="QQ Plot LM")
qqline(resid_lm)
hist(resid_lm, main="Histogram LM Residuals", xlab="Residuals")
plot(fitted(mod_fe_slope), resid_lm, main="LM Fitted vs Residuals")
abline(h=0, col="red")

# Residual diagnostic plots for gamlss
par(mfrow=c(2,2))
resid_gamlss <- residuals(mod_gamlss, type="weighted")
qqnorm(resid_gamlss, main="QQ Plot gamlss Weighted Residuals")
qqline(resid_gamlss)
hist(resid_gamlss, main="Histogram gamlss Residuals", xlab="Weighted Residuals")
plot(fitted(mod_gamlss), resid_gamlss, main="gamlss Fitted vs Residuals")
abline(h=0, col="red")
wp(mod_gamlss) # worm plot
par(mfrow=c(1,1))


# Combine both sets to determine limits
all_resid <- c(resid_lm, resid_gamlss)

# Sampling quantiles for axes
qq_x_lm      <- qqnorm(resid_lm, plot.it=FALSE)$x
qq_y_lm      <- qqnorm(resid_lm, plot.it=FALSE)$y
qq_x_gamlss  <- qqnorm(resid_gamlss, plot.it=FALSE)$x
qq_y_gamlss  <- qqnorm(resid_gamlss, plot.it=FALSE)$y

xlim <- range(c(qq_x_lm, qq_x_gamlss))
ylim <- range(c(qq_y_lm, qq_y_gamlss))

# Side-by-side plots with shared axes
par(mfrow=c(1,2))
qqnorm(resid_lm, main="QQ Plot LM", xlim=xlim, ylim=ylim)
qqline(resid_lm, col="red")
qqnorm(resid_gamlss, main="QQ Plot gamlss Weighted Residuals", xlim=xlim, ylim=ylim)
qqline(resid_gamlss, col="red")
par(mfrow=c(1,1))


# AIC
cat("AIC (gamlss-Weibull):", AIC(mod_gamlss), "\n")
cat("AIC (lm-Gaussian):", AIC(mod_fe_slope), "\n")




###### just quickly try other distributions ###################


AIC(mod_gamlss_weibull)



# Fit alternative models
mod_gamlss_weibull  <- gamlss(Dissolution ~ Time * Batch, data = df_sub, family = WEI)
mod_gamlss_gamma    <- gamlss(Dissolution ~ Time * Batch, data = df_sub, family = GA)
mod_gamlss_lognorm  <- gamlss(Dissolution ~ Time * Batch, data = df_sub, family = LOGNO)
mod_gamlss_invgauss <- gamlss(Dissolution ~ Time * Batch, data = df_sub, family = IG)

# Compare AIC
aics <- c(
  Weibull  = AIC(mod_gamlss_weibull),
  Gamma    = AIC(mod_gamlss_gamma),
  Lognorm  = AIC(mod_gamlss_lognorm),
  InvGauss = AIC(mod_gamlss_invgauss)
)
print(aics)

## Weibull wins out 100% 





##### GLM Weibull with Batch Specific Scale Parameter ########################


# Fit
fit_global <- gamlss(Dissolution ~ Time * Batch, data = df_sub, family = WEI)

fit_batch <- gamlss(Dissolution ~ Time * Batch, 
                    sigma.formula = ~ Batch,data = df_sub, 
                    family = WEI)

AIC(fit_global)   
AIC(fit_batch) 


# Compare with GAIC (for AIC, BIC, etc.)
GAIC(fit_global, fit_batch, k = 2)   # k = 2 for AIC; k = log(n) for BIC

gamlss::LR.test(fit_global, fit_batch)

gamlss::rqres.plot(fit_batch)

res_batch <- get.rqres(fit_batch)   # For your fitted model

# This produces a QQ plot of the residuals:
qqnorm(res_batch)
qqline(res_batch)


#### compare to linear, global and batch specific scale #########


resid_global <- residuals(fit_global, type="simple")
resid_batch <- residuals(fit_batch, type = "simple")

weibull_residuals <- c(resid_global, resid_batch)

range(weibull_residuals)

# Sample quantiles for axes (optional, can use 'all_resid' for xlim/ylim)
xlim <- range(weibull_residuals)
ylim <- range(weibull_residuals)

# Side-by-side plots
par(mfrow=c(1,2))
qqnorm(resid_global, main="QQ Plot: Global Scale", xlim=xlim, ylim=ylim)
qqline(resid_global, col="red")
qqnorm(resid_batch, main="QQ Plot: Batch Specific Scale", xlim=xlim, ylim=ylim)
qqline(resid_batch, col="red")
par(mfrow=c(1,1))


fit_batch
