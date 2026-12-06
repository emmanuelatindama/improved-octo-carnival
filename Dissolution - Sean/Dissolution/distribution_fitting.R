# Install only once, if needed:
# install.packages("nortest")    # Anderson-Darling, Lilliefors
# install.packages("goftest")    # Cramér–von Mises

library(fitdistrplus)
library(MASS)
library(goftest)
library(nortest)
library(ggplot2)

df_raw <- read_xlsx("/mnt/Bottle_&_Blister_Dissolution_SO.xlsx")

df = df_raw %>% filter(Condition == "25C60RH" & Packaging == "Bottle")

data <- df$Dissolution

# Fit Normal
fit_norm <- fitdist(data, "norm")

# Fit Student's t (location-scale; MASS)
fit_t <- MASS::fitdistr(data, "t")

# Fit Lognormal
fit_ln <- fitdist(data, "lnorm")

# Fit Gamma
fit_gamma <- fitdist(data, "gamma")

# Fit Weibull
fit_weibull <- fitdist(data, "weibull")

# Empirical density overlay for histogram plot
dens_norm    <- dnorm(data, mean = fit_norm$estimate["mean"], sd = fit_norm$estimate["sd"])
dens_lnorm   <- dlnorm(data, meanlog = fit_ln$estimate["meanlog"], sdlog = fit_ln$estimate["sdlog"])
dens_gamma   <- dgamma(data, shape = fit_gamma$estimate["shape"], rate = fit_gamma$estimate["rate"])
dens_weibull <- dweibull(data, shape = fit_weibull$estimate["shape"], scale = fit_weibull$estimate["scale"])
z_seq        <- (data - fit_t$estimate['m']) / fit_t$estimate['s']
dens_t       <- dt(z_seq, df = fit_t$estimate['df']) / fit_t$estimate['s']

density_df <- data.frame(
  x = rep(data, 5),
  y = c(dens_norm, dens_lnorm, dens_gamma, dens_weibull, dens_t),
  dist = rep(c("Normal", "Lognormal", "Gamma", "Weibull", "t"), each = length(data))
)

obs_density <- density(data)
obs_density_df <- data.frame(x = obs_density$x, y = obs_density$y)

ggplot() +
  geom_histogram(
    data = df, aes(x = Dissolution, y = ..density..), 
    bins = 30, fill = "skyblue", color = "black", alpha = 0.5
  ) +
  geom_line(
    data = density_df, aes(x = x, y = y, color = dist, linetype = dist), size = 1
  ) +
  labs(
    title = "Empirical vs Fitted Distributions",
    x = "Dissolution", y = "Density",
    color = "Distribution", linetype = "Distribution"
  ) +
  theme_bw() +
  theme(
    text = element_text(family = "Segoe UI", size = 12),
    legend.position = "right"
  )

# QQ plots for each distribution
data_sorted <- sort(na.omit(data))
n <- length(data_sorted)
p <- (1:n - 0.5) / n

theo_q_norm    <- qnorm(p, mean = fit_norm$estimate["mean"], sd = fit_norm$estimate["sd"])
theo_q_lnorm   <- qlnorm(p, meanlog = fit_ln$estimate["meanlog"], sdlog = fit_ln$estimate["sdlog"])
theo_q_gamma   <- qgamma(p, shape = fit_gamma$estimate["shape"], rate = fit_gamma$estimate["rate"])
theo_q_weibull <- qweibull(p, shape = fit_weibull$estimate["shape"], scale = fit_weibull$estimate["scale"])
theo_q_t       <- fit_t$estimate["m"] + fit_t$estimate["s"] * qt(p, df = fit_t$estimate["df"])

qq_df <- rbind(
  data.frame(dist = "Normal",    x = theo_q_norm,    y = data_sorted),
  data.frame(dist = "Lognormal", x = theo_q_lnorm,   y = data_sorted),
  data.frame(dist = "Gamma",     x = theo_q_gamma,   y = data_sorted),
  data.frame(dist = "Weibull",   x = theo_q_weibull, y = data_sorted),
  data.frame(dist = "t",         x = theo_q_t,       y = data_sorted)
)

ggplot(qq_df, aes(x = x, y = y)) +
  geom_point(alpha = 0.7, shape = 16, color = "navy") +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "grey40") +
  facet_wrap(~ dist, scales = "free") +
  labs(
    title = "QQ Plots by Distribution Fit",
    x = "Theoretical Quantiles",
    y = "Observed Quantiles"
  ) +
  theme_bw() +
  theme(
    text = element_text(family = "Segoe UI", size = 12),
    strip.background = element_rect(fill = "grey90"),
    strip.text = element_text(size = 12)
  )

### AIC calculation
aic_norm    <- fit_norm$aic
aic_lnorm   <- fit_ln$aic
aic_gamma   <- fit_gamma$aic
aic_weibull <- fit_weibull$aic

# Manual AIC for t-dist
m     <- fit_t$estimate["m"]
s     <- fit_t$estimate["s"]
df_t  <- fit_t$estimate["df"]
ll_each <- dt((data - m) / s, df = df_t, log = TRUE) - log(s)
ll_t <- sum(ll_each)
aic_t <- 2*3 - 2*ll_t

# Log-likelihood
ll_norm    <- fit_norm$loglik
ll_lnorm   <- fit_ln$loglik
ll_gamma   <- fit_gamma$loglik
ll_weibull <- fit_weibull$loglik

### Extract parameter sets for tests
param_norm    <- fit_norm$estimate
param_lnorm   <- fit_ln$estimate
param_gamma   <- fit_gamma$estimate
param_weibull <- fit_weibull$estimate
param_t       <- fit_t$estimate

### KS tests
ks_norm    <- ks.test(data, "pnorm", mean = param_norm["mean"], sd = param_norm["sd"])
ks_lnorm   <- ks.test(data, "plnorm", meanlog = param_lnorm["meanlog"], sdlog = param_lnorm["sdlog"])
ks_gamma   <- ks.test(data, "pgamma", shape = param_gamma["shape"], rate = param_gamma["rate"])
ks_weibull <- ks.test(data, "pweibull", shape = param_weibull["shape"], scale = param_weibull["scale"])
z_t        <- (data - param_t["m"]) / param_t["s"]
ks_t       <- ks.test(z_t, "pt", df = param_t["df"])

### Anderson-Darling
ad_norm    <- ad.test(data)
ad_lnorm   <- ad.test(log(data))        # for lognormal, apply to log-transformed data
ad_gamma   <- ad.test(data, distrfun = pgamma, shape = param_gamma["shape"], rate = param_gamma["rate"])
ad_weibull <- ad.test(data, distrfun = pweibull, shape = param_weibull["shape"], scale = param_weibull["scale"])

### Cramér–von Mises (not available for lognormal/t)
cvm_norm    <- cvm.test(data, "pnorm", mean = param_norm["mean"], sd = param_norm["sd"])
cvm_gamma   <- cvm.test(data, "pgamma", shape = param_gamma["shape"], rate = param_gamma["rate"])
cvm_weibull <- cvm.test(data, "pweibull", shape = param_weibull["shape"], scale = param_weibull["scale"])

### Shapiro-Wilk (only for normal)
shapiro <- shapiro.test(data)

### Lilliefors (normal, estimated mean/sd)
lilliefors <- lillie.test(data)

# Compile fit test results into a summary data frame:
summary_df <- data.frame(
  Distribution = c("Normal","Lognormal","Gamma","Weibull","t"),
  KS_Statistic = c(ks_norm$statistic, ks_lnorm$statistic, ks_gamma$statistic, ks_weibull$statistic, ks_t$statistic),
  KS_pvalue    = c(ks_norm$p.value, ks_lnorm$p.value, ks_gamma$p.value, ks_weibull$p.value, ks_t$p.value),
  AD_Statistic = c(ad_norm$statistic, ad_lnorm$statistic, ad_gamma$statistic, ad_weibull$statistic, NA),
  AD_pvalue    = c(ad_norm$p.value, ad_lnorm$p.value, ad_gamma$p.value, ad_weibull$p.value, NA),
  CVM_Statistic= c(cvm_norm$statistic, NA, cvm_gamma$statistic, cvm_weibull$statistic, NA),
  CVM_pvalue   = c(cvm_norm$p.value, NA, cvm_gamma$p.value, cvm_weibull$p.value, NA),
  AIC          = c(aic_norm, aic_lnorm, aic_gamma, aic_weibull, aic_t),
  LogLik       = c(ll_norm, ll_lnorm, ll_gamma, ll_weibull, ll_t)
)
print(summary_df)

# Additional: Shapiro-Wilk (normal only), Lilliefors
cat("\nShapiro-Wilk test (normal only):\n")
print(shapiro)

cat("\nLilliefors test (normal, estimated mean/sd):\n")
print(lilliefors)
