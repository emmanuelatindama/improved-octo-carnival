library(readxl)
library(dplyr)
library(tidyr)
library(brms)


data <- read_excel("Final_Data_13_02_26.xlsx")

sub <- data[data$Packaging=="Bottle" & data$Condition== "25C60RH",]

# Estimate prior values
mu <- mean(sub$Result, na.rm = TRUE)
sigma <- sd(sub$Result, na.rm = TRUE)
batch_sd <- sd(tapply(sub$Result, sub$Batch, mean))


fit <- brm(
  Result ~ 1 + Group + (1 | Batch),      # Hierarchical model: random intercept & slope per batch
  data = sub,
  family = weibull(),
  chains = 4, iter = 2400, warmup = 500, cores = 5, seed = 123, 
  control = list(adapt_delta = 0.99)
)
return(fit)