
#install.packages('ggpubr')#
#install.packages("fitdistrplus")

library(ggpubr)
library(readxl)
library(fitdistrplus)



data = read_xlsx("/mnt/New_Mezi/7ct_and_21_ct_Dissolution_Data.xlsx")

# remove empty col
data = data[,-c(3)]

# rename columns
colnames(data) <- c("Packaging", "Analysis", "Tests", "TestArticle", 
                    "Batch","Strength", "Condition", "Time", "30min")

# rename to Tests to vessel and remove "30-min" section so Vessel number is left
colnames(data)[colnames(data) == "Tests"] <- "Vessel"

# Extract the vessel number
data$Vessel <- sub("30-min-", "", data$Vessel)

# reformat strength col, same reason: 
data$Strength <- sub("^([0-9\\.]+-mg).*", "\\1", data$Strength)


colnames(data)

data

writexl::write_xlsx(data, "Mezigdomide_7ctBlister_21ct_Bottle.xlsx")

#### Fit Distributions to the data (by packaging and by condition) #######

# For each Packaging-Condition group

data$Group <- paste(data$Packaging, data$Condition, data$Strength, sep = " / ")


# Split by group
grouped <- split(data, data$Group)

fit_results <- list()

for (group_name in names(grouped)) {
  df <- grouped[[group_name]]
  values <- as.numeric(df$`30min`)
  values <- values[!is.na(values)] # Remove NAs
  
  # Fit distributions
  fit_norm <- fitdist(values, "norm")
  fit_lognorm <- fitdist(values, "lnorm")
  fit_gamma <- fitdist(values, "gamma")
  fit_weibull <- fitdist(values, "weibull")
  
  # Compare fits using AIC/BIC
  comparison <- gofstat(list(fit_norm, fit_lognorm, fit_gamma, fit_weibull))
  fit_results[[group_name]] <- comparison
  
  # Plot Q-Q and histograms with density overlays
  plot.legend <- c("Normal", "Lognormal", "Gamma", "Weibull")
  denscomp(list(fit_norm, fit_lognorm, fit_gamma, fit_weibull), legendtext = plot.legend, main = paste("Density Comparison:", group_name))
  qqcomp(list(fit_norm, fit_lognorm, fit_gamma, fit_weibull), legendtext = plot.legend, main = paste("QQ Plot:", group_name))
}




distribution_keys <- c(
  Normal    = "1-mle-norm",
  Lognormal = "2-mle-lnorm",
  Gamma     = "3-mle-gamma",
  Weibull   = "4-mle-weibull"
)

summary_table <- data.frame(
  Group = character(),
  AIC_Normal = numeric(),
  AIC_Lognormal = numeric(),
  AIC_Gamma = numeric(),
  AIC_Weibull = numeric(),
  stringsAsFactors = FALSE
)

for (grp in names(fit_results)) {
  result <- fit_results[[grp]]
  aic <- result$aic
  aic_norm     <- if(distribution_keys["Normal"]    %in% names(aic)) aic[distribution_keys["Normal"]]    else NA
  aic_lognorm  <- if(distribution_keys["Lognormal"] %in% names(aic)) aic[distribution_keys["Lognormal"]] else NA
  aic_gamma    <- if(distribution_keys["Gamma"]     %in% names(aic)) aic[distribution_keys["Gamma"]]     else NA
  aic_weibull  <- if(distribution_keys["Weibull"]   %in% names(aic)) aic[distribution_keys["Weibull"]]   else NA
  
  summary_table <- rbind(summary_table, data.frame(
    Group = grp,
    AIC_Normal = aic_norm,
    AIC_Lognormal = aic_lognorm,
    AIC_Gamma = aic_gamma,
    AIC_Weibull = aic_weibull,
    stringsAsFactors = FALSE
  ))
}

summary_table

print(summary_table)
