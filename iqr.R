# SETUP
library(readxl)
library(ggplot2)

df <- read_excel("~/Desktop/referral/Bugando_Analysis_Working_Copy.xlsx", sheet = "Patient Data")
colnames(df)[2] <- "region"
colnames(df)[3] <- "education"
colnames(df)[4] <- "entry_point"
colnames(df)[7] <- "referral_delay"
df <- df[!is.na(df$referral_delay), ]

# IQR for entry point groups
tapply(df$referral_delay, df$entry_point, quantile, probs = c(0.25, 0.75), na.rm = TRUE)

# IQR for education groups
tapply(df$referral_delay, df$education, quantile, probs = c(0.25, 0.75), na.rm = TRUE)