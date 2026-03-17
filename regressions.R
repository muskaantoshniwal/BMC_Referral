# SETUP
library(readxl)
library(ggplot2)

df <- read_excel("~/Desktop/referral/Bugando_Analysis_Working_Copy.xlsx", sheet = "Patient Data")
colnames(df)[1] <- "patient_id"
colnames(df)[2] <- "region"
colnames(df)[3] <- "education"
colnames(df)[4] <- "entry_point"
colnames(df)[7] <- "referral_delay"
df <- df[!is.na(df$referral_delay), ]

# Add transport
transport_lookup <- data.frame(
  patient_id = c(1,2,5,6,7,8,9,10,12,13,14,15,17,18,19,20,21,31,32,33,34,35,38,39,41,42,43,44,45,46,47,48,49,50,51,52,53,54,56,57,58,59,60,62,63),
  transport_label = c("Walking/Bike","Car/Dala Dala","Car/Dala Dala","Walking/Bike","Walking/Bike","Walking/Bike","Walking/Bike","Car/Dala Dala","Car/Dala Dala","Walking/Bike","Car/Dala Dala","Motorcycle","Walking/Bike","Walking/Bike","Car/Dala Dala","Bus","Walking/Bike","Motorcycle","Bus","Bus","Motorcycle","Motorcycle","Bus","Car/Dala Dala","Walking/Bike","Walking/Bike","Motorcycle","Motorcycle","Walking/Bike","Walking/Bike","Motorcycle","Car/Dala Dala","Walking/Bike","Walking/Bike","Walking/Bike","Walking/Bike","Walking/Bike","Walking/Bike","Bus","Motorcycle","Car/Dala Dala","Walking/Bike","Walking/Bike","Other","Walking/Bike")
)
df <- merge(df, transport_lookup, by = "patient_id", all.x = TRUE)

# Set reference categories
df$region        <- relevel(factor(df$region),         ref = "Other")
df$education     <- relevel(factor(df$education),       ref = "Primary")
df$entry_point   <- relevel(factor(df$entry_point),     ref = "Dispensary/Pharmacy")
df$transport_label <- relevel(factor(df$transport_label), ref = "Walking/Bike")

# REGRESSION
model <- lm(referral_delay ~ region + education + entry_point + transport_label, data = df)
summary(model)

# Confidence intervals
confint(model)