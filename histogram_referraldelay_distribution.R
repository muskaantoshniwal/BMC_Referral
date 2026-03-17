install.packages("readxl")
install.packages("ggplot2")

library(readxl)
library(ggplot2)

df <- read_excel("~/Desktop/referral/Bugando_Analysis_Working_Copy.xlsx", sheet = "Patient Data")
colnames(df)[7] <- "referral_delay"
colnames(df)[2] <- "region"
df <- df[!is.na(df$referral_delay), ]

# Histogram of all referral delays
ggplot(df, aes(x = referral_delay)) +
  geom_histogram(binwidth = 30, fill = "#1F4E79", color = "white") +
  geom_vline(aes(xintercept = median(referral_delay, na.rm=TRUE), color = "Median (91 days)"),
             linetype = "dashed", linewidth = 1) +
  geom_vline(aes(xintercept = mean(referral_delay, na.rm=TRUE), color = "Mean (103 days)"),
             linetype = "dashed", linewidth = 1) +
  scale_color_manual(name = "", values = c("Median (91 days)" = "red", "Mean (103 days)" = "orange")) +
  labs(title = "Distribution of Referral Delay for All Patients (n=45)",
       subtitle = "Right-skewed distribution justifies use of non-parametric testing (Mann-Whitney U)",
       x = "Referral Delay (days)", y = "Number of Patients") +
  theme_minimal() +
  theme(legend.position = "top")

class(df$referral_delay)
summary(df$referral_delay)