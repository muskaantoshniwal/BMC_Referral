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

# HISTOGRAM
ggplot(df, aes(x = referral_delay)) +
  geom_histogram(binwidth = 30, fill = "#1F4E79", color = "white") +
  geom_vline(aes(xintercept = median(referral_delay), color = "Median (91 days)"),
             linetype = "dashed", linewidth = 1) +
  geom_vline(aes(xintercept = mean(referral_delay), color = "Mean (103 days)"),
             linetype = "dashed", linewidth = 1) +
  scale_color_manual(name = "", values = c("Median (91 days)" = "red", "Mean (103 days)" = "orange")) +
  labs(title = "Distribution of Referral Delay (n=45)",
       x = "Referral Delay (days)", y = "Number of Patients") +
  theme_minimal() +
  theme(legend.position = "top")

# TEST 1: Mwanza vs Other
wilcox.test(df$referral_delay[df$region == "Mwanza"],
            df$referral_delay[df$region == "Other"],
            alternative = "two.sided")

# TEST 2: District hospital vs non-district
wilcox.test(df$referral_delay[df$entry_point == "District Hospital"],
            df$referral_delay[df$entry_point != "District Hospital"],
            alternative = "two.sided")

# TEST 3: Education (Kruskal-Wallis)
kruskal.test(referral_delay ~ education, data = df)

# TEST 4: Mwanza district visits vs other (pending Emma n=9 vs 10)
mwanza_visits <- c(1, 1, 1, 1, 6, 11, 21, 28, 44)
other_visits  <- c(1, 180, 90, 21, 1, 14, 1, 6, 60, 2, 40, 0, 10, 3, 1, 14, 3, 14, 4, 10, 38, 30, 14, 21, 60, 16, 16)
wilcox.test(mwanza_visits, other_visits, alternative = "two.sided")

# TEST 5: Transportation mode
transport_lookup <- data.frame(
  patient_id = c(1,2,5,6,7,8,9,10,12,13,14,15,17,18,19,20,21,31,32,33,34,35,38,39,41,42,43,44,45,46,47,48,49,50,51,52,53,54,56,57,58,59,60,62,63),
  transport_label = c("Walking/Bike","Car/Dala Dala","Car/Dala Dala","Walking/Bike","Walking/Bike","Walking/Bike","Walking/Bike","Car/Dala Dala","Car/Dala Dala","Walking/Bike","Car/Dala Dala","Motorcycle","Walking/Bike","Walking/Bike","Car/Dala Dala","Bus","Walking/Bike","Motorcycle","Bus","Bus","Motorcycle","Motorcycle","Bus","Car/Dala Dala","Walking/Bike","Walking/Bike","Motorcycle","Motorcycle","Walking/Bike","Walking/Bike","Motorcycle","Car/Dala Dala","Walking/Bike","Walking/Bike","Walking/Bike","Walking/Bike","Walking/Bike","Walking/Bike","Bus","Motorcycle","Car/Dala Dala","Walking/Bike","Walking/Bike","Other","Walking/Bike")
)
df <- merge(df, transport_lookup, by = "patient_id", all.x = TRUE)

# Kruskal-Wallis
kruskal.test(referral_delay ~ transport_label, data = df)

# Mann-Whitney Walking/Bike vs others
wilcox.test(
  df$referral_delay[df$transport_label == "Walking/Bike"],
  df$referral_delay[df$transport_label %in% c("Motorcycle", "Car/Dala Dala", "Bus")],
  alternative = "two.sided"
)

# Summary by group
tapply(df$referral_delay, df$transport_label, function(x)
  c(n=length(x), median=median(x), mean=round(mean(x),1), sd=round(sd(x),1)))

median(df$referral_delay[df$transport_label %in% c("Motorcycle", "Car/Dala Dala", "Bus")])
