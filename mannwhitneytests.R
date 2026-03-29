# Bugando Referral Delay Study - Statistical Analysis

# SETUP
library(readxl)
library(ggplot2)

df <- read_excel("~/Desktop/referral/Bugando_Analysis_Final_Muskaan.xlsx", sheet = "Patient Data")
colnames(df)[1] <- "patient_id"
colnames(df)[2] <- "region"
colnames(df)[3] <- "education"
colnames(df)[4] <- "entry_point"
colnames(df)[7] <- "referral_delay"
df <- df[!is.na(df$referral_delay), ]

# Add transport
transport_lookup <- data.frame(
  patient_id = c(1,2,5,6,7,8,9,10,12,13,14,15,17,18,19,20,21,31,32,33,34,35,
                 38,39,41,42,43,44,45,46,47,48,49,50,51,52,53,54,56,57,58,59,60,62,63),
  transport_label = c("Walking/Bike","Car/Dala Dala","Car/Dala Dala","Walking/Bike",
                      "Walking/Bike","Walking/Bike","Walking/Bike","Car/Dala Dala",
                      "Car/Dala Dala","Walking/Bike","Car/Dala Dala","Motorcycle",
                      "Walking/Bike","Walking/Bike","Car/Dala Dala","Bus","Walking/Bike",
                      "Motorcycle","Bus","Bus","Motorcycle","Motorcycle","Bus",
                      "Car/Dala Dala","Walking/Bike","Walking/Bike","Motorcycle",
                      "Motorcycle","Walking/Bike","Walking/Bike","Motorcycle",
                      "Car/Dala Dala","Walking/Bike","Walking/Bike","Walking/Bike",
                      "Walking/Bike","Walking/Bike","Walking/Bike","Bus","Motorcycle",
                      "Car/Dala Dala","Walking/Bike","Walking/Bike","Other","Walking/Bike")
)
df <- merge(df, transport_lookup, by = "patient_id", all.x = TRUE)

# Set reference categories for regression
df$region          <- relevel(factor(df$region),          ref = "Other")
df$education       <- relevel(factor(df$education),        ref = "Primary")
df$entry_point     <- relevel(factor(df$entry_point),      ref = "Dispensary/Pharmacy")
df$transport_label <- relevel(factor(df$transport_label),  ref = "Walking/Bike")

# HISTOGRAM
ggplot(df, aes(x = referral_delay)) +
  geom_histogram(binwidth = 30, fill = "#1F4E79", color = "white") +
  geom_vline(aes(xintercept = median(referral_delay), color = "Median (91 days)"),
             linetype = "dashed", linewidth = 1) +
  geom_vline(aes(xintercept = mean(referral_delay), color = "Mean (103 days)"),
             linetype = "dashed", linewidth = 1) +
  scale_color_manual(name = "", values = c("Median (91 days)" = "red",
                                           "Mean (103 days)" = "orange")) +
  labs(title = "Distribution of Referral Delay (n=45)",
       x = "Referral Delay (days)", y = "Number of Patients") +
  theme_minimal() +
  theme(legend.position = "top")

# IQR BY GROUP
tapply(df$referral_delay, df$entry_point,     quantile, probs = c(0.25, 0.75), na.rm = TRUE)
tapply(df$referral_delay, df$education,       quantile, probs = c(0.25, 0.75), na.rm = TRUE)
tapply(df$referral_delay, df$transport_label, quantile, probs = c(0.25, 0.75), na.rm = TRUE)

# TEST 1: Mwanza vs Other (patient-level, two-sided)
wilcox.test(df$referral_delay[df$region == "Mwanza"],
            df$referral_delay[df$region == "Other"],
            alternative = "two.sided")
# Result: W=170, p=0.902 - NOT significant

# TEST 2: District hospital vs non-district entry (two-sided)
wilcox.test(df$referral_delay[df$entry_point == "District Hospital"],
            df$referral_delay[df$entry_point != "District Hospital"],
            alternative = "two.sided")
# Result: W=130, p=0.224 - NOT significant

# TEST 3: Education (Kruskal-Wallis, 3 groups)
kruskal.test(referral_delay ~ education, data = df)
# Result: H=0.842, df=2, p=0.656 - NOT significant

# TEST 4: Mwanza district visits vs other - KEY FINDING
# One-sided test used (directional hypothesis: Mwanza delays lower than Other)
# Mwanza source cells: H22,M4,M5,M22,M40,R12,R26,R40,W26,W36 (original Excel AL58)
# Other source cells: AL50 formula from original Excel (n=36)
mwanza_visits <- c(1, 1, 1, 1, 2, 2, 3, 7, 11, 44)
other_visits  <- c(0,0,1,1,1,1,1,2,2,2,2,4,5,7,7,7,10,11,14,14,14,14,14,14,16,16,18,21,30,38,60,60,60,150,180,185)
wilcox.test(mwanza_visits, other_visits, alternative = "less")
# Result: W=109, p=0.029 - SIGNIFICANT (84% reduction: 2 vs 12.5 days)

# TEST 5: Transportation mode (two-sided)
kruskal.test(referral_delay ~ transport_label, data = df)
# Result: H=3.788, df=4, p=0.435 - NOT significant

wilcox.test(
  df$referral_delay[df$transport_label == "Walking/Bike"],
  df$referral_delay[df$transport_label %in% c("Motorcycle", "Car/Dala Dala", "Bus")],
  alternative = "two.sided"
)
# Result: W=308.5, p=0.121 - NOT significant (trend: 104 vs 67.5 days)

tapply(df$referral_delay, df$transport_label, function(x)
  c(n=length(x), median=median(x), mean=round(mean(x),1), sd=round(sd(x),1)))

median(df$referral_delay[df$transport_label %in% c("Motorcycle", "Car/Dala Dala", "Bus")])

# REGRESSION
model <- lm(referral_delay ~ region + education + entry_point + transport_label, data = df)
summary(model)
confint(model)
# Result: F=0.652, p=0.783, adj R2=-0.105 - NOT significant, exploratory only
