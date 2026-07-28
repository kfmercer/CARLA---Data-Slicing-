## Radio Talking Points ## 
## K.Mercer 07/28/26 ## 

#Designate working directory# 

setwd("//HomeDrive/HDriveProd/kfmercer/Desktop/CARLA/Data")
getwd()

#Upload Export# 
radio <- read.csv("//HomeDrive/HDriveProd/kfmercer/Desktop/CARLA/Data/Radio Import.csv")

#Load packages# 
library(dplyr)
library(lubridate)
library(ggplot2)

#August - August Year# 

august_counts <- radio %>%
  mutate(nt_ref_date = as.Date(nt_ref_date),
         august_year= if_else(
           month(nt_ref_date) >= 8, 
           year(nt_ref_date), 
           year(nt_ref_date) - 1
         )
         ) %>%
  filter(august_year %in%
           c(2023, 2024,2025,2026)) %>%
  group_by(august_year) %>%
  summarize(
    n_record_id = n_distinct(record_id), .groups = "drop")

print(august_counts)

# Median Cost and Range of CAF abortion pledge ##

sum(radio$caf_pledge_ab != 0 & !is.na(radio$caf_pledge_ab))

summary(radio$caf_pledge_ab[radio$caf_pledge_ab != 0])

hist(
  radio$caf_pledge_ab[radio$caf_pledge_ab != 0],
  breaks = 30,
  main = "Distribution of CAF Pledge Amounts (Excluding Zeros)",
  xlab = "CAF Pledge Amount",
  col = "lightblue",
  border = "white"
)


#Frequency distributions for Reasons for Referral (1) ##
class(radio$nt_ref)

barplot(
  table(radio$nt_ref),
  main = "Distribution of Referral Reasons",
  xlab = "",
  ylab = "Patient Number",
  las = 2  # rotate labels if needed
)

table(
  radio$nt_ref[
    !is.na(radio$nt_ref) &
      radio$nt_ref != ""
  ]
)

#Check if there is a significant difference in % referral reasons across the years ## 
class(radio$report_year)
class(radio$nt_ref)

ref_year_tab <- table(radio$report_year, radio$nt_ref)

ref_year_tab

##Chi-SQ## 
chisq.test(ref_year_tab)
test <- chisq.test(ref_year_tab)

round(test$stdres, 2)

#Effect Size## 
install.packages("rcompanion")
library(rcompanion)

cramerV(ref_year_tab)

#Reporting Year %%## 
round(prop.table(ref_year_tab, 1) * 100, 1)
#Frequency Distribution for REF (2) ## 
barplot(
  table(radio$nt_ref_2),
  main = "Distribution of Referral Reasons (2)",
  xlab = "",
  ylab = "Patient Number",
  las = 2  # rotate labels if needed
)

#Frequency Distribution for State of Residence## 
barplot(
  table(radio$nt_stateresidence),
  main = "Distribution of State of Residence",
  xlab = "",
  ylab = "Patient Number",
  las = 2  # rotate labels if needed
)


state_res_distribution <- as.data.frame(table(
  radio$nt_stateresidence[
    !is.na(radio$nt_stateresidence) &
      radio$nt_stateresidence != ""
  ]
))


#Create new variables as In state vs. Out of State ## 

radio$state_dist = if_else(radio$nt_stateresidence == "IL","IL","OOS")

freq <- table(radio$state_dist)

pct_state_dist <- round(100 * freq / sum(freq),1)

state_dist <- barplot(
  table(radio$state_dist),
  main = "Distribution of State of Residence (IL vs OOS)",
  xlab = "",
  ylab = "Patient Number",
  las = 2  # rotate labels if needed
)

text(
  x = state_dist, 
  y = freq , 
  labels = paste0(pct_state_dist,"%"), 
  pos= 3, #above bars# 
  cex = 0.9)
  

table(
  radio$state_dist[
    !is.na(radio$state_dist) &
      radio$state_dist != ""
  ]
)


plot_data <- radio %>%
  filter(!is.na(report_year), !is.na(state_dist)) %>%
  count(report_year, state_dist) %>%
  group_by(report_year) %>%
  mutate(
    pct = n / sum(n),
    label = paste0(n, "\n", round(100 * pct, 1), "%")
  )

ggplot(
  plot_data,
  aes(x = report_year, y = pct, fill = state_dist)
) +
  geom_col() +
  geom_text(
    aes(label = label),
    position = position_stack(vjust = 0.5),
    size = 3
  ) +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_manual(
    values = c(
      "IL" = "steelblue",
      "OOS" = "orange"
    )
  ) +
  labs(
    title = "State of Residence Distribution by Reporting Year",
    x = "Reporting Year (Aug-Jul)",
    y = "Percent of Patients",
    fill = "Residence"
  ) +
  theme_minimal()


#Gestational Age Frequency Distribution # 

hist(
  radio$intake_firstus_ga_weeks[radio$intake_firstus_ga_weeks != 0],
  breaks = 2,
  main = "Distribution of Gestational Age Weeks (Excluding Zeros)",
  xlab = "Weeks",
  col = "lightblue",
  border = "white"
)


#Created new variable of total days ##
radio$total_ga_days <- (radio$intake_firstus_ga_weeks * 7) +
  radio$intake_firstus_ga_days

hist(
  radio$total_ga_days[radio$total_ga_days != 0],
  breaks = 2,
  main = "Distribution of Gestational Age (Total Days) (Excluding Zeros)",
  xlab = "Days",
  col = "lightblue",
  border = "white"
)

radio$trimester <- cut(
  radio$total_ga_days,
  breaks = c(-Inf, 35, 70, 105, 140, 175, 210, 245, Inf),
  labels = c("0-5W", "5W-10W", "10W-15W", "15W-20W", "20W-25W", "25W-30W", "30W-35W", "35W & Up")
)

counts <- 
  table(radio$trimester)

bp <- barplot(counts,
              main = "Gestational Age at First US by 5 Week Groups", 
              ylab = "Patient Count", 
              col = "pink",
              ylim=c(0,max(counts)*1.15))

text(
  x=bp, 
  y=counts, labels = counts,
  pos = 3, 
  cex= 0.9)



## Make a report year for August - August ## 
radio$report_year <- case_when(
  month(radio$nt_ref_date) >= 8 ~
    paste0(year(radio$nt_ref_date), "-", year(radio$nt_ref_date) + 1),
  
  month(radio$nt_ref_date) < 8 ~
    paste0(year(radio$nt_ref_date) - 1, "-", year(radio$nt_ref_date))
)
table(radio$report_year)


##Ga distribution across the years## 
trim_year <- table(radio$report_year, radio$trimester)

trim_year_pct <- prop.table(
  table(radio$report_year, radio$trimester),
  1
)

barplot(
  t(trim_year_pct),
  col = c("skyblue", "gold", "tomato"),
  legend.text = c("1st", "2nd", "3rd"),
  main = "Trimester Distribution by Reporting Year",
  xlab = "Reporting Year (Aug-Jul)",
  ylab = "Proportion"
)

axis(
  2,
  at = ,
  labels = paste0(seq(0, 100, 20), "%"),
  las = 1
)

#Summary total GA days## 
summary(radio$total_ga_days)

#New Later Care vriable # 
radio$latercare = if_else(radio$total_ga_days >= 168,"24W & Over","Below 24W")

freq_l8 <- table(radio$later)

pct_l8 <- round(100 * freq / sum(freq_l8),1)

later <- barplot(
  table(radio$latercare),
  main = "Distribution of Later Care Patients",
  xlab = "",
  ylab = "Patient Number",
  las = 2  # rotate labels if needed
)

text(
  x = later, 
  y = freq_l8 , 
  labels = paste0(pct_l8,"%"), 
  pos= 3, #above bars# 
  cex = 0.9)


table(
  radio$latercare[
    !is.na(radio$latercare) &
      radio$latercare != ""
  ]
)


plot_data <- radio %>%
  filter(!is.na(report_year), !is.na(latercare)) %>%
  count(report_year, latercare) %>%
  group_by(report_year) %>%
  mutate(
    pct = n / sum(n),
    label = paste0(n, "\n", round(100 * pct, 1), "%")
  )

ggplot(
  plot_data,
  aes(x = report_year, y = pct, fill = latercare)
) +
  geom_col() +
  geom_text(
    aes(label = label),
    position = position_stack(vjust = 0.5),
    size = 3
  ) +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_manual(
    values = c(
      "24W & Over" = "steelblue",
      "Under 24W" = "orange"
    )
  ) +
  labs(
    title = "Gestational Age Distribution (> 24W and < 24W, over three years)",
    x = "Reporting Year (Aug-Jul)",
    y = "Percent of Patients",
    fill = "Gestational Age"
  ) +
  theme_minimal()


#What % Patients are PEP # 
PEP_tbl <- table(radio$nt_pep_yn,radio$report_year)

PEP_tbl
pre_Pep <- table(radio$nt_ref,radio$report_year)
pre_Pep
