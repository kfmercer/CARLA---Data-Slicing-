#Data Dump Jan 2026 - TODAY ## 
# KM  6/17/26 # 

library(dplyr)
library(tidyr)

#Convert to Date properly
CARLA_reformatted$nt_ref_date <- as.Date(CARLA_reformatted$nt_ref_date, format = "%Y-%m-%d")

# Replace NA only in character columns
CARLA_JANMAY <- CARLA_reformatted %>%
  mutate(across(where(is.character), ~ replace_na(., ""))) %>%
  
# Filter using proper Date comparisons
  filter(nt_ref_date >= as.Date("2026-01-01") & 
           nt_ref_date <= as.Date("2026-06-01")) ##JAN 2026 - JUN 2026

# Ensure it's a data frame ##
CARLA_JANMAY <- as.data.frame(CARLA_JANMAY)

class(CARLA_JANMAY$nt_ref_date)

#Upload # 

write.csv(CARLA_JANMAY, "CARLA_JANMAYUpload.csv", row.names = FALSE)