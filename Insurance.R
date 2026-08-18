##CARLA Insurance Type Breakdown## 
##K.Mercer 08/14/26##

#Load packages#
library (redcapAPI)
library(tidyverse)
library(readxl)
library(dplyr)
library(reticulate)
library(janitor)
library(lubridate)
library(reticulate)
library(tidyr)

#Designate path - UPDATE WITH EACH UPLOAD # 
insur_path <-  "//HomeDrive/HDriveProd/kfmercer/Desktop/CARLA/Data/Insur3.csv"

CARLA_insur <- read_csv(insur_path)
class(CARLA_insur)
CARLA_insur <- as.data.frame(CARLA_insur)
print(CARLA_insur)

##Keep only 'PEP accepted' or above## 

CARLA_insur_serv <- CARLA_insur %>%
  filter(nt_navoutcome >= 6) 

##Count all different insurance types## 
table(CARLA_insur$insur_type___1) ## uninsured 
table(CARLA_insur$insur_type___2) ## commercial
table(CARLA_insur$insur_type___3) ## medicaid 
table(CARLA_insur$insur_type___4) ## medicare
table(CARLA_insur$insur_type___99) ## other 
table(CARLA_insur$insur_type____9) ## unknown 

## All patients Coverage ## 

table(CARLA_insur$insur_therab_covered) #theraputic abortion covered 

table(CARLA_insur$insur_electab_covered) #elective abortion covered 

##Commercial Coverage ###theraputic abortion covered 
table(CARLA_insur$insur_type___2, CARLA_insur$insur_therab_covered)

#elective abortion covered 
table(CARLA_insur$insur_type___2, CARLA_insur$insur_electab_covered)



## Only clinical patients Coverage ## 

table(CARLA_insur_serv$insur_therab_covered) #theraputic abortion covered 

table(CARLA_insur_serv$insur_electab_covered) #elective abortion covered 

##Commercial Coverage ###theraputic abortion covered 
table(CARLA_insur_serv$insur_type___2, CARLA_insur_serv$insur_therab_covered)

#elective abortion covered 
table(CARLA_insur_serv$insur_type___2, CARLA_insur_serv$insur_electab_covered)


###Create In State vs. OOS variable ###

CARLA_insur$oos <- ifelse(CARLA_insur$nt_stateresidence == "IL", 1, 0)
###All patients ##
table(CARLA_insur$oos, CARLA_insur$insur_therab_covered)
table(CARLA_insur$oos, CARLA_insur$insur_electab_covered)

###In state for Commercial only## 
table(CARLA_insur$oos[CARLA_insur$insur_type___2 == 1], CARLA_insur$insur_therab_covered[CARLA_insur$insur_type___2 == 1])
table(CARLA_insur$oos[CARLA_insur$insur_type___2 == 1], CARLA_insur$insur_electab_covered[CARLA_insur$insur_type___2 == 1])

