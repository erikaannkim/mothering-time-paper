# KLoWF data extraction
## the raw data from the KLoWF is from survey waves 1-9

# packages
library(tidyverse)
library(dplyr)
library(haven)

# set working directory
setwd("")

# 1. set file path
file_path <- ""
files <- list.files(file_path, pattern = "\\.dta$", full.names = TRUE)

# 2. import
data_birth_hx <- read_dta(files[1]) # birth history file
indiv_data <- read_dta(files[2]) # klowf_01_09_p_L_E.dta

# 3. select variables
korea_indiv <- indiv_data %>% select(Pwave, OPID, PweiC, P99AG, P02ED01, P15PG01)
korea_birth <- data_birth_hx %>% select(OPID, ENTERW, OPIDBN, BTY, BTM, BTNUM)

korea_indiv <- korea_indiv %>% 
  mutate(across(.cols = everything(), .fns = as.numeric))
korea_birth <- korea_birth %>%
  mutate(across(.cols = everything(), .fns = as.numeric)) # making all variables numeric

# 4. rename columns
names(korea_indiv)[names(korea_indiv) == "OPID"] <- "ID"
names(korea_indiv)[names(korea_indiv) == "Pwave"] <- "int_wave"
names(korea_indiv)[names(korea_indiv) == "PweiC"] <- "weights"
names(korea_indiv)[names(korea_indiv) == "P99AG"] <- "par_age"
names(korea_indiv)[names(korea_indiv) == "P02ED01"] <- "educ_years"
names(korea_indiv)[names(korea_indiv) == "P15PG01"] <- "birth_hx"

names(korea_birth)[names(korea_birth) == "OPID"] <- "ID"
names(korea_birth)[names(korea_birth) == "ENTERW"] <- "int_wave"
names(korea_birth)[names(korea_birth) == "OPIDBN"] <- "ID_child"
names(korea_birth)[names(korea_birth) == "BTY"] <- "birth_year"
names(korea_birth)[names(korea_birth) == "BTM"] <- "birth_month"
names(korea_birth)[names(korea_birth) == "BTNUM"] <- "birth_number"

# 5. recode NA values
korea_birth$birth_year <- replace(korea_birth$birth_year, korea_birth$birth_year == -9, NA)
korea_birth$birth_year <- replace(korea_birth$birth_year, korea_birth$birth_year == -8, NA)
korea_birth$birth_month <- replace(korea_birth$birth_month, korea_birth$birth_month == -9, NA)
korea_birth$birth_month <- replace(korea_birth$birth_month, korea_birth$birth_month == -8, NA)
korea_birth <- korea_birth %>% filter(!is.na(birth_year) & !is.na(birth_month))

# 6. change birth file from long to wide
korea_birth_wide <- korea_birth %>%
  pivot_wider(
    id_cols = c(ID, int_wave),
    names_from = birth_number,
    values_from = c(birth_year, birth_month)
  )

# 7. change individual file to only keep person's first wave data
korea_indiv <- korea_indiv[!duplicated(korea_indiv$ID),]

# 8. merge individual and birth files
korea <- korea_indiv %>%
  left_join(korea_birth_wide, by = "ID")

# 9. save as RDS
saveRDS(korea, file = "")