# CFPS data extraction
## the data we use are family and individual files from surveys 2016, 2018, 2020, 2022

# packages
library(tidyverse)
library(dplyr)
library(haven)

# set working directory
# setwd("")

# 1. import data 
file_path <- ""
files <- list.files(file_path, pattern = "\\.dta$", full.names = TRUE)

data_2016_indiv <- read_dta(files[1]) # ecfps2016adult_201906.dta
data_2016_fam <- read_dta(files[2]) # ecfps2016famconf_201804.dta
data_2018_fam <- read_dta(files[3]) # ecfps2018famconf_202008.dta
data_2018_indiv <- read_dta(files[4]) # ecfps2018person_202012.dta
data_2020_fam <- read_dta(files[5]) # ecfps2020famconf_202306.dta
data_2020_indiv <- read_dta(files[6]) # ecfps2020person_202306.dta
data_2022_fam <- read_dta(files[7]) # ecfps2022famconf_202410.dta
data_2022_indiv <- read_dta(files[8]) # ecfps2022person_202410.dta

# 2. subset to include only necessary variables
data_2016_indiv <- subset(data_2016_indiv, select=c(pid, rswt_natcs16))
data_2016_fam <- subset(data_2016_fam, select=c(pid, tb2_a_p, tb1y_a_p, tb4_a16_p, pid_c1, tb1y_a_c1, tb1m_a_c1, ta4y_a16_c1, ta4m_a16_c1, pid_c2, tb1y_a_c2, tb1m_a_c2, ta4y_a16_c2, ta4m_a16_c2, pid_c3, tb1y_a_c3, tb1m_a_c3, ta4y_a16_c3, ta4m_a16_c3, pid_c4, tb1y_a_c4, tb1m_a_c4, ta4y_a16_c4, ta4m_a16_c4, pid_c5, tb1y_a_c5, tb1m_a_c5, ta4y_a16_c5, ta4m_a16_c5, pid_c6, tb1y_a_c6, tb1m_a_c6, ta4y_a16_c6, ta4m_a16_c6, pid_c7, tb1y_a_c7, tb1m_a_c7, ta4y_a16_c7, ta4m_a16_c7, pid_c8, tb1y_a_c8, tb1m_a_c8, ta4y_a16_c8, ta4m_a16_c8, pid_c9, tb1y_a_c9, tb1m_a_c9, ta4y_a16_c9, ta4m_a16_c9, pid_c10, tb1y_a_c10, tb1m_a_c10, ta4y_a16_c10, ta4m_a16_c10, cyear)) # 2016
data_2018_indiv <- subset(data_2018_indiv, select=c(pid, rswt_natcs18n))
data_2018_fam <- subset(data_2018_fam, select=c(pid, tb2_a_p, tb1y_a_p, tb4_a18_p, pid_a_c1, tb1y_a_c1, tb1m_a_c1, ta4y_a18_c1, ta4m_a18_c1, pid_a_c2, tb1y_a_c2, tb1m_a_c2, ta4y_a18_c2, ta4m_a18_c2, pid_a_c3, tb1y_a_c3, tb1m_a_c3, ta4y_a18_c3, ta4m_a18_c3, pid_a_c4, tb1y_a_c4, tb1m_a_c4, ta4y_a18_c4, ta4m_a18_c4, pid_a_c5, tb1y_a_c5, tb1m_a_c5, ta4y_a18_c5, ta4m_a18_c5, pid_a_c6, tb1y_a_c6, tb1m_a_c6, ta4y_a18_c6, ta4m_a18_c6, pid_a_c7, tb1y_a_c7, tb1m_a_c7, ta4y_a18_c7, ta4m_a18_c7, pid_a_c8, tb1y_a_c8, tb1m_a_c8, ta4y_a18_c8, ta4m_a18_c8, pid_a_c9, tb1y_a_c9, tb1m_a_c9, ta4y_a18_c9, ta4m_a18_c9, pid_a_c10, tb1y_a_c10, tb1m_a_c10, ta4y_a18_c10, ta4m_a18_c10, cyear18)) # 2018
data_2020_indiv <- subset(data_2020_indiv, select=c(pid, rswt_natcs20n))
data_2020_fam <- subset(data_2020_fam, select=c(pid, tb2_a_p, tb1y_a_p, tb4_a20_p, pid_a_c1, tb1y_a_c1, tb1m_a_c1, ta4y_a20_c1, ta4m_a20_c1, pid_a_c2, tb1y_a_c2, tb1m_a_c2, ta4y_a20_c2, ta4m_a20_c2, pid_a_c3, tb1y_a_c3, tb1m_a_c3, ta4y_a20_c3, ta4m_a20_c3, pid_a_c4, tb1y_a_c4, tb1m_a_c4, ta4y_a20_c4, ta4m_a20_c4, pid_a_c5, tb1y_a_c5, tb1m_a_c5, ta4y_a20_c5, ta4m_a20_c5, pid_a_c6, tb1y_a_c6, tb1m_a_c6, ta4y_a20_c6, ta4m_a20_c6, pid_a_c7, tb1y_a_c7, tb1m_a_c7, ta4y_a20_c7, ta4m_a20_c7, pid_a_c8, tb1y_a_c8, tb1m_a_c8, ta4y_a20_c8, ta4m_a20_c8, pid_a_c9, tb1y_a_c9, tb1m_a_c9, ta4y_a20_c9, ta4m_a20_c9, pid_a_c10, tb1y_a_c10, tb1m_a_c10, ta4y_a20_c10, ta4m_a20_c10, cyear20)) # 2020
data_2022_indiv <- subset(data_2022_indiv, select=c(pid, rswt_natcs22n))
data_2022_fam <- subset(data_2022_fam, select=c(pid, tb2_a_p, tb1y_a_p, tb4_a22_p, pid_c1, tb1y_a_c1, tb1m_a_c1, ta4y_a22_c1, ta4m_a22_c1, pid_c2, tb1y_a_c2, tb1m_a_c2, ta4y_a22_c2, ta4m_a22_c2, pid_c3, tb1y_a_c3, tb1m_a_c3, ta4y_a22_c3, ta4m_a22_c3, pid_c4, tb1y_a_c4, tb1m_a_c4, ta4y_a22_c4, ta4m_a22_c4, pid_c5, tb1y_a_c5, tb1m_a_c5, ta4y_a22_c5, ta4m_a22_c5, pid_c6, tb1y_a_c6, tb1m_a_c6, ta4y_a22_c6, ta4m_a22_c6, pid_c7, tb1y_a_c7, tb1m_a_c7, ta4y_a22_c7, ta4m_a22_c7, pid_c8, tb1y_a_c8, tb1m_a_c8, ta4y_a22_c8, ta4m_a22_c8, pid_c9, tb1y_a_c9, tb1m_a_c9, ta4y_a22_c9, ta4m_a22_c9, pid_c10, tb1y_a_c10, tb1m_a_c10, ta4y_a22_c10, ta4m_a22_c10, cyear22)) # 2022

# 3. formatting all variables to be numeric
data_2016_indiv <- data_2016_indiv %>% 
  mutate(across(.cols = everything(), .fns = as.numeric))
data_2016_fam <- data_2016_fam %>%
  mutate(across(.cols = everything(), .fns = as.numeric)) # 2016
data_2018_indiv <- data_2018_indiv %>% 
  mutate(across(.cols = everything(), .fns = as.numeric))
data_2018_fam <- data_2018_fam %>%
  mutate(across(.cols = everything(), .fns = as.numeric)) # 2018
data_2020_indiv <- data_2020_indiv %>% 
  mutate(across(.cols = everything(), .fns = as.numeric))
data_2020_fam <- data_2020_fam %>%
  mutate(across(.cols = everything(), .fns = as.numeric)) # 2020
data_2022_indiv <- data_2022_indiv %>% 
  mutate(across(.cols = everything(), .fns = as.numeric))
data_2022_fam <- data_2022_fam %>%
  mutate(across(.cols = everything(), .fns = as.numeric)) # 2022

# 4. merge individual and family file by pid
## also discards non-matching pids
data_2016 <- merge(data_2016_fam, data_2016_indiv, by = "pid")
data_2018 <- merge(data_2018_fam, data_2018_indiv, by = "pid")
data_2020 <- merge(data_2020_fam, data_2020_indiv, by = "pid")
data_2022 <- merge(data_2022_fam, data_2022_indiv, by = "pid")

# 5. save as RDS
saveRDS(data_2016, file = "")
saveRDS(data_2018, file = "")
saveRDS(data_2020, file = "")
saveRDS(data_2022, file = "")