# CFPS cleaning and analysis
## need to run "CFPS_extraction" code first

library(tidyverse)
library(dplyr)

# read raw data file
data_2016 <- readRDS("")
data_2018 <- readRDS("")
data_2020 <- readRDS("")
data_2022 <- readRDS("")

# normalizing 2016 weight to match the other waves
# (from 2018 and on CFPS used a different weighting system)
data_2016$rswt_natcs16 <- data_2016$rswt_natcs16 / mean(data_2016$rswt_natcs16, na.rm = TRUE)

# renaming variables
names(data_2016)[names(data_2016) == "pid"] <- "ID"
names(data_2016)[names(data_2016) == "tb2_a_p"] <- "gender"
names(data_2016)[names(data_2016) == "tb1y_a_p"] <- "par_birthyear"
names(data_2016)[names(data_2016) == "tb4_a16_p"] <- "educ_country"
names(data_2016)[names(data_2016) == "pid_c1"] <- "child_ID_01"
names(data_2016)[names(data_2016) == "tb1y_a_c1"] <- "child_birthyear_01"
names(data_2016)[names(data_2016) == "tb1m_a_c1"] <- "child_birthmonth_01"
names(data_2016)[names(data_2016) == "ta4y_a16_c1"] <- "child_deathyear_01"
names(data_2016)[names(data_2016) == "ta4m_a16_c1"] <- "child_deathmonth_01"
names(data_2016)[names(data_2016) == "pid_c2"] <- "child_ID_02"
names(data_2016)[names(data_2016) == "tb1y_a_c2"] <- "child_birthyear_02"
names(data_2016)[names(data_2016) == "tb1m_a_c2"] <- "child_birthmonth_02"
names(data_2016)[names(data_2016) == "ta4y_a16_c2"] <- "child_deathyear_02"
names(data_2016)[names(data_2016) == "ta4m_a16_c2"] <- "child_deathmonth_02"
names(data_2016)[names(data_2016) == "pid_c3"] <- "child_ID_03"
names(data_2016)[names(data_2016) == "tb1y_a_c3"] <- "child_birthyear_03"
names(data_2016)[names(data_2016) == "tb1m_a_c3"] <- "child_birthmonth_03"
names(data_2016)[names(data_2016) == "ta4y_a16_c3"] <- "child_deathyear_03"
names(data_2016)[names(data_2016) == "ta4m_a16_c3"] <- "child_deathmonth_03"
names(data_2016)[names(data_2016) == "pid_c4"] <- "child_ID_04"
names(data_2016)[names(data_2016) == "tb1y_a_c4"] <- "child_birthyear_04"
names(data_2016)[names(data_2016) == "tb1m_a_c4"] <- "child_birthmonth_04"
names(data_2016)[names(data_2016) == "ta4y_a16_c4"] <- "child_deathyear_04"
names(data_2016)[names(data_2016) == "ta4m_a16_c4"] <- "child_deathmonth_04"
names(data_2016)[names(data_2016) == "pid_c5"] <- "child_ID_05"
names(data_2016)[names(data_2016) == "tb1y_a_c5"] <- "child_birthyear_05"
names(data_2016)[names(data_2016) == "tb1m_a_c5"] <- "child_birthmonth_05"
names(data_2016)[names(data_2016) == "ta4y_a16_c5"] <- "child_deathyear_05"
names(data_2016)[names(data_2016) == "ta4m_a16_c5"] <- "child_deathmonth_05"
names(data_2016)[names(data_2016) == "pid_c6"] <- "child_ID_06"
names(data_2016)[names(data_2016) == "tb1y_a_c6"] <- "child_birthyear_06"
names(data_2016)[names(data_2016) == "tb1m_a_c6"] <- "child_birthmonth_06"
names(data_2016)[names(data_2016) == "ta4y_a16_c6"] <- "child_deathyear_06"
names(data_2016)[names(data_2016) == "ta4m_a16_c6"] <- "child_deathmonth_06"
names(data_2016)[names(data_2016) == "pid_c7"] <- "child_ID_07"
names(data_2016)[names(data_2016) == "tb1y_a_c7"] <- "child_birthyear_07"
names(data_2016)[names(data_2016) == "tb1m_a_c7"] <- "child_birthmonth_07"
names(data_2016)[names(data_2016) == "ta4y_a16_c7"] <- "child_deathyear_07"
names(data_2016)[names(data_2016) == "ta4m_a16_c7"] <- "child_deathmonth_07"
names(data_2016)[names(data_2016) == "pid_c8"] <- "child_ID_08"
names(data_2016)[names(data_2016) == "tb1y_a_c8"] <- "child_birthyear_08"
names(data_2016)[names(data_2016) == "tb1m_a_c8"] <- "child_birthmonth_08"
names(data_2016)[names(data_2016) == "ta4y_a16_c8"] <- "child_deathyear_08"
names(data_2016)[names(data_2016) == "ta4m_a16_c8"] <- "child_deathmonth_08"
names(data_2016)[names(data_2016) == "pid_c9"] <- "child_ID_09"
names(data_2016)[names(data_2016) == "tb1y_a_c9"] <- "child_birthyear_09"
names(data_2016)[names(data_2016) == "tb1m_a_c9"] <- "child_birthmonth_09"
names(data_2016)[names(data_2016) == "ta4y_a16_c9"] <- "child_deathyear_09"
names(data_2016)[names(data_2016) == "ta4m_a16_c9"] <- "child_deathmonth_09"
names(data_2016)[names(data_2016) == "pid_c10"] <- "child_ID_10"
names(data_2016)[names(data_2016) == "tb1y_a_c10"] <- "child_birthyear_10"
names(data_2016)[names(data_2016) == "tb1m_a_c10"] <- "child_birthmonth_10"
names(data_2016)[names(data_2016) == "ta4y_a16_c10"] <- "child_deathyear_10"
names(data_2016)[names(data_2016) == "ta4m_a16_c10"] <- "child_deathmonth_10"
names(data_2016)[names(data_2016) == "cyear"] <- "int_year"
names(data_2016)[names(data_2016) == "rswt_natcs16"] <- "weights" # 2016

names(data_2018)[names(data_2018) == "pid"] <- "ID"
names(data_2018)[names(data_2018) == "tb2_a_p"] <- "gender"
names(data_2018)[names(data_2018) == "tb1y_a_p"] <- "par_birthyear"
names(data_2018)[names(data_2018) == "tb4_a18_p"] <- "educ_country"
names(data_2018)[names(data_2018) == "pid_a_c1"] <- "child_ID_01"
names(data_2018)[names(data_2018) == "tb1y_a_c1"] <- "child_birthyear_01"
names(data_2018)[names(data_2018) == "tb1m_a_c1"] <- "child_birthmonth_01"
names(data_2018)[names(data_2018) == "ta4y_a18_c1"] <- "child_deathyear_01"
names(data_2018)[names(data_2018) == "ta4m_a18_c1"] <- "child_deathmonth_01"
names(data_2018)[names(data_2018) == "pid_a_c2"] <- "child_ID_02"
names(data_2018)[names(data_2018) == "tb1y_a_c2"] <- "child_birthyear_02"
names(data_2018)[names(data_2018) == "tb1m_a_c2"] <- "child_birthmonth_02"
names(data_2018)[names(data_2018) == "ta4y_a18_c2"] <- "child_deathyear_02"
names(data_2018)[names(data_2018) == "ta4m_a18_c2"] <- "child_deathmonth_02"
names(data_2018)[names(data_2018) == "pid_a_c3"] <- "child_ID_03"
names(data_2018)[names(data_2018) == "tb1y_a_c3"] <- "child_birthyear_03"
names(data_2018)[names(data_2018) == "tb1m_a_c3"] <- "child_birthmonth_03"
names(data_2018)[names(data_2018) == "ta4y_a18_c3"] <- "child_deathyear_03"
names(data_2018)[names(data_2018) == "ta4m_a18_c3"] <- "child_deathmonth_03"
names(data_2018)[names(data_2018) == "pid_a_c4"] <- "child_ID_04"
names(data_2018)[names(data_2018) == "tb1y_a_c4"] <- "child_birthyear_04"
names(data_2018)[names(data_2018) == "tb1m_a_c4"] <- "child_birthmonth_04"
names(data_2018)[names(data_2018) == "ta4y_a18_c4"] <- "child_deathyear_04"
names(data_2018)[names(data_2018) == "ta4m_a18_c4"] <- "child_deathmonth_04"
names(data_2018)[names(data_2018) == "pid_a_c5"] <- "child_ID_05"
names(data_2018)[names(data_2018) == "tb1y_a_c5"] <- "child_birthyear_05"
names(data_2018)[names(data_2018) == "tb1m_a_c5"] <- "child_birthmonth_05"
names(data_2018)[names(data_2018) == "ta4y_a18_c5"] <- "child_deathyear_05"
names(data_2018)[names(data_2018) == "ta4m_a18_c5"] <- "child_deathmonth_05"
names(data_2018)[names(data_2018) == "pid_a_c6"] <- "child_ID_06"
names(data_2018)[names(data_2018) == "tb1y_a_c6"] <- "child_birthyear_06"
names(data_2018)[names(data_2018) == "tb1m_a_c6"] <- "child_birthmonth_06"
names(data_2018)[names(data_2018) == "ta4y_a18_c6"] <- "child_deathyear_06"
names(data_2018)[names(data_2018) == "ta4m_a18_c6"] <- "child_deathmonth_06"
names(data_2018)[names(data_2018) == "pid_a_c7"] <- "child_ID_07"
names(data_2018)[names(data_2018) == "tb1y_a_c7"] <- "child_birthyear_07"
names(data_2018)[names(data_2018) == "tb1m_a_c7"] <- "child_birthmonth_07"
names(data_2018)[names(data_2018) == "ta4y_a18_c7"] <- "child_deathyear_07"
names(data_2018)[names(data_2018) == "ta4m_a18_c7"] <- "child_deathmonth_07"
names(data_2018)[names(data_2018) == "pid_a_c8"] <- "child_ID_08"
names(data_2018)[names(data_2018) == "tb1y_a_c8"] <- "child_birthyear_08"
names(data_2018)[names(data_2018) == "tb1m_a_c8"] <- "child_birthmonth_08"
names(data_2018)[names(data_2018) == "ta4y_a18_c8"] <- "child_deathyear_08"
names(data_2018)[names(data_2018) == "ta4m_a18_c8"] <- "child_deathmonth_08"
names(data_2018)[names(data_2018) == "pid_a_c9"] <- "child_ID_09"
names(data_2018)[names(data_2018) == "tb1y_a_c9"] <- "child_birthyear_09"
names(data_2018)[names(data_2018) == "tb1m_a_c9"] <- "child_birthmonth_09"
names(data_2018)[names(data_2018) == "ta4y_a18_c9"] <- "child_deathyear_09"
names(data_2018)[names(data_2018) == "ta4m_a18_c9"] <- "child_deathmonth_09"
names(data_2018)[names(data_2018) == "pid_a_c10"] <- "child_ID_10"
names(data_2018)[names(data_2018) == "tb1y_a_c10"] <- "child_birthyear_10"
names(data_2018)[names(data_2018) == "tb1m_a_c10"] <- "child_birthmonth_10"
names(data_2018)[names(data_2018) == "ta4y_a18_c10"] <- "child_deathyear_10"
names(data_2018)[names(data_2018) == "ta4m_a18_c10"] <- "child_deathmonth_10"
names(data_2018)[names(data_2018) == "cyear18"] <- "int_year"
names(data_2018)[names(data_2018) == "rswt_natcs18n"] <- "weights" # 2018

names(data_2020)[names(data_2020) == "pid"] <- "ID"
names(data_2020)[names(data_2020) == "tb2_a_p"] <- "gender"
names(data_2020)[names(data_2020) == "tb1y_a_p"] <- "par_birthyear"
names(data_2020)[names(data_2020) == "tb4_a20_p"] <- "educ_country"
names(data_2020)[names(data_2020) == "pid_a_c1"] <- "child_ID_01"
names(data_2020)[names(data_2020) == "tb1y_a_c1"] <- "child_birthyear_01"
names(data_2020)[names(data_2020) == "tb1m_a_c1"] <- "child_birthmonth_01"
names(data_2020)[names(data_2020) == "ta4y_a20_c1"] <- "child_deathyear_01"
names(data_2020)[names(data_2020) == "ta4m_a20_c1"] <- "child_deathmonth_01"
names(data_2020)[names(data_2020) == "pid_a_c2"] <- "child_ID_02"
names(data_2020)[names(data_2020) == "tb1y_a_c2"] <- "child_birthyear_02"
names(data_2020)[names(data_2020) == "tb1m_a_c2"] <- "child_birthmonth_02"
names(data_2020)[names(data_2020) == "ta4y_a20_c2"] <- "child_deathyear_02"
names(data_2020)[names(data_2020) == "ta4m_a20_c2"] <- "child_deathmonth_02"
names(data_2020)[names(data_2020) == "pid_a_c3"] <- "child_ID_03"
names(data_2020)[names(data_2020) == "tb1y_a_c3"] <- "child_birthyear_03"
names(data_2020)[names(data_2020) == "tb1m_a_c3"] <- "child_birthmonth_03"
names(data_2020)[names(data_2020) == "ta4y_a20_c3"] <- "child_deathyear_03"
names(data_2020)[names(data_2020) == "ta4m_a20_c3"] <- "child_deathmonth_03"
names(data_2020)[names(data_2020) == "pid_a_c4"] <- "child_ID_04"
names(data_2020)[names(data_2020) == "tb1y_a_c4"] <- "child_birthyear_04"
names(data_2020)[names(data_2020) == "tb1m_a_c4"] <- "child_birthmonth_04"
names(data_2020)[names(data_2020) == "ta4y_a20_c4"] <- "child_deathyear_04"
names(data_2020)[names(data_2020) == "ta4m_a20_c4"] <- "child_deathmonth_04"
names(data_2020)[names(data_2020) == "pid_a_c5"] <- "child_ID_05"
names(data_2020)[names(data_2020) == "tb1y_a_c5"] <- "child_birthyear_05"
names(data_2020)[names(data_2020) == "tb1m_a_c5"] <- "child_birthmonth_05"
names(data_2020)[names(data_2020) == "ta4y_a20_c5"] <- "child_deathyear_05"
names(data_2020)[names(data_2020) == "ta4m_a20_c5"] <- "child_deathmonth_05"
names(data_2020)[names(data_2020) == "pid_a_c6"] <- "child_ID_06"
names(data_2020)[names(data_2020) == "tb1y_a_c6"] <- "child_birthyear_06"
names(data_2020)[names(data_2020) == "tb1m_a_c6"] <- "child_birthmonth_06"
names(data_2020)[names(data_2020) == "ta4y_a20_c6"] <- "child_deathyear_06"
names(data_2020)[names(data_2020) == "ta4m_a20_c6"] <- "child_deathmonth_06"
names(data_2020)[names(data_2020) == "pid_a_c7"] <- "child_ID_07"
names(data_2020)[names(data_2020) == "tb1y_a_c7"] <- "child_birthyear_07"
names(data_2020)[names(data_2020) == "tb1m_a_c7"] <- "child_birthmonth_07"
names(data_2020)[names(data_2020) == "ta4y_a20_c7"] <- "child_deathyear_07"
names(data_2020)[names(data_2020) == "ta4m_a20_c7"] <- "child_deathmonth_07"
names(data_2020)[names(data_2020) == "pid_a_c8"] <- "child_ID_08"
names(data_2020)[names(data_2020) == "tb1y_a_c8"] <- "child_birthyear_08"
names(data_2020)[names(data_2020) == "tb1m_a_c8"] <- "child_birthmonth_08"
names(data_2020)[names(data_2020) == "ta4y_a20_c8"] <- "child_deathyear_08"
names(data_2020)[names(data_2020) == "ta4m_a20_c8"] <- "child_deathmonth_08"
names(data_2020)[names(data_2020) == "pid_a_c9"] <- "child_ID_09"
names(data_2020)[names(data_2020) == "tb1y_a_c9"] <- "child_birthyear_09"
names(data_2020)[names(data_2020) == "tb1m_a_c9"] <- "child_birthmonth_09"
names(data_2020)[names(data_2020) == "ta4y_a20_c9"] <- "child_deathyear_09"
names(data_2020)[names(data_2020) == "ta4m_a20_c9"] <- "child_deathmonth_09"
names(data_2020)[names(data_2020) == "pid_a_c10"] <- "child_ID_10"
names(data_2020)[names(data_2020) == "tb1y_a_c10"] <- "child_birthyear_10"
names(data_2020)[names(data_2020) == "tb1m_a_c10"] <- "child_birthmonth_10"
names(data_2020)[names(data_2020) == "ta4y_a20_c10"] <- "child_deathyear_10"
names(data_2020)[names(data_2020) == "ta4m_a20_c10"] <- "child_deathmonth_10"
names(data_2020)[names(data_2020) == "cyear20"] <- "int_year"
names(data_2020)[names(data_2020) == "rswt_natcs20n"] <- "weights" # 2020

names(data_2022)[names(data_2022) == "pid"] <- "ID"
names(data_2022)[names(data_2022) == "tb2_a_p"] <- "gender"
names(data_2022)[names(data_2022) == "tb1y_a_p"] <- "par_birthyear"
names(data_2022)[names(data_2022) == "tb4_a22_p"] <- "educ_country"
names(data_2022)[names(data_2022) == "pid_c1"] <- "child_ID_01"
names(data_2022)[names(data_2022) == "tb1y_a_c1"] <- "child_birthyear_01"
names(data_2022)[names(data_2022) == "tb1m_a_c1"] <- "child_birthmonth_01"
names(data_2022)[names(data_2022) == "ta4y_a22_c1"] <- "child_deathyear_01"
names(data_2022)[names(data_2022) == "ta4m_a22_c1"] <- "child_deathmonth_01"
names(data_2022)[names(data_2022) == "pid_c2"] <- "child_ID_02"
names(data_2022)[names(data_2022) == "tb1y_a_c2"] <- "child_birthyear_02"
names(data_2022)[names(data_2022) == "tb1m_a_c2"] <- "child_birthmonth_02"
names(data_2022)[names(data_2022) == "ta4y_a22_c2"] <- "child_deathyear_02"
names(data_2022)[names(data_2022) == "ta4m_a22_c2"] <- "child_deathmonth_02"
names(data_2022)[names(data_2022) == "pid_c3"] <- "child_ID_03"
names(data_2022)[names(data_2022) == "tb1y_a_c3"] <- "child_birthyear_03"
names(data_2022)[names(data_2022) == "tb1m_a_c3"] <- "child_birthmonth_03"
names(data_2022)[names(data_2022) == "ta4y_a22_c3"] <- "child_deathyear_03"
names(data_2022)[names(data_2022) == "ta4m_a22_c3"] <- "child_deathmonth_03"
names(data_2022)[names(data_2022) == "pid_c4"] <- "child_ID_04"
names(data_2022)[names(data_2022) == "tb1y_a_c4"] <- "child_birthyear_04"
names(data_2022)[names(data_2022) == "tb1m_a_c4"] <- "child_birthmonth_04"
names(data_2022)[names(data_2022) == "ta4y_a22_c4"] <- "child_deathyear_04"
names(data_2022)[names(data_2022) == "ta4m_a22_c4"] <- "child_deathmonth_04"
names(data_2022)[names(data_2022) == "pid_c5"] <- "child_ID_05"
names(data_2022)[names(data_2022) == "tb1y_a_c5"] <- "child_birthyear_05"
names(data_2022)[names(data_2022) == "tb1m_a_c5"] <- "child_birthmonth_05"
names(data_2022)[names(data_2022) == "ta4y_a22_c5"] <- "child_deathyear_05"
names(data_2022)[names(data_2022) == "ta4m_a22_c5"] <- "child_deathmonth_05"
names(data_2022)[names(data_2022) == "pid_c6"] <- "child_ID_06"
names(data_2022)[names(data_2022) == "tb1y_a_c6"] <- "child_birthyear_06"
names(data_2022)[names(data_2022) == "tb1m_a_c6"] <- "child_birthmonth_06"
names(data_2022)[names(data_2022) == "ta4y_a22_c6"] <- "child_deathyear_06"
names(data_2022)[names(data_2022) == "ta4m_a22_c6"] <- "child_deathmonth_06"
names(data_2022)[names(data_2022) == "pid_c7"] <- "child_ID_07"
names(data_2022)[names(data_2022) == "tb1y_a_c7"] <- "child_birthyear_07"
names(data_2022)[names(data_2022) == "tb1m_a_c7"] <- "child_birthmonth_07"
names(data_2022)[names(data_2022) == "ta4y_a22_c7"] <- "child_deathyear_07"
names(data_2022)[names(data_2022) == "ta4m_a22_c7"] <- "child_deathmonth_07"
names(data_2022)[names(data_2022) == "pid_c8"] <- "child_ID_08"
names(data_2022)[names(data_2022) == "tb1y_a_c8"] <- "child_birthyear_08"
names(data_2022)[names(data_2022) == "tb1m_a_c8"] <- "child_birthmonth_08"
names(data_2022)[names(data_2022) == "ta4y_a22_c8"] <- "child_deathyear_08"
names(data_2022)[names(data_2022) == "ta4m_a22_c8"] <- "child_deathmonth_08"
names(data_2022)[names(data_2022) == "pid_c9"] <- "child_ID_09"
names(data_2022)[names(data_2022) == "tb1y_a_c9"] <- "child_birthyear_09"
names(data_2022)[names(data_2022) == "tb1m_a_c9"] <- "child_birthmonth_09"
names(data_2022)[names(data_2022) == "ta4y_a22_c9"] <- "child_deathyear_09"
names(data_2022)[names(data_2022) == "ta4m_a22_c9"] <- "child_deathmonth_09"
names(data_2022)[names(data_2022) == "pid_c10"] <- "child_ID_10"
names(data_2022)[names(data_2022) == "tb1y_a_c10"] <- "child_birthyear_10"
names(data_2022)[names(data_2022) == "tb1m_a_c10"] <- "child_birthmonth_10"
names(data_2022)[names(data_2022) == "ta4y_a22_c10"] <- "child_deathyear_10"
names(data_2022)[names(data_2022) == "ta4m_a22_c10"] <- "child_deathmonth_10"
names(data_2022)[names(data_2022) == "cyear22"] <- "int_year"
names(data_2022)[names(data_2022) == "rswt_natcs22n"] <- "weights" # 2022

# merging years
china_all <- bind_rows(data_2016, data_2018, data_2020, data_2022)
china <- china_all %>%
  group_by(ID) %>%
  slice_max(order_by = int_year, n = 1) %>%
  ungroup()

# formatting NAs
china$gender <- replace(china$gender, china$gender <0, NA)
china$par_birthyear <- replace(china$par_birthyear, china$par_birthyear < 0, NA)
china$educ_country <- replace(china$educ_country, china$educ_country < 0, NA)
china$child_ID_01 <- replace(china$child_ID_01, china$child_ID_01 < 100, NA)
china$child_ID_02 <- replace(china$child_ID_02, china$child_ID_02 < 100, NA)
china$child_ID_03 <- replace(china$child_ID_03, china$child_ID_03 < 100, NA)
china$child_ID_04 <- replace(china$child_ID_04, china$child_ID_04 < 100, NA)
china$child_ID_05 <- replace(china$child_ID_05, china$child_ID_05 < 100, NA)
china$child_ID_06 <- replace(china$child_ID_06, china$child_ID_06 < 100, NA)
china$child_ID_07 <- replace(china$child_ID_07, china$child_ID_07 < 100, NA)
china$child_ID_08 <- replace(china$child_ID_08, china$child_ID_08 < 100, NA)
china$child_ID_09 <- replace(china$child_ID_09, china$child_ID_09 < 100, NA)
china$child_ID_10 <- replace(china$child_ID_10, china$child_ID_10 < 100, NA)
china$child_birthyear_01 <- replace(china$child_birthyear_01, china$child_birthyear_01 < 0, NA)
china$child_birthyear_02 <- replace(china$child_birthyear_02, china$child_birthyear_02 < 0, NA)
china$child_birthyear_03 <- replace(china$child_birthyear_03, china$child_birthyear_03 < 0, NA)
china$child_birthyear_04 <- replace(china$child_birthyear_04, china$child_birthyear_04 < 0, NA)
china$child_birthyear_05 <- replace(china$child_birthyear_05, china$child_birthyear_05 < 0, NA)
china$child_birthyear_06 <- replace(china$child_birthyear_06, china$child_birthyear_06 < 0, NA)
china$child_birthyear_07 <- replace(china$child_birthyear_07, china$child_birthyear_07 < 0, NA)
china$child_birthyear_08 <- replace(china$child_birthyear_08, china$child_birthyear_08 < 0, NA)
china$child_birthyear_09 <- replace(china$child_birthyear_09, china$child_birthyear_09 < 0, NA)
china$child_birthyear_10 <- replace(china$child_birthyear_10, china$child_birthyear_10 < 0, NA)
china$child_birthmonth_01 <- replace(china$child_birthmonth_01, china$child_birthmonth_01 < 0, NA)
china$child_birthmonth_02 <- replace(china$child_birthmonth_02, china$child_birthmonth_02 < 0, NA)
china$child_birthmonth_03 <- replace(china$child_birthmonth_03, china$child_birthmonth_03 < 0, NA)
china$child_birthmonth_04 <- replace(china$child_birthmonth_04, china$child_birthmonth_04 < 0, NA)
china$child_birthmonth_05 <- replace(china$child_birthmonth_05, china$child_birthmonth_05 < 0, NA)
china$child_birthmonth_06 <- replace(china$child_birthmonth_06, china$child_birthmonth_06 < 0, NA)
china$child_birthmonth_07 <- replace(china$child_birthmonth_07, china$child_birthmonth_07 < 0, NA)
china$child_birthmonth_08 <- replace(china$child_birthmonth_08, china$child_birthmonth_08 < 0, NA)
china$child_birthmonth_09 <- replace(china$child_birthmonth_09, china$child_birthmonth_09 < 0, NA)
china$child_birthmonth_10 <- replace(china$child_birthmonth_10, china$child_birthmonth_10 < 0, NA)
china$child_deathyear_01 <- replace(china$child_deathyear_01, china$child_deathyear_01 < 0, NA)
china$child_deathyear_02 <- replace(china$child_deathyear_02, china$child_deathyear_02 < 0, NA)
china$child_deathyear_03 <- replace(china$child_deathyear_03, china$child_deathyear_03 < 0, NA)
china$child_deathyear_04 <- replace(china$child_deathyear_04, china$child_deathyear_04 < 0, NA)
china$child_deathyear_05 <- replace(china$child_deathyear_05, china$child_deathyear_05 < 0, NA)
china$child_deathyear_06 <- replace(china$child_deathyear_06, china$child_deathyear_06 < 0, NA)
china$child_deathyear_07 <- replace(china$child_deathyear_07, china$child_deathyear_07 < 0, NA)
china$child_deathyear_08 <- replace(china$child_deathyear_08, china$child_deathyear_08 < 0, NA)
china$child_deathyear_09 <- replace(china$child_deathyear_09, china$child_deathyear_09 < 0, NA)
china$child_deathyear_10 <- replace(china$child_deathyear_10, china$child_deathyear_10 < 0, NA)
china$child_deathmonth_01 <- replace(china$child_deathmonth_01, china$child_deathmonth_01 < 0, NA)
china$child_deathmonth_02 <- replace(china$child_deathmonth_02, china$child_deathmonth_02 < 0, NA)
china$child_deathmonth_03 <- replace(china$child_deathmonth_03, china$child_deathmonth_03 < 0, NA)
china$child_deathmonth_04 <- replace(china$child_deathmonth_04, china$child_deathmonth_04 < 0, NA)
china$child_deathmonth_05 <- replace(china$child_deathmonth_05, china$child_deathmonth_05 < 0, NA)
china$child_deathmonth_06 <- replace(china$child_deathmonth_06, china$child_deathmonth_06 < 0, NA)
china$child_deathmonth_07 <- replace(china$child_deathmonth_07, china$child_deathmonth_07 < 0, NA)
china$child_deathmonth_08 <- replace(china$child_deathmonth_08, china$child_deathmonth_08 < 0, NA)
china$child_deathmonth_09 <- replace(china$child_deathmonth_09, china$child_deathmonth_09 < 0, NA)
china$child_deathmonth_10 <- replace(china$child_deathmonth_10, china$child_deathmonth_10 < 0, NA)

# creating variables
china$par_age <- china$int_year - china$par_birthyear # mother's age
birth_years <- paste0("child_birthyear_", sprintf("%02d", 1:10)) # child birth year
china$parity <- rowSums(!is.na(china[birth_years])) # parity value by summing the non-NA observations for each child birth year column
china$Country <- "China"
china$Region <- "East Asia"
china$unique_ID <- china$ID

# education categories
china <- china %>%
  mutate(
    educ_cat = case_when(
      educ_country == 1 ~ "Less than Primary",
      educ_country >= 2 & educ_country <= 3 ~ "Completed Primary",
      educ_country == 4 ~ "Completed Secondary",
      educ_country > 4 ~ "Post Secondary",
      TRUE ~ NA_character_
    )
  ) %>%
  ungroup()
china$educ_cat <- factor(china$educ_cat, levels = c("Less than Primary", "Completed Primary", "Completed Secondary", "Post Secondary"))

# inclusions and exclusions
cols_id <- paste0("child_ID_", sprintf("%02d", 1:10))
cols_year <- paste0("child_birthyear_", sprintf("%02d", 1:10))
cols_month <- paste0("child_birthmonth_", sprintf("%02d", 1:10))

china <- china %>%
  filter(par_age >= 45 & par_age <= 54, # women between age of 45 and 54
         gender == 0, # women only
         !is.na(par_birthyear), # has valid birth year for mother
         rowSums(
           !is.na(pick(all_of(cols_id))) &
             (is.na(pick(all_of(cols_year))) | is.na(pick(all_of(cols_month))))
         ) == 0 # remove rows that have inconsistencies between child ID, child birth year, child birth month/keep all non-problematic rows
  )

# creating birthdates for each child (merging month and year of birth)
for (i in 1:10) {
  child_bday_col <- paste("child_bday_", sprintf("%02d", i), sep = "") # creating variables for bdays

  china[[child_bday_col]] <- as.Date(ifelse(
    !is.na(china[[paste("child_birthyear_", sprintf("%02d", i), sep = "")]]) &
      !is.na(china[[paste("child_birthmonth_", sprintf("%02d", i), sep = "")]]),
    paste(china[[paste("child_birthyear_", sprintf("%02d", i), sep = "")]],
          china[[paste("child_birthmonth_", sprintf("%02d", i), sep = "")]],
          "01", sep = "-"), # pairs up month of birth and year of birth, if each row has both values then they get merged and turn into a date.
    NA #if a row doesn't have one or more of these values, then date is NA
  ))
}

# creating DEATH dates for each child (merging month and year of birth)
for (i in 1:10) {
  child_death_col <- paste("child_death_", sprintf("%02d", i), sep = "")

  china[[child_death_col]] <- as.Date(ifelse(
    !is.na(china[[paste("child_deathyear_", sprintf("%02d", i), sep = "")]]) &
      !is.na(china[[paste("child_deathmonth_", sprintf("%02d", i), sep = "")]]),
    paste(china[[paste("child_deathyear_", sprintf("%02d", i), sep = "")]],
          china[[paste("child_deathmonth_", sprintf("%02d", i), sep = "")]],
          "01", sep = "-"),
    NA
  ))
} #end function

# age at death for each child in months
for (i in 1:10) {

  age_at_death_col <- paste0("age_at_death_", sprintf("%02d", i))

  death_col <- paste0("child_death_", sprintf("%02d", i))
  bday_col <- paste0("child_bday_", sprintf("%02d", i))

  china[[age_at_death_col]] <- as.numeric(difftime(
    china[[death_col]],
    china[[bday_col]],
    units = "weeks") / 4.345) # weeks to months

  china[[age_at_death_col]] <- round(china[[age_at_death_col]], 2)
  china[[age_at_death_col]] <- ifelse(
    is.na(china[[bday_col]]) |
      is.na(china[[death_col]]),
    NA,
    china[[age_at_death_col]]
  )
}

bday_cols <- paste0("child_bday_", sprintf("%02d", 1:10))
sorted_dates_list <- apply(china[bday_cols], 1, sort, decreasing = TRUE, na.last = TRUE)
sorted_dates_matrix <- t(sorted_dates_list)
sorted_dates_df <- as.data.frame(sorted_dates_matrix)
sorted_dates_df[] <- lapply(sorted_dates_df, as.Date, origin = "1900-01-01")
names(sorted_dates_df) <- bday_cols
china[bday_cols] <- sorted_dates_df # sorts birth dates in chronological order

# life expectancy values and data
# for this, need to have UN WPP Excel file for life expectancy by age (female only) in working directory
file_path <- "" # path for excel file

sheets <- excel_sheets(file_path)
print(sheets) #importing

life_exp <- read_excel(file_path, sheet = "Estimates")

china <- china %>%
  rename(Country = Country)
life_exp <- life_exp %>%
  rename(Country = 'Region, subregion, country or area')

life_exp_long <- life_exp %>%
  pivot_longer(cols = starts_with("e_"), names_prefix = "e_", names_to = "age", values_to = "life_expectancy") %>%
  mutate(age = as.integer(age)) # reshaping the UN life expectancy file

country_year_pairs <- china %>%
  select(Country, int_year) %>%
  distinct() # pulling only the necessary country and years from the UN file to match the main dataset

life_exp_long_filtered <- life_exp_long %>%
  semi_join(country_year_pairs, by = c("Country" = "Country", "Year" = "int_year")) %>%
  select(Country, Year, age, life_expectancy) %>%
  mutate(life_expectancy = as.numeric(life_expectancy)) # creating a more specific UN dataset that matches the main dataset prior to merging

china <- china %>%
  left_join(life_exp_long_filtered, by = c("Country" = "Country", "par_age" = "age", "int_year" = "Year")) # full merge, adds the life_expectancy column to the main dataset by age, year, country

# function to calculate spans, and childrearing times
handle_no_children <- function(row) {
  return(c(
    pregnancy_time = 0,
    childrearing_time = 0,
    total_time = 0,
    childrearing_time_overlap = 0,
    int_year = as.numeric(row["int_year"]),
    int2 = 0,
    par_birthyear = 0,
    par_ageatoldest = 0
  ))
} # no births scenario

calculate_time <- function(row) {
  birth_dates <- rev(na.omit(as.Date(row[startsWith(names(row), "child_bday_")], format = "%Y-%m-%d"))) # extract birth dates, change them into dates
  unique_birth_dates <- unique(birth_dates) # this is the new way I'm dealing with twins, so they are not double counted in pregnancy time
  death_ages <- as.numeric(row[startsWith(names(row), "age_at_death_")]) # age at death in months
  death_ages <- death_ages[seq_along(birth_dates)]
  death_ages <- rev(death_ages) # child bday order is reveresed, so this also gets reversed

  # print(paste("Length of death_ages:", length(death_ages)))
  # print(paste("Length of birth_dates:", length(birth_dates)))
  # print("Birth dates:")
  # print(birth_dates)
  # print("Death ages (aligned):")
  # print(death_ages)

  if (length(birth_dates) == 0) {
    return(handle_no_children(row))
  }

  pregnancy_time <- length(unique_birth_dates) * 0.77
  childrearing_time <- 0
  childrearing_time_overlap <- 0

  # CHILDREARING TIME AND OVERLAP
  if (length(birth_dates) > 1) {
    for (i in 1:(length(birth_dates) - 1)) {

      gap_to_next_birth <- abs(as.numeric(difftime(birth_dates[i], birth_dates[i + 1], units = "days")) / 365) #time in years between births

      child_lifespan <- ifelse(!is.na(death_ages[i]), death_ages[i] / 12, Inf) # if a certain child has died, change their age at death from months to years, if no value then infinite

      child_time <- min(child_lifespan, gap_to_next_birth, 5)
      childrearing_time <- childrearing_time + child_time

      if (gap_to_next_birth < 5) {
        gap_to_conception <- max(0, gap_to_next_birth - 0.77)
        overlap_gap <- min(child_lifespan, gap_to_conception)

        if (child_lifespan < 5 && i > 1) { # if child lifespan is under 5 AND there is a prev child
          prev_child_lifespan <- ifelse(!is.na(death_ages[i - 1]), death_ages[i - 1] / 12, Inf) # calc previous child's life span
          gap_from_prev <- abs(as.numeric(difftime(birth_dates[i - 1], birth_dates[i], units = "days")) / 365) # time between child i and one child previous

          prev_remaining <- min(prev_child_lifespan - gap_from_prev, 5 - gap_from_prev) # pre remaining is the time between child and previous child, or 5 minus previous child whichever is smaller

          if (prev_remaining > child_lifespan) {
            extra_time <- min(prev_remaining, gap_to_conception) - overlap_gap
            if (extra_time > 0) {
              overlap_gap <- overlap_gap + extra_time # add extra time from previous child up to conception or age 5
            }
          }
        }

        childrearing_time_overlap <- childrearing_time_overlap + overlap_gap # this accounts for the overlap in pregnancy and childrearing time for births that occur less than 5 years apart
      } else {
        childrearing_time_overlap <- childrearing_time_overlap + min(child_lifespan, gap_to_next_birth, 5)
        # print(paste("Cumulative childrearing time overlap (years) (gap >= 5):", childrearing_time_overlap))
      }
    }
  }

  n_children <- length(birth_dates)
  last_birth_date <- birth_dates[length(birth_dates)] # youngest/most recent birth
  last_child_death_age <- death_ages[length(death_ages)]
  int_year <- as.numeric(row["int_year"])

  last_child_lifespan <- if (!is.na(last_child_death_age)) last_child_death_age / 12 else Inf
  last_child_time <- min(last_child_lifespan, 5)

  if (last_child_lifespan < 5 && n_children > 1) {
    prev_idx <- n_children - 1
    prev_child_lifespan <- if (!is.na(death_ages[prev_idx])) death_ages[prev_idx] / 12 else Inf

    gap_from_prev <- abs(as.numeric(difftime(birth_dates[prev_idx], last_birth_date, units = "days")) / 365) # gap between previous child's birth and last child's birth

    prev_remaining <- min(prev_child_lifespan - gap_from_prev, 5 - gap_from_prev) # prev child's remaining time from last child's birth onward (capped at age 5)

    if (prev_remaining > last_child_time) {
      last_child_time <- min(prev_remaining, 5)  # if prev child survived longer than last child, take the larger value (capped at 5)
    }
  }

  childrearing_time <- childrearing_time + last_child_time # adding the youngest birth years to the total of the childrearing years
  childrearing_time_overlap <- childrearing_time_overlap + last_child_time

  # REPRODUCTIVE SPAN
  conception_date <- birth_dates[1] - (0.77 * 365)
  youngest_birth_date <- birth_dates[length(birth_dates)]
  youngest_death_age <- death_ages[length(death_ages)]

  end_date <- if (!is.na(youngest_death_age)) {
    min(youngest_birth_date + (youngest_death_age / 12 * 365), youngest_birth_date + (5 * 365), as.Date(paste(int_year, "-06-30", sep = ""))) # if the youngest child has a death age value, then their "end date" is their age at death, 5 years, or number of years until interview year, whichever is smaller.
  } else {
    min(youngest_birth_date + (5 * 365), as.Date(paste(int_year, "-06-30", sep = ""))) # if the youngest child doesn't have a death age, then we don't pay attention to that.
  }

  int2 <- as.numeric(difftime(end_date, conception_date, units = "days")) / 365

  # Total time
  total_time <- pregnancy_time + childrearing_time_overlap

  # new var: mother's age at eldest born
  par_age <- as.numeric(row["par_age"])
  par_birthyear <- int_year - par_age
  oldest_birth_year <- as.numeric(format(birth_dates[1], "%Y"))
  par_ageatoldest <- oldest_birth_year - par_birthyear

  # Return results
  return(c(
    pregnancy_time = round(pregnancy_time, 2),
    childrearing_time = round(childrearing_time, 2),
    total_time = round(total_time, 2),
    childrearing_time_overlap = round(childrearing_time_overlap, 2),
    int_year = int_year,
    int2 = round(int2, 2),
    par_birthyear = par_birthyear,
    par_ageatoldest = par_ageatoldest
  ))
}

# applying childrearing function to dataset
time_spent <- apply(china, 1, function(row) calculate_time(row))
time_spent <- t(time_spent)
china <- cbind(china, time_spent)

china <- china %>%
  setNames(make.names(names(.), unique = TRUE)) %>%
  select(-matches("*\\.[1-9]+$"))

### INTENSITY CALCULATIONS/MEASURES
china$life_span2 <- 70
china <- china %>%
  mutate(
    life_span = par_age + life_expectancy, # life span as age + life expectancy
    intensity_life2 = total_time / life_span, # pregnancy and childrearing intensity of life span
    intensity_life2_rob = total_time / life_span2, # intensity with a standardized denominator
    across(where(is.numeric), ~ round(., 2))
  )

china$par_ageatoldest <- replace(china$par_ageatoldest, china$par_ageatoldest == 0, NA) # formatting NAs for age at first birth
china$weights[is.na(china$weights)] <- 0.001

# Export
china_data <- china[, c("ID", "unique_ID", "weights", "Country", "Region", "int_year", "par_age", "par_birthyear", "par_ageatoldest", "parity", "educ_cat", "int2", "life_span", "intensity_life2", "intensity_life2_rob", "pregnancy_time", "childrearing_time", "total_time")]
saveRDS(china_data, file = "")
