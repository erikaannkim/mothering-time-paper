# JHPS data extraction
## the data wwe use ends at year 2022

# packages
library(tidyverse)
library(dplyr)
library(haven)

# set working directory
setwd("")

# 1. import data
japan_full <- read_dta("")
japan_weights <- read.csv("")

# 2. reformat varaible names
weight <- japan_weights %>% select(id, Cross_Weight_2)
names(weight)[names(weight) == "id"] <- "ID"
names(weight)[names(weight) == "Cross_Weight_2"] <- "weights"

# 3. select variables from individual file
japan <- japan_full %>% select(year, v1, v5, v6, v11, v13, v14, v21, v23, v24, v31, v33, v34, v41, v43, v44, v51, v53, v54, v61, v63, v64, v71, v73, v74, v81, v83, v84, v91, v93, v94, v142, educ)

# 4. save as RDS
## do for both files
saveRDS(japan, file = "")
saveRDS(weight, file = "")