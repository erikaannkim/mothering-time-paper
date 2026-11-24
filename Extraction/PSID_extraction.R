# PSID (childbirth file) data extraction
## data we downloaded went up to year 2021

# packages
library(easyPSID)
library(dplyr)

# set working directory
setwd("")

# 1. turn files into RDS files
unzip_all_files(in_direc="PSID Childbirth 1985-2021", out_direc="PSID Childbirth 1985-2021")
convert_to_rds(in_direc="PSID Childbirth 1985-2021/cah85_21", out_direc="PSID Childbirth 1985-2021")
convert_to_rds(in_direc="PSID Childbirth 1985-2021/J343809", out_direc="PSID Childbirth 1985-2021")
convert_to_rds(in_direc="PSID Childbirth 1985-2021/J352468", out_direc="PSID Childbirth 1985-2021")

# 2. import
america_full <- readRDS("PSID Childbirth 1985-2021/CAH85.rds") # childbirth file (1985-2021)
america_indiv <- readRDS("PSID Childbirth 1985-2021/J34343809.rds") # individual file
america_weights <- readRDS("PSID Childbirth 1985-2021/J35352468.rds") # weights

# 3. selcting variables
america <- america_full %>% select(CAH1, CAH2, CAH3, CAH4, CAH5, CAH7, CAH9, CAH13, CAH15, CAH25, CAH26, CAH35, CAH36, CAH104, CAH106)
america2 <- america_indiv %>% select(ER30001, ER30002, ER30010, ER30052, ER30076, ER30100, ER30126, ER30147, ER30169, ER30197, ER30226, ER30255, ER30296, ER30326, ER30356, ER30384, ER30413, ER30443, ER30478, ER30513, ER30549, ER30584, ER30620, ER30657, ER30703, ER30748, ER30820, ER33115, ER33215, ER33315, ER33415, ER33516, ER33616, ER33716, ER33817, ER33917, ER34020, ER34119, ER34230, ER34349, ER34548, ER34752, ER34752)
america3 <- america_weights %>% select(ER30001, ER30002, ER34155, ER34269, ER34414, ER34651, ER34864, ER35065) #selecting cross sectional weights 2011-2021 + ID variables

# 4. save as RDS
## do for all 3 files
saveRDS(america, file = "")
saveRDS(america2, file = "")
saveRDS(america3, file = "")