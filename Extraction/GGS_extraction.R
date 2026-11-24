# GGS data extraction
## note: we download Denmark, Germany and Argentina separately because their variable structure is not exactly the same as the majority of the other countries (as of our initial download, round 2 wave 1 files weren't harmonized yet by the GGP)

# packages
library(tidyverse)
library(dplyr)
library(haven)

# set working directory
setwd("")

# 1. read data files
## Denmark and Germany
### it's best to put these two countries in a separate folder
file_path <- ""
files <- list.files(file_path, pattern = "\\.csv$", full.names = TRUE)

process_file <- function(file) {
  tryCatch(
    {
      suppressWarnings({
        
        data <- read.csv(file)
        
        if (!is.null(data)) {
          data <- zap_labels(data)
          
          country_code <- str_sub(basename(file), 13, 14)
          
          data <- data %>%
            select(respid, weight, intdatey, dem01, dem02y, dem07isced,  
                   starts_with("lhi29_m"), starts_with("lhi29_y"), starts_with("lhi08_")) %>% 
            mutate(
              Country = case_when(
                country_code == "DE" ~ "Germany",
                country_code == "DK" ~ "Denmark",
                TRUE ~ NA_character_
              )
            ) %>%
            mutate(across(everything(), as.character))
          
          return(data)
        }
      })
    },
    error = function(e) {
      message(paste("Skipping file due to missing variables or structure:", basename(file)))
      return(NULL) # if there is a problematic file that doesn't have the right variables etc., will not include those files in the final dataset
    }
  )
}

data_all_1 <- map_dfr(files, process_file) # final file for Germany and Denmark

## group of countries
### put all of these in their own folder
file_path <- ""
files <- list.files(file_path, pattern = "\\.csv$", full.names = TRUE)

process_file <- function(file) {
  tryCatch(
    {
      suppressWarnings({
        
        data <- read.csv(file)
        
        if (!is.null(data)) {
          data <- zap_labels(data)
          
          country_code <- str_sub(basename(file), 13, 14)
          
          data <- data %>%
            select(respid, weight, intdatey, dem01, dem02y, dem07isced, 
                   starts_with("lhi29_m"), starts_with("lhi29_y"), starts_with("lhi08_")) %>% 
            mutate(
              Country = case_when(
                country_code == "AR" ~ "Argentina",
                country_code == "AT" ~ "Austria",
                country_code == "CZ" ~ "Czech Republic",
                country_code == "EE" ~ "Estonia",
                country_code == "FI" ~ "Finland",
                country_code == "HK" ~ "Hong Kong",
                country_code == "HR" ~ "Croatia",
                country_code == "NL" ~ "Netherlands",
                country_code == "SW" ~ "Sweden",
                country_code == "UK" ~ "United Kingdom",
                country_code == "UY" ~ "Uruguay",
                country_code == "FR" ~ "France",
                country_code == "NO" ~ "Norway",
                country_code == "TW" ~ "Taiwan",
                TRUE ~ NA_character_
              )
            ) %>%
            mutate(across(everything(), as.character))
          
          return(data)
        }
      })
    },
    error = function(e) {
      message(paste("Skipping file due to missing variables or structure:", basename(file)))
      return(NULL) # if there is a problematic file that doesnt have the right variables etc., this will let me know and not include those files in the final dataset
    }
  )
}

data_all_2 <- map_dfr(files, process_file) # final file

## argentina only

argentina <- read.csv("")
argentina <- argentina %>% select(respid, weight, intdatey, dem01, dem02y, dem07, country, 
                                  starts_with("lhi29_m"), starts_with("lhi29_y"), starts_with("lhi08_"))

# 2. rename variables so they all match prior to merging
names(argentina)[names(argentina) == "respid"] <- "ID"
names(argentina)[names(argentina) == "weight"] <- "weights"
names(argentina)[names(argentina) == "intdatey"] <- "int_year"
names(argentina)[names(argentina) == "dem01"] <- "sex"
names(argentina)[names(argentina) == "dem02y"] <- "par_birthyear"
names(argentina)[names(argentina) == "dem07"] <- "educ_country"
names(argentina)[names(argentina) == "country"] <- "Country"
names(argentina)[names(argentina) == "respid"] <- "ID"

names(data_all_1)[names(data_all_1) == "respid"] <- "ID"
names(data_all_1)[names(data_all_1) == "weight"] <- "weights"
names(data_all_1)[names(data_all_1) == "intdatey"] <- "int_year"
names(data_all_1)[names(data_all_1) == "dem01"] <- "sex"
names(data_all_1)[names(data_all_1) == "dem02y"] <- "par_birthyear"
names(data_all_1)[names(data_all_1) == "dem07isced"] <- "educ_country"

names(data_all_2)[names(data_all_2) == "respid"] <- "ID"
names(data_all_2)[names(data_all_2) == "weight"] <- "weights"
names(data_all_2)[names(data_all_2) == "intdatey"] <- "int_year"
names(data_all_2)[names(data_all_2) == "dem01"] <- "sex"
names(data_all_2)[names(data_all_2) == "dem02y"] <- "par_birthyear"
names(data_all_2)[names(data_all_2) == "dem07isced"] <- "educ_country"

# 3. merge files
GGS <- rbind(data_all_1, data_all_2, argentina)

# 4. save as RDS
saveRDS(GGS, file = "")