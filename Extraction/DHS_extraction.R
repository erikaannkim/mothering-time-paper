# DHS data extraction
## note: for codebook, please refer to Standard Recode Manual for DHS 6.
## country codes can be found on DHS website.

# packages
library(tidyverse)
library(dplyr)
library(haven)

# set working directory
setwd("")

# 1. set file path
file_path <- ""
files <- list.files(file_path, pattern = "\\.DTA$", full.names = TRUE) # see supplemental figure 1 for all the DHS countries and survey years we used

# 2. Store list of columns to drop outside download function
## variables for birth counts past 20 (very rare and not all countries count this far, so we exclude them)
cols_to_drop <- c(
  "b7_21", "b7_22", "b7_23", "b7_24", "b2_21", "b2_22", "b2_23", "b2_24", 
  "b1_21", "b1_22", "b1_23", "b1_24", "b0_21", "b0_22", "b0_23", "b0_24", 
  "b7_92_01", "b7_92_02", "b7_92_03", "b7_92_04", "b7_92_05", "b7_92_06", "b7_92_07", "b7_92_08", "b7_92_09", "b7_92_10", "b7_92_11", "b7_92_12", "b7_92_13", "b7_92_14", "b7_92_15", "b7_92_16", "b7_92_17", "b7_92_18", "b7_92_19", "b7_92_20", "b7_92_21", "b7_92_22", "b7_92_23",
  "b6_92_01", "b6_92_02", "b6_92_03", "b6_92_04", "b6_92_05", "b6_92_06", "b6_92_07", "b6_92_08", "b6_92_09", "b6_92_10", "b6_92_11", "b6_92_12", "b6_92_13", "b6_92_14", "b6_92_15", "b6_92_16", "b6_92_17", "b6_92_18", "b6_92_19", 
  "b2_92_01", "b2_92_02", "b2_92_03", "b2_92_04", "b2_92_05", "b2_92_06", "b2_92_07", "b2_92_08", "b2_92_09", "b2_92_10", "b2_92_11", "b2_92_12", "b2_92_13", "b2_92_14", "b2_92_15", "b2_92_16", "b2_92_17", "b2_92_18", "b2_92_19", "b2_92_20", "b2_92_21", "b2_92_22", "b2_92_23", 
  "b1_92_01", "b1_92_02", "b1_92_03", "b1_92_04", "b1_92_05", "b1_92_06", "b1_92_07", "b1_92_08", "b1_92_09", "b1_92_10", "b1_92_11", "b1_92_12", "b1_92_13", "b1_92_14", "b1_92_15", "b1_92_16", "b1_92_17", "b1_92_18", "b1_92_19", "b1_92_20", "b1_92_21", "b1_92_22", "b1_92_23", 
  "b0_92_01", "b0_92_02", "b0_92_03", "b0_92_04", "b0_92_05", "b0_92_06", "b0_92_07", "b0_92_08", "b0_92_09", "b0_92_10", "b0_92_11", "b0_92_12", "b0_92_13", "b0_92_14", "b0_92_15", "b0_92_16", "b0_92_17", "b0_92_18", "b0_92_19", "b0_92_20", "b0_92_21", "b0_92_22", "b0_92_23"
)

# 3. Define tidyselect logic for reading files
## this prevents haven from loading unwanted variables which frees up RAM
cols_to_keep <- expr(c(caseid, v000, v012, v201, v007, v005, v102, v106, v107, v133, starts_with(c("b7_", "b2_", "b6_", "b1_", "b0_"))))

# 4. Function for reading through/downloading variables from each file
process_file <- function(file) {
  data <- tryCatch(
    {
      # read only the necessary columns directly from the disk
      read_dta(file, col_select = !!cols_to_keep)
    },
    error = function(e) {
      if (grepl("Unable to convert string", e$message)) {
        cat("Encoding issue detected in file:", basename(file), "\n")
        return(read_dta(file, encoding = "latin1", col_select = !!cols_to_keep))
      } else {
        cat("Error reading file:", basename(file), "\n", e$message, "\n")
        return(NULL)
      }
    }
  )
  
  if (!is.null(data)) {
    if (!"caseid" %in% colnames(data)) {
      cat("File missing 'caseid':", basename(file), "\n")
      return(NULL)
    }
    country_code <- str_sub(basename(file), 1, 2)
    data <- data %>%
      zap_labels() %>%
      filter(v007 > 100) %>% 
      select(-any_of(cols_to_drop)) %>% 
      mutate(
        caseid = as.numeric(gsub(" ", "", caseid)),  
        ID = paste(caseid, v000, sep = "_"),        
        Country = case_when(
          country_code == "AL" ~ "Albania",
          country_code == "AM" ~ "Armenia",
          country_code == "AO" ~ "Angola",
          country_code == "AP" ~ "India (State Code)",
          country_code == "AZ" ~ "Azerbaijan",
          country_code == "BD" ~ "Bangladesh",
          country_code == "BF" ~ "Burkina Faso",
          country_code == "BD" ~ "Bangladesh",
          country_code == "BH" ~ "India (State Code)",
          country_code == "BJ" ~ "Benin",
          country_code == "BO" ~ "Bolivia",
          country_code == "BR" ~ "Brazil",
          country_code == "BU" ~ "Burundi",
          country_code == "CD" ~ "Democratic Republic of Congo",
          country_code == "CF" ~ "Central African Republic",
          country_code == "CG" ~ "Congo",
          country_code == "CI" ~ "Cote d'Ivoire",
          country_code == "CM" ~ "Cameroon",
          country_code == "CO" ~ "Colombia",
          country_code == "DL" ~ "India (State Code)",
          country_code == "DR" ~ "Dominican Republic",
          country_code == "EG" ~ "Egypt",
          country_code == "ET" ~ "Ethiopia",
          country_code == "GA" ~ "Gabon",
          country_code == "GH" ~ "Ghana",
          country_code == "GJ" ~ "India (State Code)",
          country_code == "GM" ~ "Gambia",
          country_code == "GN" ~ "Guinea",
          country_code == "GO" ~ "India (State Code)",
          country_code == "GU" ~ "Guatemala",
          country_code == "HP" ~ "India (State Code)",
          country_code == "HR" ~ "India (State Code)",
          country_code == "HT" ~ "Haiti",
          country_code == "IA" ~ "India",
          country_code == "ID" ~ "Indonesia",
          country_code == "JM" ~ "India (State Code)",
          country_code == "JO" ~ "Jordan",
          country_code == "KA" ~ "India (State Code)",
          country_code == "KE" ~ "Kenya",
          country_code == "KH" ~ "Cambodia",
          country_code == "KM" ~ "Comoros",
          country_code == "LB" ~ "Liberia",
          country_code == "LS" ~ "Lesotho",
          country_code == "MA" ~ "Morocco",
          country_code == "MB" ~ "Moldova",
          country_code == "MD" ~ "Madagascar",
          country_code == "MG" ~ "India (State Code)",
          country_code == "MH" ~ "India (State Code)",
          country_code == "ML" ~ "Mali",
          country_code == "MN" ~ "India (State Code)",
          country_code == "MP" ~ "India (State Code)",
          country_code == "MR" ~ "Mauritania",
          country_code == "MW" ~ "Malawi",
          country_code == "MZ" ~ "Mozambique",
          country_code == "NA" ~ "India (State Code)",
          country_code == "NC" ~ "Nicaragua",
          country_code == "NG" ~ "Nigeria",
          country_code == "NI" ~ "Niger",
          country_code == "NM" ~ "Namibia",
          country_code == "NP" ~ "Nepal",
          country_code == "OR" ~ "India (State Code)",
          country_code == "OS" ~ "Nigeria",
          country_code == "PE" ~ "Peru",
          country_code == "PH" ~ "Philippines",
          country_code == "PJ" ~ "India (State Code)",
          country_code == "RJ" ~ "India (State Code)",
          country_code == "RW" ~ "Rwanda",
          country_code == "SD" ~ "Sudan",
          country_code == "SK" ~ "India (State Code)",
          country_code == "SL" ~ "Sierra Leone",
          country_code == "SN" ~ "Senegal",
          country_code == "ST" ~ "Sao Tome and Principe",
          country_code == "SZ" ~ "Swaziland",
          country_code == "TD" ~ "Chad",
          country_code == "TG" ~ "Togo",
          country_code == "TN" ~ "Tunisia",
          country_code == "TR" ~ "Turkey",
          country_code == "TZ" ~ "Tanzania",
          country_code == "UA" ~ "Ukraine",
          country_code == "UG" ~ "Uganda",
          country_code == "UP" ~ "India (State Code)",
          country_code == "VN" ~ "Vietnam",
          country_code == "WB" ~ "India (State Code)",
          country_code == "YE" ~ "Yemen",
          country_code == "ZA" ~ "South Africa",
          country_code == "ZM" ~ "Zambia",
          country_code == "ZW" ~ "Zimbabwe",
          TRUE ~ NA_character_
        )
      )
    return(data)
  } else {
    return(NULL)
  }
}

# 5. Process and bind
data_all <- map_dfr(files, process_file)

# 6. Save data as RDS file somewehre in working directory
saveRDS(data_all, file = "")