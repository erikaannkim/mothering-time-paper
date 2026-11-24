# PSID cleaning and analysis
## need to run "PSID_extraction" code first

library(tidyverse)
library(dplyr)

# read raw data files
america <- readRDS("") # childbirth file
america2 <- readRDS("") # individual file
america3 <- readRDS("") # weights

# creating unique ID numbers
america$ID <- (america$CAH3 * 1000) + america$CAH4 # took this method of handling case IDs from the PSID website
america2$ID <- (america2$ER30001 * 1000) + america2$ER30002
america3$ID <- (america3$ER30001 * 1000) + america3$ER30002

# dataset with weights
america3$weights_2011 <- america3$ER34155
america3$weights_2013 <- america3$ER34269
america3$weights_2015 <- america3$ER34414
america3$weights_2017 <- america3$ER34651
america3$weights_2019 <- america3$ER34864
america3$weights_2021 <- america3$ER35065

america3 <- america3 %>%
  select(-c("ER34155", "ER34269", "ER34414", "ER34651", "ER34864",
            "ER35065"))

america3_long <- america3 %>%
  pivot_longer(
    cols = starts_with("weights_"),
    names_to = "int_year",
    names_prefix = "weights_",
    values_to = "weights"
  )

america3_long$int_year <- as.numeric(america3_long$int_year)
america_weights <- america3_long %>%
  select(ID, int_year, weights)
america <- merge(america, america_weights, by.x = c("ID", "CAH104"), by.y = c("ID", "int_year"), all.x = TRUE)

# education variable
vars <- c("ER30010", "ER30052", "ER30076", "ER30100", "ER30126", "ER30147", "ER30169", "ER30197",
          "ER30226", "ER30255", "ER30296", "ER30326", "ER30356", "ER30384", "ER30413", "ER30443",
          "ER30478", "ER30513", "ER30549", "ER30584", "ER30620", "ER30657", "ER30703", "ER30748",
          "ER30820", "ER33115", "ER33215", "ER33315", "ER33415", "ER33516", "ER33616", "ER33716",
          "ER33817", "ER33917", "ER34020", "ER34119", "ER34230", "ER34349", "ER34548", "ER34752", "ER34752")

america2 <- america2 %>%
  mutate(across(all_of(vars), ~ ifelse(. == 0 | . >= 98, NA, .)))

america2 <- america2 %>%
  mutate(educ_years = pmax(ER30010, ER30052, ER30076, ER30100, ER30126, ER30147, ER30169, ER30197, ER30226, ER30255, ER30296, ER30326, ER30356, ER30384, ER30413, ER30443, ER30478, ER30513, ER30549, ER30584, ER30620, ER30657, ER30703, ER30748, ER30820, ER33115, ER33215, ER33315, ER33415, ER33516, ER33616, ER33716, ER33817, ER33917, ER34020, ER34119, ER34230, ER34349, ER34548, ER34752, ER34752, na.rm = TRUE)) # creating standardized education variable

america_educ <- america2 %>%
  select(-c("ER30001", "ER30002", "ER30010", "ER30052", "ER30076",
            "ER30100", "ER30126", "ER30147", "ER30169", "ER30197",
            "ER30226", "ER30255", "ER30296", "ER30326", "ER30356",
            "ER30384", "ER30413", "ER30443", "ER30478", "ER30513",
            "ER30549", "ER30584", "ER30620", "ER30657", "ER30703",
            "ER30748", "ER30820", "ER33115", "ER33215", "ER33315",
            "ER33415", "ER33516", "ER33616", "ER33716", "ER33817",
            "ER33917", "ER34020", "ER34119", "ER34230", "ER34349",
            "ER34548", "ER34752", "ER34752"))

# correcting some weird coding in the raw dataset
america$CAH15 <- replace(america$CAH15, america$CAH15 > 9998, 9999)
america$CAH26 <- replace(america$CAH26, america$CAH26 > 9998, 9999)

# round all numeric columns to the nearest whole number
america <- america %>%
  mutate(across(where(is.numeric), round))
america_educ <- america_educ %>%
  mutate(across(where(is.numeric), round))

# cleaning
america_long <- america %>%
  filter(CAH2 == 1, # birth records only
         CAH7 <= 2006, # parent's birth year
         CAH5 == 2, # women only
         CAH104 >= 2010, # info collected at or beyond 2010
         CAH106 <= 18, # number of children
         CAH13 <= 12 | CAH13 == 99, # month of birth
         CAH15 <= 2021 | CAH15 == 9999, # year of birth
         CAH25 <= 12 | CAH25 == 99, # month child died
         CAH26 <= 2021 | CAH26 == 9999, # year child died
         CAH36 == 1 | CAH36 == 9, # whether child part of multiple birth
         CAH9 <= 18 | CAH9 == 99 # valid birth orrder number or no child
  )

# making NA values NAs
america_long$CAH9 <- replace(america_long$CAH9, america_long$CAH9 == 99, NA)
america_long$CAH13 <- replace(america_long$CAH13, america_long$CAH13 == 99, NA)
america_long$CAH15 <- replace(america_long$CAH15, america_long$CAH15 == 9999, NA)
america_long$CAH25 <- replace(america_long$CAH25, america_long$CAH25 == 99, NA)
america_long$CAH26 <- replace(america_long$CAH26, america_long$CAH26 == 9999, NA)
america_long$CAH35 <- replace(america_long$CAH35, america_long$CAH35 == 9, NA)
america_long$CAH36 <- replace(america_long$CAH36, america_long$CAH36 == 9, NA)

# selecting older ladies only
america_long$par_age <- america_long$CAH104 - america_long$CAH7
america_long <- america_long %>%
  filter(par_age >= 45) # women over 45

# merging america_long and america2 (adding educ varibales to main)
america_long <- merge(america_long, america_educ[, c("ID", "educ_years")], by = "ID", all.x = TRUE)

# Creating education categories
america_long <- america_long %>%
  mutate(
    educ_cat = case_when(
      educ_years <= 4 ~ "Less than Primary",
      educ_years <= 11 ~ "Completed Primary",
      educ_years == 12 ~ "Completed Secondary",
      educ_years > 12 ~ "Post Secondary",
      TRUE ~ NA_character_
    )
  ) %>%
  ungroup()
america_long$educ_cat <- factor(america_long$educ_cat, levels = c("Less than Primary", "Completed Primary", "Completed Secondary", "Post Secondary"))

# renaming variables
america_long$parity <- america_long$CAH106
america_long$unique_ID <- america_long$ID
america_long$releasenum <- america_long$CAH1
america_long$recordtype <- america_long$CAH2
america_long$intnum <- america_long$CAH3
america_long$personnum <- america_long$CAH4
america_long$par_sex <- america_long$CAH5
america_long$par_birthyear <- america_long$CAH7
america_long$birth_order <- america_long$CAH9
america_long$child_birthmonth <- america_long$CAH13
america_long$child_birthyear <- america_long$CAH15
america_long$month_died <- america_long$CAH25
america_long$year_died <- america_long$CAH26
america_long$twin <- america_long$CAH36
america_long$intyear <- america_long$CAH104
america_long$educ_years <- america_long$educ_years
america_long$educ_country <- america_long$educ_country
america_long$educ_cat <- america_long$educ_cat
america_long$educ_cat2 <- america_long$educ_cat2
america_long$weights <- america_long$weights
america_long <- america_long[ -c(1:16) ]

# Convert birth_order to an ordered factor with levels from 1 to 14
america_long$birth_order <- factor(america_long$birth_order, levels = as.character(1:14))

# Pivot from long to wide
america_wide <- america_long %>%
  group_by(unique_ID) %>% # group by the individual
  pivot_wider(
    id_cols = c(unique_ID, parity, releasenum, recordtype, intnum, personnum, par_sex, par_birthyear, intyear, par_age, educ_years, educ_cat,, weights),  # pivot to create separate columns for each child's details
    names_from = birth_order,
    values_from = c(child_birthmonth, child_birthyear, month_died, year_died, twin),
    names_glue = "{.value}_{birth_order}"
  ) %>%
  ungroup()

# making sure that there's full birth histories pertaining to each mother's parity
america_wide <- america_wide %>%
  filter(!(parity == 2 & is.na(child_birthmonth_1)))
america_wide <- america_wide %>%
  filter(!(parity == 2 & is.na(child_birthmonth_2)))
america_wide <- america_wide %>%
  filter(!(parity == 3 & is.na(child_birthmonth_1)))
america_wide <- america_wide %>%
  filter(!(parity == 3 & is.na(child_birthmonth_2)))
america_wide <- america_wide %>%
  filter(!(parity == 3 & is.na(child_birthmonth_3)))
america_wide <- america_wide %>%
  filter(!(parity == 4 & is.na(child_birthmonth_1)))
america_wide <- america_wide %>%
  filter(!(parity == 4 & is.na(child_birthmonth_2)))
america_wide <- america_wide %>%
  filter(!(parity == 4 & is.na(child_birthmonth_3)))
america_wide <- america_wide %>%
  filter(!(parity == 4 & is.na(child_birthmonth_4)))
america_wide <- america_wide %>%
  filter(!(parity == 5 & is.na(child_birthmonth_1)))
america_wide <- america_wide %>%
  filter(!(parity == 5 & is.na(child_birthmonth_2)))
america_wide <- america_wide %>%
  filter(!(parity == 5 & is.na(child_birthmonth_3)))
america_wide <- america_wide %>%
  filter(!(parity == 5 & is.na(child_birthmonth_4)))
america_wide <- america_wide %>%
  filter(!(parity == 5 & is.na(child_birthmonth_5)))
america_wide <- america_wide %>%
  filter(!(parity == 6 & is.na(child_birthmonth_1)))
america_wide <- america_wide %>%
  filter(!(parity == 6 & is.na(child_birthmonth_2)))
america_wide <- america_wide %>%
  filter(!(parity == 6 & is.na(child_birthmonth_3)))
america_wide <- america_wide %>%
  filter(!(parity == 6 & is.na(child_birthmonth_4)))
america_wide <- america_wide %>%
  filter(!(parity == 6 & is.na(child_birthmonth_5)))
america_wide <- america_wide %>%
  filter(!(parity == 6 & is.na(child_birthmonth_6)))
america_wide <- america_wide %>%
  filter(!(parity == 7 & is.na(child_birthmonth_1)))
america_wide <- america_wide %>%
  filter(!(parity == 7 & is.na(child_birthmonth_2)))
america_wide <- america_wide %>%
  filter(!(parity == 7 & is.na(child_birthmonth_3)))
america_wide <- america_wide %>%
  filter(!(parity == 7 & is.na(child_birthmonth_4)))
america_wide <- america_wide %>%
  filter(!(parity == 7 & is.na(child_birthmonth_5)))
america_wide <- america_wide %>%
  filter(!(parity == 7 & is.na(child_birthmonth_6)))
america_wide <- america_wide %>%
  filter(!(parity == 7 & is.na(child_birthmonth_7)))
america_wide <- america_wide %>%
  filter(!(parity == 8 & is.na(child_birthmonth_1)))
america_wide <- america_wide %>%
  filter(!(parity == 8 & is.na(child_birthmonth_2)))
america_wide <- america_wide %>%
  filter(!(parity == 8 & is.na(child_birthmonth_3)))
america_wide <- america_wide %>%
  filter(!(parity == 8 & is.na(child_birthmonth_4)))
america_wide <- america_wide %>%
  filter(!(parity == 8 & is.na(child_birthmonth_5)))
america_wide <- america_wide %>%
  filter(!(parity == 8 & is.na(child_birthmonth_6)))
america_wide <- america_wide %>%
  filter(!(parity == 8 & is.na(child_birthmonth_7)))
america_wide <- america_wide %>%
  filter(!(parity == 8 & is.na(child_birthmonth_8)))
america_wide <- america_wide %>%
  filter(!(parity == 9 & is.na(child_birthmonth_1)))
america_wide <- america_wide %>%
  filter(!(parity == 9 & is.na(child_birthmonth_2)))
america_wide <- america_wide %>%
  filter(!(parity == 9 & is.na(child_birthmonth_3)))
america_wide <- america_wide %>%
  filter(!(parity == 9 & is.na(child_birthmonth_4)))
america_wide <- america_wide %>%
  filter(!(parity == 9 & is.na(child_birthmonth_5)))
america_wide <- america_wide %>%
  filter(!(parity == 9 & is.na(child_birthmonth_6)))
america_wide <- america_wide %>%
  filter(!(parity == 9 & is.na(child_birthmonth_7)))
america_wide <- america_wide %>%
  filter(!(parity == 9 & is.na(child_birthmonth_8)))
america_wide <- america_wide %>%
  filter(!(parity == 9 & is.na(child_birthmonth_9)))
america_wide <- america_wide %>%
  filter(!(parity == 10 & is.na(child_birthmonth_1)))
america_wide <- america_wide %>%
  filter(!(parity == 10 & is.na(child_birthmonth_2)))
america_wide <- america_wide %>%
  filter(!(parity == 10 & is.na(child_birthmonth_3)))
america_wide <- america_wide %>%
  filter(!(parity == 10 & is.na(child_birthmonth_4)))
america_wide <- america_wide %>%
  filter(!(parity == 10 & is.na(child_birthmonth_5)))
america_wide <- america_wide %>%
  filter(!(parity == 10 & is.na(child_birthmonth_6)))
america_wide <- america_wide %>%
  filter(!(parity == 10 & is.na(child_birthmonth_7)))
america_wide <- america_wide %>%
  filter(!(parity == 10 & is.na(child_birthmonth_8)))
america_wide <- america_wide %>%
  filter(!(parity == 10 & is.na(child_birthmonth_9)))
america_wide <- america_wide %>%
  filter(!(parity == 10 & is.na(child_birthmonth_10)))
america_wide <- america_wide %>%
  filter(!(parity == 11 & is.na(child_birthmonth_1)))
america_wide <- america_wide %>%
  filter(!(parity == 11 & is.na(child_birthmonth_2)))
america_wide <- america_wide %>%
  filter(!(parity == 11 & is.na(child_birthmonth_3)))
america_wide <- america_wide %>%
  filter(!(parity == 11 & is.na(child_birthmonth_4)))
america_wide <- america_wide %>%
  filter(!(parity == 11 & is.na(child_birthmonth_5)))
america_wide <- america_wide %>%
  filter(!(parity == 11 & is.na(child_birthmonth_6)))
america_wide <- america_wide %>%
  filter(!(parity == 11 & is.na(child_birthmonth_7)))
america_wide <- america_wide %>%
  filter(!(parity == 11 & is.na(child_birthmonth_8)))
america_wide <- america_wide %>%
  filter(!(parity == 11 & is.na(child_birthmonth_9)))
america_wide <- america_wide %>%
  filter(!(parity == 11 & is.na(child_birthmonth_10)))
america_wide <- america_wide %>%
  filter(!(parity == 11 & is.na(child_birthmonth_11)))
america_wide <- america_wide %>%
  filter(!(parity == 12 & is.na(child_birthmonth_1)))
america_wide <- america_wide %>%
  filter(!(parity == 12 & is.na(child_birthmonth_2)))
america_wide <- america_wide %>%
  filter(!(parity == 12 & is.na(child_birthmonth_3)))
america_wide <- america_wide %>%
  filter(!(parity == 12 & is.na(child_birthmonth_4)))
america_wide <- america_wide %>%
  filter(!(parity == 12 & is.na(child_birthmonth_5)))
america_wide <- america_wide %>%
  filter(!(parity == 12 & is.na(child_birthmonth_6)))
america_wide <- america_wide %>%
  filter(!(parity == 12 & is.na(child_birthmonth_7)))
america_wide <- america_wide %>%
  filter(!(parity == 12 & is.na(child_birthmonth_8)))
america_wide <- america_wide %>%
  filter(!(parity == 12 & is.na(child_birthmonth_9)))
america_wide <- america_wide %>%
  filter(!(parity == 12 & is.na(child_birthmonth_10)))
america_wide <- america_wide %>%
  filter(!(parity == 12 & is.na(child_birthmonth_11)))
america_wide <- america_wide %>%
  filter(!(parity == 12 & is.na(child_birthmonth_12)))
america_wide <- america_wide %>%
  filter(!(parity == 12 & is.na(child_birthmonth_12)))
america_wide <- america_wide %>%
  filter(!(parity == 13 & is.na(child_birthmonth_1)))
america_wide <- america_wide %>%
  filter(!(parity == 13 & is.na(child_birthmonth_2)))
america_wide <- america_wide %>%
  filter(!(parity == 13 & is.na(child_birthmonth_3)))
america_wide <- america_wide %>%
  filter(!(parity == 13 & is.na(child_birthmonth_4)))
america_wide <- america_wide %>%
  filter(!(parity == 13 & is.na(child_birthmonth_5)))
america_wide <- america_wide %>%
  filter(!(parity == 13 & is.na(child_birthmonth_6)))
america_wide <- america_wide %>%
  filter(!(parity == 13 & is.na(child_birthmonth_7)))
america_wide <- america_wide %>%
  filter(!(parity == 13 & is.na(child_birthmonth_8)))
america_wide <- america_wide %>%
  filter(!(parity == 13 & is.na(child_birthmonth_9)))
america_wide <- america_wide %>%
  filter(!(parity == 13 & is.na(child_birthmonth_10)))
america_wide <- america_wide %>%
  filter(!(parity == 13 & is.na(child_birthmonth_11)))
america_wide <- america_wide %>%
  filter(!(parity == 13 & is.na(child_birthmonth_12)))
america_wide <- america_wide %>%
  filter(!(parity == 13 & is.na(child_birthmonth_13)))
america_wide <- america_wide %>%
  filter(!(parity == 14 & is.na(child_birthmonth_1)))
america_wide <- america_wide %>%
  filter(!(parity == 14 & is.na(child_birthmonth_2)))
america_wide <- america_wide %>%
  filter(!(parity == 14 & is.na(child_birthmonth_3)))
america_wide <- america_wide %>%
  filter(!(parity == 14 & is.na(child_birthmonth_4)))
america_wide <- america_wide %>%
  filter(!(parity == 14 & is.na(child_birthmonth_5)))
america_wide <- america_wide %>%
  filter(!(parity == 14 & is.na(child_birthmonth_6)))
america_wide <- america_wide %>%
  filter(!(parity == 14 & is.na(child_birthmonth_7)))
america_wide <- america_wide %>%
  filter(!(parity == 14 & is.na(child_birthmonth_8)))
america_wide <- america_wide %>%
  filter(!(parity == 14 & is.na(child_birthmonth_9)))
america_wide <- america_wide %>%
  filter(!(parity == 14 & is.na(child_birthmonth_10)))
america_wide <- america_wide %>%
  filter(!(parity == 14 & is.na(child_birthmonth_11)))
america_wide <- america_wide %>%
  filter(!(parity == 14 & is.na(child_birthmonth_12)))
america_wide <- america_wide %>%
  filter(!(parity == 14 & is.na(child_birthmonth_13)))
america_wide <- america_wide %>%
  filter(!(parity == 14 & is.na(child_birthmonth_14)))

# taking away some columns
america_wide <- america_wide %>%
  select(-child_birthmonth_NA, -child_birthyear_NA, -month_died_NA, -year_died_NA, -twin_NA)

# reordering columns
america_wide <- america_wide %>%
  select(unique_ID, parity, releasenum, recordtype, intnum, personnum,
         par_sex, par_birthyear, intyear, par_age, educ_years, educ_cat, weights,
         child_birthmonth_1, child_birthmonth_2, child_birthmonth_3,
         child_birthmonth_4, child_birthmonth_5, child_birthmonth_6,
         child_birthmonth_7, child_birthmonth_8, child_birthmonth_9,
         child_birthmonth_10, child_birthmonth_11, child_birthmonth_12,
         child_birthmonth_13, child_birthmonth_14,
         child_birthyear_1, child_birthyear_2, child_birthyear_3,
         child_birthyear_4, child_birthyear_5, child_birthyear_6,
         child_birthyear_7, child_birthyear_8, child_birthyear_9,
         child_birthyear_10, child_birthyear_11, child_birthyear_12,
         child_birthyear_13, child_birthyear_14,
         month_died_1, month_died_2, month_died_3, month_died_4, month_died_5, month_died_6, month_died_7, month_died_8, month_died_9, month_died_10, month_died_11, month_died_12, month_died_13, month_died_14,
         year_died_1, year_died_2, year_died_3, year_died_4, year_died_5, year_died_6, year_died_7, year_died_8, year_died_9, year_died_10, year_died_11, year_died_12, year_died_13, year_died_14,
         twin_1, twin_2, twin_3, twin_4, twin_5, twin_6, twin_7, twin_8, twin_9, twin_10, twin_11, twin_12, twin_13, twin_14)

# creating birthdates for every child by combining birth month and year columns (same method as DHS)
for (i in 1:14) {
  child_bday_col <- paste("child_bday_", i, sep = "")

  america_wide[[child_bday_col]] <- as.Date(ifelse(
    !is.na(america_wide[[paste("child_birthmonth_", i, sep = "")]]) &
      !is.na(america_wide[[paste("child_birthyear_", i, sep = "")]]),
    paste(america_wide[[paste("child_birthyear_", i, sep = "")]],
          america_wide[[paste("child_birthmonth_", i, sep = "")]],
          "01", sep = "-"),
    NA
  ))
}

# death dates (if applicable)
for (i in 1:14) {
  child_death_col <- paste("child_death_", i, sep = "")

  america_wide[[child_death_col]] <- as.Date(ifelse(
    !is.na(america_wide[[paste("month_died_", i, sep = "")]]) &
      !is.na(america_wide[[paste("year_died_", i, sep = "")]]),
    paste(america_wide[[paste("year_died_", i, sep = "")]],
          america_wide[[paste("month_died_", i, sep = "")]],
          "01", sep = "-"),
    NA
  ))
}

# age at death for each child in months
for (i in 1:14) {

  age_at_death_col <- paste("age_at_death_", i, sep = "")
  america_wide[[age_at_death_col]] <- as.numeric(difftime(  # dif time between death and birth
    america_wide[[paste("child_death_", i, sep = "")]],
    america_wide[[paste("child_bday_", i, sep = "")]],
    units = "weeks") / 4.345)  # convert weeks to months

  america_wide[[age_at_death_col]] <- round(america_wide[[age_at_death_col]], 2)

  america_wide[[age_at_death_col]] <- ifelse(
    is.na(america_wide[[paste("child_bday_", i, sep = "")]]) |
      is.na(america_wide[[paste("child_death_", i, sep = "")]]),
    NA,
    america_wide[[age_at_death_col]]
  )
}

america_wide$Country <- "United States of America"

# life expectancy values and data
# for this, need to have UN WPP Excel file for life expectancy by age (female only) in working directory
file_path <- "" # path for excel file

sheets <- excel_sheets(file_path)
print(sheets) #importing

life_exp <- read_excel(file_path, sheet = "Estimates")

america_wide <- america_wide %>%
  rename(Country = Country)
life_exp <- life_exp %>%
  rename(Country = 'Region, subregion, country or area')

life_exp_long <- life_exp %>%
  pivot_longer(cols = starts_with("e_"), names_prefix = "e_", names_to = "age", values_to = "life_expectancy") %>%
  mutate(age = as.integer(age)) # reshaping the UN life expectancy file

country_year_pairs <- america_wide %>%
  select(Country, intyear) %>%
  distinct() # pulling only the necessary country and years from the UN file to match the main dataset

life_exp_long_filtered <- life_exp_long %>%
  semi_join(country_year_pairs, by = c("Country" = "Country", "Year" = "intyear")) %>%
  select(Country, Year, age, life_expectancy) %>%
  mutate(life_expectancy = as.numeric(life_expectancy)) # creating a more specific UN dataset that matches the main dataset prior to merging

america_wide <- america_wide %>%
  left_join(life_exp_long_filtered, by = c("Country" = "Country", "par_age" = "age", "intyear" = "Year")) # full merge, adds the life_expectancy column to the main dataset by age, year, country
# end of life expectancy portion

# function to calculate spans, and childrearing times
handle_no_children <- function(row) {
  return(c(
    pregnancy_time = 0,
    childrearing_time = 0,
    total_time = 0,
    childrearing_time_overlap = 0,
    int_year = as.numeric(row["intyear"]),
    int2 = 0,
    par_ageatoldest = 0
  ))
} # no births scenario

calculate_time <- function(row) {
  birth_dates <- na.omit(as.Date(row[startsWith(names(row), "child_bday_")], format = "%Y-%m-%d")) # extract birth dates, change them into dates
  unique_birth_dates <- unique(birth_dates) # this is the new way I'm dealing with twins, so they are not double counted in pregnancy time
  death_ages <- as.numeric(row[startsWith(names(row), "age_at_death_")]) # age at death in months
  death_ages <- death_ages[seq_along(birth_dates)]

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
  int_year <- as.numeric(row["intyear"])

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
  par_birthyear <- as.numeric(row["par_birthyear"])
  oldest_birth_year <- as.numeric(format(birth_dates[1], "%Y"))
  par_ageatoldest <- oldest_birth_year - par_birthyear

  end_date <- if (!is.na(youngest_death_age)) {
    min(youngest_birth_date + (youngest_death_age / 12 * 365), youngest_birth_date + (5 * 365), as.Date(paste(int_year, "-06-30", sep = ""))) # if the youngest child has a death age value, then their "end date" is their age at death, 5 years, or number of years until interview year, whichever is smaller.
  } else {
    min(youngest_birth_date + (5 * 365), as.Date(paste(int_year, "-06-30", sep = ""))) # if the youngest child doesn't have a death age, then we don't pay attention to that.
  }

  int2 <- as.numeric(difftime(end_date, conception_date, units = "days")) / 365

  # Total time
  total_time <- pregnancy_time + childrearing_time_overlap

  # Return results
  return(c(
    pregnancy_time = round(pregnancy_time, 2),
    childrearing_time = round(childrearing_time, 2),
    total_time = round(total_time, 2),
    childrearing_time_overlap = round(childrearing_time_overlap, 2),
    int_year = int_year,
    int2 = round(int2, 2),
    par_ageatoldest = par_ageatoldest
  ))
}

# applying childrearing function to dataset
time_spent <- apply(america_wide, 1, function(row) calculate_time(row))
time_spent <- t(time_spent)
america_wide <- cbind(america_wide, time_spent)

### INTENSITY CALCULATIONS/MEASURES
america_wide$life_span2 <- 70
america_wide <- america_wide %>%
  mutate(
    life_span = par_age + life_expectancy, # life span as age + life expectancy
    intensity_life2 = total_time / life_span, # pregnancy and childrearing intensity of life span
    intensity_life2_rob = total_time / life_span2, # intensity with a standardized denominator
    across(where(is.numeric), ~ round(., 2))
  )

america_wide$ID <- 0
america_wide$Region  <- "Americas"

america_wide$par_ageatoldest <- replace(america_wide$par_ageatoldest, america_wide$par_ageatoldest == 0, NA) # dealing with NAs for age at first birth

# Export
US_data <- america_wide[, c("ID", "unique_ID", "weights", "Country", "Region", "int_year", "par_age", "par_birthyear", "par_ageatoldest", "parity", "educ_cat", "int2", "life_span", "intensity_life2", "intensity_life2_rob", "pregnancy_time", "childrearing_time", "total_time")]
saveRDS(US_data, file = "")
