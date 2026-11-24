# JHPS cleaning and analysis
## need to run "JHPS_extraction" code first

library(tidyverse)
library(dplyr)

# read data files
japan <- readRDS("")
weight <- readRDS("")

# round all values to nearest whole number
japan <- japan %>%
  mutate(across(where(is.numeric), round))

# function for only keeping the birth months and years for children of the respondent, conditioning on variable that identifies each family member
for (i in 1:9) {
  v_trigger <- paste0("v", i, "1")
  v_target1 <- paste0("v", i, "3")
  v_target2 <- paste0("v", i, "4")

  japan <- japan %>%
    mutate(
      !!v_target1 := if_else(.data[[v_trigger]] != 2, NA, .data[[v_target1]]),
      !!v_target2 := if_else(.data[[v_trigger]] != 2, NA, .data[[v_target2]])
    )
}

target_cols <- c("v11", "v21", "v31", "v41", "v51", "v61", "v71", "v81", "v91") # relationship to ___ member of family variables, child == 2

japan <- japan %>%
  mutate(
    parity = rowSums(pick(all_of(target_cols)) == 2, na.rm = TRUE)
  ) # summing up all the times that the value in the above columns is 2 (indicating that person is respondent's child)

# cleaning
japan_long <- japan %>%
  filter(v5 == 2 & year == 2019) # women only, and 2019 cohort onlu (contains repsonses from new 2019 cohort and any retaining people from the original cohort)

# making NA values NAs
japan_long$v11 <- replace(japan_long$v11, japan_long$v11 == 88, NA)
japan_long$v11 <- replace(japan_long$v11, japan_long$v11 == 99, NA)
japan_long$v13 <- replace(japan_long$v13, japan_long$v13 == 8888, NA)
japan_long$v13 <- replace(japan_long$v13, japan_long$v13 == 9999, NA)
japan_long$v14 <- replace(japan_long$v14, japan_long$v14 == 88, NA)
japan_long$v14 <- replace(japan_long$v14, japan_long$v14 == 99, NA)
japan_long$v21 <- replace(japan_long$v21, japan_long$v21 == 88, NA)
japan_long$v21 <- replace(japan_long$v21, japan_long$v21 == 99, NA)
japan_long$v23 <- replace(japan_long$v23, japan_long$v23 == 8888, NA)
japan_long$v23 <- replace(japan_long$v23, japan_long$v23 == 9999, NA)
japan_long$v24 <- replace(japan_long$v24, japan_long$v24 == 88, NA)
japan_long$v24 <- replace(japan_long$v24, japan_long$v24 == 99, NA)
japan_long$v31 <- replace(japan_long$v31, japan_long$v31 == 88, NA)
japan_long$v31 <- replace(japan_long$v31, japan_long$v31 == 99, NA)
japan_long$v33 <- replace(japan_long$v33, japan_long$v33 == 8888, NA)
japan_long$v33 <- replace(japan_long$v33, japan_long$v33 == 9999, NA)
japan_long$v34 <- replace(japan_long$v34, japan_long$v34 == 88, NA)
japan_long$v34 <- replace(japan_long$v34, japan_long$v34 == 99, NA)
japan_long$v41 <- replace(japan_long$v41, japan_long$v41 == 88, NA)
japan_long$v43 <- replace(japan_long$v43, japan_long$v43 == 8888, NA)
japan_long$v44 <- replace(japan_long$v44, japan_long$v44 == 88, NA)
japan_long$v51 <- replace(japan_long$v51, japan_long$v51 == 88, NA)
japan_long$v53 <- replace(japan_long$v53, japan_long$v53 == 8888, NA)
japan_long$v54 <- replace(japan_long$v54, japan_long$v54 == 88, NA)
japan_long$v61 <- replace(japan_long$v61, japan_long$v61 == 88, NA)
japan_long$v63 <- replace(japan_long$v63, japan_long$v63 == 8888, NA)
japan_long$v64 <- replace(japan_long$v64, japan_long$v64 == 88, NA)
japan_long$v71 <- replace(japan_long$v71, japan_long$v71 == 88, NA)
japan_long$v73 <- replace(japan_long$v73, japan_long$v73 == 8888, NA)
japan_long$v74 <- replace(japan_long$v74, japan_long$v74 == 88, NA)
japan_long$v81 <- replace(japan_long$v81, japan_long$v81 == 88, NA)
japan_long$v83 <- replace(japan_long$v83, japan_long$v83 == 8888, NA)
japan_long$v84 <- replace(japan_long$v84, japan_long$v84 == 88, NA)
japan_long$v91 <- replace(japan_long$v91, japan_long$v91 == 88, NA)
japan_long$v93 <- replace(japan_long$v93, japan_long$v93 == 8888, NA)
japan_long$v94 <- replace(japan_long$v94, japan_long$v94 == 88, NA)
japan_long$educ <- replace(japan_long$educ, japan_long$educ == -9, NA)
japan_long$educ <- replace(japan_long$educ, japan_long$educ == 9, NA)

# selecting women 45-49 only
japan_long$par_age <- japan_long$year - japan_long$v6 # creating age variable
japan_long <- japan_long %>%
  filter(par_age >= 45 & par_age <= 49)

# renaming variables
names(japan_long)[names(japan_long) == "year"] <- "int_year"
names(japan_long)[names(japan_long) == "v1"] <- "ID"
names(japan_long)[names(japan_long) == "v5"] <- "sex"
names(japan_long)[names(japan_long) == "v6"] <- "par_birthyear"
names(japan_long)[names(japan_long) == "v11"] <- "child_1"
names(japan_long)[names(japan_long) == "v13"] <- "child_birthyear_1"
names(japan_long)[names(japan_long) == "v14"] <- "child_birthmonth_1"
names(japan_long)[names(japan_long) == "v21"] <- "child_2"
names(japan_long)[names(japan_long) == "v23"] <- "child_birthyear_2"
names(japan_long)[names(japan_long) == "v24"] <- "child_birthmonth_2"
names(japan_long)[names(japan_long) == "v31"] <- "child_3"
names(japan_long)[names(japan_long) == "v33"] <- "child_birthyear_3"
names(japan_long)[names(japan_long) == "v34"] <- "child_birthmonth_3"
names(japan_long)[names(japan_long) == "v41"] <- "child_4"
names(japan_long)[names(japan_long) == "v43"] <- "child_birthyear_4"
names(japan_long)[names(japan_long) == "v44"] <- "child_birthmonth_4"
names(japan_long)[names(japan_long) == "v51"] <- "child_5"
names(japan_long)[names(japan_long) == "v53"] <- "child_birthyear_5"
names(japan_long)[names(japan_long) == "v54"] <- "child_birthmonth_5"
names(japan_long)[names(japan_long) == "v61"] <- "child_6"
names(japan_long)[names(japan_long) == "v63"] <- "child_birthyear_6"
names(japan_long)[names(japan_long) == "v64"] <- "child_birthmonth_6"
names(japan_long)[names(japan_long) == "v71"] <- "child_7"
names(japan_long)[names(japan_long) == "v73"] <- "child_birthyear_7"
names(japan_long)[names(japan_long) == "v74"] <- "child_birthmonth_7"
names(japan_long)[names(japan_long) == "v81"] <- "child_8"
names(japan_long)[names(japan_long) == "v83"] <- "child_birthyear_8"
names(japan_long)[names(japan_long) == "v84"] <- "child_birthmonth_8"
names(japan_long)[names(japan_long) == "v91"] <- "child_9"
names(japan_long)[names(japan_long) == "v93"] <- "child_birthyear_9"
names(japan_long)[names(japan_long) == "v94"] <- "child_birthmonth_9"

japan_long$Country <- "Japan"
japan_long$Region  <- "East Asia"

# creating birthdates for every child by combining birth month and year columns
for (i in 1:9) {
  child_bday_col <- paste("child_bday_", i, sep = "")

  japan_long[[child_bday_col]] <- as.Date(ifelse(
    !is.na(japan_long[[paste("child_birthmonth_", i, sep = "")]]) &
      !is.na(japan_long[[paste("child_birthyear_", i, sep = "")]]),
    paste(japan_long[[paste("child_birthyear_", i, sep = "")]],
          japan_long[[paste("child_birthmonth_", i, sep = "")]],
          "01", sep = "-"),
    NA
  ))
}

bday_cols <- paste0("child_bday_", 1:9)
sorted_dates_list <- apply(japan_long[bday_cols], 1, sort, decreasing = FALSE, na.last = TRUE)
sorted_dates_matrix <- t(sorted_dates_list)
sorted_dates_df <- as.data.frame(sorted_dates_matrix)
sorted_dates_df[] <- lapply(sorted_dates_df, as.Date, origin = "1900-01-01")
names(sorted_dates_df) <- bday_cols
japan_long[bday_cols] <- sorted_dates_df # forcing ordering of birthday columns to be oldest to youngest

# education categories
japan_long <- japan_long %>%
  mutate(
    educ_cat = case_when(
      educ == 0 ~ "Less than Primary",
      educ == 1 ~ "Completed Primary",
      educ == 2 ~ "Completed Secondary",
      educ >= 3 & educ < 6 ~ "Post Secondary",
      TRUE ~ NA_character_
    )
  ) %>%
  ungroup()
japan_long$educ_cat <- factor(japan_long$educ_cat, levels = c("Less than Primary", "Completed Primary", "Completed Secondary", "Post Secondary"))

# life expectancy values and data
# for this, need to have UN WPP Excel file for life expectancy by age (female only) in working directory
file_path <- "" # path for excel file

sheets <- excel_sheets(file_path)
print(sheets) #importing

life_exp <- suppressWarnings(read_excel(file_path, sheet = "Estimates"))

japan_long <- japan_long %>%
  rename(Country = Country)
life_exp <- life_exp %>%
  rename(Country = 'Region, subregion, country or area')

life_exp_long <- life_exp %>%
  pivot_longer(cols = starts_with("e_"), names_prefix = "e_", names_to = "age", values_to = "life_expectancy") %>%
  mutate(age = as.integer(age)) # reshaping the UN life expectancy file

country_year_pairs <- japan_long %>%
  select(Country, int_year) %>%
  distinct() # pulling only the necessary country and years from the UN file to match the main dataset

life_exp_long_filtered <- life_exp_long %>%
  semi_join(country_year_pairs, by = c("Country" = "Country", "Year" = "int_year")) %>%
  select(Country, Year, age, life_expectancy) %>%
  mutate(life_expectancy = as.numeric(life_expectancy)) # creating a more specific UN dataset that matches the main dataset prior to merging

japan_long <- japan_long %>%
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
  birth_dates <- na.omit(as.Date(row[startsWith(names(row), "child_bday_")], format = "%Y-%m-%d")) # extract birth dates, change them into dates
  unique_birth_dates <- unique(birth_dates) # this is the new way I'm dealing with twins, so they are not double counted in pregnancy time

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

      # print(paste("Iteration:", i))
      # print(paste("Gap to next birth (years):", gap_to_next_birth))

      child_time <- min(gap_to_next_birth, 5)
      # print(paste("Child time (years):", child_time))

      childrearing_time <- childrearing_time + child_time
      # print(paste("Cumulative childrearing time (years):", childrearing_time))

      if (gap_to_next_birth < 5) {
        overlap_gap <- min(gap_to_next_birth - 0.77)
        childrearing_time_overlap <- childrearing_time_overlap + overlap_gap # this accounts for the overlap in pregnancy and childrearing time for births that occur less than 5 years apart

        # rint(paste("Cumulative childrearing time overlap (years):", childrearing_time_overlap))
      } else {
        childrearing_time_overlap <- childrearing_time_overlap + min(gap_to_next_birth, 5)
        # print(paste("Cumulative childrearing time overlap (years) (gap >= 5):", childrearing_time_overlap))
      }
    }
  }

  last_birth_date <- birth_dates[length(birth_dates)] # youngest/most recent birth
  int_year <- as.numeric(row["int_year"])

  last_child_time <- 5

  childrearing_time <- childrearing_time + last_child_time # adding the youngest birth years to the total of the childrearing years
  childrearing_time_overlap <- childrearing_time_overlap + last_child_time

  # REPRODUCTIVE SPAN
  conception_date <- birth_dates[1] - (0.77 * 365)
  youngest_birth_date <- birth_dates[length(birth_dates)]

  end_date <- min(youngest_birth_date + (5 * 365), as.Date(paste(int_year, "-06-30", sep = ""))) # if the youngest child doesn't have a death age, then we don't pay attention to that.

  int2 <- as.numeric(difftime(end_date, conception_date, units = "days")) / 365

  # Total time
  total_time <- pregnancy_time + childrearing_time_overlap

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
time_spent <- apply(japan_long, 1, function(row) calculate_time(row))
time_spent <- t(time_spent)
japan_long <- cbind(japan_long, time_spent)

japan_long <- japan_long[, !duplicated(colnames(japan_long))]

### INTENSITY CALCULATIONS/MEASURES
japan_long$life_span2 <- 70
japan_long <- japan_long %>%
  mutate(
    life_span = par_age + life_expectancy, # life span as age + life expectancy
    intensity_life2 = total_time / life_span, # pregnancy and childrearing intensity of life span
    intensity_life2_rob = total_time / life_span2, # intensity with a standardized denominator
    across(where(is.numeric), ~ round(., 2))
  )

japan_long$unique_ID <- 0
japan_long$Region  <- "East Asia"
japan_long$par_ageatoldest <- replace(japan_long$par_ageatoldest, japan_long$par_ageatoldest == 0, NA)

japan_long <- japan_long %>% # adding weights to main dataset from weight dataset, by ID
  left_join(weight, by = "ID")

# Export
japan_data <- japan_long[, c("ID", "unique_ID", "weights", "Country", "Region", "int_year", "par_age", "par_birthyear", "par_ageatoldest", "parity", "educ_cat", "int2", "life_span", "intensity_life2", "intensity_life2_rob", "pregnancy_time", "childrearing_time", "total_time")]
saveRDS(japan_data, file = "")
