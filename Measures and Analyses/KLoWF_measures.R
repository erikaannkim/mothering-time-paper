# KLoWF cleaning and analysis
## need to run "KLoWF_extraction" code first

library(tidyverse)
library(dplyr)

# read raw data file
korea <- readRDS("")

# making NA values NAs
korea$educ_years <- replace(korea$educ_years, korea$educ_years == -9, NA)
korea$educ_years <- replace(korea$educ_years, korea$educ_years == -8, NA)
korea$educ_years <- replace(korea$educ_years, korea$educ_years == 9, NA)
korea$educ_years <- replace(korea$educ_years, korea$educ_years == 8, NA)
korea$birth_hx <- replace(korea$birth_hx, korea$birth_hx == -9, NA)
korea$birth_hx <- replace(korea$birth_hx, korea$birth_hx == -8, NA)

korea <- korea %>% filter(!is.na(birth_hx)) %>% # removing row that has NA for the birth history variable (n = 1)
  select(int_wave = int_wave.x, everything()) # keeping only 1 interview year/wave column

# cleaning
korea <- korea %>%
  filter(par_age >= 45 & par_age <= 54 & int_wave <= 8) # women 45-54 and waves 1-8 only (birth file only has up to wave 8)

# interview year variable from wave variable
korea <- korea %>%
  mutate(
    int_year = case_when(
      int_wave == 1 ~ "2007",
      int_wave == 2 ~ "2008",
      int_wave == 3 ~ "2010",
      int_wave == 4 ~ "2012",
      int_wave == 5 ~ "2014",
      int_wave == 6 ~ "2016",
      int_wave == 7 ~ "2018",
      int_wave == 8 ~ "2020",
      TRUE ~ NA_character_
    )
  ) %>%
  ungroup()
korea$int_year <- as.numeric(korea$int_year)

korea <- korea %>% filter(int_year == 2016) # only keeping 2016

korea <- korea %>%
  rowwise() %>%
  mutate(parity = sum(!is.na(c_across(starts_with("birth_year_"))))) %>%
  ungroup() # parity variable, counting observations across birth_year_ columns

# changing educ_years to number of years of schooling (instead of categories)
korea <- korea %>%
  mutate(
    educ_years = case_when(
      educ_years == 1 ~ 0,
      educ_years == 2 ~ 1,
      educ_years == 3 ~ 9,
      educ_years == 4 ~ 12,
      educ_years == 5 ~ 14,
      educ_years == 6 ~ 16,
      educ_years == 7 ~ 20,
      TRUE ~ educ_years
    )
  )

# education categories
korea <- korea %>%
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
korea$educ_cat <- factor(korea$educ_cat, levels = c("Less than Primary", "Completed Primary", "Completed Secondary", "Post Secondary"))

# creating birthdates for every child by combining birth month and year columns
for (i in 1:9) {
  child_bday_col <- paste("child_bday_", i, sep = "")

  korea[[child_bday_col]] <- as.Date(ifelse(
    !is.na(korea[[paste("birth_month_", i, sep = "")]]) &
      !is.na(korea[[paste("birth_year_", i, sep = "")]]),
    paste(korea[[paste("birth_year_", i, sep = "")]],
          korea[[paste("birth_month_", i, sep = "")]],
          "01", sep = "-"),
    NA
  ))
}

bday_cols <- paste0("child_bday_", 1:9)
sorted_dates_list <- apply(korea[bday_cols], 1, sort, decreasing = FALSE, na.last = TRUE)
sorted_dates_matrix <- t(sorted_dates_list)
sorted_dates_df <- as.data.frame(sorted_dates_matrix)
sorted_dates_df[] <- lapply(sorted_dates_df, as.Date, origin = "1900-01-01")
names(sorted_dates_df) <- bday_cols
korea[bday_cols] <- sorted_dates_df # forcing ordering of birthday columns to be oldest to youngest

# note: no death date data for korea

korea$Country <- "Republic of Korea"

# life expectancy values and data
# for this, need to have UN WPP Excel file for life expectancy by age (female only) in working directory
file_path <- "" # path for excel file

sheets <- excel_sheets(file_path)
print(sheets) #importing
life_exp <- read_excel(file_path, sheet = "Estimates")

korea <- korea %>%
  rename(Country = Country)
life_exp <- life_exp %>%
  rename(Country = 'Region, subregion, country or area')

life_exp_long <- life_exp %>%
  pivot_longer(cols = starts_with("e_"), names_prefix = "e_", names_to = "age", values_to = "life_expectancy") %>%
  mutate(age = as.integer(age)) # reshaping the UN life expectancy file

country_year_pairs <- korea %>%
  select(Country, int_year) %>%
  distinct() # pulling only the necessary country and years from the UN file to match the main dataset

life_exp_long_filtered <- life_exp_long %>%
  semi_join(country_year_pairs, by = c("Country" = "Country", "Year" = "int_year")) %>%
  select(Country, Year, age, life_expectancy) %>%
  mutate(life_expectancy = as.numeric(life_expectancy)) # creating a more specific UN dataset that matches the main dataset prior to merging

korea <- korea %>%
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
time_spent <- apply(korea, 1, function(row) calculate_time(row))
time_spent <- t(time_spent)
korea <- cbind(korea, time_spent)

korea <- korea[, !duplicated(colnames(korea))]

### INTENSITY CALCULATIONS/MEASURES
korea$life_span2 <- 70
korea <- korea %>%
  mutate(
    life_span = par_age + life_expectancy, # life span as age + life expectancy
    intensity_life2 = total_time / life_span, # pregnancy and childrearing intensity of life span
    intensity_life2_rob = total_time / life_span2, # intensity with a standardized denominator
    across(where(is.numeric), ~ round(., 2))
  )

korea$unique_ID <- 0
korea$Region  <- "East Asia"
korea$par_birthyear <- korea$int_year - korea$par_age
korea$par_ageatoldest <- replace(korea$par_ageatoldest, korea$par_ageatoldest == 0, NA)

# Export
korea_data <- korea[, c("ID", "unique_ID", "weights", "Country", "Region", "int_year", "par_age", "par_birthyear", "par_ageatoldest", "parity", "educ_cat", "int2", "life_span", "intensity_life2", "intensity_life2_rob", "pregnancy_time", "childrearing_time", "total_time")]
saveRDS(korea_data, file = "")
