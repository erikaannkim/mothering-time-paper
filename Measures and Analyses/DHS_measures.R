# DHS cleaning and analysis
## need to run "DHS_extraction" code first

library(tidyverse)
library(dplyr)

# read raw data file
data <- readRDS("")

# add Region variable
data$Country <- as.factor(data$Country)

data <- data %>% mutate(Region = case_when(
  Country == "Benin" ~ "Sub-Saharan Africa",
  Country == "Burkina Faso" ~ "Sub-Saharan Africa",
  Country == "Cote d'Ivoire" ~ "Sub-Saharan Africa",
  Country == "Gambia" ~ "Sub-Saharan Africa",
  Country == "Ghana" ~ "Sub-Saharan Africa",
  Country == "Guinea" ~ "Sub-Saharan Africa",
  Country == "Liberia" ~ "Sub-Saharan Africa",
  Country == "Mali" ~ "Sub-Saharan Africa",
  Country == "Mauritania" ~ "Sub-Saharan Africa",
  Country == "Niger" ~ "Sub-Saharan Africa",
  Country == "Nigeria" ~ "Sub-Saharan Africa",
  Country == "Senegal" ~ "Sub-Saharan Africa",
  Country == "Sierra Leone" ~ "Sub-Saharan Africa",
  Country == "Togo" ~ "Sub-Saharan Africa",

  Country == "Ethiopia" ~ "Sub-Saharan Africa",
  Country == "Kenya" ~ "Sub-Saharan Africa",
  Country == "Comoros" ~ "Sub-Saharan Africa",
  Country == "Madagascar" ~ "Sub-Saharan Africa",
  Country == "Malawi" ~ "Sub-Saharan Africa",
  Country == "Mozambique" ~ "Sub-Saharan Africa",
  Country == "Rwanda" ~ "Sub-Saharan Africa",
  Country == "Sudan" ~ "Sub-Saharan Africa",
  Country == "Tanzania" ~ "Sub-Saharan Africa",
  Country == "Uganda" ~ "Sub-Saharan Africa",
  Country == "Burundi" ~ "Sub-Saharan Africa",

  Country == "Angola" ~ "Sub-Saharan Africa",
  Country == "Cameroon" ~ "Sub-Saharan Africa",
  Country == "Central African Republic" ~ "Sub-Saharan Africa",
  Country == "Chad" ~ "Sub-Saharan Africa",
  Country == "Congo" ~ "Sub-Saharan Africa",
  Country == "Democratic Republic of Congo" ~ "Sub-Saharan Africa",
  Country == "Gabon" ~ "Sub-Saharan Africa",
  Country == "South Africa" ~ "Sub-Saharan Africa",
  Country == "Lesotho" ~ "Sub-Saharan Africa",
  Country == "Namibia" ~ "Sub-Saharan Africa",
  Country == "Swaziland" ~ "Sub-Saharan Africa",
  Country == "Zambia" ~ "Sub-Saharan Africa",
  Country == "Zimbabwe" ~ "Sub-Saharan Africa",

  Country == "Egypt" ~ "Northern Africa/Middle East",
  Country == "Morocco" ~ "Northern Africa/Middle East",
  Country == "Tunisia" ~ "Northern Africa/Middle East",
  Country == "Armenia" ~ "Northern Africa/Middle East",
  Country == "Azerbaijan" ~ "Northern Africa/Middle East",
  Country == "Jordan" ~ "Northern Africa/Middle East",
  Country == "Yemen" ~ "Northern Africa/Middle East",

  Country == "Albania" ~ "Europe",
  Country == "Moldova" ~ "Europe",
  Country == "Ukraine" ~ "Europe",
  Country == "Turkey" ~ "Europe",

  Country == "Bangladesh" ~ "South Asia",
  Country == "Cambodia" ~ "South Asia",
  Country == "India" ~ "South Asia",
  Country == "Indonesia" ~ "South Asia",
  Country == "Nepal" ~ "South Asia",
  Country == "Philippines" ~ "South Asia",

  Country == "Bolivia" ~ "Americas",
  Country == "Colombia" ~ "Americas",
  Country == "Guatemala" ~ "Americas",
  Country == "Nicaragua" ~ "Americas",
  Country == "Peru" ~ "Americas",
  Country == "Dominican Republic" ~ "Americas",
  Country == "Haiti" ~ "Americas",
  TRUE ~ NA_character_
))

# creating unique IDs
data$unique_ID <- 1000 + seq_along(data$caseid) - 1

# cleaning and filtering
data <- data %>%
  filter(v012 >= 45, # keep women at or over 45 y/o
         v007 >= 2010, # keep interview years at or over 2010
         !is.na(v201)) %>% # keep only non-NA values for parity
  mutate(
    parity = v201 # renaming parity variable
  )

# for Nepal only, change birth year values to Gregorian values
data <- data %>%
  mutate(across(c(v007, starts_with("b2_")),
                ~ ifelse(Country == "Nepal", floor(. - 56.71), .),
                .names = "{.col}"))

# education variable
data <- data %>%
  group_by(Country) %>%
  mutate(
    v106 = ifelse(v106 == 8, NA, v106), # coding NAs
    educ_cat = case_when(
      v106 == 0 ~ "Less than Primary",
      v106 == 1 ~ "Completed Primary",
      v106 == 2 ~ "Completed Secondary",
      v106 == 3 ~ "Post Secondary",
      TRUE ~ NA_character_
    )
  ) %>%
  ungroup()
data$educ_cat <- factor(data$educ_cat, levels = c("Less than Primary", "Completed Primary", "Completed Secondary", "Post Secondary"))

# creating birthdates for each child (merging month and year of birth)
for (i in 1:20) {
  child_bday_col <- paste("child_bday_", sprintf("%02d", i), sep = "") # creating variables for bdays

  data[[child_bday_col]] <- as.Date(ifelse(
    !is.na(data[[paste("b2_", sprintf("%02d", i), sep = "")]]) &
      !is.na(data[[paste("b1_", sprintf("%02d", i), sep = "")]]),
    paste(data[[paste("b2_", sprintf("%02d", i), sep = "")]],
          data[[paste("b1_", sprintf("%02d", i), sep = "")]],
          "01", sep = "-"), # pairs up month of birth and year of birth, if each row has both values then they get merged and turn into a date
    NA #if a row doesn't have one or more of these values, then date is NA
  ))
}

# life expectancy values and data
# for this, need to have UN WPP Excel file for life expectancy by age (female only) in working directory
file_path <- "" # path for excel file

sheets <- excel_sheets(file_path)
print(sheets)

life_exp <- read_excel(file_path, sheet = "Estimates")

data <- data %>%
  rename(Country = Country)
life_exp <- life_exp %>%
  rename(Country = 'Region, subregion, country or area')

life_exp_long <- life_exp %>%
  pivot_longer(cols = starts_with("e_"), names_prefix = "e_", names_to = "age", values_to = "life_expectancy") %>%
  mutate(age = as.integer(age)) # reshaping the UN life expectancy file

country_year_pairs <- data %>%
  select(Country, v007) %>%
  distinct() # pulling only the necessary country and years from the UN file to match the main dataset

life_exp_long_filtered <- life_exp_long %>%
  semi_join(country_year_pairs, by = c("Country" = "Country", "Year" = "v007")) %>%
  select(Country, Year, age, life_expectancy) %>%
  mutate(life_expectancy = as.numeric(life_expectancy)) # creating a more specific UN dataset that matches the main dataset prior to merging

data <- data %>%
  left_join(life_exp_long_filtered, by = c("Country" = "Country", "v012" = "age", "v007" = "Year")) # full merge, adds the life_expectancy column to the main dataset by age, year, country

# making the birth dates that resulted in 0 mothering days (b6 = 100 for the corresponding birth) NA so they don't get included in the following function
data <- data %>%
  mutate(
    across(
      child_bday_01:child_bday_20,
      ~ if_else(
        get(sub("child_bday_", "b6_", cur_column())) %in% 100,
        as.Date(NA),
        as.Date(.x)
      )
    ), # goes across all the child_bday columns to look for non-NA values, then corresponding b6_ for values of 100. if there is a b6_ column with 100, then the corresponding child_bday_ gets changed to NA
    across(
      b7_01:b7_20,
      ~ if_else(
        get(sub("b7_", "b6_", cur_column())) %in% 100,
        NA_real_,
        as.numeric(.x)
      )
    ), # same thing as above but for the months lived (b7_) columns, this is necessary for the following function
    parity = parity - rowSums(pick(b6_01:b6_20) == 100, na.rm = TRUE) # for the rows affected, changes the parity variable accordingly
  )

# function to calculate mothering time measures
## NOTE: int_2 is mothering duration, intensity_life2 is mothering saturation
handle_no_children <- function(row) {
  return(c(
    pregnancy_time = 0,
    childrearing_time = 0,
    total_time = 0,
    childrearing_time_overlap = 0,
    int_year = as.numeric(row["v007"]),
    int2 = 0,
    par_birthyear = 0,
    par_ageatoldest = 0
  ))
} # no births scenario

calculate_time <- function(row) {
  raw_birth_dates <- as.Date(row[startsWith(names(row), "child_bday_")], format = "%Y-%m-%d")
  raw_death_ages <- as.numeric(row[startsWith(names(row), "b7_")])

  valid_indices <- !is.na(raw_birth_dates)

  birth_dates <- rev(raw_birth_dates[valid_indices])
  death_ages <- rev(raw_death_ages[valid_indices])

  unique_birth_dates <- unique(birth_dates)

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
  int_year <- as.numeric(row["v007"])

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
  par_age <- as.numeric(row["v012"])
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
time_spent <- apply(data, 1, function(row) calculate_time(row))
time_spent <- t(time_spent)
data <- cbind(data, time_spent)

# mothering saturation
data$life_span2 <- 70 # for robustness check that uses a standardized life expectancy
data <- data %>%
  mutate(
    life_span = v012 + life_expectancy, # life span as age + life expectancy
    intensity_life2 = total_time / life_span, # pregnancy and childrearing intensity of life span
    intensity_life2_rob = total_time / life_span2, # intensity with a standardized denominator
    across(where(is.numeric), ~ round(., 2))
  )

# weights
data$weights <- data$v005 / 1000000 #DHS manuals says to do this with weights

# rename some variables
names(data)[names(data) == "v012"] <- "par_age"
data$par_birthyear <- data$int_year - data$par_age
data$par_ageatoldest <- replace(data$par_ageatoldest, data$par_ageatoldest == 0, NA)

# export data
DHS_data <- data[, c("ID", "unique_ID", "weights", "Country", "Region", "int_year", "par_age", "par_birthyear", "par_ageatoldest", "parity", "educ_cat", "int2", "life_span", "intensity_life2", "intensity_life2_rob", "pregnancy_time", "childrearing_time", "total_time")]

saveRDS(DHS_data, file = "")
