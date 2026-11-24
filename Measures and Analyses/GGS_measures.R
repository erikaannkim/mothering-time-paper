# GGS cleaning and analysis
## need to run "GGS_extraction" code first

library(tidyverse)
library(dplyr)

# read raw data file
ggs <- readRDS("")

# format values as numeric
ggs <- ggs %>%
  mutate(across(c(weights, int_year, par_birthyear, lhi08_1, lhi08_2, lhi08_3, lhi08_4, lhi08_5, lhi08_6, lhi08_7, lhi08_8, lhi08_9, lhi08_10, lhi08_11, lhi08_12, lhi08_13, lhi08_14, lhi08_15, lhi08_16, lhi08_17, lhi08_18, lhi08_19, lhi08_20), as.numeric))

# formatting NAs
ggs$sex <- replace(ggs$sex, ggs$sex == "", NA)
ggs$educ_country <- replace(ggs$educ_country, ggs$educ_country == "", NA)
ggs$educ_country <- replace(ggs$educ_country, ggs$educ_country == "Don't know", NA)
ggs$educ_country <- replace(ggs$educ_country, ggs$educ_country == "Dont know", NA)
ggs$educ_country <- replace(ggs$educ_country, ggs$educ_country == "Incomplete survey", NA)
ggs$educ_country <- replace(ggs$educ_country, ggs$educ_country == "Missing by study design", NA)
ggs$educ_country <- replace(ggs$educ_country, ggs$educ_country == "Refusal", NA)
ggs$educ_country <- replace(ggs$educ_country, ggs$educ_country == "In education", NA)

na_strings <- c("", "Don't know", "Dont know", "Implausible value", "Refusal", "Missing by study design") #vector of character strings that represent NA values

ggs <- ggs %>%
  mutate(across(num_range("lhi29_m", 1:20),
                ~ replace(., . %in% na_strings, NA))) # coding NAs using above vector

na_strings <- c("", "1012", "Don't know", "Dont know", "Implausible value", "Refusal", "Missing by study design")
ggs <- ggs %>%
  mutate(across(num_range("lhi29_y", 1:20),
                ~ replace(., . %in% na_strings, NA))) # coding NAs using above vector

ggs <- ggs %>%
  mutate(across(num_range("lhi08_", 1:20),
                ~ replace(., . > 20, NA))) # replace any value greater than 20 [births] with NA

# selecting unique IDs
ggs <- ggs[!duplicated(ggs$ID),]

# education variable
ggs <- ggs %>%
  mutate(
    educ_cat = case_when(
      educ_country == "Early childhood education" ~ "Less than Primary",
      educ_country == "Early childhood or primary education" ~ "Less than Primary",
      educ_country == "Intial education (45 days to 5 years)" ~ "Less than Primary",
      educ_country == "None" ~ "Less than Primary",
      educ_country == "Lower secondary education" ~ "Completed Primary",
      educ_country == "Primary education" ~ "Completed Primary",
      educ_country == "Secondary education" ~ "Completed Secondary",
      educ_country == "Upper secondary education" ~ "Completed Secondary",
      educ_country == "Bachelor or equivalent" ~ "Post Secondary",
      educ_country == "Doctoral or equivalent" ~ "Post Secondary",
      educ_country == "Graduate education (Doctorate)" ~ "Post Secondary",
      educ_country == "Master or equivalent" ~ "Post Secondary",
      educ_country == "Non-university tertiary/higher education" ~ "Post Secondary",
      educ_country == "Post-secondary non tertiary education" ~ "Post Secondary",
      educ_country == "Post-secondary non-tertiary education" ~ "Post Secondary",
      educ_country == "Postgraduate education (Master's degree)" ~ "Post Secondary",
      educ_country == "Short cycle tertiary education" ~ "Post Secondary",
      educ_country == "University education (Bachelor's degree)" ~ "Post Secondary",
      TRUE ~ NA_character_
    )
  )
ggs$educ_cat <- factor(ggs$educ_cat, levels = c("Less than Primary", "Completed Primary", "Completed Secondary", "Post Secondary")) # factoring

# age variable
ggs$par_age <- ggs$int_year - ggs$par_birthyear

# inclusion/exclusion
ggs <- ggs %>%
  filter(par_age >= 45 & # keep ppl 45 or older
          par_age <= 54 & # keep ppl 54 or younger
          sex == "Female") # keep women only

# creating birth dates
ggs <- ggs %>%
  mutate(across(
    starts_with("lhi29_m"),
    ~ match(tolower(.), tolower(month.name))
  )) # taking the values for month of birth (which are character values) and turning them into numbers (1-12)

ggs <- ggs %>%
  mutate(across(starts_with("lhi29_y"), as.numeric)) %>%
  mutate(across(starts_with("lhi29_m"), as.numeric)) # make month and year of birth values numeric

# creating birthdates for every child by combining birth month and year columns
for (i in 1:20) {
  col_month <- paste0("lhi29_m", i) # month of birth
  col_year  <- paste0("lhi29_y", i) # year of birth
  col_bday  <- paste0("child_bday_", i) # child birthdate variable

  if(col_month %in% names(ggs) & col_year %in% names(ggs)) {

    ggs[[col_bday]] <- make_date(year = ggs[[col_year]],
                                 month = ggs[[col_month]],
                                 day = 1) # if there is a month and year value for each corresponding birth number, format them into a date value in the child_bday_ column with 1 as the day
  }
}

bday_cols <- paste0("child_bday_", 1:20)
sorted_dates_list <- apply(ggs[bday_cols], 1, sort, decreasing = FALSE, na.last = TRUE)
sorted_dates_matrix <- t(sorted_dates_list)
sorted_dates_df <- as.data.frame(sorted_dates_matrix)
sorted_dates_df[] <- lapply(sorted_dates_df, as.Date, origin = "1900-01-01")
names(sorted_dates_df) <- bday_cols
ggs[bday_cols] <- sorted_dates_df # forcing ordering of birthday columns to be oldest to youngest

ggs$parity <- rowSums(!is.na(ggs[bday_cols])) # parity is the sum of observations across the child_bday_ columns

# life expectancy values and data
# for this, need to have UN WPP Excel file for life expectancy by age (female only) in working directory
file_path <- "" # path for excel file

sheets <- excel_sheets(file_path)
print(sheets) #importing

life_exp <- read_excel(file_path, sheet = "Estimates")

ggs <- ggs %>%
  rename(Country = Country)
life_exp <- life_exp %>%
  rename(Country = 'Region, subregion, country or area')

life_exp_long <- life_exp %>%
  pivot_longer(cols = starts_with("e_"), names_prefix = "e_", names_to = "age", values_to = "life_expectancy") %>%
  mutate(age = as.integer(age)) # reshaping the UN life expectancy file

country_year_pairs <- ggs %>%
  select(Country, int_year) %>%
  distinct() # pulling only the necessary country and years from the UN file to match the main dataset

life_exp_long_filtered <- life_exp_long %>%
  semi_join(country_year_pairs, by = c("Country" = "Country", "Year" = "int_year")) %>%
  select(Country, Year, age, life_expectancy) %>%
  mutate(life_expectancy = as.numeric(life_expectancy)) # creating a more specific UN dataset that matches the main dataset prior to merging
#
ggs <- ggs %>%
  left_join(life_exp_long_filtered, by = c("Country" = "Country", "par_age" = "age", "int_year" = "Year")) # full merge, adds the life_expectancy column to the main dataset by age, year, country
# end of life expectancy portion

# function to calculate measures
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
time_spent <- apply(ggs, 1, function(row) calculate_time(row))
time_spent <- t(time_spent)
ggs <- cbind(ggs, time_spent)

ggs <- ggs[, !duplicated(colnames(ggs))]

### INTENSITY CALCULATIONS/MEASURES
ggs$life_span2 <- 70
ggs <- ggs %>%
  mutate(
    life_span = par_age + life_expectancy, # life span as age + life expectancy
    intensity_life2 = total_time / life_span, # pregnancy and childrearing intensity of life span
    intensity_life2_rob = total_time / life_span2, # intensity with a standardized denominator
    across(where(is.numeric), ~ round(., 2))
  )

# assigning regions from countries
ggs <- ggs %>% mutate(Region = case_when(
  Country == "Argentina" ~ "Americas",
  Country == "Austria" ~ "Europe",
  Country == "Croatia" ~ "Europe",
  Country == "Czech Republic" ~ "Europe",
  Country == "Denmark" ~ "Europe",
  Country == "Estonia" ~ "Europe",
  Country == "Finland" ~ "Europe",
  Country == "France" ~ "Europe",
  Country == "Germany" ~ "Europe",
  Country == "Hong Kong" ~ "East Asia",
  Country == "Netherlands" ~ "Europe",
  Country == "Norway" ~ "Europe",
  Country == "Sweden" ~ "Europe",
  Country == "Taiwan" ~ "East Asia",
  Country == "United Kingdom" ~ "Europe",
  Country == "Uruguay" ~ "Americas"))

ggs$par_ageatoldest <- replace(ggs$par_ageatoldest, ggs$par_ageatoldest == 0, NA) # formatting NAs for age at oldest birth

ggs$educ_country <- as.factor(ggs$educ_country)
ggs$educ_cat <- as.factor(ggs$educ_cat)
ggs$ID   <- as.character(ggs$ID)
ggs$unique_ID <- 0

# Export data
ggs_data <- ggs[, c("ID", "unique_ID", "weights", "Country", "Region", "int_year", "par_age", "par_birthyear", "par_ageatoldest", "parity", "educ_cat", "int2", "life_span", "intensity_life2", "intensity_life2_rob", "pregnancy_time", "childrearing_time", "total_time")]
saveRDS(ggs_data, file = "")
