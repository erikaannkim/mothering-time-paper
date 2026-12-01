# Mothering Time Analysis File
# Before running this, need to have run: 1) extraction files and 2) measures files

# packages
library(dplyr)
library(readxl)
library(survey)
library(srvyr)
library(gtsummary)
library(openxlsx)
library(ggtext)
library(showtext)
library(patchwork)

# fonts used in figures
font_add_google("Atkinson Hyperlegible", "atkinson")
showtext_auto()

######################## downloading, merging, cleaning ########################
DHS <- readRDS("")
US <- readRDS("")
Korea <- readRDS("")
China <- readRDS("")
GGS <- readRDS("")
Japan <- readRDS("")

# survey variable
DHS$survey <- "DHS"
US$survey <- "PSID"
Korea$survey <- "KLoWF"
China$survey <- "CFPS"
GGS$survey <- "GGS"
Japan$survey <- "JHPS"

# formatting ID variable
DHS$ID   <- as.character(DHS$ID)
US$ID    <- as.character(US$ID)
Korea$ID <- as.character(Korea$ID)
China$ID <- as.character(China$ID)
Japan$ID <- as.character(Japan$ID)

data <- bind_rows(DHS, US, Korea, China, GGS, Japan) # combining datasets

### combined global dataset starts here ###

data <- data %>% filter(par_age <= 49)

# removing rows with positive parity values but no mothering saturation value
data <- data %>%
  filter(!(parity >= 1 & intensity_life2 == 0))

# birth cohort calculation
# using most recent interview year, calculates the range of birth years present in that year, and then drops anyone from other years who falls outside that birth range
data <- data %>%
  group_by(Country) %>%
  mutate(
    latest_year = max(int_year, na.rm = TRUE),
    target_min_birth = min(par_birthyear[int_year == latest_year], na.rm = TRUE),
    target_max_birth = max(par_birthyear[int_year == latest_year], na.rm = TRUE)
  ) %>%
  filter(par_birthyear >= target_min_birth & par_birthyear <= target_max_birth) %>%
  ungroup()

# renaming country labels (so that they fit better on the axes of the graphs)
data$Country[data$Country == "United States of America"] <- "USA"
data$Country[data$Country == "Democratic Republic of Congo"] <- "Dem Republic of Congo"

# removing observations of women who have a first birth at OR less than 10 years old
data <- data %>%
  filter(par_ageatoldest >= 11 | is.na(par_ageatoldest))

######################## UN WPP completed cohort fertility values ########################
# importing data
file_path2 <- ".../WPP 2024 Completed Cohort Fertility Estimates.xlsx"
national_parity_raw <-suppressWarnings(read_excel(file_path2, sheet = "Median"))

# calculating tfr
national_tfr <- suppressWarnings(
  national_parity_raw %>%
    rename(Country = `Region, subregion, country or area`) %>%
    pivot_longer(
      cols = starts_with("x_"),
      names_to = "par_birthyear",
      names_prefix = "x_",
      values_to = "births_perwoman"
    ) %>%

    mutate(births_perwoman = as.numeric(births_perwoman)) %>%

    mutate(par_birthyear = as.numeric(par_birthyear))
)

# importing data
file_path3 <- ".../WPP 2024 Completed Cohort Fertility Real.xlsx"
national_parity_raw2 <-suppressWarnings(read_excel(file_path3, sheet = "Estimates"))

# calculating tfr
national_tfr2 <- suppressWarnings(
  national_parity_raw2 %>%
    rename(Country = `Region, subregion, country or area`) %>%
    pivot_longer(
      cols = starts_with("x_"),
      names_to = "par_birthyear",
      names_prefix = "x_",
      values_to = "births_perwoman"
    ) %>%

    mutate(births_perwoman = as.numeric(births_perwoman)) %>%

    mutate(par_birthyear = as.numeric(par_birthyear))
)

data <- data %>%
  left_join(national_tfr, by = c("Country", "par_birthyear")) %>%
  left_join(national_tfr2, by = c("Country", "par_birthyear"), suffix = c("_src1", "_src2")) %>%
  mutate(TFR_estimate = coalesce(births_perwoman_src1, births_perwoman_src2)) %>%
  select(-births_perwoman_src1, -births_perwoman_src2)

######################## Weights and UN WPP Population Estimates ########################

# scaling the weights across surveys first
data <- data %>%
  group_by(survey) %>%
  mutate(
    survey_weight = weights / mean(weights, na.rm = TRUE)
  ) %>%
  ungroup()

# importing 45-49 y/o population sizes from WPP data
file_path4 <- ".../WPP 2024 Population 5 Year Estimates.xlsx"
pop_size_raw <- suppressWarnings(read_excel(file_path4, sheet = "Estimates"))

pop_size <- pop_size_raw %>%
  rename(Country = `Region, subregion, country or area`, int_year = `Year`) %>%
  pivot_longer(
    cols = starts_with("x_"),
    names_to = "cohort",
    names_prefix = "x_",
    values_to = "pop_per_1000"
  ) %>%
  mutate(
    cohort = as.numeric(cohort),
    pop_per_1000 = as.numeric(pop_per_1000)
  ) %>%
  filter(cohort == 45) %>%
  select(Country, int_year, pop_per_1000)
# warning here: NAs introduced by coercion. We don't care because it's not for particular countries but rather groupings (Americas, SDG regions, World bank groups). Will be weeded out in the next step.

# population numerator
pop_numerator <- pop_size %>%
  group_by(Country, int_year) %>%
  summarise(
    pop_est = sum(pop_per_1000, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  ungroup()

# weighting calculation
data <- data %>%
  add_count(Country, int_year, name = "sample_size") %>% # sample size is calculated by adding the number of rows within each country-year grouping
  left_join(pop_numerator, by = c("Country", "int_year")) %>% # add pop numerator to the dataset by country/year pair
  mutate(
    global_weight = if_else(!is.na(pop_est) & pop_est > 0,
                            survey_weight * (pop_est / sample_size), # global weight is equal to the survey weight times population estimate over sample size, IF pop_est is not NA and greater than zero.
                            NA_real_
    )
  )

# creating a combined dataset (needed for figures S2 and S3)
full_sample_data <- data
mothers_only_data <- data[data$parity > 0, ]

combined_data <- rbind(
  data.frame(Country = full_sample_data$Country, Region = full_sample_data$Region, total_time = full_sample_data$total_time, int2 = full_sample_data$int2, intensity_life2 = full_sample_data$intensity_life2, ID = full_sample_data$unique_ID, sample_type = "Full Sample", parity = full_sample_data$parity, weights = full_sample_data$weights, int_year = full_sample_data$int_year, global_weight = full_sample_data$global_weight, TFR_estimate = full_sample_data$TFR_estimate, Country = full_sample_data$Country, Region = full_sample_data$Region),
  data.frame(Country = mothers_only_data$Country, Region = mothers_only_data$Region, total_time = mothers_only_data$total_time, int2 = mothers_only_data$int2, intensity_life2 = mothers_only_data$intensity_life2, ID = mothers_only_data$unique_ID, sample_type = "Mothers Only", parity = mothers_only_data$parity, weights = mothers_only_data$weights, int_year = mothers_only_data$int_year, global_weight = mothers_only_data$global_weight, TFR_estimate = mothers_only_data$TFR_estimate, Country = mothers_only_data$Country, Region = mothers_only_data$Region)
)

combined_data$Region_Country <- with(combined_data, interaction(Region, Country, drop = TRUE))
combined_data$Region_Country <- factor(combined_data$Region_Country,
                                       levels = unique(combined_data$Region_Country[order(combined_data$Region, combined_data$Country)]))

############################################################# main text #############################################################

######################## Table 1 + S2. Sample Summary ########################

# apply weights
summary_data <- svydesign(ids = ~1, data = data, weights = ~global_weight)

# create summary table using weighted dataset
summary_table_weights <- summary_data %>%
  tbl_svysummary(
    include = c(parity, par_ageatoldest, par_birthyear, educ_cat, life_span, TFR_estimate, int2, intensity_life2, intensity_life2_rob, Region),
    label = list(
      parity ~ "Number of Children",
      par_ageatoldest ~ "Mother's Age at First Birth",
      par_birthyear ~ "Mother's Birthyear",
      educ_cat ~ "Highest Education",
      life_span ~ "Estimated Life Span",
      TFR_estimate ~ "Country Completed Cohort Fertility Rate",
      int2 ~ "Mothering Duration",
      intensity_life2 ~ "Mothering Saturation",
      intensity_life2_rob ~ "Mothering Saturation - Standardized",
      Region ~ "Region"
    ),
    by = Country,
    statistic = list(
      all_continuous() ~ "{mean} ({p25}, {p75})",
      life_span ~ "{mean}",
      TFR_estimate ~ "{mean}",
      intensity_life2 ~ "{mean}% ({p25}%, {p75}%)",
      intensity_life2_rob ~ "{mean}% ({p25}%, {p75}%)"
    ),
    digits = list(
      all_continuous() ~ 2,
      life_span ~ 1,
      TFR_estimate ~ 2,
      int2 ~ 1,
      intensity_life2 ~ label_style_percent(digits = 0),
      intensity_life2_rob ~ label_style_percent(digits = 0)
    )
  ) |>
  bold_labels()

# unmute below if you want to export table as excel file:

# # making summary_table_weights an excel file
# summary_table_weights_excel <- summary_table_weights %>% as_tibble()
#
# # pivoting to wide format
# wide_excel_data <- summary_table_weights_excel %>%
#   rename(Variable = 1) %>%
#   pivot_longer(cols = -Variable, names_to = "Country", values_to = "Value") %>%
#   pivot_wider(names_from = Variable, values_from = Value)
#
# # formatting edits
# wide_excel_data$Country <- gsub("\\*\\*", "", wide_excel_data$Country) # removing asteriks
# wide_excel_data$Country <- gsub("\\s*N\\s*=.*", "", wide_excel_data$Country) # removing N
# colnames(wide_excel_data) <- gsub("__", "", colnames(wide_excel_data)) # removing __ characters from variable titles
#
# # export to excel
# write.xlsx(wide_excel_data, file = "/sample_summary_wide.xlsx")

######################## Figure 1. distribution of mean mothering duration with IQR  ########################

# dataframe with weighted values
svy_data <- data %>%
  as_survey_design(ids = 1, weights = global_weight)

df_summary <- svy_data %>%
  filter(!is.na(int2)) %>%
  group_by(Region, Country) %>%
  summarise(
    mean_int2 = survey_mean(int2, na.rm = TRUE),
    quant_int2 = survey_quantile(int2, quantiles = c(0.25, 0.75), na.rm = TRUE),
    mean_tfr = survey_mean(TFR_estimate, na.rm = TRUE)
  )

# adding completed cohort TFR to dataframe
data_raw <- data %>%
  filter(!is.na(int2)) %>%
  left_join(df_summary %>% select(Country, mean_tfr), by = "Country")

# aesthetic things
bg_color <- "white"
font_family <- "sans"

fig1 <- ggplot() +
  geom_errorbar(
    data = df_summary,
    aes(x = mean_tfr, ymin = quant_int2_q25, ymax = quant_int2_q75, group = Country, color = Region),
    linewidth = 0.75,
    width = 0.05,
    alpha = 0.8
  ) +
  geom_point(
    data = df_summary,
    aes(x = mean_tfr, y = mean_int2, color = Region),
    size = 2
  ) +
  coord_flip(clip = "off") +
  labs(
    #title = "Global Distribution of Mothering Duration",
    #subtitle = "Dot = Weighted Mean, Bar = 25th to 75th Percentile",
    x = "Completed Cohort Fertility Rate",
    y = "Mothering Duration (Years)",
    color = "Region"
  ) +
  scale_color_manual(
    values = c("#009E73", "#0072B2", "#E69F00", "#D55E00", "#56B4E9", "#CC79A7")
  ) +
  theme_minimal(base_size = 14, base_family = "atkinson") +
  theme(
    plot.background = element_rect(color = NA, fill = bg_color),
    panel.grid = element_blank(),
    panel.grid.major.x = element_line(linewidth = 0.1, color = "grey75"),
    plot.title = element_text(face = "bold"),
    plot.title.position = "plot",
    plot.subtitle = element_textbox_simple(margin = margin(t = 4, b = 16), size = 10),
    axis.text.y = element_text(hjust = 0, margin = margin(r = -10), face = "bold"),
    plot.margin = margin(10, 10, 10, 10),
    legend.position = "inside",
    legend.position.inside = c(0.85, 0.1),
    legend.background = element_rect(fill = bg_color, color = NA)
  ) +
  scale_x_continuous(breaks = 1:8, limits = c(1, 8)) +
  scale_y_continuous(limits = c(0, 30), breaks = seq(0, 30, by = 10))

######################## Figure 2. heatmaps of duration/saturation observations by parity  ########################

data2 <- data %>% filter(parity >= 2 & parity <= 8)

# duration heatmap

heatmap_counts <- data2 %>%
  mutate(int2_rounded = round(int2)) %>%
  filter(int2_rounded >= 0 & int2_rounded <= 38) %>%
  group_by(parity, int2_rounded) %>%
  summarise(count = n(), .groups = 'drop')

heatmap_full_grid_span <- heatmap_counts %>%
  tidyr::complete(
    parity = seq(2, 8),
    int2_rounded = seq(0, 38),
    fill = list(count = 0)
  ) %>%
  group_by(parity) %>%
  mutate(proportion = count / max(sum(count), 1)) %>%
  mutate(proportion = ifelse(proportion == 0, NA, proportion)) %>%
  ungroup()

parity_span_heat <- ggplot(heatmap_full_grid_span, aes(x = parity, y = int2_rounded, fill = proportion)) +
  geom_tile() +
  scale_fill_distiller(palette = "YlGnBu", direction = 1, trans = "sqrt", na.value = "white", limits = c(0, 0.20), oob = scales::squish) +
  scale_x_continuous(breaks = seq(2, 8, by = 1)) +
  scale_y_continuous(breaks = seq(0, 38, by = 2)) +
  theme_minimal(base_size = 14, base_family = "atkinson") +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    legend.position = "none"
  ) +
  labs(
    title = "Mothering Duration",
    x = "Parity",
    y = "Mothering Duration (Years)"
    #fill = "Proportion"
  )

# saturation heatmap

heatmap_counts <- data2 %>%
  mutate(saturation_rounded = round(intensity_life2, 2)) %>%
  filter(saturation_rounded >= 0 & saturation_rounded <= 0.5) %>%
  group_by(parity, saturation_rounded) %>%
  summarise(count = n(), .groups = 'drop')

heatmap_full_grid_sat <- heatmap_counts %>%
  tidyr::complete(
    parity = seq(2, 8),
    saturation_rounded = seq(0, 0.5, by = 0.01),
    fill = list(count = 0)
  ) %>%
  group_by(parity) %>%
  mutate(proportion = count / max(sum(count), 1)) %>%
  mutate(proportion = ifelse(proportion == 0, NA, proportion)) %>%
  ungroup()

parity_saturation_heat <- ggplot(heatmap_full_grid_sat, aes(x = parity, y = saturation_rounded, fill = proportion)) +
  geom_tile() +
  scale_fill_distiller(palette = "YlGnBu", direction = 1, trans = "sqrt", na.value = "white", limits = c(0, 0.20), oob = scales::squish) +
  scale_x_continuous(breaks = seq(2, 8, by = 1)) +
  scale_y_continuous(breaks = seq(0, 0.5, by = 0.05), labels = scales::percent) +
  theme_minimal(base_size = 14, base_family = "atkinson") +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank()
  ) +
  labs(
    title = "Mothering Saturation",
    x = "Parity",
    y = "Mothering Saturation (% of Life)",
    fill = "Parity-Specific Proportion"
  )

# plot duration and saturation heat maps side by side

fig2 <- parity_span_heat + parity_saturation_heat

######################## Figure 3. heatmaps of saturation by duration  ########################

data3 <- data %>% filter(parity >= 2 & int2 <=36)

heatmap_counts <- data3 %>%
  mutate(
    int2_rounded = round(int2),
    saturation_rounded = round(intensity_life2, 2)
  ) %>%
  filter(
    int2_rounded >= 1 & int2_rounded <= 36,
    saturation_rounded >= 0 & saturation_rounded <= 0.5
  ) %>%
  group_by(int2_rounded, saturation_rounded) %>%
  summarise(count = n(), .groups = 'drop')

heatmap_full_grid <- heatmap_counts %>%
  tidyr::complete(
    int2_rounded = seq(1, 36, by = 1), 
    saturation_rounded = seq(0, 0.5, by = 0.01), 
    fill = list(count = 0) 
  ) %>%
  group_by(int2_rounded) %>%
  mutate(proportion = count / max(sum(count), 1)) %>%
  ungroup()

heatmap_full_grid2 <- heatmap_full_grid
heatmap_full_grid2$proportion[heatmap_full_grid2$proportion==0] <- NA
heatmap_full_grid2 <- heatmap_full_grid2[heatmap_full_grid2$int2_rounded>=2 & heatmap_full_grid2$int2_rounded<=36,]

fig3 <- ggplot(heatmap_full_grid2, aes(x = int2_rounded, y = saturation_rounded, fill = proportion)) +
  geom_tile() +
  scale_fill_distiller(palette = "YlGnBu", direction = 1, trans = "sqrt", na.value = "white") +
  scale_x_continuous(breaks = seq(2, 36, by = 2)) + 
  scale_y_continuous(
    breaks = seq(0, 0.5, by = 0.05),
    labels = percent
  ) +
  theme_minimal(base_size = 14, base_family = "atkinson") +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5),
    panel.grid.major = element_blank(), 
    panel.grid.minor = element_blank()
  ) +
  labs(
    #title = "Heatmap of Mothering Saturation by Duration",
    #subtitle = "For Women with Parity 2+",
    x = "Mothering Duration (Years)",
    y = "Mothering Saturation (% of Life)",
    fill = "Proportion"
  )

######################## Figure 4. boxplots summarizing differences in deviations by parity  ########################

fig4 <- data_prop_dist %>%
  mutate(parity = factor(parity)) %>%
  ggplot(aes(x = parity, y = prop_dist_ratio, fill = parity)) +
  geom_boxplot(fill = "#AC543E", outlier.alpha = 0.25, alpha = 0.75) +
  theme_minimal() +
  labs(
    #title = "Distribution of Diff in Relative Deviation by Parity",
    caption = "*Relative deviations = the proportion larger/smaller an individual’s deviation/saturation is relative to the parity-specific median\nAbsolute difference in relative deviations = duration deviation - saturation deviation",
    x = "Parity",
    y = "Absolute Difference in Relative Deviation*"
  ) +
  theme(
    legend.position = "none",
    plot.caption = element_text(size = 5)) +
  scale_y_continuous(breaks = seq(-0.5, 2.5, by = 0.5)) +
  coord_cartesian(ylim = c(-0.75, 2.5)) +
  theme_minimal(base_size = 14, base_family = "atkinson")

######################## Figure 5. slope plot of duration by TFR and by education  ########################

data <- data %>%
  filter(!is.na(educ_cat)) %>% # removing NAs
  mutate(
    educ_cat = factor(
      case_when(
        educ_cat %in% c("Less than Primary", "Completed Primary") ~ "Primary or Less",
        educ_cat == "Completed Secondary" ~ "Completed Secondary",
        educ_cat == "Post Secondary" ~ "Post Secondary"),
      levels = c("Primary or Less", "Completed Secondary", "Post Secondary"))) # re-factoring educ categories to combine lowest 2

# we weight the 3 dots to the far left of the graph more in order to pull the smoothed line closer to them for aesthetic purposes
plot_data2_weighted <- data %>%
  group_by(Country, int_year, educ_cat) %>%
  summarise(
    mean_int2 = weighted.mean(int2, w = global_weight, na.rm = TRUE),
    TFR_estimate = weighted.mean(TFR_estimate, w = global_weight, na.rm = TRUE),
    n_group = n(),
    .groups = 'drop'
  ) %>%
  filter(n_group >= 50)

min_tfr <- floor(min(plot_data2_weighted$TFR_estimate, na.rm = TRUE))
max_tfr <- ceiling(max(plot_data2_weighted$TFR_estimate, na.rm = TRUE))

hk_replicated <- plot_data2_weighted %>%
  filter(Country == "Hong Kong") %>%
  uncount(6) # for all rows that have Country == Hong Kong, replicate those rows 6 times

plot_data2_weighted2 <- plot_data2_weighted %>%
  filter(Country != "Hong Kong") %>%
  bind_rows(hk_replicated) # adding all the hong kong rows to dataset

# plot
fig5 <- ggplot(plot_data2_weighted2, aes(x = TFR_estimate, y = mean_int2, group = educ_cat, color = educ_cat)) +
  geom_point(aes(alpha = (Country == "Hong Kong")), size = 2.5) +
  scale_alpha_manual(values = c("TRUE" = 0.1, "FALSE" = 0.5), guide = "none") +
  geom_smooth(method = "loess", se = FALSE, linewidth = 1.2) +
  scale_color_manual(values = c("#B97C75", "#e59903", "#9bc5c6", "#5D7490")) +
  labs(
    #title = "Mean Mothering Duration by Education Level and TFR",
    x = "Cohort Completed Fertility Rate",
    y = "Mothering Duration (Years)",
    color = "Educational Attainment"
  ) +
  theme_minimal(base_size = 14, base_family = "atkinson") +
  theme(
    legend.position = "top",
    plot.title = element_text(face = "bold"),
    axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1),
    #panel.grid.major.x = element_blank(),
    panel.grid.minor.y = element_blank()
  ) +
  scale_x_continuous(breaks = seq(from = min_tfr, to = max_tfr, by = 0.5))

############################################################# supplemental #############################################################

######################## Table S3. table of percent distances and differences  ########################

data_prop_dist <- data %>%
  filter(parity >=2 & parity <= 8) %>%
  group_by(parity) %>%
  mutate(prop_distance_dur = (int2 - median(int2, na.rm = TRUE)) / median(int2, na.rm = TRUE)) %>%
  mutate(prop_distance_sat = (intensity_life2 - median(intensity_life2, na.rm = TRUE)) / median(intensity_life2, na.rm = TRUE)) %>%
  mutate(prop_dist_ratio = prop_distance_dur - prop_distance_sat) %>%
  ungroup()

tables3 <- data_prop_dist %>%
  filter(parity >= 2 & parity <= 8) %>%
  group_by(parity) %>%
  summarise(
    parity_median_dur = median(int2, na.rm = TRUE),
    parity_median_sat = median(intensity_life2, na.rm = TRUE),
    prop_at_0 = mean(abs(prop_dist_ratio) <= 0.01, na.rm = TRUE),
    prop_within_0_1 = mean(abs(prop_dist_ratio) <= 0.1, na.rm = TRUE),
    prop_within_0_5 = mean(abs(prop_dist_ratio) <= 0.5, na.rm = TRUE),
    min_dist_dur = min(prop_distance_dur, na.rm = TRUE),
    max_dist_dur = max(prop_distance_dur, na.rm = TRUE),
    min_dist_sat = min(prop_distance_sat, na.rm = TRUE),
    max_dist_sat = max(prop_distance_sat, na.rm = TRUE)
  )

# unmute below to export table to excel

#write.xlsx(prop_dist_summary, file = "R Output and Crosstabs/prop_dist_summary.xlsx", na.string = "")

######################## Figure S1. duration - means, medians, IQRs of full and mothers only samples  ########################

svy_data <- combined_data %>%
  as_survey_design(ids = 1, weights = global_weight)

fig1s <- function(combined_data) {

  region_palette <- list(
    "East Asia"                   = c("#0072B2", "#B8E5FF"),
    "Americas"                    = c("#009E73", "#B8FFEC"),
    "Europe"                      = c("#E69F00", "#FFE8B8"),
    "Northern Africa/Middle East" = c("#D55E00", "#FFD7B8"),
    "South Asia"                  = c("#56B4E9", "#C0E3F7"),
    "Sub-Saharan Africa"          = c("#CC79A7", "#EBCBDD")
  )

  color_vector <- unlist(lapply(names(region_palette), function(reg) {
    cols <- region_palette[[reg]]
    setNames(cols, c(paste0(reg, ".Full Sample"), paste0(reg, ".Mothers Only")))
  }))

  region_dark_colors <- sapply(region_palette, function(x) x[1])

  svy_data <- combined_data %>%
    as_survey_design(ids = 1, weights = global_weight)

  df_summary <- svy_data %>%
    filter(!is.na(int2)) %>%
    group_by(Region, Country, sample_type) %>%
    summarise(
      mean_int2   = survey_mean(int2, na.rm = TRUE),
      quantiles   = survey_quantile(int2, quantiles = c(0.25, 0.75), na.rm = TRUE),
      mean_tfr    = survey_mean(TFR_estimate, na.rm = TRUE),
      median_int2 = survey_median(int2, na.rm = TRUE),
      .groups     = "drop"
    ) %>%
    rename(
      q25_int2 = quantiles_q25,
      q75_int2 = quantiles_q75
    ) %>%
    mutate(
      color_key = paste(Region, sample_type, sep = "."),
      Country   = fct_reorder(Country, mean_tfr)
    )

  bg_color <- "white"
  font_family <- "sans"

  pd <- position_dodge(width = 0.5)

  ggplot(df_summary, aes(x = Country, group = sample_type)) +
    geom_errorbar(
      aes(ymin = q25_int2, ymax = q75_int2, color = color_key),
      width = 0.5,
      linewidth = 1.1,
      position = pd) +
    scale_color_manual(
      name = "Region & Sample",
      values = color_vector,
      labels = function(x) gsub("\\.", " - ", x),
      guide = guide_legend(order = 2)
    ) +
    ggnewscale::new_scale_color() +
    geom_point(
      aes(y = mean_int2, shape = "Mean"),
      color = "black",
      size = 1.5,
      position = pd
    ) +
    geom_point(
      aes(y = median_int2, shape = "Median", color = Region),
      size = 1.5,
      position = pd
    ) +
    scale_color_manual(
      values = region_dark_colors,
      guide = "none"
    ) +
    scale_shape_manual(
      name = "Statistic",
      values = c("Mean" = 16, "Median" = 16),
      guide = guide_legend(
        order = 1,
        override.aes = list(
          color = c("Mean" = "black", "Median" = "#A82C38")
        )
      )
    ) +
    labs(
      x = "",
      y = "Mothering Duration (Years)"
    ) +
    theme_minimal(base_size = 14, base_family = "atkinson") +
    theme(
      panel.background = element_rect(fill = bg_color, color = NA),
      plot.background  = element_rect(fill = bg_color, color = NA),
      axis.text.x      = element_text(angle = 90, vjust = 0.5, hjust = 1, size = 12),
      plot.margin = margin(10, 10, 10, 10),
      plot.title = element_text(face = "bold"),
      plot.title.position = "plot",
      plot.subtitle = element_textbox_simple(margin = margin(t = 4, b = 16), size = 10)) +
    scale_y_continuous(limits = c(0, 30), breaks = seq(0, 30, by = 10))
}

######################## Figure S2. distribution of mean mothering saturation with IQR  ########################

df_summary <- svy_data %>%
  filter(!is.na(intensity_life2)) %>%
  group_by(Region, Country) %>%
  summarise(
    mean_intensity_life2 = survey_mean(intensity_life2, na.rm = TRUE),
    quant_intensity_life2 = survey_quantile(intensity_life2, quantiles = c(0.25, 0.75), na.rm = TRUE),
    mean_tfr = survey_mean(TFR_estimate, na.rm = TRUE)
  )

data_raw <- data %>%
  filter(!is.na(intensity_life2)) %>%
  left_join(df_summary %>% select(Country, mean_tfr), by = "Country")

bg_color <- "white"
font_family <- "sans"

fig2s <- ggplot() +
  geom_errorbar(
    data = df_summary,
    aes(x = mean_tfr, ymin = quant_intensity_life2_q25, ymax = quant_intensity_life2_q75, group = Country, color = Region),
    linewidth = 0.75,
    width = 0.05,
    alpha = 0.8
  ) +
  geom_point(
    data = df_summary,
    aes(x = mean_tfr, y = mean_intensity_life2, color = Region),
    size = 2
  ) +
  coord_flip(clip = "off") +
  labs(
    #title = "Global Distribution of Mothering Saturation",
    #subtitle = "Dot = Weighted Mean, Bar = 25th to 75th Percentile",
    x = "Completed Cohort Fertility Rate",
    y = "Mothering Saturation (% of Life)",
    color = "Region"
  ) +
  scale_color_manual(
    values = c("#009E73", "#0072B2", "#E69F00", "#D55E00", "#56B4E9", "#CC79A7")
  ) +
  theme_minimal(base_size = 14, base_family = "atkinson") +
  theme(
    plot.background = element_rect(color = NA, fill = bg_color),
    panel.grid = element_blank(),
    panel.grid.major.x = element_line(linewidth = 0.1, color = "grey75"),
    plot.title = element_text(face = "bold"),
    plot.title.position = "plot",
    plot.subtitle = element_textbox_simple(margin = margin(t = 4, b = 16), size = 10),
    axis.text.y = element_text(hjust = 0, margin = margin(r = -10), face = "bold"),
    plot.margin = margin(10, 10, 10, 10),
    legend.position = "inside",
    legend.position.inside = c(0.85, 0.1),
    legend.background = element_rect(fill = bg_color, color = NA)
  ) +
  scale_x_continuous(breaks = 1:8, limits = c(1, 8)) +
  scale_y_continuous(limits = c(0, 0.4), breaks = seq(0, 1, by = 0.1), labels = percent)

######################## Figure S3. saturation - means, medians, IQRs of full and mothers only samples ########################

fig3s <- function(combined_data) {

  region_palette <- list(
    "East Asia"                   = c("#0072B2", "#B8E5FF"),
    "Americas"                    = c("#009E73", "#B8FFEC"),
    "Europe"                      = c("#E69F00", "#FFE8B8"),
    "Northern Africa/Middle East" = c("#D55E00", "#FFD7B8"),
    "South Asia"                  = c("#56B4E9", "#C0E3F7"),
    "Sub-Saharan Africa"          = c("#CC79A7", "#EBCBDD"))

  color_vector <- unlist(lapply(names(region_palette), function(reg) {
    cols <- region_palette[[reg]]
    setNames(cols, c(paste0(reg, ".Full Sample"), paste0(reg, ".Mothers Only")))
  }))

  region_dark_colors <- sapply(region_palette, function(x) x[1])

  svy_data <- combined_data %>%
    as_survey_design(ids = 1, weights = global_weight)

  df_summary <- svy_data %>%
    filter(!is.na(intensity_life2)) %>%
    group_by(Region, Country, sample_type) %>%
    summarise(
      mean_saturation = survey_mean(intensity_life2, na.rm = TRUE),
      quantiles = survey_quantile(intensity_life2, quantiles = c(0.25, 0.75), na.rm = TRUE),
      mean_tfr = survey_mean(TFR_estimate, na.rm = TRUE),
      median_saturation = survey_median(intensity_life2, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    rename(
      q25_sat = quantiles_q25,
      q75_sat = quantiles_q75
    ) %>%
    mutate(
      color_key = paste(Region, sample_type, sep = "."),
      Country   = fct_reorder(Country, mean_tfr)
    )

  bg_color <- "white"
  font_family <- "sans"

  pd <- position_dodge(width = 0.5)

  ggplot(df_summary, aes(x = Country, group = sample_type)) +
    geom_errorbar(
      aes(ymin = q25_sat, ymax = q75_sat, color = color_key),
      width = 0.5,
      linewidth = 1.1,
      position = pd) +
    scale_color_manual(
      name = "Region & Sample",
      values = color_vector,
      labels = function(x) gsub("\\.", " - ", x),
      guide = guide_legend(order = 2)
    ) +
    ggnewscale::new_scale_color() +
    geom_point(
      aes(y = mean_saturation, shape = "Mean"),
      color = "black",
      size = 1.5,
      position = pd
    ) +
    geom_point(
      aes(y = median_saturation, shape = "Median", color = Region),
      size = 1.5,
      position = pd
    ) +
    scale_color_manual(
      values = region_dark_colors,
      guide = "none"
    ) +
    scale_shape_manual(
      name = "Statistic",
      values = c("Mean" = 16, "Median" = 16),
      guide = guide_legend(
        order = 1,
        override.aes = list(
          color = c("Mean" = "black", "Median" = "#A82C38")
        )
      )
    ) +
    labs(
      x = "",
      y = "Mothering Saturation (Proportion)"
    ) +
    theme_minimal(base_size = 14, base_family = "atkinson") +
    theme(
      panel.background = element_rect(fill = bg_color, color = NA),
      plot.background  = element_rect(fill = bg_color, color = NA),
      axis.text.x      = element_text(angle = 90, vjust = 0.5, hjust = 1, size = 12),
      plot.margin = margin(10, 10, 10, 10),
      plot.title = element_text(face = "bold"),
      plot.title.position = "plot",
      plot.subtitle = element_textbox_simple(margin = margin(t = 4, b = 16), size = 10)) +
    scale_y_continuous(limits = c(0, 0.4), breaks = seq(0, 4, by = 0.1))
}

######################## print results  ########################

summary_table_weights
fig1
fig2
fig3
fig4
fig5
tables3
fig1s
fig2s
fig3s
